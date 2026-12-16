{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE MagicHash #-}
-- | rlv-b2-selftest (lane-HPSCENE, 2026-12-04; Envy B2 job). Clean room: the public RLV spec + our code.
--
-- CLAIMS
--  (1) item flags -> layer / stored point; the lock checks stop refusing conservatively when known.
--  (2) the checked point is sent ONLY while an attachment lock is live (else 0).
--  (3) @getoutfit / @getgroup / @findfolder / @getpath:<layer> / bare @detach=force / forced-sit rules.
--  (4) SOLE-FORCER: maps written by the real B2 writers (insertNodesStrict, publishNodes, casPublish +
--      expirePrune / mergeSnapshot) hold NO thunk (GHC.Exts.Heap walk, nothing forced by the walk).
--  (5) TIMING: a 50K-entry ingest, master publishNodes (inlined) vs B2 (RLV_B2_TIMING_FOLDERS x 100
--      entries, RLV_B2_TIMING_REPS interleaved pairs, median [min..max]); and per-write cost of
--      insertNodesStrict into a 1K vs a 50K map (cost = what changed, not the map size).
--  (6) CONCURRENT: 4 threads x 2000 writes through insertNodesStrict and through each CAS twin
--      (casIORefExactInv, casIORefExact): every write applied, none lost, no livelock (60 s cap), retries > 0.
-- NEG (RLV_B2_NEG=1): master behaviour at every seam the claims test (no flags -> unknown layer / no
--  point, point always 0, no forced-sit rule, master's lazy writers inlined; (6) = read / yield / write,
--  no CAS). Must exit 1.
module Main (main) where

import qualified OpenGirl.Env
import Control.Concurrent (forkOn, getNumCapabilities, newEmptyMVar, putMVar, readMVar, setNumCapabilities, takeMVar, yield)
import Control.Exception (SomeException, evaluate, try)
import Control.Monad (forM, forM_, unless, when)
import qualified Data.ByteString as BS
import Data.IORef
import Data.Either (isRight)
import Data.List (isPrefixOf, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (getCurrentTime, UTCTime(..))
import Data.Word (Word8)
import GHC.Clock (getMonotonicTime)
import GHC.Exts (isTrue#, reallyUnsafePtrEquality#)
import qualified GHC.Exts.Heap as H
import System.Environment (lookupEnv)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hFlush, stdout)
import System.Timeout (timeout)
import GHC.Stats (RTSStats(mutator_elapsed_ns, gc_elapsed_ns, major_gcs, gcs, allocated_bytes), getRTSStats, getRTSStatsEnabled)
import System.Mem (performMajorGC, performMinorGC)
import Text.Read (readMaybe)

import LLCommon.UUID (LLUUID(..), uuidToString)
import Viewer.AvatarAttachmentCache (casIORefExact, casPublish, expirePrune, mergeSnapshot)
import Viewer.AvatarCache (CachedAttachment(..))
import Viewer.GUI.PanelState (InventoryState(..), newInventoryState)
import Viewer.InventoryHandler (casIORefExactInv, insertNodesStrict, publishNodes, invEntryChars, rlvFindFolderPath)
import Viewer.InventoryModel (InvEntry(..))
import Viewer.RLV (processRLVMessage)
import Viewer.RLVLocks
import Viewer.RLVState
import Viewer.SceneTypes (defaultVolumeParams)
import Viewer.UdpCircuit (parseAgentDataUpdate)

-- ---------------------------------------------------------------- harness

data Res = Res { rPass :: IORef Int, rFail :: IORef Int }

check :: Res -> String -> Bool -> IO ()
check r name ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  hFlush stdout
  modifyIORef' (if ok then rPass r else rFail r) (+ 1)

collar :: Text
collar = "c0110000-0000-0000-0000-0000000000a2"

-- | Live restrictions from (command, option) pairs, through the real store.
liveRs :: [(Text, Text)] -> IO [RLVRestriction]
liveRs cmds = do
  st <- newRLVStateData
  forM_ cmds $ \(c, o) -> rlvAddRestriction st c o collar "collar" 0 Nothing
  now <- getCurrentTime
  rlvLiveRestrictions now <$> readIORef (rlvRestrictions st)

-- | Unevaluated closures reachable from a value, WITHOUT forcing anything: constructors are walked
-- through their pointer fields, indirections / evaluated blackholes followed. Bounded.
-- Also returns the first thunk met as "<kind>@<visit index>" ("-" = none; index 0 = the root).
thunksIn :: a -> IO (Int, String)
thunksIn x0 = go [H.asBox x0] (0 :: Int) 0 "-"
  where
    go [] _ n fk = pure (n, fk)
    go _ seen n fk | seen > 2000000 = pure (n, fk)
    go (H.Box b : rest) seen n fk = do
      c <- H.getClosureData b
      let hit k = go rest (seen + 1) (n + 1) (if fk == "-" then k ++ "@" ++ show seen else fk)
      case c of
        H.ThunkClosure{}                    -> hit "THUNK"
        H.APClosure{}                       -> hit "AP"
        H.SelectorClosure{}                 -> hit "SELECTOR"
        H.APStackClosure{}                  -> hit "AP_STACK"
        H.BlackholeClosure{ H.indirectee = i } -> go (i : rest) (seen + 1) n fk
        H.IndClosure{ H.indirectee = i }    -> go (i : rest) (seen + 1) n fk
        H.ConstrClosure{ H.ptrArgs = ps }   -> go (ps ++ rest) (seen + 1) n fk
        _                                   -> go rest (seen + 1) n fk

-- | The closure kind at the root (indirections followed), so a HEAP line says WHERE a thunk sits
-- (0e9df47d6: thunks=1 in every case = a selector thunk at the root, from atomicModifyIORef').
rootKind :: a -> IO String
rootKind x0 = go (H.asBox x0) (0 :: Int)
  where
    go (H.Box b) d = do
      c <- H.getClosureData b
      case c of
        H.BlackholeClosure{ H.indirectee = i } | d < 16 -> go i (d + 1)
        H.IndClosure{ H.indirectee = i }       | d < 16 -> go i (d + 1)
        H.ConstrClosure{}   -> pure "constr"
        H.SelectorClosure{} -> pure "SELECTOR-THUNK"
        H.ThunkClosure{}    -> pure "THUNK"
        H.APClosure{}       -> pure "AP-THUNK"
        _                   -> pure "other"

uuidN :: Int -> LLUUID
uuidN i = LLUUID (BS.pack (replicate 12 0xB2 ++ [ fromIntegral (i `div` 16777216), fromIntegral (i `div` 65536)
                                                , fromIntegral (i `div` 256), fromIntegral i :: Word8 ]))

mkCA :: LLUUID -> LLUUID -> CachedAttachment
mkCA u p = CachedAttachment
  { caFullID = u, caParentFullID = p, caPCode = 9, caMaterial = 0, caClickAction = 0, caState = 0
  , caUpdateFlags = 0, caScaleX = 1, caScaleY = 1, caScaleZ = 1, caPosX = 0, caPosY = 0, caPosZ = 0
  , caRotX = 0, caRotY = 0, caRotZ = 0, caRotW = 1, caVolume = defaultVolumeParams, caTextureIDs = []
  , caFaceData = [], caMeshID = Nothing, caIsSculpt = False, caSculptID = Nothing, caSculptType = 0
  , caRenderMaterials = Map.empty, caGLTFOverrides = Map.empty }

itemE :: Int -> Int -> InvEntry
itemE i fl = InvEntryItem ("item " ++ show i) (uuidToString (uuidN i)) 6 6 (uuidToString (uuidN (i + 7000000)))
                          "" "" 0 0 0 "" fl

-- | master's publishNodes, inlined (forces only the touched buckets' spines; no key characters).
publishNodesMaster :: InventoryState -> [String] -> (Map.Map String [InvEntry] -> Map.Map String [InvEntry]) -> IO ()
publishNodesMaster inv touched f = loop
  where
    loop = do
      old <- readIORef (invNodes inv)
      new <- evaluate (f old)
      _ <- evaluate (sum [ length es | k <- touched, Just es <- [Map.lookup k new] ])
      ok <- atomicModifyIORef' (invNodes inv) $ \cur ->
              if isTrue# (reallyUnsafePtrEquality# cur old) then (new, True) else (cur, False)
      unless ok loop

-- ---------------------------------------------------------------- world for processRLVMessage

data World = World
  { wSaid :: IORef [(Int, Text)], wSits :: IORef [Text], wDetach :: IORef [[Text]], wAsked :: IORef Int
  , wLayers :: IORef (Maybe [(Text, Int)]), wDist :: IORef (Maybe Double) }

mkActs :: World -> RLVActions
mkActs w = RLVActions
  { rlvaForceSit = \u -> modifyIORef' (wSits w) (u :), rlvaUnsit = pure ()
  , rlvaTeleportGlobal = \_ _ _ -> pure (), rlvaSendChat = \c t -> modifyIORef' (wSaid w) ((c, t) :)
  , rlvaAttachPath = \_ _ -> pure (), rlvaDetachPath = \_ _ -> pure (), rlvaGetInvWorn = \_ -> pure ""
  , rlvaRemOutfit = pure ()
  , rlvaWornAtts = pure [ RLVWornAtt "i-collar" "r-collar" (Just 39), RLVWornAtt "i-shirt" "r-shirt" (Just 1)
                        , RLVWornAtt "" "r-ghost" (Just 2) ]
  , rlvaDetachItems = \is -> modifyIORef' (wDetach w) (is :)
  , rlvaRootOf = \_ -> pure Nothing, rlvaSitTarget = pure Nothing, rlvaGetInv = \_ -> pure ""
  , rlvaItemPaths = \is -> pure [ p | i <- is, Just p <- [lookup i [("i-pants", "outfits/pants")]] ]
  , rlvaWornLayers = readIORef (wLayers w), rlvaFindFolder = \_ -> pure ""
  , rlvaSeatDistance = \_ -> readIORef (wDist w), rlvaRequestAgentData = modifyIORef' (wAsked w) (+ 1) }

freshW :: IO (RLVStateData, World)
freshW = do
  st <- newRLVStateData
  w <- World <$> newIORef [] <*> newIORef [] <*> newIORef [] <*> newIORef 0 <*> newIORef Nothing <*> newIORef Nothing
  writeIORef (rlvActions st) (Just (mkActs w))
  pure (st, w)

-- ---------------------------------------------------------------- main

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  neg <- (== Just "1") <$> lookupEnv "RLV_B2_NEG"
  res <- Res <$> newIORef 0 <*> newIORef 0
  putStrLn ("rlv-b2-selftest NEG=" ++ show neg)
  -- master behaviour at each seam under NEG
  let itemLayer at fl = if neg then RLVLayerUnknown (at == 13) else rlvItemLayer at fl
      itemPoint fl    = if neg then Nothing else rlvItemPoint fl
      sendPoint rs t  = if neg then 0 else rlvSendPoint rs t
      sitBlocked rs d = if neg then Nothing else rlvForceSitBlockedBy rs d

  -- (1) flags -> layer / point
  check res "layer: body part flags 2 = hair" (itemLayer 13 2 == RLVLayerType 2)
  check res "layer: clothing flags 0x104 = shirt (low byte)" (itemLayer 5 0x104 == RLVLayerType 4)
  check res "layer: clothing flags 0 = unknown (0 is a body type)" (rlvItemLayer 5 0 == RLVLayerUnknown False)
  check res "layer: body part flags 7 = unknown" (rlvItemLayer 13 7 == RLVLayerUnknown True)
  check res "point: flags 9 = spine; 0x89 = spine (add bit cleared); 0 = none"
    (itemPoint 9 == Just 9 && itemPoint 0x89 == Just 9 && rlvItemPoint 0 == Nothing)
  rsSkull <- liveRs [("addattach", "skull")]
  check res "attach: @addattach:skull=n, item stored on spine = allowed (B1 refused: point unknown)"
    (rlvAttachVerdict id rsSkull [] (itemPoint 9) True == RLVWearOk)
  check res "attach: same lock, flags name no point = still refused (conservative)"
    (case rlvAttachVerdict id rsSkull [] (rlvItemPoint 0) True of RLVWearRefused _ -> True; _ -> False)
  rsPants <- liveRs [("addoutfit", "pants")]
  check res "outfit: @addoutfit:pants=n, a shirt by its flags = allowed (B1 refused: layer unknown)"
    (rlvOutfitBlockedBy rsPants True (itemLayer 5 4) == Nothing)
  check res "outfit: same lock, pants by its flags = refused"
    (rlvOutfitBlockedBy rsPants True (itemLayer 5 5) /= Nothing)

  -- (2) point sent
  rsOutfit <- liveRs [("addoutfit", "pants")]
  rsRem <- liveRs [("remattach", "")]
  check res "send point: no lock = 0" (sendPoint [] (Just 9) == 0)
  check res "send point: outfit lock only = 0" (sendPoint rsOutfit (Just 9) == 0)
  check res "send point: attachment lock live + known point = that point" (sendPoint rsRem (Just 9) == 9)
  check res "send point: attachment lock live + unknown point = 0" (rlvSendPoint rsRem Nothing == 0)

  -- (3a) pure replies + sit rule
  check res "getoutfit: 16 digits, spec order (shirt pants skin eyes hair shape worn)"
    (rlvGetOutfitReply "" [4, 5, 0, 1, 2, 3] == Just "0011000001111000")
  check res "getoutfit:<part>: one digit; unknown part = no reply"
    (rlvGetOutfitReply "pants" [5] == Just "1" && rlvGetOutfitReply "socks" [5] == Just "0"
     && rlvGetOutfitReply "bogus" [5] == Nothing)
  rsSit <- liveRs [("sit", "")]
  rsUnsit <- liveRs [("unsit", "")]
  rsTp <- liveRs [("sittp", "")]
  rsTp2 <- liveRs [("sittp", "5"), ("sittp", "3")]
  let tagged t m = maybe False (T.isPrefixOf t) m
  check res "force sit: @sit=n discards (reason=sit=n)" (tagged "reason=sit=n" (sitBlocked rsSit (Just 0.5)))
  check res "force sit: @unsit=n discards (reason=unsit=n)" (tagged "reason=unsit=n" (sitBlocked rsUnsit (Just 0.5)))
  check res "force sit: @sittp, seat 2 m = discarded (reason=sittp-distance)" (tagged "reason=sittp-distance" (sitBlocked rsTp (Just 2)))
  check res "force sit: @sittp, distance unknown = discarded (reason=sittp-unknown)" (tagged "reason=sittp-unknown" (sitBlocked rsTp Nothing))
  check res "force sit: @sittp, seat 1 m = allowed; no restriction = allowed"
    (rlvForceSitBlockedBy rsTp (Just 1) == Nothing && rlvForceSitBlockedBy [] Nothing == Nothing)
  check res "force sit: @sittp:5 + @sittp:3, seat 4 m = discarded (smallest limit)" (tagged "reason=sittp-distance" (sitBlocked rsTp2 (Just 4)))
  let (cx, cy, cz) = rlvChildWorldPos (10, 20, 30) (0, 0, sqrt 0.5, sqrt 0.5) (1, 0, 0)
  check res "child prim world position: 90 deg about Z turns +X into +Y"
    (abs (cx - 10) < 1e-5 && abs (cy - 21) < 1e-5 && abs (cz - 30) < 1e-5)

  -- (3b) AgentDataUpdate parse + the active group
  let var1 s = let b = BS.pack (map (fromIntegral . fromEnum) (s ++ "\0")) in BS.cons (fromIntegral (BS.length b)) b
      aidB = BS.replicate 16 0xA1
      gidB = BS.replicate 16 0x61
      body = BS.concat [aidB, var1 "First", var1 "Last", var1 "Title", gidB, BS.replicate 8 0, var1 "OpenGirl Group"]
  check res "AgentDataUpdate parse: agent, active group id, name"
    (case parseAgentDataUpdate body of
       Just (a, g, n) -> a == LLUUID aidB && g == LLUUID gidB && T.dropWhileEnd (== '\0') (T.pack n) == "OpenGirl Group"
       Nothing -> False)
  check res "AgentDataUpdate parse: truncated body = Nothing" (parseAgentDataUpdate (BS.take (BS.length body - 4) body) == Nothing)

  writeIORef rlvActiveGroupRef Nothing
  do (st, w) <- freshW
     _ <- processRLVMessage st "@getgroup=2222" collar "collar"
     s0 <- readIORef (wSaid w)
     asked <- readIORef (wAsked w)
     check res "@getgroup before AgentDataUpdate: NO reply, AgentDataUpdate requested" (null s0 && asked == 1)
     rlvSetActiveGroup False "OpenGirl Group"
     _ <- processRLVMessage st "@getgroup=2223" collar "collar"
     rlvSetActiveGroup False ""   -- a named group id with no name: not an answer, kept
     _ <- processRLVMessage st "@getgroup=2224" collar "collar"
     rlvSetActiveGroup True ""
     _ <- processRLVMessage st "@getgroup=2225" collar "collar"
     s1 <- reverse <$> readIORef (wSaid w)
     check res "@getgroup: the active group's name; kept on an empty name; \"none\" for the null group"
       (s1 == [(2223, "OpenGirl Group"), (2224, "OpenGirl Group"), (2225, "none")])

  -- (3c) getoutfit / getpath:<layer> / bare detach / force sit through the RLV front end
  do (st, w) <- freshW
     _ <- processRLVMessage st "@getoutfit=2222" collar "collar"
     writeIORef (wLayers w) (Just [("i-shirt", 4), ("i-pants", 5)])
     _ <- processRLVMessage st "@getoutfit=2223,getoutfit:pants=2224,getpathnew:pants=2225" collar "collar"
     s <- reverse <$> readIORef (wSaid w)
     check res "@getoutfit: no reply while layers unknown; then 16 digits, a part digit; @getpathnew:pants = its path"
       (s == [(2223, "0011000000000000"), (2224, "1"), (2225, "outfits/pants")])
     _ <- processRLVMessage st "@detach=force" collar "collar"
     _ <- processRLVMessage st "@remattach=force" collar "collar"
     _ <- processRLVMessage st "@detachall=force" collar "collar"
     d <- reverse <$> readIORef (wDetach w)
     check res "bare @detach=force / @remattach=force: every placed worn attachment (each lock-gated downstream); bare @detachall: nothing"
       (d == [["i-collar", "i-shirt"], ["i-collar", "i-shirt"]])
  do (st, w) <- freshW
     let seat = "5ea70000-0000-0000-0000-0000000000a1"
     _ <- processRLVMessage st ("@sit:" <> seat <> "=force") collar "collar"
     rlvAddRestriction st "sit" "" collar "collar" 0 Nothing
     _ <- processRLVMessage st ("@sit:" <> seat <> "=force") collar "collar"
     sits <- readIORef (wSits w)
     check res "@sit:<uuid>=force: goes through free; discarded under @sit=n" (length sits == 1)

  -- findfolder (pure)
  let nodes = Map.fromList
        [ ("root", [InvEntryFolder "#RLV" "rlv" 0])
        , ("rlv",  [InvEntryFolder "~tmp collar red" "t" 0, InvEntryFolder "collars" "c" 0, InvEntryFolder ".hidden collar red" "h" 0])
        , ("c",    [InvEntryFolder "collar red" "c2" 0, InvEntryFolder "blue" "c1" 0])
        , ("h",    [InvEntryFolder "collar red inner" "h1" 0]) ]
  check res "findfolder: depth-first, every part, '.'/'~' folders skipped"
    (rlvFindFolderPath nodes "root" "collar&&red" == "collars/collar red")
  check res "findfolder: no match / no part = \"\""
    (rlvFindFolderPath nodes "root" "zzz" == "" && rlvFindFolderPath nodes "root" "" == "")

  -- (4) SOLE-FORCER heap views
  do inv <- newInventoryState
     insertNodesStrict inv "folder-a" [itemE 1 0, itemE 2 0]   -- seed (not under test)
     let k = uuidToString (uuidN 0xA)            -- a lazily built key + entry strings, as the create path has
         e = InvEntryFolder "New Folder" (uuidToString (uuidN 0xF)) (-1)
     insertNodesStrict inv k [itemE 3 0]
     if neg then atomicModifyIORef' (invNodes inv) (\m -> (Map.insertWith (++) (uuidToString (uuidN 0xA)) [e] m, ()))
            else insertNodesStrict inv k [e]
     m <- readIORef (invNodes inv)
     (t, fk) <- thunksIn m
     rk <- rootKind m
     putStrLn ("  HEAP invNodes after a folder create: thunks=" ++ show t ++ " root=" ++ rk ++ " firstThunk=" ++ fk)
     check res "HEAP: invNodes after insertNodesStrict holds 0 thunks" (t == 0)
  do now <- getCurrentTime
     _ <- evaluate (utctDay now) >> evaluate (utctDayTime now)   -- the test's own time, evaluated
     let a = uuidN 100; b = uuidN 200
         x = uuidN 101; y = uuidN 102; z = uuidN 103; q = uuidN 201
         seed = Map.fromList [(a, ([mkCA x a, mkCA y x, mkCA z a], now)), (b, ([mkCA q b], now))]
     _ <- evaluate (sum [ length r | (r, _) <- Map.elems seed ])
     ref <- newIORef seed
     (ids, rel) <- if neg
       then atomicModifyIORef' ref $ \cache ->     -- master's expireByFullID body, inlined
              let cas = concatMap (fst . snd) (Map.toList cache)
                  close s = let s' = Set.union s (Set.fromList [ caFullID ca | ca <- cas, Set.member (caParentFullID ca) s ])
                            in if s' == s then s else close s'
                  ids0 = close (Set.singleton x)
                  keep (rows, ts) = (filter (\ca -> Set.notMember (caFullID ca) ids0) rows, ts)
              in (Map.map keep cache, (ids0, True))
       else casPublish ref (expirePrune x)
     c1 <- readIORef ref
     (t1, fk1) <- thunksIn c1
     rk1 <- rootKind c1
     putStrLn ("  HEAP acAllRef after expire: thunks=" ++ show t1 ++ " root=" ++ rk1 ++ " firstThunk=" ++ fk1)
     check res "HEAP: AttachmentCache after expire (casPublish . expirePrune) holds 0 thunks" (t1 == 0)
     check res "expire: closure = the object + its child; the avatar keeps its unrelated row"
       (ids == Set.fromList [x, y] && rel
        && fmap (map caFullID . fst) (Map.lookup a c1) == Just [z] && fmap (map caFullID . fst) (Map.lookup b c1) == Just [q])
     let snap = Map.fromList [(b, ([mkCA (uuidN 202) b], now :: UTCTime))]
     _ <- evaluate (sum [ length r | (r, _) <- Map.elems snap ])
     if neg
       then modifyIORef ref (\old -> Map.unionWith (\(o, _) (n, ts) ->
              (Map.elems (Map.union (Map.fromList [(caFullID ca, ca) | ca <- n]) (Map.fromList [(caFullID ca, ca) | ca <- o])), ts)) old snap)
       else casPublish ref (\old -> (mergeSnapshot old snap, ()))
     c2 <- readIORef ref
     (t2, fk2) <- thunksIn c2
     rk2 <- rootKind c2
     putStrLn ("  HEAP acAllRef after snapshot merge: thunks=" ++ show t2 ++ " root=" ++ rk2 ++ " firstThunk=" ++ fk2)
     check res "HEAP: AttachmentCache after a snapshot merge holds 0 thunks" (t2 == 0)

  -- (5) TIMING: ingest of FOLDERS x 100 entries, master publishNodes vs B2.
  -- RLV_B2_TIMING_FOLDERS (default 500 = 50K entries), RLV_B2_TIMING_REPS (default 1): REPS pairs run
  -- interleaved M B M B ..., each timed run on a fresh map after a major GC (no run pays for the
  -- previous run's garbage). Summary = median [min..max] per arm, ratio of the medians.
  folders <- maybe 500 (max (1 :: Int)) . (>>= readMaybe) <$> lookupEnv "RLV_B2_TIMING_FOLDERS"
  reps <- maybe 1 (max (1 :: Int)) . (>>= readMaybe) <$> lookupEnv "RLV_B2_TIMING_REPS"
  -- With RTS stats on (GHCRTS=-T; the exe has -rtsopts), each run also reports its mutator vs GC
  -- elapsed ms and the GC counts, so a mode split between runs can be put on GC or on the writer.
  statsOn <- getRTSStatsEnabled
  let want = folders * 100
      label = show (want `div` 1000) ++ "K"
      snapStats = if statsOn then Just <$> getRTSStats else pure Nothing
      ingest pub = do
        inv <- newInventoryState
        performMajorGC
        s0 <- snapStats
        t0 <- getMonotonicTime
        forM_ [0 .. folders - 1] $ \f -> do
          let k = uuidToString (uuidN (900000 + f))
              es = [ itemE (f * 100 + i) 4 | i <- [0 .. 99] ]
          _ <- evaluate (sum (map invEntryChars es))   -- the fetch merge forces its entries first
          pub inv [k] (Map.insert k es)
        t1 <- getMonotonicTime
        -- allocated_bytes is brought up to date at a GC: one minor GC (after t1, same in both arms)
        when statsOn performMinorGC
        s1 <- snapStats
        n <- sum . map length . Map.elems <$> readIORef (invNodes inv)
        let split = case (s0, s1) of
              (Just a, Just b) ->
                ( fromIntegral (mutator_elapsed_ns b - mutator_elapsed_ns a) / 1e6 :: Double
                , fromIntegral (gc_elapsed_ns b - gc_elapsed_ns a) / 1e6 :: Double
                , fromIntegral (major_gcs b - major_gcs a) :: Int
                , fromIntegral (gcs b - gcs a) :: Int
                , fromIntegral (allocated_bytes b - allocated_bytes a) / 1e6 :: Double )
              _ -> (-1, -1, -1, -1, -1)
        pure ((t1 - t0) * 1000, n, split)
      fmtSplit (mu, g, mj, ng, al) = if mj < 0 then "" else
        " (mut " ++ show2 mu ++ " gc " ++ show2 g ++ " majors " ++ show mj ++ "/gcs " ++ show ng
        ++ " alloc " ++ show2 al ++ " MB)"
      med xs = let s = sort xs; m = length s
               in if even m then (s !! (m `div` 2 - 1) + s !! (m `div` 2)) / 2 else s !! (m `div` 2)
      span3 xs = show2 (med xs) ++ " [" ++ show2 (minimum xs) ++ ".." ++ show2 (maximum xs) ++ "]"
  _ <- ingest publishNodes                              -- warm-up
  runs <- mapM (\r -> do
      (mo, no, so) <- ingest publishNodesMaster
      (mn, nn, sn) <- ingest publishNodes
      when (reps > 1) $
        putStrLn ("  TIMING ingest " ++ label ++ " pair " ++ show r ++ "/" ++ show reps ++ ": master="
                  ++ show2 mo ++ " ms" ++ fmtSplit so ++ "  B2=" ++ show2 mn ++ " ms" ++ fmtSplit sn)
      pure (mo, no, so, mn, nn, sn)) [1 .. reps]
  let msOlds = [ a | (a, _, _, _, _, _) <- runs ]
      msNews = [ d | (_, _, _, d, _, _) <- runs ]
      mutOlds = [ m | (_, _, (m, _, _, _, _), _, _, _) <- runs ]
      mutNews = [ m | (_, _, _, _, _, (m, _, _, _, _)) <- runs ]
      gcOlds = [ g | (_, _, (_, g, _, _, _), _, _, _) <- runs ]
      gcNews = [ g | (_, _, _, _, _, (_, g, _, _, _)) <- runs ]
      majOlds = [ fromIntegral j :: Double | (_, _, (_, _, j, _, _), _, _, _) <- runs ]
      majNews = [ fromIntegral j :: Double | (_, _, _, _, _, (_, _, j, _, _)) <- runs ]
      alOlds = [ a | (_, _, (_, _, _, _, a), _, _, _) <- runs ]
      alNews = [ a | (_, _, _, _, _, (_, _, _, _, a)) <- runs ]
      nsOk = and [ no == want && nn == want | (_, no, _, _, nn, _) <- runs ]
      msOld = med msOlds
      msNew = med msNews
  if reps > 1
    then putStrLn ("  TIMING ingest " ++ label ++ " x" ++ show reps ++ " (median [min..max]): master="
                   ++ span3 msOlds ++ " ms  B2=" ++ span3 msNews ++ " ms  ratio(medians)="
                   ++ show2 (msNew / max 1e-6 msOld) ++ "  entriesOk=" ++ show nsOk)
    else putStrLn ("  TIMING ingest " ++ label ++ ": master=" ++ show2 msOld ++ " ms  B2=" ++ show2 msNew
                   ++ " ms  ratio=" ++ show2 (msNew / max 1e-6 msOld) ++ "  entries="
                   ++ concat [ show no ++ "/" ++ show nn | (_, no, _, _, nn, _) <- runs ])
  when (reps > 1 && statsOn) $
    putStrLn ("  TIMING ingest " ++ label ++ " x" ++ show reps ++ " MUTATOR (median [min..max]): master="
              ++ span3 mutOlds ++ " ms  B2=" ++ span3 mutNews ++ " ms  ratio(medians)="
              ++ show2 (med mutNews / max 1e-6 (med mutOlds)) ++ "  ALLOC MB: master=" ++ span3 alOlds
              ++ "  B2=" ++ span3 alNews ++ "  ratio(medians)=" ++ show2 (med alNews / max 1e-6 (med alOlds))
              ++ "  GC ms: master=" ++ span3 gcOlds ++ "  B2=" ++ span3 gcNews
              ++ "  majors: master=" ++ span3 majOlds ++ "  B2=" ++ span3 majNews)
  check res ("TIMING: " ++ label ++ " ingest, B2 median within 1.5x master + 20 ms (only the touched keys' characters added)")
    (nsOk && msNew <= msOld * 1.5 + 20)
  let perWrite size = do
        inv <- newInventoryState
        forM_ [0 .. size `div` 100 - 1] $ \f ->
          insertNodesStrict inv (uuidToString (uuidN (800000 + f))) [ itemE (f * 100 + i) 0 | i <- [0 .. 99] ]
        t0 <- getMonotonicTime
        forM_ [0 .. 999 :: Int] $ \i -> insertNodesStrict inv ("new-" ++ show i) [itemE (5000000 + i) 0]
        t1 <- getMonotonicTime
        pure ((t1 - t0) * 1e6 / 1000)
  _ <- perWrite 1000
  usSmall <- perWrite 1000
  usBig <- perWrite 50000
  putStrLn ("  TIMING insertNodesStrict per write: 1K map=" ++ show2 usSmall ++ " us  50K map=" ++ show2 usBig ++ " us")
  check res "TIMING: per-write cost does not scale with the map (50K map <= 5x the 1K map)" (usBig <= usSmall * 5 + 5)

  -- (6) CONCURRENT: nT threads (one per capability, released together) x nM writes. Final state = every write
  -- applied, none lost; a 60 s cap per case catches a livelock. (a) the real invNodes writer insertNodesStrict
  -- (publishNodes -> casIORefExactInv) into 16 shared keys; (b) each twin directly, with its failed-CAS count:
  -- retries > 0 = the contention path really ran. NEG: the same writes as read / yield / write (no CAS) lose writes.
  n0 <- getNumCapabilities
  when (n0 < 4) (setNumCapabilities 4)
  caps <- getNumCapabilities
  let nT = 4 :: Int
      nM = 2000 :: Int
      runThreads :: (Int -> IO a) -> IO (Maybe [Either SomeException a])
      runThreads act = do
        go <- newEmptyMVar
        dones <- forM [0 .. nT - 1] $ \t -> do
          d <- newEmptyMVar
          _ <- forkOn t (try (readMVar go >> act t) >>= putMVar d)
          pure d
        putMVar go ()
        timeout 60000000 (mapM takeMVar dones)
      casCount :: (IORef (Map.Map Int ()) -> Map.Map Int () -> Map.Map Int () -> IO Bool) -> IO (Maybe (Int, Int))
      casCount casFn = do
        ref <- newIORef Map.empty
        r <- runThreads $ \t -> do
          retries <- newIORef (0 :: Int)
          forM_ [0 .. nM - 1] $ \i -> do
            let key = t * nM + i
                loop = do
                  old <- readIORef ref
                  new <- evaluate (Map.insert key () old)
                  if neg
                    then yield >> writeIORef ref new
                    else do
                      ok <- casFn ref old new
                      unless ok (modifyIORef' retries (+ 1) >> loop)
            loop
          readIORef retries
        case r of
          Just rs | all isRight rs -> do
            final <- readIORef ref
            pure (Just (Map.size final, sum [ n | Right n <- rs ]))
          _ -> pure Nothing
  invC <- newInventoryState
  rC <- runThreads $ \t ->
    forM_ [0 .. nM - 1] $ \i -> do
      let k = "conc-" ++ show (i `mod` 16)
          e = itemE (6000000 + t * nM + i) 0
      if neg
        then do
          old <- readIORef (invNodes invC)
          new <- evaluate (Map.insertWith (++) k [e] old)
          yield
          writeIORef (invNodes invC) new
        else insertNodesStrict invC k [e]
  mC <- readIORef (invNodes invC)
  let gotIds = [ entryIdC e | (k, es) <- Map.toList mC, "conc-" `isPrefixOf` k, e <- es ]
      wantIds = Set.fromList [ entryIdC (itemE n 0) | n <- [6000000 .. 6000000 + nT * nM - 1] ]
      c1ok = maybe False (all isRight) rC && length gotIds == nT * nM && Set.fromList gotIds == wantIds
  ci <- casCount casIORefExactInv
  ca <- casCount casIORefExact
  let showC = maybe "TIMEOUT/ERROR" (\(sz, rt) -> "size=" ++ show sz ++ " retries=" ++ show rt)
  putStrLn ("  CONC caps=" ++ show caps ++ " " ++ show nT ++ " threads x " ++ show nM ++ " writes: insertNodesStrict entries="
            ++ show (length gotIds) ++ "/" ++ show (nT * nM) ++ " (" ++ maybe "TIMEOUT" (const "done") rC
            ++ ")  casIORefExactInv " ++ showC ci ++ "  casIORefExact " ++ showC ca)
  check res "CONC: insertNodesStrict, 4 threads x 2000 writes into 16 shared keys: every write applied, none lost, no livelock" c1ok
  check res "CONC: casIORefExactInv, 4 threads x 2000: final size = every write, no livelock" (fmap fst ci == Just (nT * nM))
  check res "CONC: casIORefExact, 4 threads x 2000: final size = every write, no livelock" (fmap fst ca == Just (nT * nM))
  check res "CONC: contention exercised (failed CAS retries > 0), else the case proves nothing"
    (maybe 0 snd ci + maybe 0 snd ca > 0)

  p <- readIORef (rPass res)
  f <- readIORef (rFail res)
  putStrLn ("RLV-B2 SELFTEST: " ++ show p ++ "/" ++ show (p + f) ++ " PASS, " ++ show f ++ " FAIL (NEG=" ++ show neg ++ ")")
  hFlush stdout
  when (f > 0) exitFailure
  exitSuccess
  where
    entryIdC :: InvEntry -> String
    entryIdC e = case e of
      InvEntryItem _ i _ _ _ _ _ _ _ _ _ _ -> i
      InvEntryFolder _ fid _ -> fid
    show2 :: Double -> String
    show2 v = show (fromIntegral (round (v * 100) :: Int) / 100 :: Double)

