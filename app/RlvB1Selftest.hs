{-# LANGUAGE OverloadedStrings #-}
-- | rlv-b1-selftest (lane-HPSCENE, 2026-12-03): RLV B1 offline gate.
-- (a) every wear / take-off / replace entry point's lock check, with NEG cases;
-- (b) the honest query replies through processRLVMessage with fake actions;
-- (c) the early-boot queue: in order, once, nothing lost, [RLV-EARLY] counts.
-- Clean room: public RLV spec v2.9 + our code. Exit 0 = all PASS.
module Main (main) where

import qualified OpenGirl.Env
import Control.Monad (forM, forM_, unless, when)
import Data.IORef
import Data.List (sort)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime(..))
import Data.Text (Text)
import qualified Data.Text as T
import System.Environment (lookupEnv)
import System.Exit (exitFailure, exitSuccess)

import Viewer.RLV (processRLVMessage)
import Viewer.RLVState
import Viewer.RLVLocks
import Viewer.RLVEarly

-- ---------------------------------------------------------------- fixtures
collarItem, collarRoot, collarChild, shirtItem, shirtRoot, hudItem, hudRoot, ghostItem, seat :: Text
collarItem  = "c0110000-0000-0000-0000-000000000001"
collarRoot  = "c0110000-0000-0000-0000-0000000000a1"
collarChild = "c0110000-0000-0000-0000-0000000000a2"
shirtItem   = "5b170000-0000-0000-0000-000000000001"
shirtRoot   = "5b170000-0000-0000-0000-0000000000a1"
hudItem     = "40d00000-0000-0000-0000-000000000001"
hudRoot     = "40d00000-0000-0000-0000-0000000000a1"
ghostItem   = "60570000-0000-0000-0000-000000000001"   -- worn, object not in the scene
seat        = "5ea70000-0000-0000-0000-0000000000a1"

wornAll :: [RLVWornAtt]
wornAll =
  [ RLVWornAtt collarItem collarRoot (Just 39)   -- neck
  , RLVWornAtt shirtItem  shirtRoot  (Just 1)    -- chest
  , RLVWornAtt hudItem    hudRoot    (Just 35) ] -- HUD center

rootOfT :: Text -> Maybe Text
rootOfT t = lookup t [ (collarChild, collarRoot), (collarRoot, collarRoot), (shirtRoot, shirtRoot), (hudRoot, hudRoot) ]

data World = World
  { wNotices :: IORef [Text]
  , wSaid    :: IORef [(Int, Text)]
  , wDetach  :: IORef [[Text]]
  , wPaths   :: IORef [Text]
  , wSeat    :: IORef (Maybe Text)
  }

newWorld :: IO World
newWorld = World <$> newIORef [] <*> newIORef [] <*> newIORef [] <*> newIORef [] <*> newIORef Nothing

mkGate :: RLVStateData -> World -> RLVGate
mkGate st w = RLVGate
  { rgState = st
  , rgWorn = pure wornAll
  , rgItemRoot = \i -> pure (lookup i [ (collarItem, collarRoot), (shirtItem, shirtRoot) ])
  , rgRootOf = pure . rootOfT
  , rgNotice = \t -> modifyIORef' (wNotices w) (t :)
  }

mkActs :: World -> RLVActions
mkActs w = RLVActions
  { rlvaForceSit = \_ -> pure ()
  , rlvaUnsit = pure ()
  , rlvaTeleportGlobal = \_ _ _ -> pure ()
  , rlvaSendChat = \c t -> modifyIORef' (wSaid w) ((c, t) :)
  , rlvaAttachPath = \_ _ -> pure ()
  , rlvaDetachPath = \_ p -> modifyIORef' (wPaths w) (("detachpath:" <> p) :)
  , rlvaGetInvWorn = \_ -> pure ""
  , rlvaRemOutfit = pure ()
  , rlvaWornAtts = pure wornAll
  , rlvaDetachItems = \is -> modifyIORef' (wDetach w) (is :)
  , rlvaRootOf = pure . rootOfT
  , rlvaSitTarget = readIORef (wSeat w)
  , rlvaGetInv = \p -> pure (if p == "outfits" then "red,blue" else "")
  , rlvaItemPaths = \is -> pure [ p | i <- is, Just p <- [lookup i [(collarItem, "collars/red"), (shirtItem, "outfits/blue")]] ]
  , rlvaWornLayers = pure Nothing, rlvaFindFolder = \_ -> pure ""
  , rlvaSeatDistance = \_ -> pure Nothing, rlvaRequestAgentData = pure ()
  }

-- | NEG control: RLV_B1_NEG=1 removes the lock gate (master has none), so every
-- "refused / holds" check MUST fail and the run MUST exit 1.
negControl :: IO Bool
negControl = (== Just "1") <$> lookupEnv "RLV_B1_NEG"

fresh :: IO (RLVStateData, World, Maybe RLVGate)
fresh = do
  st <- newRLVStateData
  w <- newWorld
  writeIORef (rlvActions st) (Just (mkActs w))
  neg <- negControl
  pure (st, w, if neg then Nothing else Just (mkGate st w))

restrict :: RLVStateData -> Text -> Text -> Text -> IO ()
restrict st cmd opt src = rlvAddRestriction st cmd opt src "collar" 0 Nothing

-- | The gate call(s) each B1 entry point makes in the viewer (InventoryHandler,
-- LiveScript, the RLV force paths); True when every one allows as asked. An
-- entry point with no mapping returns False, so the NOLOCK sweep fails loudly.
noLockAllows :: Maybe RLVGate -> RLVOrigin -> Text -> IO Bool
noLockAllows g o e
  | e `elem` ["A1", "A2", "A3", "A4", "A5", "A6", "E2", "E2p"] = rlvGateDetach g o e collarItem
  | e `elem` ["B1", "B4", "E1"] = (== Just True) <$> rlvGateAttach g o e Nothing True
  | e `elem` ["B2", "L1"] = (== Just False) <$> rlvGateAttach g o e Nothing False
  | e == "C4" = and <$> sequence
      [ (== Just True) <$> rlvGateAttach g o e Nothing True
      , rlvGateOutfit g o e True (RLVLayerUnknown False)
      , rlvGateOutfit g o e True (RLVLayerUnknown True)
      , rlvGateOutfit g o e False (RLVLayerUnknown True) ]
  | e == "D1" = rlvGateOutfit g o e True (RLVLayerUnknown False)
  | e == "D2" = and <$> sequence [ rlvGateOutfit g o e True (RLVLayerUnknown True)
                                 , rlvGateOutfit g o e False (RLVLayerUnknown True) ]
  | e `elem` ["D3", "E3"] = and <$> sequence [ rlvGateOutfit g o e False (RLVLayerUnknown False)
                                              , rlvGateDetach g o e collarItem ]
  | e `elem` ["B3", "C1", "C2", "C3", "C7"] = do
      let adds = [RLVStepAttach, RLVStepAddClothing, RLVStepAddBodyPart (RLVLayerType 0)]
          dels = [RLVStepDetach collarItem, RLVStepRemoveClothing (RLVLayerType 5), RLVStepRemoveBodyPart (RLVLayerType 0)]
      (ad, dl) <- rlvGateBatch g e adds dels
      pure (ad == map (const True) adds && dl == map (const True) dels)
  | otherwise = pure False

-- ---------------------------------------------------------------- harness
type Results = IORef [(Text, Bool)]

check :: Results -> Text -> Bool -> IO ()
check res name ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ T.unpack name)
  modifyIORef' res ((name, ok) :)

-- every entry point of the B1 list (memory/lanes/lane-HPSCENE_RLV_B1_ENTRYPOINTS_2026-12-03.md)
-- + C7 (CommandSurface caWearOutfit), E2p (force detach by point / uuid / detachme), L1 (LiveScript dev wear)
entryPoints :: [Text]
entryPoints = ["A1","A2","A3","A4","A5","A6","B1","B2","B3","B4","C1","C2","C3","C4","C7","D1","D2","D3","E1","E2","E2p","E3","L1"]

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  res <- newIORef []
  covered <- newIORef ([] :: [Text])
  negCtl <- negControl
  when negCtl $ putStrLn "NEG-CONTROL RLV_B1_NEG=1: lock gate removed (master has none); lock checks MUST fail, exit 1 expected"
  let cover e = modifyIORef' covered (e :)

  -- ======================= (a) detach entries =======================
  -- A1/A2 (inventory Take Off / Detach), A3/A4 (Worn panel, multi-select),
  -- A5 (HUD Detach), E2 / E2p (forced): rlvGateDetach on the worn item.
  forM_ [("A1",RLVUser),("A2",RLVUser),("A3",RLVUser),("A4",RLVUser),("A5",RLVUser),("E2",RLVForced),("E2p",RLVForced)] $ \(e, o) -> do
    cover e
    (st, w, g) <- fresh
    restrict st "detach" "" collarChild          -- the collar's own lock, said by a CHILD prim
    lockedOk <- rlvGateDetach g o e collarItem
    shirtOk  <- rlvGateDetach g o e shirtItem
    ns <- readIORef (wNotices w)
    check res (e <> " own @detach=n (child prim) holds the collar") (not lockedOk)
    check res (e <> " other attachment still comes off") shirtOk
    check res (e <> " refusal notice only for the user") ((o == RLVUser) == not (null ns))
    (_, _, g0) <- fresh
    neg <- rlvGateDetach g0 o e collarItem
    check res (e <> " NEG no restriction: collar comes off") neg
  -- A6: the item has no inventory entry and no scene row; the bridge maps it to the collar root
  do cover "A6"
     (st, _, g0) <- fresh
     restrict st "detach" "" collarRoot
     -- the scene row has no item id (bridge reverse miss): only the forward bridge places it
     let g = fmap (\x -> x { rgWorn = pure [ a { rwaItem = if rwaItem a == collarItem then "" else rwaItem a } | a <- wornAll ] }) g0
     a6 <- rlvGateDetach g RLVUser "A6" collarItem
     check res "A6 bridge-only item resolves to the locked collar" (not a6)
     ghost <- rlvGateDetach g RLVUser "A6" ghostItem
     check res "A6 unplaced item is allowed when every own-lock is placed elsewhere" ghost
     (st2, _, g2) <- fresh
     restrict st2 "detach" "" "dead0000-0000-0000-0000-0000000000a1"   -- a locker we cannot place
     ghost2 <- rlvGateDetach g2 RLVUser "A6" ghostItem
     check res "A6 unplaced item refused while an unplaced own-lock exists" (not ghost2)
  -- point locks
  do (st, _, g) <- fresh
     restrict st "detach" "Neck" collarRoot
     a <- rlvGateDetach g RLVUser "A3" collarItem
     b <- rlvGateDetach g RLVUser "A3" shirtItem
     check res "@detach:neck=n holds the neck occupant (name case-insensitive)" (not a)
     check res "@detach:neck=n leaves the chest" b
  do (st, _, g) <- fresh
     restrict st "remattach" "chest" hudRoot
     a <- rlvGateDetach g RLVUser "A4" shirtItem
     b <- rlvGateDetach g RLVUser "A4" collarItem
     check res "@remattach:chest=n holds the chest" (not a)
     check res "@remattach:chest=n leaves the neck" b
  do (st, _, g) <- fresh
     restrict st "remattach" "" hudRoot
     a <- rlvGateDetach g RLVUser "A5" hudItem
     check res "bare @remattach=n holds everything (HUD too)" (not a)
     rlvRemoveRestriction st "remattach" "" hudRoot
     b <- rlvGateDetach g RLVUser "A5" hudItem
     check res "NEG @remattach=y lifts it" b
  do (st, _, g) <- fresh
     restrict st "detach" "" collarRoot
     writeIORef (rlvEnabled st) False
     a <- rlvGateDetach g RLVUser "A1" collarItem
     check res "NEG RLV off: no lock" a
  do a <- rlvGateDetach Nothing RLVUser "A1" collarItem
     check res "NEG no gate installed (pre-boot): no lock" a

  -- ======================= (a) attach entries =======================
  -- B1 (Wear = replace), B4 (no-cap Wear), C4 (no-cap outfit), E1 (force attach): replace, point unknown
  forM_ [("B1",RLVUser),("B4",RLVUser),("C4",RLVUser),("E1",RLVForced)] $ \(e, o) -> do
    cover e
    (st, _, g) <- fresh
    restrict st "detach" "" collarChild
    r <- rlvGateAttach g o e Nothing True
    check res (e <> " replace with a locked collar worn goes out as ADD") (r == Just False)
    (_, _, g0) <- fresh
    r0 <- rlvGateAttach g0 o e Nothing True
    check res (e <> " NEG no restriction: replace stays replace") (r0 == Just True)
    (st2, _, g2) <- fresh
    restrict st2 "addattach" "" collarRoot
    r2 <- rlvGateAttach g2 o e Nothing True
    check res (e <> " bare @addattach=n refuses") (r2 == Nothing)
  -- B2 (Add), L1 (LiveScript add): add mode, point unknown
  forM_ ["B2","L1"] $ \e -> do
    cover e
    (st, _, g) <- fresh
    restrict st "detach" "" collarChild
    r <- rlvGateAttach g RLVUser e Nothing False
    check res (e <> " add with a locked collar worn is allowed (nothing comes off)") (r == Just False)
    (st2, _, g2) <- fresh
    restrict st2 "addattach" "chest" collarRoot
    r2 <- rlvGateAttach g2 RLVUser e Nothing False
    check res (e <> " @addattach:<pt>=n with the target point unknown refuses (conservative, B2)") (r2 == Nothing)
  do (st, _, g) <- fresh
     restrict st "detach" "neck" collarRoot      -- neck occupied: locked FULL
     r <- rlvGateAttach g RLVUser "B1" Nothing True
     check res "@detach:neck=n (occupied) + unknown target: replace goes as ADD" (r == Just False)
     restrict st "detach" "spine" collarRoot     -- spine empty: locked EMPTY
     r2 <- rlvGateAttach g RLVUser "B1" Nothing True
     check res "@detach:spine=n (empty) + unknown target: refused" (r2 == Nothing)
  -- the pure verdict with a KNOWN target point (the B2 precision path)
  do let rs = [ RLVRestriction "detach" "" collarChild "collar" 0 Nothing epoch
              , RLVRestriction "addattach" "skull" collarRoot "collar" 0 Nothing epoch ]
         ro t = maybe t id (rootOfT t)
         isRef v = case v of { RLVWearRefused _ -> True; _ -> False }
     check res "known target neck, replace, collar locked: refused" (isRef (rlvAttachVerdict ro rs wornAll (Just 39) True))
     check res "known target neck, add: ok" (rlvAttachVerdict ro rs wornAll (Just 39) False == RLVWearOk)
     check res "known target chest, replace (shirt unlocked): ok" (rlvAttachVerdict ro rs wornAll (Just 1) True == RLVWearOk)
     check res "known target skull under @addattach:skull=n: refused" (isRef (rlvAttachVerdict ro rs wornAll (Just 2) False))

  -- ======================= (a) outfit (clothing / body parts) =======================
  forM_ [("D1",True,False),("D3",False,False),("E3",False,False)] $ \(e, adding, _) -> do
    cover e
    let cmd = if adding then "addoutfit" else "remoutfit"
        o = if e == "E3" then RLVForced else RLVUser
    (st, _, g) <- fresh
    restrict st cmd "" collarRoot
    a <- rlvGateOutfit g o e adding (RLVLayerUnknown False)
    check res (e <> " bare @" <> cmd <> "=n refuses clothing") (not a)
    (st2, _, g2) <- fresh
    restrict st2 cmd "pants" collarRoot
    b <- rlvGateOutfit g2 o e adding (RLVLayerUnknown False)
    check res (e <> " @" <> cmd <> ":pants=n refuses clothing of unknown layer (conservative, B2)") (not b)
    c <- rlvGateOutfit g2 o e adding (RLVLayerType 4)
    check res (e <> " @" <> cmd <> ":pants=n leaves a known shirt") c
    (st3, _, g3) <- fresh
    restrict st3 cmd "shape" collarRoot
    d <- rlvGateOutfit g3 o e adding (RLVLayerUnknown False)
    check res (e <> " NEG a body-part layer lock leaves clothing") d
  do cover "D2"
     (st, _, g) <- fresh
     restrict st "remoutfit" "shape" collarRoot
     a <- rlvGateOutfit g RLVUser "D2" True (RLVLayerUnknown True)
     b <- if a then rlvGateOutfit g RLVUser "D2" False (RLVLayerUnknown True) else pure False
     check res "D2 body-part wear is a take-off too: @remoutfit:shape=n refuses" (not b)
     (_, _, g0) <- fresh
     n <- rlvGateOutfit g0 RLVUser "D2" False (RLVLayerUnknown True)
     check res "D2 NEG no restriction: allowed" n

  -- ======================= (a) outfit batches =======================
  forM_ ["B3","C1","C2","C3","C7"] $ \e -> do
    cover e
    (st, _, g) <- fresh
    restrict st "detach" "" collarChild
    restrict st "remoutfit" "pants" collarRoot
    (ad, dl) <- rlvGateBatch g e [RLVStepAttach, RLVStepAddClothing]
                                 [RLVStepDetach collarItem, RLVStepDetach shirtItem, RLVStepRemoveClothing (RLVLayerType 5)]
    check res (e <> " batch keeps the locked collar + locked pants, drops the rest as planned")
          (ad == [True, True] && dl == [False, True, False])
    (st2, _, g2) <- fresh
    restrict st2 "addoutfit" "shape" collarRoot
    (ad2, dl2) <- rlvGateBatch g2 e [RLVStepAddBodyPart (RLVLayerType 0), RLVStepAddBodyPart (RLVLayerType 1)]
                                    [RLVStepRemoveBodyPart (RLVLayerType 0), RLVStepRemoveBodyPart (RLVLayerType 1)]
    check res (e <> " body parts move together: one refused = no slot changes") (ad2 == [False, False] && dl2 == [False, False])
    (_, _, g0) <- fresh
    (ad0, dl0) <- rlvGateBatch g0 e [RLVStepAttach, RLVStepAddClothing] [RLVStepDetach collarItem, RLVStepRemoveClothing (RLVLayerType 5)]
    check res (e <> " NEG no restriction: every step runs") (and ad0 && and dl0)

  -- ======================= (b) honest replies =======================
  do (st, w, _) <- fresh
     let ask m = processRLVMessage st m collarChild "collar"
         said = reverse <$> readIORef (wSaid w)
     _ <- ask "@getattach=2222"
     s1 <- said
     let want = T.pack [ if i `elem` [1, 35, 39] then '1' else '0' | i <- [0 .. 40 :: Int] ]
     check res "@getattach: 41 digits from the scene (chest, HUD center, neck)" (s1 == [(2222, want)])
     writeIORef (wSaid w) []
     _ <- ask "@getattach:neck=2222,getattach:skull=2223,getattach:bogus=2224"
     s2 <- said
     check res "@getattach:<pt>: one digit; unknown name: no reply" (s2 == [(2222, "1"), (2223, "0")])
     writeIORef (wSaid w) []
     _ <- ask "@getsitid=2222"
     writeIORef (wSeat w) (Just seat)
     _ <- ask "@getsitid=2223"
     s3 <- said
     check res "@getsitid: NULL_KEY standing, the seat UUID sitting"
           (s3 == [(2222, "00000000-0000-0000-0000-000000000000"), (2223, seat)])
     writeIORef (wSaid w) []
     _ <- ask "@getgroup=2222,getoutfit=2223,getoutfit:pants=2224"
     s4 <- said
     -- B2 changed both: @getgroup answers only once AgentDataUpdate has named the
     -- active group (none arrives here); @getoutfit only when the layers are known.
     check res "@getgroup / @getoutfit: NO reply while not known (B2 contract; rlv-b2-selftest covers the answers)" (null s4)
     writeIORef (wSaid w) []
     _ <- ask "@getinv:outfits=2222,getinv:nothere=2223"
     s5 <- said
     check res "@getinv: sub-folder names; none = nothing sent" (s5 == [(2222, "red,blue")])
     writeIORef (wSaid w) []
     _ <- ask "@getpathnew:neck=2222,getpathnew=2223,getpath:chest=2224"
     s6 <- said
     check res "@getpath[new]: by point, by the asking object (child prim), first path"
           (s6 == [(2222, "collars/red"), (2223, "collars/red"), (2224, "outfits/blue")])

  -- ======================= (a/E) force routing =======================
  do (st, w, _) <- fresh
     let say m = processRLVMessage st m collarChild "collar"
     _ <- say "@detach:neck=force"
     _ <- say ("@remattach:" <> shirtRoot <> "=force")
     _ <- say "@detachme=force"
     _ <- say "@detach:collars/red=force"
     ds <- reverse <$> readIORef (wDetach w)
     ps <- readIORef (wPaths w)
     check res "@detach:<point>=force -> nothing as long as nobody looks for \"nostrip\"" (length ds == 2)
     check res "@remattach:<uuid>=force -> that attachment" (take 1 ds == [[shirtItem]])
     check res "@detachme=force (child prim) -> its own attachment" (drop 1 ds == [[collarItem]])
     check res "@detach:<folder>=force still reads an #RLV path" (ps == ["detachpath:collars/red"])

  -- ======================= (c) early queue =======================
  do q <- newRLVEarlyQueue
     let l n = RLVLine (T.pack ("@line" ++ show n)) collarChild "collar"
     oks <- mapM (rlvEarlyOffer q . l) [1, 2, 3 :: Int]
     applied <- newIORef []
     (qd, ap, dr) <- rlvEarlyDrain q $ \x -> do
       modifyIORef' applied (rlMessage x :)
       -- a line arriving DURING the drain joins the tail, it does not jump the queue
       when (rlMessage x == "@line2") $ () <$ rlvEarlyOffer q (l (4 :: Int))
     got <- reverse <$> readIORef applied
     check res "[RLV-EARLY] every early line queued" (and oks)
     check res "[RLV-EARLY] applied once, in arrival order, incl. one that arrived mid-drain"
           (got == ["@line1", "@line2", "@line3", "@line4"])
     check res "[RLV-EARLY] counts queued=4 applied=4 dropped=0" ((qd, ap, dr) == (4, 4, 0))
     after <- rlvEarlyOffer q (l (5 :: Int))
     check res "[RLV-EARLY] after the drain the queue is closed (caller applies)" (not after)
     again <- rlvEarlyDrain q (\_ -> modifyIORef' applied ("DOUBLE" :))
     got2 <- readIORef applied
     check res "[RLV-EARLY] NEG a second drain applies nothing again" (notElem "DOUBLE" got2 && again == (4, 4, 0))
  do -- integration: a login burst through the real processor, drained once
     (st, w, _) <- fresh
     q <- newRLVEarlyQueue
     mapM_ (rlvEarlyOffer q) [ RLVLine "@detach=n,version=2222" collarChild "collar"
                             , RLVLine "@getstatus=2223" collarChild "collar" ]
     _ <- rlvEarlyDrain q (\x -> () <$ processRLVMessage st (rlMessage x) (rlSourceUUID x) (rlSourceName x))
     _ <- rlvEarlyDrain q (\x -> () <$ processRLVMessage st (rlMessage x) (rlSourceUUID x) (rlSourceName x))
     rs <- rlvGetRestrictions st
     s <- reverse <$> readIORef (wSaid w)
     check res "[RLV-EARLY] burst applied once: one @detach=n stored, @version answered once, status after it"
           (sum (map (length . snd) rs) == 1 && map fst s == [2222, 2223] && snd (last s) == "/detach")

  -- ======================= NO LOCK = every entry point ALLOWS =======================
  -- Envy 12-03: the worst bug here is blocking ordinary wear / take-off for every
  -- user. Each of the 23 entry points runs the gate call(s) it makes in the viewer,
  -- as the user AND as a force, in four no-lock worlds: no restriction; only
  -- non-lock restrictions live (@tploc=n, @sendchat=n); RLV off with every lock
  -- kind live; no gate installed (pre-boot). Every call must allow, with no notice.
  forM_ entryPoints $ \e -> do
    results <- forM [RLVUser, RLVForced] $ \o -> do
      (_, w1, g1) <- fresh
      a <- noLockAllows g1 o e
      (st2, w2, g2) <- fresh
      restrict st2 "tploc" "" collarRoot
      restrict st2 "sendchat" "" collarRoot
      b <- noLockAllows g2 o e
      (st3, w3, g3) <- fresh
      mapM_ (\c -> restrict st3 c "" collarChild) ["detach", "addattach", "remattach", "addoutfit", "remoutfit"]
      writeIORef (rlvEnabled st3) False
      c <- noLockAllows g3 o e
      d <- noLockAllows Nothing o e
      ns <- concat <$> mapM (readIORef . wNotices) [w1, w2, w3]
      pure (a && b && c && d && null ns)
    check res ("NOLOCK " <> e <> " allows (user + forced; no restriction / non-lock only / RLV off / no gate; no notice)") (and results)

  -- ======================= coverage + verdict =======================
  cov <- readIORef covered
  let missing = [ e | e <- entryPoints, e `notElem` cov ]
  check res ("every B1 entry point has a case (" <> T.pack (show (length entryPoints)) <> "; C5 login re-rez not gated per Envy, C6 local read only)")
        (null missing)
  unless (null missing) $ putStrLn ("missing: " ++ show (sort missing))
  rsAll <- readIORef res
  let fails = [ n | (n, False) <- rsAll ]
  putStrLn ("rlv-b1-selftest: " ++ show (length rsAll - length fails) ++ "/" ++ show (length rsAll) ++ " PASS"
            ++ (if negCtl then " (NEG-CONTROL run: FAIL count " ++ show (length fails) ++ ", exit 1 = FIRED)" else ""))
  if null fails then exitSuccess else exitFailure
  where
    epoch = UTCTime (fromGregorian 2026 1 1) 0

