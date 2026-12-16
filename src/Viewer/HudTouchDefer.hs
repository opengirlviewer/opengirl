{-# LANGUAGE BangPatterns #-}
-- | Viewer.HudTouchDefer — make a tap on a cache-restored HUD prim reach the
-- script once the authoritative object exists.
--
-- == The bug this fixes (owner report 2026-09-13 19:27, right after login)
--
-- @
-- [HUD-TOUCH] tap lid=4293394439 *** SYNTHETIC (cache-ghost lid, base 0xFFE00000) ***
-- [HUD-TOUCH] deferred lid=4293394439 (awaiting authoritative attachment/object arrival)
-- @
--
-- Those lids are @0xFFE80007@ / @0xFFE80003@ — 'Viewer.HudCache' synthetics
-- (its allocator base is @0xFFE80000@).  'Viewer.UdpCircuit.sendObjectTouchAt'
-- refuses to put a synthetic LocalID on the wire (correct — the simulator
-- answers 'KillObject' for an ID it never issued), printed "deferred", and then
-- *dropped the tap on the floor*.  There was no queue behind that word: the
-- user's button press was simply gone, and the HUD read as dead.
--
-- Worse, nothing could ever un-stick it for a HUD-cache ghost.  The promotion
-- machinery that does exist is UUID-keyed (@admitPartReplacementLocked@ in
-- @engine/scene_object_manager.cpp@ matches on @uuidKey(real.fullId)@), but a
-- 'Viewer.HudCache' ghost carries the record fullID from a PREVIOUS session's
-- .bin, and that module's own header states attachment fullIDs churn on every
-- relog.  The ghost's UUID therefore names nothing in this session; the
-- authoritative row can never be matched to it by identity.  At login the
-- ghosts just sit there until the whole ghost linkset is expired wholesale by
-- @reconcileSimTruth@'s YIELD — and every tap in between is lost.
--
-- == What this module does
--
--   * 'hudTouchDefer' — at the moment the send is refused, remember the tap:
--     the ghost lid, its fullID, the tap's face + surface (s,t), and the
--     ghost's position RELATIVE to its nearest real (non-sheltered) ancestor,
--     walked through the scene at tap time.  One pending tap per attachment
--     (keyed by that anchor), last write wins.
--
--   * 'hudTouchPromoteTick' — on the render thread, every 30 frames while
--     something is pending, try to bind each pending ghost to an authoritative
--     row two ways:
--       1. IDENTITY — @sceneFindByUUID@ on the ghost's own fullID returns a
--          live, non-sheltered row with that UUID.  This is the teleport case
--          ('Viewer.AvatarAttachmentCache' restores, base @0xFFE00000@), where
--          fullIDs do NOT churn: the destination sim's ObjectUpdate lands under
--          the same UUID and the ghost's identity promotes cleanly.
--       2. PLACE — the anchor still resolves to a live real row, and exactly
--          one real descendant of it sits at the ghost's recorded relative
--          position (and scale) within 5 mm.  This is the login/HUD-cache case,
--          where the ghost's UUID is stale and identity can never match: the
--          prim that took the ghost's place IS the button the user pressed.
--     On a bind, the remembered tap is replayed ONCE per press with the
--     original face/(s,t) and the entry is dropped.  Stale deferrals are
--     dropped after 30 s.
--
--   * 'hudTouchClearFor' — a later tap on the same lid that DID go out
--     authoritatively cancels the pending replay (the user already got through).
--
-- Log lines, so the lifecycle is visible in the owner's run log:
--
-- @
-- [HUD-TOUCH] promoted ghost=4293394439 -> real=298687401 item=a1b2c3d4 replayed=1
-- [HUD-TOUCH] ghost 4293394439 still unresolved after 5s
-- [HUD-TOUCH] ghost 4293394439 dropped after 30s item=a1b2c3d4 (no authoritative row arrived)
-- @
--
-- == Threading
-- Both entry points run on the RENDER thread ('Viewer.HUDInteraction' tap
-- handling and the per-frame tick next to 'Viewer.HudCache.hudCacheTick'), so
-- module-level NOINLINE 'IORef's suffice — the 'Viewer.HudPredict' pattern.
-- No forkIO, no cross-thread mutation.
--
-- Cost: zero while nothing is pending (the tick early-outs on an empty map).
-- While a tap IS pending it builds one parent index over the scene map every
-- 30 frames, for at most 30 s.
--
-- ON by default; @OPENGIRL_HUD_TOUCH_REPLAY=0@ is the only opt-out.
module Viewer.HudTouchDefer
  ( hudTouchDefer
  , hudTouchClearFor
  , hudTouchPromoteTick
  ) where

import Control.Monad (when, unless, forM_, filterM)
import Data.IORef
import Data.Int (Int32)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Time.Clock (UTCTime, getCurrentTime, diffUTCTime)
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)

import LLCommon.UUID (LLUUID(..), uuidToString)
import Viewer.SceneTypes (SceneObject(..))
import Viewer.SceneFFI
  ( CSceneObject(..), sceneGetObject, sceneFindByUUID, scenePartShelterIsSynthetic )

-- ============================================================
-- Env opt-out (ON by default — opt-OUT only, never opt-in)
-- ============================================================

{-# NOINLINE hudTouchReplayEnabled #-}
hudTouchReplayEnabled :: Bool
hudTouchReplayEnabled =
  unsafePerformIO $ (/= Just "0") <$> lookupEnv "OPENGIRL_HUD_TOUCH_REPLAY"

-- ============================================================
-- State
-- ============================================================

type V3 = (Float, Float, Float)

-- | One remembered tap that could not be sent because the prim under the
-- cursor was a continuity copy.
data Pending = Pending
  { pGhostLid  :: !Word32        -- ^ the synthetic lid that was tapped
  , pItem      :: !LLUUID        -- ^ that row's fullID (the @item=@ in the log)
  , pAnchorFid :: !(Maybe LLUUID)
    -- ^ fullID of the nearest NON-sheltered ancestor at tap time (the live HUD
    --   root, usually).  'Nothing' when the whole chain was synthetic — a grace
    --   ghost of a HUD the simulator delivered nothing for, which no amount of
    --   waiting can make touchable.
  , pRel       :: !V3            -- ^ ghost position relative to that anchor
  , pScale     :: !V3            -- ^ ghost scale (secondary match gate)
  , pFace      :: !Int32
  , pS         :: !Float
  , pT         :: !Float
  , pWhen      :: !UTCTime
  , pWarned    :: !Bool          -- ^ the "still unresolved" line already printed
  }

-- | Pending taps, keyed by ATTACHMENT (the anchor fullID, or the ghost's own
-- fullID when there is no real anchor).  One entry per attachment: a second tap
-- before the first resolves replaces it, so only the LAST tap is ever replayed.
{-# NOINLINE pendingRef #-}
pendingRef :: IORef (Map LLUUID Pending)
pendingRef = unsafePerformIO (newIORef Map.empty)

-- | Deferred PRESSES already replayed, identified by (attachment key, tap time): a second
-- promotion of the same press logs @replayed=0@ and sends nothing — one deferred press
-- must never become two script events.
--
-- This used to be keyed by the attachment alone and was never cleared, so after ONE
-- deferred tap on a HUD had been replayed, every later deferred tap on that HUD was
-- swallowed for the rest of the session (@replayed=0@). Deferrals happen in the
-- TP-arrival window and on HUD-cache ghosts the sim never re-delivers, so the HUD went
-- dead after a TP (owner 27b; lane B scope, P/_SCOPE_BUGBATCH2_2026-09-27.md §3).
-- Entries older than 2 x 'staleSecs' are pruned (their pending tap is long gone).
{-# NOINLINE replayedRef #-}
replayedRef :: IORef (Set (LLUUID, UTCTime))
replayedRef = unsafePerformIO (newIORef Set.empty)

-- | Positional match tolerance, metres.  The cached record stored the prim's
-- own position, so a real replacement should match to the float, not merely to
-- a neighbourhood; 5 mm is slop for the codec round trip, not a search radius.
matchEps :: Float
matchEps = 0.005

-- | A deferral older than this is the user's intent gone cold — drop it rather
-- than fire a button press half a minute after the finger left the mouse.
staleSecs :: Double
staleSecs = 30

-- ============================================================
-- Record
-- ============================================================

-- | Remember a tap that 'Viewer.UdpCircuit.sendObjectTouchAt' refused to send.
-- Walks the ghost's parent chain (a handful of FFI reads, only on a refused
-- tap) to find the nearest authoritative ancestor and the ghost's offset from
-- it — the two facts that let the tick re-bind the tap later.
{-# INLINE hudTouchDefer #-}
hudTouchDefer :: Word32      -- ^ ghost lid that was tapped
              -> LLUUID      -- ^ that row's fullID
              -> Int32       -- ^ face
              -> Float       -- ^ s
              -> Float       -- ^ t
              -> IO ()
hudTouchDefer ghostLid item faceIdx sCoord tCoord =
  when hudTouchReplayEnabled $ do
    (mAnchor, rel, scl) <- anchorOf ghostLid
    now <- getCurrentTime
    let !key = maybe item id mAnchor
        !p = Pending { pGhostLid  = ghostLid
                     , pItem      = item
                     , pAnchorFid = mAnchor
                     , pRel       = rel
                     , pScale     = scl
                     , pFace      = faceIdx
                     , pS         = sCoord
                     , pT         = tCoord
                     , pWhen      = now
                     , pWarned    = False
                     }
    modifyIORef' pendingRef (Map.insert key p)

-- | Walk up from the tapped ghost to the first NON-sheltered ancestor,
-- accumulating local positions on the way.  Rotation is deliberately ignored:
-- for the case that matters (a cached child injected directly under the live
-- HUD root) the offset is the child's own local position and no rotation
-- enters.  A deeper chain under a rotated intermediate parent just fails to
-- match later and the deferral expires — a missed replay, never a wrong one.
anchorOf :: Word32 -> IO (Maybe LLUUID, V3, V3)
anchorOf lid0 = do
  m0 <- sceneGetObject lid0
  case m0 of
    Nothing  -> pure (Nothing, (0, 0, 0), (0, 0, 0))
    Just row -> do
      let !scl = (csoScaleX row, csoScaleY row, csoScaleZ row)
      (anchor, rel) <- go row (csoPosX row, csoPosY row, csoPosZ row) (0 :: Int)
      pure (anchor, rel, scl)
  where
    go row !acc !d = do
      let pid = csoParentId row
      if pid == 0 || d >= 16
        then pure (Nothing, acc)
        else do
          mp <- sceneGetObject pid
          case mp of
            Nothing -> pure (Nothing, acc)
            Just prow -> do
              synth <- scenePartShelterIsSynthetic pid
              if not synth
                then pure (Just (LLUUID (csoFullId prow)), acc)
                else go prow (addV acc (csoPosX prow, csoPosY prow, csoPosZ prow)) (d + 1)

-- | A tap on this lid went out authoritatively — cancel any replay still
-- queued for its attachment (the user already reached the script).
{-# INLINE hudTouchClearFor #-}
hudTouchClearFor :: Word32 -> IO ()
hudTouchClearFor lid =
  modifyIORef' pendingRef (Map.filter ((/= lid) . pGhostLid))

-- ============================================================
-- Promote + replay
-- ============================================================

-- | Render-thread tick, called next to 'Viewer.HudCache.hudCacheTick'.  Free
-- when nothing is pending.  The send callback is
-- @Viewer.UdpCircuit.sendObjectTouchPackets udpCfg@ — an unconditional send to
-- a lid this module has already proven authoritative.
{-# INLINABLE hudTouchPromoteTick #-}
hudTouchPromoteTick
  :: Map Word32 SceneObject                      -- ^ objectsRaw (this frame)
  -> Int                                         -- ^ frameCount
  -> (Word32 -> Int32 -> Float -> Float -> IO ()) -- ^ send touch at (lid, face, s, t)
  -> IO ()
hudTouchPromoteTick objectsRaw frameCount send =
  when (hudTouchReplayEnabled && frameCount `mod` 30 == 0) $ do
    pend <- readIORef pendingRef
    unless (Map.null pend) $ do
      now <- getCurrentTime
      -- Parent index over the frame's scene map.  Built ONLY while a tap is
      -- pending, at most once every 30 frames for at most 30 s.
      let childIdx = Map.fromListWith (++)
            [ (soParentID o, [o]) | o <- Map.elems objectsRaw, soParentID o /= 0 ]
      modifyIORef' replayedRef $ Set.filter
        (\(_, t) -> realToFrac (diffUTCTime now t) < (2 * staleSecs :: Double))
      forM_ (Map.toList pend) $ \(key, p) -> do
        mReal <- resolvePending childIdx p
        case mReal of
          Just realLid -> do
            done <- readIORef replayedRef
            let press = (key, pWhen p)
                already = Set.member press done
            unless already $ do
              modifyIORef' replayedRef (Set.insert press)
              send realLid (pFace p) (pS p) (pT p)
            putStrLn $ "[HUD-TOUCH] promoted ghost=" ++ show (pGhostLid p)
                    ++ " -> real=" ++ show realLid
                    ++ " item=" ++ shortId (pItem p)
                    ++ " replayed=" ++ (if already then "0" else "1")
            hFlush stdout
            modifyIORef' pendingRef (Map.delete key)
          Nothing -> do
            let age = realToFrac (diffUTCTime now (pWhen p)) :: Double
            if age >= staleSecs
              then do
                putStrLn $ "[HUD-TOUCH] ghost " ++ show (pGhostLid p)
                        ++ " dropped after " ++ show (round age :: Int) ++ "s"
                        ++ " item=" ++ shortId (pItem p)
                        ++ " (no authoritative row arrived)"
                hFlush stdout
                modifyIORef' pendingRef (Map.delete key)
              else when (age >= 5 && not (pWarned p)) $ do
                putStrLn $ "[HUD-TOUCH] ghost " ++ show (pGhostLid p)
                        ++ " still unresolved after " ++ show (round age :: Int) ++ "s"
                hFlush stdout
                modifyIORef' pendingRef (Map.adjust (\q -> q { pWarned = True }) key)

-- | Bind a pending tap to an authoritative lid, or 'Nothing' to keep waiting.
resolvePending :: Map Word32 [SceneObject] -> Pending -> IO (Maybe Word32)
resolvePending childIdx p = do
  -- 1. IDENTITY. The teleport case: same UUID, new LocalID.
  idLid <- sceneFindByUUID (pItem p)
  idOk  <- isAuthoritative idLid (pItem p)
  if idOk
    then pure (Just idLid)
    else case pAnchorFid p of
      Nothing -> pure Nothing        -- whole chain synthetic: nothing to bind to
      Just afid -> do
        -- 2. PLACE. The login / HUD-cache case: the ghost's UUID is stale, so
        -- the prim standing where the ghost stood is the one that was pressed.
        anchorLid <- sceneFindByUUID afid
        anchorOk  <- isAuthoritative anchorLid afid
        if not anchorOk
          then pure Nothing
          else do
            let cands = descendants childIdx anchorLid
            real <- filterM (\(l, _, _) -> not <$> scenePartShelterIsSynthetic l)
                            [ c | c@(l, _, _) <- cands, l /= pGhostLid p ]
            let scored = sortOn fst
                  [ (dist rp (pRel p), l)
                  | (l, rp, sc) <- real, closeV sc (pScale p) ]
            pure $ case scored of
              ((d0, l0) : rest)
                | d0 <= matchEps
                , all ((> matchEps) . fst) (take 1 rest) -> Just l0
              _ -> Nothing

-- | A live row at this lid, carrying this UUID, that is NOT a continuity copy.
isAuthoritative :: Word32 -> LLUUID -> IO Bool
isAuthoritative lid uuid
  | lid == 0  = pure False
  | otherwise = do
      synth <- scenePartShelterIsSynthetic lid
      if synth
        then pure False
        else do
          mrow <- sceneGetObject lid
          pure $ case mrow of
            Just row -> LLUUID (csoFullId row) == uuid
            Nothing  -> False

-- | Every descendant of @root@ (depth ≤ 8) with its position relative to the
-- root and its own scale.
descendants :: Map Word32 [SceneObject] -> Word32 -> [(Word32, V3, V3)]
descendants childIdx = go (0 :: Int) (0, 0, 0)
  where
    go !d !acc lid
      | d > 8 = []
      | otherwise =
          concat [ let !rp = addV acc (soPosX c, soPosY c, soPosZ c)
                       !sc = (soScaleX c, soScaleY c, soScaleZ c)
                   in (soLocalID c, rp, sc) : go (d + 1) rp (soLocalID c)
                 | c <- Map.findWithDefault [] lid childIdx ]

-- ============================================================
-- Small helpers
-- ============================================================

addV :: V3 -> V3 -> V3
addV (a, b, c) (x, y, z) = (a + x, b + y, c + z)

dist :: V3 -> V3 -> Float
dist (a, b, c) (x, y, z) =
  let !dx = a - x; !dy = b - y; !dz = c - z
  in sqrt (dx * dx + dy * dy + dz * dz)

closeV :: V3 -> V3 -> Bool
closeV (a, b, c) (x, y, z) =
  abs (a - x) <= matchEps && abs (b - y) <= matchEps && abs (c - z) <= matchEps

shortId :: LLUUID -> String
shortId = take 8 . uuidToString
