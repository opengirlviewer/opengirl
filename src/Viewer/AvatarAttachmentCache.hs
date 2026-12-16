{-# LANGUAGE BangPatterns #-}
-- | Multi-avatar attachment cache — tracks ALL nearby avatars' attachments
-- across teleports.  After TP the sim inconsistently re-delivers attachment
-- child prims; this cache provides the known-good set for every avatar
-- until the new sim catches up.
--
-- Builds on top of 'Viewer.AvatarCache.CachedAttachment' for the per-object
-- representation and binary serialization.
--
-- Lifecycle:
--   1. 'newAttachmentCache'    — create empty cache at startup
--   2. 'snapshotAll'           — before TP, snapshot every avatar's attachments
--   3. 'restoreCached'         — after TP, re-inject cached objects into scene
--   4. 'expireByFullID'        — when a specific object is re-delivered by sim
--   5. 'persistAll'/'loadAll'  — optional disk round-trip (JSON via binary)
--
-- B3 (scene-graph→C++ migration): the readers query the C++ SceneObjectManager
-- directly instead of the Haskell ucSceneGraph TVar — the TVar is the legacy
-- mirror being retired (B4). 'snapshotAll' rebuilds the same object map the TVar
-- used to hold via 'sceneGetNearbyObjects' (the exact call the TeleportHandler
-- pre-sync used to populate the TVar), then runs the UNCHANGED Haskell
-- 'snapshotAttachments' over it — byte-identical to the pre-B3 TVar path,
-- preserving the state==0 root-attachment retention 'snapshotAttachments'
-- deliberately performs (a per-avatar C++ getChildren walk would have dropped
-- those, losing attachments on TP). 'restoreCached' uses 'sceneGetAvatars' for
-- the destination avatar-presence map (avatars are roots, no state==0 concern).
-- The KillObject-driven synthetic removal ('expireByFullID') runs on the UDP
-- recv thread and MUST NOT touch the C++ store directly (render-thread
-- coherency); it routes through 'acExpireQueueRef', drained + fullID-verified on
-- the render thread by 'drainExpireQueue'.
module Viewer.AvatarAttachmentCache
  ( -- * Cache state
    AttachmentCache(..)
  , newAttachmentCache
    -- * Pre-TP snapshot
  , snapshotAll
    -- * Post-TP restore
  , restoreCached
    -- * Expiry / dedup
  , expireByFullID
  , drainExpireQueue
  , dedupSyntheticsDeferred
  , expireStale
  , enforceCap
  , clearAll
  , clearRestored
    -- * Disk persistence
  , persistAll
  , loadAll
    -- * Mesh face data fallback
  , lookupMeshFaceData
  , snapshotMeshFaceData
  , selfAppearanceRestore
  , meshFaceDataGen
    -- * Per-avatar mesh-id snapshot (Session-42 TAM Warm-tier S3 protect-set)
  , getAvatarAttachmentMeshIds
    -- * RLV B2 sole-forcer: strict writes (pure parts exported for rlv-b2-selftest)
  , casPublish
  , casIORefExact
  , expirePrune
  , mergeSnapshot
  ) where

import Control.Exception (evaluate, try, SomeException, bracket)
import Control.Monad (forM_, when)
import Data.IORef
import Data.List (partition, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Time.Clock (UTCTime, diffUTCTime)
import Data.Word (Word32, Word64)
import Foreign (mallocBytes, free, peekElemOff)
import System.Directory (createDirectoryIfMissing, listDirectory)
import System.IO (hFlush, stdout)
import Data.Maybe (isJust, mapMaybe)
import Viewer.StrictPublish (casIORefExact)   -- re-exported; the one definition (sweep T0)

import LLCommon.UUID (LLUUID(..), uuidFromString, notNull)
import Viewer.SceneTypes
    ( SceneObject(..) )
import Viewer.SelfAppearanceRestore (selfAppearanceRestorePlan)
import Viewer.AvatarCache
    ( CachedAttachment(..), snapshotAttachments, loadFromDisk, saveToDisk )
import Viewer.SceneFFI
    ( sceneRestoreCachedAttachment, sceneCachedAttachmentEpoch, sceneExpireCachedAttachment, sceneGetAvatars
    , sceneGetNearbyObjects, sceneGetCount, cSceneObjectSize
    , cToSceneObject )
import LLPrimitive.TextureEntry (LLTextureEntry(..))

-- ============================================================
-- Cache state
-- ============================================================

-- | In-memory cache of all nearby avatars' attachments.
-- Keyed by avatar UUID; each entry is the full list of CachedAttachments
-- that were present when the snapshot was taken, plus a timestamp for
-- staleness expiry.
data AttachmentCache = AttachmentCache
  { acAllRef        :: !(IORef (Map LLUUID ([CachedAttachment], UTCTime)))
    -- ^ avatar UUID -> (attachments, snapshot time)
  , acSyntheticBase :: !(IORef Word32)
    -- ^ Next synthetic LocalID to assign when injecting cached objects.
    --   Starts at 0xFFE00000 to avoid collision with real LocalIDs.
  , acSyntheticMap  :: !(IORef (Map LLUUID Word32))
    -- ^ object full UUID -> synthetic local ID (for dedup when real arrives)
  , acRestoredRef   :: !(IORef (Set LLUUID))
    -- ^ Set of avatar UUIDs whose cached attachments are currently in the scene.
    --   Used to avoid double-injection.
  , acMeshFaceDataRef :: !(IORef (Map LLUUID ([LLUUID], [LLTextureEntry])))
    -- ^ mesh UUID -> (textureIDs, faceData) for render-time fallback.
    --   Populated at snapshotAll time from CachedAttachments that have a mesh
    --   UUID and non-null textures.  Draw loop consults this when server sends
    --   null textures or all-zero alphas on mesh attachments after TP.
  , acMeshFaceDataGenRef :: !(IORef Word64)
    -- ^ CI-2 GENMEMO (2026-07-30): change generation for 'acMeshFaceDataRef'.
    --   Bumped (strictly, +1) by EVERY writer of that ref and by nothing else:
    --   'snapshotAll', 'rebuildMeshFaceData' (the eviction resync),
    --   'clearAll', and the disk 'loadAll' union. Four writers, four bumps —
    --   audited by grep at the time of writing; a fifth writer added without a
    --   bump would make the consumer memo stale, so the invariant is stated
    --   HERE, next to the field, rather than at the consumer.
    --
    --   WHY THIS EXISTS AT ALL. The per-frame engine face-data feed
    --   (OpenGirl.hs, the fbNrRefeed window) derives its upsert delta with a
    --   whole-Map 'Map.differenceWith' over the RETAINED table every miss
    --   frame — 81% of the refeed cost after club exposure, re-deriving an
    --   EMPTY delta over an unchanged map. The engine's mesh-inventory
    --   generation ('mesh_inventory_gen') cannot gate that work: it covers
    --   g_mesh_by_uuid membership + GPU tier transitions and says NOTHING
    --   about avatar appearance/attachment state, which is the sole input
    --   here. Memoizing the face-data delta on the ENGINE generation would be
    --   UNSOUND (an appearance change during a gen-quiet window would never be
    --   fed). This counter is that missing avatar-side signal.
    --
    --   Bias: over-bump = a harmless missed memo hit (the delta re-derives the
    --   same empty answer); under-bump = a stale engine table, which is why
    --   every writer bumps unconditionally rather than comparing first.
  , acExpireQueueRef :: !(IORef [(Word64, LLUUID)])
    -- ^ Deferred (scene epoch, UUID) expiry. UDP enqueues; the render thread
    --   removes native/cache continuity by provenance under one scene lock.
    --   Relocation and same-UUID/same-ID arrivals cannot redirect deletion.
  }

{-# INLINE newAttachmentCache #-}
-- | Create an empty multi-avatar attachment cache.
newAttachmentCache :: IO AttachmentCache
newAttachmentCache = AttachmentCache
  <$> newIORef Map.empty
  <*> newIORef 0xFFE00000
  <*> newIORef Map.empty
  <*> newIORef Set.empty
  <*> newIORef Map.empty
  <*> newIORef 0            -- acMeshFaceDataGenRef (CI-2 GENMEMO)
  <*> newIORef []

-- ============================================================
-- Pre-TP snapshot
-- ============================================================

-- | B3: rebuild the (localId -> SceneObject) object map that the legacy
-- ucSceneGraph TVar used to hold, sourced from the C++ SceneObjectManager via
-- 'sceneGetNearbyObjects' — the EXACT call the TeleportHandler pre-sync used to
-- populate that TVar immediately before 'snapshotAll' read it. 'snapshotAll'
-- then runs the UNCHANGED Haskell 'snapshotAttachments' over this map, exactly
-- as the pre-B3 code did over the TVar map.
--
-- WHY THIS (and NOT a per-avatar C++ getChildren walk): C++ getChildren gates
-- @state > 0@ at every tier, but 'snapshotAttachments' DELIBERATELY keeps
-- @state == 0@ direct root attachments (AvatarCache.hs ~115-121: "the sim often
-- delivers attachment child prims with state=0 ... Without caching these, ~25
-- objects are lost per TP"). Sourcing the whole map and running
-- 'snapshotAttachments' over it preserves that retention — byte-identical to
-- the old TVar path by construction (the TVar WAS this same query's result).
--
-- The pre-sync used @sceneGetNearbyObjects cx cy cz 10000.0@ with the live
-- camera position. The drawDist of 10000 m dwarfs the whole region (≤ ~444 m
-- diagonal) so EVERY in-region root passes the distance test regardless of the
-- exact camera; the returned object SET is camera-independent. The map is keyed
-- by localId, so the output-buffer order is irrelevant — 'Map.fromList' yields
-- the identical map. Buffer sized from the live count exactly as the pre-sync
-- did (hardcoded 8192 truncated attachment children when a scene had >8192
-- objects, e.g. 9420 in a busy region).
buildSceneMapCpp :: IO (Map Word32 SceneObject)
buildSceneMapCpp = do
  cppCount <- sceneGetCount
  let bufSize = max 8192 (cppCount + 1024) :: Word32
  -- C-2 fix (mirrors the TeleportHandler pre-sync): sceneGetNearbyObjects
  -- returns n :: Word32 — NEVER enumerate [0 .. n-1] over an unsigned count
  -- (at n==0 it underflows to ~4.29B). The signed Int range makes [0 .. -1]
  -- correctly empty; bracket the buffer so a throw mid-marshal can't leak it.
  bracket (mallocBytes (fromIntegral bufSize * cSceneObjectSize)) free $ \buf -> do
    n <- sceneGetNearbyObjects 0 0 0 10000.0 buf bufSize
    objs <- mapM (\i -> do
      cobj <- peekElemOff buf i
      let !so = cToSceneObject cobj  -- force WHNF (GHC blackholing AV defense)
      pure (soLocalID so, so)
      ) [0 .. fromIntegral n - 1 :: Int]
    pure $! Map.fromList objs

{-# INLINE snapshotAll #-}
-- | Before TP: snapshot every avatar's attachments. B3: the object map comes
-- from the C++ scene store ('buildSceneMapCpp', the same 'sceneGetNearbyObjects'
-- query that fed the legacy TVar) instead of the ucSceneGraph TVar;
-- 'snapshotAttachments' runs over the C++-sourced map unchanged. Avatars are the
-- pcode==47 && parentId==0 && notNull fullID roots, exactly as the pre-B3 code
-- enumerated them from @Map.elems objects@.
snapshotAll :: AttachmentCache -> UTCTime -> IO Int
snapshotAll ac now = do
  objects <- buildSceneMapCpp
  -- Find all avatar root objects (pCode 47, parentID 0) — the pre-B3 predicate.
  let avatars = [ so | so <- Map.elems objects
                     , soPCode so == 47
                     , soParentID so == 0
                     , notNull (soFullID so) ]
  -- Snapshot each avatar's attachments, then force-evaluate each
  -- CachedAttachment to prevent lazy field crashes from soState=0 objects.
  entries <- mapM (\av -> do
    let rawCas = snapshotAttachments objects (soLocalID av) (soFullID av)
    validCas <- mapM forceEvalCA rawCas
    let !good = [ca | Just ca <- validCas]
    _ <- evaluate (length good)   -- B2: the row spine too (strict on write)
    pure (soFullID av, good)
    ) avatars
  let -- Only keep avatars that actually have attachments
      nonEmpty = filter (\(_, cas) -> not (null cas)) entries
      cacheMap = Map.fromList [(uuid, (cas, now)) | (uuid, cas) <- nonEmpty]
  -- Retain missing UUIDs, refresh every observed member and its timestamp.
  -- A count comparison loses new parts in rotating incomplete cohorts and
  -- keeps old HUD face state even when the fresh snapshot is complete.
  -- B2: built and forced here, then CAS-published ('casPublish').
  merged <- casPublish (acAllRef ac) (\oldMap -> let m = mergeSnapshot oldMap cacheMap in (m, m))
  -- Build mesh UUID -> face data map for render-time fallback.
  -- Only include attachments with a mesh UUID and at least one non-null texture
  -- and at least one visible alpha (i.e. known-good face data, not protocol defaults).
  let fdEntries =
        [ (mid, (caTextureIDs ca, caFaceData ca))
        | (cas, _ts) <- Map.elems merged
        , ca <- cas
        , Just mid <- [caMeshID ca]
        , not (null (caTextureIDs ca))
        , any notNull (caTextureIDs ca)
        , not (null (caFaceData ca))
        , any (\te -> teColorA te > 0.01) (caFaceData ca)
        ]
      fdMap = Map.fromList fdEntries
  writeIORef (acMeshFaceDataRef ac) =<< evaluate fdMap   -- B2: never a thunk in the ref
  bumpMeshFaceDataGen ac   -- CI-2 GENMEMO: writer 1/4 (pre-TP snapshot)
  let total = sum [length cas | (cas, _) <- Map.elems cacheMap]
  when (total > 0) $ do
    putStrLn $ "[AttachCache] Snapshot: " ++ show (Map.size cacheMap)
             ++ " avatars, " ++ show total ++ " attachments total"
             ++ ", " ++ show (Map.size fdMap) ++ " mesh face data entries"
    hFlush stdout
  pure total

-- ============================================================
-- Post-TP restore
-- ============================================================

{-# INLINE restoreCached #-}
-- | After TP: inject all cached avatars' attachments into the scene graph.
-- Only injects for avatars whose LocalID is found in the new scene (they
-- crossed with us or are already present in the new sim).
-- Returns the total number of objects injected.
--
-- B3: the set of avatars present in the destination scene now comes from the
-- C++ store ('sceneGetAvatars') rather than the ucSceneGraph TVar. Same
-- predicate as before (pcode==47 && parentId==0 && notNull fullID) — the C++
-- query already filters pcode/parentId; the @notNull soFullID@ guard is re-added
-- here to match the old TVar comprehension exactly.
restoreCached :: AttachmentCache -> LLUUID -> IO Int
restoreCached ac selfUUID = do
  cacheMap <- readIORef (acAllRef ac)
  if Map.null cacheMap
    then pure 0
    else do
      cAvatars <- sceneGetAvatars 256
      -- Find avatars present in the new sim's scene (from the C++ store)
      let avatarsInScene = Map.insertWith (\_ live -> live) selfUUID 0 $ Map.fromList
            [ (soFullID so, soLocalID so)
            | c <- cAvatars
            , let so = cToSceneObject c
            , notNull (soFullID so) ]
      -- Always submit SELF, even before its body arrives. The native scene
      -- transaction queues unresolved UUID parents and publishes them at arrival.
      -- Other avatars retain the present-only restore policy.
      restored <- readIORef (acRestoredRef ac)
      let toInject = Map.intersectionWith (,) cacheMap
                       (Map.mapWithKey (\uuid lid -> (uuid, lid)) avatarsInScene)
          -- Filter out already-restored avatars
          fresh = Map.filterWithKey (\uuid _ -> not (Set.member uuid restored)) toInject
      if Map.null fresh
        then pure 0
        else do
          total <- foldMapM (\(uuid, ((cas, _ts), (_u, avLocalID))) ->
            injectForAvatar ac cas avLocalID uuid
            ) (Map.toList fresh)
          -- Mark these avatars as restored
          let newUUIDs = Map.keysSet fresh
          modifyIORef' (acRestoredRef ac) (Set.union newUUIDs)
          when (total > 0) $ do
            putStrLn $ "[AttachCache] Restored: " ++ show total
                     ++ " cached objects for " ++ show (Map.size fresh) ++ " avatars"
            hFlush stdout
          pure total

-- ============================================================
-- Injection helper
-- ============================================================

-- | Inject a list of cached attachments for a single avatar into the scene.
-- Assigns synthetic LocalIDs and resolves parent chains.
-- Returns the number of objects injected.
--
-- B3: injects ONLY into the C++ scene graph ('sceneInsert'). The legacy
-- ucSceneGraph TVar mirror write was removed (the TVar is being retired in B4
-- and nothing reads the synthetics back through it any more — the readers above
-- and the draw loop both source from C++). 'bumpGeneration' on the TVar is
-- intentionally left for B4 (the gen counter still gates other consumers).
injectForAvatar :: AttachmentCache
               -> [CachedAttachment] -> Word32 -> LLUUID -> IO Int
injectForAvatar ac cached avLocalID avUUID = do
  -- Separate roots (parent = avatar) from children
  let (roots, nonRoots) = partition (\ca -> caParentFullID ca == avUUID) cached

  -- Assign synthetic LocalIDs to roots
  nextID <- readIORef (acSyntheticBase ac)
  let (rootPairs, nextID') = assignIDs roots nextID

  -- Build UUID -> syntheticLocalID map for parent resolution
  let uuidToSynth = Map.fromList [(caFullID ca, lid) | (ca, lid) <- rootPairs]

  -- Recursively assign IDs to children
  let (childPairs, uuidToSynth', nextID'') = assignChildren nonRoots uuidToSynth nextID'

  writeIORef (acSyntheticBase ac) nextID''

  -- Build SceneObjects and force-evaluate lazy fields
  let buildSO (ca, lid) = do
        let pid = if caParentFullID ca == avUUID
                    then avLocalID
                    else Map.findWithDefault 0 (caParentFullID ca) uuidToSynth'
            !so = toSceneObject ca lid pid
        -- Force lazy fields to prevent blackholing race
        _ <- evaluate (length (soTextureIDs so))
        _ <- evaluate (length (soFaceData so))
        _ <- evaluate (Map.size (soRenderMaterials so))
        _ <- evaluate (Map.size (soGLTFOverrides so))
        pure so

  objects <- mapM buildSO (rootPairs ++ childPairs)

  -- PIN_RENDER -> PIN_SEQ(scene publication): destination objects and native
  -- SELF shelter rows may already exist after the loading gate. Ordinary
  -- sceneInsert would evict those UUIDs and strand their real wire LocalIDs.
  -- The native restore checks/inserts under one lock and resolves each parent
  -- by UUID, including a live parent that arrived between two cached children.
  restored <- mapM (\(so, (ca, _)) -> do
    lid <- sceneRestoreCachedAttachment so (caParentFullID ca)
    pure (so, lid)) (zip objects (rootPairs ++ childPairs))

  -- Track only copies actually inserted, never live/native-shelter identities.
  -- The native allocator may replace a colliding proposed ID. Keep the returned
  -- ID so touch provenance and deferred expiry still recognize that copy.
  let synthMap = Map.fromList
        [(soFullID so, lid) | (so, lid) <- restored, lid /= 0]
  modifyIORef' (acSyntheticMap ac) (Map.union synthMap)

  pure (Map.size synthMap)

-- ============================================================
-- Expiry
-- ============================================================

{-# INLINE expireByFullID #-}
-- | Explicit kill/detach: prune the source cache closure and enqueue UUID/epoch
-- expiry for the render thread. Native and Haskell-origin copies share that
-- lifetime; the return value only reports legacy Haskell-map membership.
expireByFullID :: AttachmentCache -> LLUUID -> IO Bool
expireByFullID ac objUUID = do
  epoch <- sceneCachedAttachmentEpoch
  -- Explicit kills/detaches retire the source cache as well as the visible
  -- copy. Native and relocated copies need no Haskell LocalID bookkeeping.
  -- RLV B2 sole-forcer: the pruned map is built and forced on THIS (UDP) thread and
  -- CAS-published; the old atomicModifyIORef' left `filter` thunks in the map's
  -- values for the next reader (render thread, forkIO forced detaches) to force.
  (expired, cached) <- casPublish (acAllRef ac) (expirePrune objUUID)
  _ <- evaluate (Set.size expired)
  matched <- atomicModifyIORef' (acSyntheticMap ac) $ \m ->
    (Map.withoutKeys m expired, Map.member objUUID m)
  when (matched || cached) $
    atomicModifyIORef' (acExpireQueueRef ac) (\q -> ((epoch, objUUID) : q, ()))
  pure matched

-- | RLV B2: the pure part of 'expireByFullID' (unchanged semantics): the pruned
-- map, the expired id closure (the object + every row parented under it,
-- transitively) and whether any row matched. Only an avatar holding an expired
-- row gets a new value, its row list built whole (the spine is forced by the
-- seq that Data.Map.Strict.map evaluates); every other value is the old,
-- already-evaluated one. Cost = the closure scan (as before) + the changed rows.
{-# INLINE expirePrune #-}
expirePrune :: LLUUID -> Map LLUUID ([CachedAttachment], UTCTime)
            -> (Map LLUUID ([CachedAttachment], UTCTime), (Set LLUUID, Bool))
expirePrune objUUID cache =
  let cas = concatMap (fst . snd) (Map.toList cache)
      relevant = any (\ca -> caFullID ca == objUUID || caParentFullID ca == objUUID) cas
      close ids =
        let next = Set.union ids $ Set.fromList
              [caFullID ca | ca <- cas, Set.member (caParentFullID ca) ids]
        in if next == ids then ids else close next
      ids = close (Set.singleton objUUID)
      hit ca = Set.member (caFullID ca) ids
      keep v@(rows, ts)
        | any hit rows = let rows' = filter (not . hit) rows in length rows' `seq` (rows', ts)
        | otherwise    = v
  in (if relevant then Map.map keep cache else cache, (ids, relevant))

-- | RLV B2: the pure merge of 'snapshotAll' (unchanged semantics): every
-- observed avatar's rows are refreshed member by member, avatars not observed
-- are retained. A merged value's row list is built whole (spine forced by the
-- seq Data.Map.Strict.unionWith evaluates); an old-only value is the old
-- evaluated one; a snapshot-only value's spine is forced by the caller.
{-# INLINE mergeSnapshot #-}
mergeSnapshot :: Map LLUUID ([CachedAttachment], UTCTime) -> Map LLUUID ([CachedAttachment], UTCTime)
              -> Map LLUUID ([CachedAttachment], UTCTime)
mergeSnapshot oldMap cacheMap = Map.unionWith (\(old, _) (new, ts) ->
    let rows = Map.elems (Map.union (Map.fromList [(caFullID ca, ca) | ca <- new])
                                    (Map.fromList [(caFullID ca, ca) | ca <- old]))
    in length rows `seq` (rows, ts)) oldMap cacheMap

-- | RLV B2 sole-forcer: publish a value THIS thread built and forced (WHNF here;
-- for a Data.Map that is the whole structure plus every value's WHNF), swapped
-- in only if nobody replaced the old one meanwhile (else recompute from the
-- newer one). The swap is 'casIORefExact', so the IORef holds the evaluated
-- value itself and never a thunk of this write. PIN class: PIN_SOLE_FORCER(attachment-cache).
{-# INLINE casPublish #-}
casPublish :: IORef a -> (a -> (a, b)) -> IO b
casPublish ref f = loop
  where
    loop = do
      old <- readIORef ref
      let (new0, res) = f old
      new <- evaluate new0
      ok <- casIORefExact ref old new
      if ok then pure res else loop

-- 'casIORefExact' (re-exported above) now lives in Viewer.StrictPublish, the one
-- definition shared with InventoryHandler.casIORefExactInv (selector-thunk sweep T0).

{-# INLINE drainExpireQueue #-}
-- | PIN_RENDER: drain UUID/epoch expiry under the scene lock. Only continuity
-- provenance can be removed; authoritative replacements survive even when
-- both their UUID and LocalID equal a former copy. Previous TP/login epochs
-- cannot remove new copies. Returns the number of removed scene rows.
drainExpireQueue :: AttachmentCache -> IO Int
drainExpireQueue ac = do
  pending <- atomicModifyIORef' (acExpireQueueRef ac) (\q -> ([], q))
  if null pending
    then pure 0
    else do
      removed <- mapM (\(epoch, uuid) -> sceneExpireCachedAttachment uuid epoch) pending
      readIORef (acAllRef ac) >>= rebuildMeshFaceData ac
      let n = fromIntegral (sum removed)
      when (n > 0) $ do
        putStrLn $ "[AttachCache] expireByFullID: removed " ++ show n
                 ++ "/" ++ show (length pending) ++ " synthetics from C++ (verified)"
        hFlush stdout
      pure n

{-# INLINE dedupSyntheticsDeferred #-}
-- | Like dedupSynthetics, but appends local IDs to a removal queue instead
-- of calling sceneRemove directly.  The caller drains the queue on the
-- render thread at frame start, avoiding the mid-frame sceneRemove crash.
-- @selfAgentUUID@ and @selfLocalID@: skip self-avatar objects (shelter handles them).
dedupSyntheticsDeferred :: AttachmentCache -> Map Word32 SceneObject -> IORef [Word32] -> LLUUID -> Word32 -> IO Int
dedupSyntheticsDeferred ac objectsRaw queueRef selfAgentUUID selfLocalID = do
  synthMap <- readIORef (acSyntheticMap ac)
  if Map.null synthMap
    then pure 0
    else do
      let realUUIDs = Map.fromList
            [ (soFullID so, soLocalID so)
            | so <- Map.elems objectsRaw
            , let lid = soLocalID so
            , not (Map.member (soFullID so) synthMap && Map.lookup (soFullID so) synthMap == Just lid)
            , notNull (soFullID so)
            ]
      let overlaps = Map.intersectionWith (,) synthMap realUUIDs
          -- Smart dedup: only remove synthetic when real counterpart can render.
          -- Requires both mesh ID (ObjectUpdate arrived) AND non-empty texture IDs
          -- (ObjectProperties arrived). Without both, the real object generates 0
          -- draws, causing sdc drops when the synthetic is removed.
          readyOverlaps = Map.filter (\(_synthLID, realLID) ->
            case Map.lookup realLID objectsRaw of
              Just so -> isJust (soMeshID so) && not (null (soTextureIDs so))
                         -- Skip self-avatar objects: shelter handles them
                         && soFullID so /= selfAgentUUID
                         && soParentID so /= selfLocalID
              Nothing -> False
            ) overlaps
      if Map.null readyOverlaps
        then pure 0
        else do
          -- Queue removals instead of calling sceneRemove directly
          let synthLIDs = [synthLID | (synthLID, _realLID) <- Map.elems readyOverlaps]
          atomicModifyIORef' queueRef (\q -> (synthLIDs ++ q, ()))
          -- Clean up synthetic tracking map (Haskell-side only, safe)
          let removedUUIDs = Map.keysSet readyOverlaps
          modifyIORef' (acSyntheticMap ac) (\m ->
            Map.filterWithKey (\uuid _ -> not (Set.member uuid removedUUIDs)) m)
          let n = Map.size readyOverlaps
          when (n > 0) $ do
            putStrLn $ "[AttachCache] Dedup: queued " ++ show n
                     ++ " synthetics for deferred removal"
            hFlush stdout
          pure n

{-# INLINE expireStale #-}
-- | Remove all cache entries older than the given age (in seconds), EXCEPT for
-- avatars in @protect@ (currently present in the destination/source scene).
--
-- ⚠ The @protect@ set is LOAD-BEARING and was added 2026-06-18 to fix a latent
-- correctness bug surfaced by dropping the TTL from 3600s to 600s. The keystone
-- assumption "snapshotAll stamps every present avatar with `now`" is FALSE:
-- 'snapshotAll' merges via @Map.unionWith (keep whichever has MORE attachments)@
-- (line ~199-201), so when the OLD cached entry has >= attachments than the fresh
-- snapshot — the COMMON case for a present avatar whose attachment count is
-- stable — the merge keeps the OLD tuple INCLUDING ITS OLD TIMESTAMP, discarding
-- `now`. Such a present avatar can carry an early-session timestamp and would be
-- expired here, then 'restoreCached' (which reads acAllRef AFTER this) could not
-- restore it → visible re-fetch of attachments on the avatar standing next to
-- you. Excluding @protect@ by UUID (NOT by timestamp) makes "evicted ⇒ not
-- present" true by construction, so avatar-restore-after-TP is never broken.
-- Pass @Set.empty@ for an unguarded periodic sweep.
expireStale :: AttachmentCache -> UTCTime -> Double -> Set LLUUID -> IO Int
expireStale ac now maxAgeSecs protect = do
  cacheMap <- readIORef (acAllRef ac)
  let isStale u (_, ts) = diffUTCTime now ts > realToFrac maxAgeSecs
                          && not (Set.member u protect)
      (stale, fresh) = Map.partitionWithKey isStale cacheMap
  if Map.null stale
    then pure 0
    else do
      writeIORef (acAllRef ac) =<< evaluate fresh   -- B2: the map, never a thunk of the partition (values are the old ones)
      -- Clean up restored set
      let staleUUIDs = Map.keysSet stale
      modifyIORef' (acRestoredRef ac) (\s -> Set.difference s staleUUIDs)
      -- Clean up synthetic map entries for stale avatars
      let staleObjUUIDs = Set.fromList
            [caFullID ca | (cas, _) <- Map.elems stale, ca <- cas]
      modifyIORef' (acSyntheticMap ac) (\m ->
        Map.filterWithKey (\uuid _ -> not (Set.member uuid staleObjUUIDs)) m)
      -- Rebuild the mesh-FD mirror from the surviving (`fresh`) avatars only.
      -- NOTE: acMeshFaceDataRef is keyed by MESH UUID, not avatar UUID (see
      -- snapshotAll line ~207-210 `Just mid <- [caMeshID ca]`), so the old
      -- `filterWithKey` by avatar staleUUIDs was a no-op (avatar UUIDs are never
      -- mesh keys). A full rebuild from `fresh` is the correct lockstep bound.
      rebuildMeshFaceData ac fresh
      let n = Map.size stale
      putStrLn $ "[AttachCache] Expired " ++ show n ++ " stale avatar entries"
      hFlush stdout
      pure n

{-# INLINE enforceCap #-}
-- | Bound the attachment cache to at most @maxAvatars@ entries — the robust
-- count bound the 3600s TTL lacked. A short busy multi-region session never
-- reaches the TTL window, so without a count cap acAllRef accumulates EVERY
-- distinct avatar encountered (300-600+/hr → GBs of [CachedAttachment] payload,
-- the +343MB ARR_WORDS / +64MB BS / +21MB LLTextureEntry per-TP heap growth).
--
-- LRU ordering is by the per-avatar last-seen UTCTime stored in acAllRef, BUT
-- the @protect@ set (currently-present avatars, from 'sceneGetAvatars') is
-- ALWAYS retained regardless of timestamp. This is required because that
-- timestamp is NOT reliably `now` for present avatars (see the long note on
-- 'expireStale': snapshotAll's merge can keep an old timestamp). Without the
-- protect guard the cap could evict a present, about-to-be-restored avatar.
--
-- ⚠ INVARIANT: call this ONLY on the render thread (TP path), AFTER snapshotAll,
-- AND BEFORE restoreCached, with @protect@ = the present-avatar UUID set. A
-- reorder that evicts present avatars silently breaks restore-after-TP with no
-- compile error.
--
-- Eviction is in-memory only (no persist-on-evict): an evicted non-present
-- avatar simply re-arrives via the normal post-TP ObjectUpdate stream — there is
-- no live disk-reload path (loadAll/loadFromDisk have no call sites), so writing
-- .bin files on the loading-screen thread would be write-only overhead.
--
-- Prunes acRestoredRef / acSyntheticMap in the SAME IO sequence (as expireStale)
-- and rebuilds the mesh-FD mirror from the surviving map. Returns evicted count.
enforceCap :: AttachmentCache -> Int -> Set LLUUID -> IO Int
enforceCap ac maxAvatars protect = do
  cacheMap <- readIORef (acAllRef ac)
  let n = Map.size cacheMap
  if n <= maxAvatars
    then pure 0
    else do
      -- Candidates = everything NOT currently present; present avatars are kept
      -- unconditionally (restore-after-TP safety). LRU within candidates by
      -- last-seen UTCTime ascending (oldest first); sortOn is STABLE so equal
      -- timestamps keep a deterministic order (no nondeterministic eviction).
      let present, candidates :: [(LLUUID, ([CachedAttachment], UTCTime))]
          (present, candidates) = partition (\(u, _) -> Set.member u protect)
                                            (Map.toList cacheMap)
          !nPresent  = length present
          -- How many candidates must go so total drops to maxAvatars. Present
          -- avatars alone may already exceed the cap in an extreme crowd; in
          -- that case evict ALL candidates (evictCnt clamps at length candidates)
          -- and accept being over-cap rather than dropping a present avatar.
          !evictCnt  = min (length candidates) (n - maxAvatars)
      if evictCnt <= 0
        then pure 0   -- everything over the cap is present-and-protected
        else do
          let !ordered = sortOn (\(_u, (_cas, ts)) -> ts) candidates
              (evictPairs, _keepCand) = splitAt evictCnt ordered
              !staleUUIDs = Set.fromList (map fst evictPairs)
              !fresh = Map.filterWithKey (\u _ -> not (Set.member u staleUUIDs)) cacheMap
          writeIORef (acAllRef ac) fresh
          modifyIORef' (acRestoredRef ac) (\s -> Set.difference s staleUUIDs)
          let !staleObjUUIDs = Set.fromList
                [caFullID ca | (_u, (cas, _)) <- evictPairs, ca <- cas]
          modifyIORef' (acSyntheticMap ac) (\m ->
            Map.filterWithKey (\u _ -> not (Set.member u staleObjUUIDs)) m)
          -- Rebuild the mesh-FD mirror from the surviving map (mesh-UUID-keyed;
          -- a UUID filter would be a no-op — see expireStale note).
          rebuildMeshFaceData ac fresh
          putStrLn $ "[AttachCache] Cap: evicted " ++ show evictCnt
                   ++ " LRU avatars (kept " ++ show (Map.size fresh)
                   ++ ", present " ++ show nPresent ++ ")"
          hFlush stdout
          pure evictCnt

-- | SELF1: only this avatar's exact attachment instance may supply alpha/TE
-- state. The mesh-keyed rendering cache is shared across all avatars and even
-- across repeated mesh instances in one outfit, so it is not an appearance key.
-- PIN_RENDER, called by the existing single +3s post-arrival event.
{-# INLINE selfAppearanceRestore #-}
selfAppearanceRestore :: AttachmentCache -> LLUUID -> [SceneObject]
                      -> IO [(LLUUID, [LLTextureEntry])]
selfAppearanceRestore ac self objects = do
  cached <- readIORef (acAllRef ac)
  let parts = maybe [] fst (Map.lookup self cached)
      known = Map.singleton self
        [(caFullID p, mesh, caFaceData p)
        | p <- parts, Just mesh <- [caMeshID p]
        , not (null (caTextureIDs p)), any notNull (caTextureIDs p)
        , any (\te -> teColorA te > 0.01) (caFaceData p)]
      incoming = [(soFullID so, mesh, null (soFaceData so)
                         || all (\te -> teColorA te < 0.01) (soFaceData so))
                 | so <- objects, Just mesh <- [soMeshID so]]
  pure (selfAppearanceRestorePlan self known incoming)

{-# INLINE rebuildMeshFaceData #-}
-- | Rebuild acMeshFaceDataRef (mesh UUID → (textureIDs, faceData)) from the
-- given avatar map, using the EXACT same gate snapshotAll/loadAll apply. Keeps
-- the mesh-FD mirror in true lockstep with acAllRef after an eviction (the map
-- is mesh-keyed, so filtering it by avatar UUIDs cannot bound it).
rebuildMeshFaceData :: AttachmentCache
                    -> Map LLUUID ([CachedAttachment], UTCTime) -> IO ()
rebuildMeshFaceData ac m = do
  let fdEntries =
        [ (mid, (caTextureIDs ca, caFaceData ca))
        | (cas, _ts) <- Map.elems m
        , ca <- cas
        , Just mid <- [caMeshID ca]
        , not (null (caTextureIDs ca))
        , any notNull (caTextureIDs ca)
        , not (null (caFaceData ca))
        , any (\te -> teColorA te > 0.01) (caFaceData ca)
        ]
  writeIORef (acMeshFaceDataRef ac) (Map.fromList fdEntries)
  bumpMeshFaceDataGen ac   -- CI-2 GENMEMO: writer 2/4 (post-eviction resync)

{-# INLINE clearAll #-}
-- | Clear the entire cache (e.g. on logout).
clearAll :: AttachmentCache -> IO ()
clearAll ac = do
  writeIORef (acAllRef ac) Map.empty
  writeIORef (acSyntheticMap ac) Map.empty
  writeIORef (acRestoredRef ac) Set.empty
  writeIORef (acMeshFaceDataRef ac) Map.empty
  bumpMeshFaceDataGen ac   -- CI-2 GENMEMO: writer 3/4 (logout clear)

-- | Reset the "already restored" set so the next restoreCached works.
-- Call this at the start of each TP before snapshotAll.
{-# INLINE clearRestored #-}
clearRestored :: AttachmentCache -> IO ()
clearRestored ac = do
  writeIORef (acRestoredRef ac) Set.empty
  writeIORef (acSyntheticMap ac) Map.empty

-- ============================================================
-- Disk persistence
-- ============================================================

multiCacheDir :: FilePath
multiCacheDir = "cache/avatar_attachments"

{-# INLINE persistAll #-}
-- | Write all cached avatars' attachments to disk.
-- Each avatar gets its own binary file using the existing AvatarCache
-- serialization format.
persistAll :: AttachmentCache -> IO Int
persistAll ac = do
  cacheMap <- readIORef (acAllRef ac)
  if Map.null cacheMap
    then pure 0
    else do
      createDirectoryIfMissing True multiCacheDir
      let entries = Map.toList cacheMap
      forM_ entries $ \(uuid, (cas, _ts)) ->
        saveToDisk uuid cas
      let n = Map.size cacheMap
      putStrLn $ "[AttachCache] Persisted " ++ show n ++ " avatars to disk"
      hFlush stdout
      pure n

{-# INLINE loadAll #-}
-- | Load all cached avatar attachments from disk.
-- Scans the cache directory for binary files and loads them.
-- Returns the number of avatars loaded.
loadAll :: AttachmentCache -> UTCTime -> IO Int
loadAll ac now = do
  let dir = "cache"
  dirExists <- doesDirExist dir
  if not dirExists
    then pure 0
    else do
      files <- listDirectory dir
      let matchingFiles = mapMaybe parseAvatarCacheFile files
      loaded <- mapM (\(uuid, _fname) -> do
        result <- loadFromDisk uuid
        case result of
          Nothing  -> pure Nothing
          Just cas -> pure (Just (uuid, cas))
        ) matchingFiles
      let valid = [ (uuid, cas) | Just (uuid, cas) <- loaded, not (null cas) ]
          cacheMap = Map.fromList [(uuid, (cas, now)) | (uuid, cas) <- valid]
      _ <- evaluate (sum [ length cas | (_, cas) <- valid ])   -- B2: loaded row spines, strict on write
      modifyIORef' (acAllRef ac) (Map.union cacheMap)
      -- Populate mesh face data map from loaded attachments
      let fdEntries =
            [ (mid, (caTextureIDs ca, caFaceData ca))
            | (_, cas) <- valid
            , ca <- cas
            , Just mid <- [caMeshID ca]
            , not (null (caTextureIDs ca))
            , any notNull (caTextureIDs ca)
            , not (null (caFaceData ca))
            , any (\te -> teColorA te > 0.01) (caFaceData ca)
            ]
          fdMap = Map.fromList fdEntries
      modifyIORef' (acMeshFaceDataRef ac) (Map.union fdMap)
      bumpMeshFaceDataGen ac   -- CI-2 GENMEMO: writer 4/4 (disk load union)
      let n = length valid
      when (n > 0) $ do
        putStrLn $ "[AttachCache] Loaded " ++ show n ++ " avatars from disk"
             ++ ", " ++ show (Map.size fdMap) ++ " mesh face data entries"
        hFlush stdout
      pure n

-- ============================================================
-- Mesh face data fallback
-- ============================================================

{-# INLINE lookupMeshFaceData #-}
-- | Look up cached face data by mesh UUID (stable across TPs).
-- Returns Just (textureIDs, faceData) if known-good face data exists.
lookupMeshFaceData :: AttachmentCache -> LLUUID -> IO (Maybe ([LLUUID], [LLTextureEntry]))
lookupMeshFaceData ac meshUUID = do
  fdMap <- readIORef (acMeshFaceDataRef ac)
  pure (Map.lookup meshUUID fdMap)

{-# INLINE snapshotMeshFaceData #-}
-- | Snapshot the mesh face data map for use in the draw loop.
-- Returns an immutable Map that can be consulted without IO per object.
-- Call once per frame, then use pure Map.lookup in the per-object loop.
snapshotMeshFaceData :: AttachmentCache -> IO (Map LLUUID ([LLUUID], [LLTextureEntry]))
snapshotMeshFaceData ac = readIORef (acMeshFaceDataRef ac)

{-# INLINE bumpMeshFaceDataGen #-}
-- | CI-2 GENMEMO: advance the face-data change generation. Strict (+1) on an
-- IORef Word64; called immediately after every write to 'acMeshFaceDataRef'.
-- Deliberately unconditional — it does NOT compare old vs new, because the
-- comparison is exactly the O(retained) work the memo exists to avoid, and an
-- over-bump only costs a missed memo hit.
bumpMeshFaceDataGen :: AttachmentCache -> IO ()
bumpMeshFaceDataGen ac = atomicModifyIORef' (acMeshFaceDataGenRef ac) (\g -> (g + 1, ()))

{-# INLINE meshFaceDataGen #-}
-- | CI-2 GENMEMO: read the face-data change generation.
--
-- CONTRACT FOR CONSUMERS: if this value is unchanged between two reads on the
-- SAME thread, the map returned by 'snapshotMeshFaceData' is the identical
-- immutable value both times, so any delta derived against the earlier
-- snapshot is provably empty. It is a monotonic counter, never reset (not even
-- on teleport — teleport goes through 'snapshotAll'/'clearAll', both of which
-- BUMP it, so a TP always invalidates a consumer memo rather than aliasing it).
--
-- SCOPE: this generation covers the attachment face-data table and NOTHING
-- else. It is not a substitute for, and does not compose with, the engine's
-- mesh-inventory generation ('mesh_inventory_gen') — the two cover disjoint
-- state, and each consumer must key on the one that actually feeds it.
meshFaceDataGen :: AttachmentCache -> IO Word64
meshFaceDataGen ac = readIORef (acMeshFaceDataGenRef ac)

-- ============================================================
-- Internal helpers
-- ============================================================

-- | Parse an avatar cache filename back to a UUID.
-- Expected format: "avatar_attachments_<uuid>.bin"
-- The prefix is 19 characters, UUID is 36 characters (with hyphens), suffix is 4.
parseAvatarCacheFile :: FilePath -> Maybe (LLUUID, FilePath)
parseAvatarCacheFile fname
  | let prefix = "avatar_attachments_"
        pfxLen = 19  -- length "avatar_attachments_"
  , take pfxLen fname == prefix
  , let stripped = drop pfxLen fname
        uuidPart = take 36 stripped
        rest = drop 36 stripped
  , rest == ".bin"
  = case uuidFromString uuidPart of
      Just uuid -> Just (uuid, fname)
      Nothing   -> Nothing
  | otherwise = Nothing

-- | Reconstruct a SceneObject from a CachedAttachment with given LocalID/ParentID.
toSceneObject :: CachedAttachment -> Word32 -> Word32 -> SceneObject
toSceneObject ca lid pid = SceneObject
  { soReflectionExtraParams = Nothing
  , soTextureAnimBlock = Nothing
  , soParticleBlock = Nothing -- cached attachments do not observe a particle field
  , soHoverText = Nothing
  , soLocalID        = lid
  , soFullID         = caFullID ca
  , soPCode          = caPCode ca
  , soMaterial       = caMaterial ca
  , soClickAction    = caClickAction ca
  , soState          = caState ca
  , soParentID       = pid
  , soUpdateFlags    = caUpdateFlags ca
  , soScaleX         = caScaleX ca
  , soScaleY         = caScaleY ca
  , soScaleZ         = caScaleZ ca
  , soPosX           = caPosX ca
  , soPosY           = caPosY ca
  , soPosZ           = caPosZ ca
  , soRotX           = caRotX ca
  , soRotY           = caRotY ca
  , soRotZ           = caRotZ ca
  , soRotW           = caRotW ca
  , soVelX           = 0
  , soVelY           = 0
  , soVelZ           = 0
  , soAngVelX        = 0
  , soAngVelY        = 0
  , soAngVelZ        = 0
  , soVolume         = caVolume ca
  , soTextureIDs     = caTextureIDs ca
  , soFaceData       = caFaceData ca
  , soMeshID         = caMeshID ca
  , soIsSculpt       = caIsSculpt ca
  , soSculptID       = caSculptID ca
  , soSculptType     = caSculptType ca
  , soRenderMaterials = caRenderMaterials ca
  , soGLTFOverrides  = caGLTFOverrides ca
  , soSoundUUID      = Nothing
  , soSoundGain      = 0
  , soSoundFlags     = 0
  , soSoundRadius    = 0
  }

-- | Assign sequential synthetic LocalIDs to a list of cached attachments.
assignIDs :: [CachedAttachment] -> Word32 -> ([(CachedAttachment, Word32)], Word32)
assignIDs cas startID = go cas startID []
  where
    go [] nid acc = (reverse acc, nid)
    go (c:cs) nid acc = go cs (nid + 1) ((c, nid) : acc)

-- | Recursively assign LocalIDs to children, resolving parent references.
-- Processes layer by layer until no more children can be resolved.
assignChildren :: [CachedAttachment] -> Map LLUUID Word32 -> Word32
               -> ([(CachedAttachment, Word32)], Map LLUUID Word32, Word32)
assignChildren [] umap nid = ([], umap, nid)
assignChildren remaining umap nid =
  let (resolvable, unresolved) = partition (\ca -> Map.member (caParentFullID ca) umap) remaining
  in if null resolvable
       then ([], umap, nid)  -- orphans, skip
       else let (pairs, nid') = assignIDs resolvable nid
                umap' = foldl' (\m (ca, lid) -> Map.insert (caFullID ca) lid m) umap pairs
                (rest, umap'', nid'') = assignChildren unresolved umap' nid'
            in (pairs ++ rest, umap'', nid'')

-- | Force-evaluate all fields of a CachedAttachment to catch lazy field
-- failures from soState=0 objects with uninitialized data.  Returns Just on
-- success, Nothing if any field throws an exception.
{-# INLINE forceEvalCA #-}
forceEvalCA :: CachedAttachment -> IO (Maybe CachedAttachment)
forceEvalCA ca = do
  result <- try $ do
    _ <- evaluate (caFullID ca)
    _ <- evaluate (caParentFullID ca)
    _ <- evaluate (caPCode ca)
    _ <- evaluate (caMaterial ca)
    _ <- evaluate (caState ca)
    _ <- evaluate (caScaleX ca)
    _ <- evaluate (caPosX ca)
    _ <- evaluate (caRotW ca)
    _ <- evaluate (length (caTextureIDs ca))
    _ <- evaluate (length (caFaceData ca))
    _ <- evaluate (caMeshID ca)
    _ <- evaluate (Map.size (caRenderMaterials ca))
    _ <- evaluate (Map.size (caGLTFOverrides ca))
    pure ca
  case (result :: Either SomeException CachedAttachment) of
    Left _e -> pure Nothing
    Right c -> pure (Just c)

-- | Monadic fold that sums results.
foldMapM :: (Monad m, Num b) => (a -> m b) -> [a] -> m b
foldMapM f = go 0
  where
    go !acc []     = pure acc
    go !acc (x:xs) = do
      n <- f x
      go (acc + n) xs

-- | Check if a directory exists (safe).
doesDirExist :: FilePath -> IO Bool
doesDirExist path = do
  result <- try (listDirectory path) :: IO (Either SomeException [FilePath])
  case result of
    Left _  -> pure False
    Right _ -> pure True

-- ============================================================
-- Session-42 TAM Warm-tier S3 — per-avatar attachment-mesh-id snapshot
-- ============================================================

-- | Return the set of mesh UUIDs attached to the given avatar in the cache.
-- Used by the V2.0 mesh-eviction protect-set in 'OpenGirl' to keep
-- self-avatar attachments always-Hot per @memory/project_tam_warm_tier_design.md@
-- §5 "Self-avatar exception — REQUIRED for any combination". Reads 'acAllRef'
-- once and projects @caMeshID@ values; returns 'Set.empty' if the avatar
-- has no cached entry yet (pre-snapshot first frames). Cheap O(k) where k
-- is the number of attachments on the avatar (~10-30 typical).
getAvatarAttachmentMeshIds :: AttachmentCache -> LLUUID -> IO (Set LLUUID)
getAvatarAttachmentMeshIds ac avatarId = do
  cacheMap <- readIORef (acAllRef ac)
  case Map.lookup avatarId cacheMap of
    Just (cas, _ts) ->
      pure $! Set.fromList [mid | ca <- cas, Just mid <- [caMeshID ca]]
    Nothing -> pure Set.empty

