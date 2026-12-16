-- | sdbw-hud-selftest (lane-HPFEED SDBW PART B D2, 2026-11-26).
--
-- The SDB worker builds its HUD list by folding the ENGINE's candidate lids
-- (scene_resolve_hud_candidates_ex; the rule is sdbwBuildHudCandidates in engine/scene_resolve.cpp)
-- through 'buildHudResolvedFrom', instead of running 'buildHudResolved' over every nearby row. That
-- is correct only if the candidate set is a SUPERSET of the rows 'buildHudResolved' accepts and
-- comes back lid-ascending. This exe checks exactly that through the SHIPPED exports, on a
-- caller-owned CullState (the worker's shape; never the render instance), judged with the HUD
-- bit rule ('sdbwHudCompare', Viewer.SceneResolve).
--
-- Inputs mirror the worker, which hands the two sides DIFFERENT records:
--   * The engine table is objRaw restricted to nearby: the RAW records, marshaled lid-ascending, no
--     self UUID, rest pose (no joint buffer; the candidate rule reads only lid / parentId / pcode /
--     state). The first call uses the shipped marshal ('pokeResolveInputFrom', the INC-5 fast lane);
--     the second uses the Storable poke of 'sceneObjectToResolveInput' (the OPENGIRL_INC5_MARSHAL=0
--     lane).
--   * The Haskell side reads objAng = objRaw with every spinning row (nonzero angVel) rotation-
--     patched, and nearbyFresh = objAng restricted to nearby. 'spin' stands in for the worker's angVel
--     patch: like it, it rewrites soRotX..W and nothing else. It is NOT the worker's own function
--     ('applyAngVelFrom' is not exported from Viewer.SceneDoubleBuffer), so this exe cannot see a
--     change to the real patch; the CHANGE BOTH notes (PrimGeom.hs, scene_resolve.cpp) cover that.
--
-- Cases: named edge cases (HUD roots on the own avatar, multi-prim HUD children, a parent outside
-- the table, cycles, a 66-deep chain, parentId 0, avatar-parented non-HUD roots, the 0.005 scale
-- floor, avatar rows with a HUD state byte, all of them in one table) + QuickCheck random scenes.
-- Every resolve runs TWICE on the same state: the second call takes the engine's topology-reuse arm
-- (same lid + parentId columns), and both calls must give the same candidates.
--
-- Two export-contract checks on the all-in-one table (summary fields early= and maxout=):
--   early   a resolve that held candidates, then an early-out on the SAME state (an empty frame,
--           the cross-region teleport shape; then a null input). The export must answer "not
--           available" and write nothing, never the previous call's lids, and the next full
--           resolve must serve correct candidates again.
--   maxout  with fewer slots than candidates (maxOut 0, 1, total-1) the export must return the TRUE
--           total, write exactly maxOut lids (the prefix of the full list) and nothing past them;
--           with room to spare (total, total+4) it writes exactly total. The worker's
--           'sdbwHudCandidates' (Viewer.SceneDoubleBuffer, not exported) sends @n > cap@ to the
--           full scan; that test only works if the export reports the true total.
--
-- Negative controls, which MUST fire (else the run FAILS):
--   NEG   drop the first accepted row's lid from the engine candidates -> mism >= 1.
--   D1    an objAng that holds lid 0 (the case SceneDoubleBuffer's D1 guard sends to the full scan):
--         the candidate path, unguarded, must disagree with the full scan.
--   SPLIT a row's walk copy carries a HUD state its table row lacks (what a patch that wrote soState
--         would do): the engine must not list it, and the compare must see the miss. This is what
--         shows the table/walk split is visible here at all.
--   UNSPLIT the all-in-one table fed the SAME records on both sides (cTable = cNear) must give
--         splitRows 0. Its partner, summary field splitRows=N, counts the all-in-one rows whose
--         table rotation differs from the walk's and must be > 0: that is what proves the cases are
--         FED split records (SPLIT alone edits its own case after 'scene'). lane-HPFEED, Duet item 13.
--
-- Needs sl-engine-dll.dll beside the exe or on PATH. Prints one PASS or FAIL line; exit 0 = PASS.
-- OPENGIRL_SDBW_HUD=0 in the environment turns the engine pass off, so this exe then FAILS.
--
-- Run (BoxName, PowerShell, from the worktree; a freshly built engine DLL carrying
-- scene_resolve_hud_candidates_ex):
--     cabal build sdbw-hud-selftest
--     $env:PATH = '<engine build dir that holds sl-engine-dll.dll>;' + $env:PATH
--     & (cabal list-bin sdbw-hud-selftest)
-- (Give both cabal commands the same --builddir if the build uses one.)
-- Every BoxName build of a sha that carries tools/selftest_registry.txt also builds and runs it
-- (remote_build_BoxName.ps1 step 8c): PASS = exit 0 and the registry's PASS line.
module Main (main) where

import qualified OpenGirl.Env
import Control.Monad (forM, forM_, unless, when)
import Data.Bits (shiftL, shiftR, (.|.))
import Data.Either (isRight)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Maybe (fromJust)
import Data.Word (Word8, Word32)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (allocaArray, peekArray, pokeArray)
import Foreign.Ptr (Ptr, nullPtr, plusPtr)
import Foreign.Storable (poke)
import Numeric (showHex)
import System.Exit (exitFailure)
import Test.QuickCheck

import LLCommon.UUID (LLUUID, uuidFromString)
import Viewer.SceneCullFFI (cullStateCreate, cullStateDestroy)
import Viewer.SceneFFI (ResolveInput, c_scene_resolve_hud_candidates_ex, c_scene_resolve_transforms_ex,
                        outXformSize, pokeResolveInputFrom, resolveInputSize, sceneObjectToResolveInput)
import Viewer.SceneResolve (buildHudResolved, buildHudResolvedFrom, sdbwHudCompare)
import Viewer.SceneTypes (SceneObject(..), defaultVolumeParams)

type Objs = Map.Map Word32 SceneObject

-- | One scene in the worker's three maps.
data Case = Case
  { cTable :: Objs   -- ^ the engine table: objRaw restricted to nearby, RAW records (what the marshal reads)
  , cAng   :: Objs   -- ^ objAng: objRaw with the spinning rows rotation-patched (the walk's lookup map)
  , cNear  :: Objs   -- ^ nearbyFresh: objAng restricted to nearby (the same keys as cTable)
  }

-- ---------------------------------------------------------------------------
-- Scene building
-- ---------------------------------------------------------------------------

pcPrim, pcAv :: Word8
pcPrim = 9
pcAv   = 47

-- | Attach point -> State byte (SL nibble-swaps it; the swap is its own inverse).
attach :: Word8 -> Word8
attach p = (p `shiftL` 4) .|. (p `shiftR` 4)

uuidN :: Word32 -> LLUUID
uuidN i = fromJust (uuidFromString ("00000000-0000-0000-0000-" ++ pad (showHex i "")))
  where pad s = replicate (12 - length s) '0' ++ s

-- | A row with every field the resolve does not read neutral. Position and rotation vary with the
-- lid so the composed HUD transforms are not all identical. Odd lids spin (nonzero angVel), so the
-- patch has rows to rewrite: HUD roots and HUD children both, on either side of every case.
obj :: Word32 -> Word8 -> Word32 -> Word8 -> SceneObject
obj lid pc parent st = SceneObject
  { soLocalID = lid, soFullID = uuidN lid, soPCode = pc, soMaterial = 0, soClickAction = 0
  , soState = st, soParentID = parent, soUpdateFlags = 0
  , soScaleX = 0.1, soScaleY = 0.2, soScaleZ = 0.05
  , soPosX = 0.01 * fromIntegral (lid `mod` 97), soPosY = -0.02, soPosZ = 0.003 * fromIntegral (lid `mod` 13)
  , soRotX = 0, soRotY = 0, soRotZ = 0.25881904, soRotW = 0.9659258
  , soVelX = 0, soVelY = 0, soVelZ = 0
  , soAngVelX = if odd lid then 0.3 else 0, soAngVelY = 0, soAngVelZ = if odd lid then 1.1 else 0
  , soVolume = defaultVolumeParams, soTextureIDs = [], soFaceData = [], soMeshID = Nothing
  , soIsSculpt = False, soSculptID = Nothing, soSculptType = 0
  , soRenderMaterials = Map.empty, soGLTFOverrides = Map.empty
  , soSoundUUID = Nothing, soSoundGain = 0, soSoundFlags = 0
  , soReflectionExtraParams = Nothing, soTextureAnimBlock = Nothing, soParticleBlock = Nothing
  , soHoverText = Nothing, soSoundRadius = 0 }

scaled :: (Float, Float, Float) -> SceneObject -> SceneObject
scaled (x, y, z) so = so { soScaleX = x, soScaleY = y, soScaleZ = z }

mapOf :: [SceneObject] -> Objs
mapOf = Map.fromList . map (\o -> (soLocalID o, o))

-- | The worker patches only the rows with a nonzero angVel ('angPatch' in Viewer.SceneDoubleBuffer).
spinning :: SceneObject -> Bool
spinning so = soAngVelX so /= 0 || soAngVelY so /= 0 || soAngVelZ so /= 0

-- | Stand-in for the worker's angVel patch: the clean-path integrator of 'applyAngVelFrom' at
-- dt = 0.5 s. It rewrites soRotX..W and nothing else, which is the property the candidate proof
-- needs from the real patch. Called on spinning rows only, so the speed is nonzero.
spin :: SceneObject -> SceneObject
spin so =
  let avx = soAngVelX so; avy = soAngVelY so; avz = soAngVelZ so
      speed = sqrt (avx * avx + avy * avy + avz * avz)
      halfA = speed * 0.5 * 0.5
      s = sin halfA / speed
      dqx = avx * s; dqy = avy * s; dqz = avz * s; dqw = cos halfA
      qx = soRotX so; qy = soRotY so; qz = soRotZ so; qw = soRotW so
  in so { soRotX = dqw * qx + dqx * qw + dqy * qz - dqz * qy
        , soRotY = dqw * qy - dqx * qz + dqy * qw + dqz * qx
        , soRotZ = dqw * qz + dqx * qy - dqy * qx + dqz * qw
        , soRotW = dqw * qw - dqx * qx - dqy * qy - dqz * qz }

-- | The worker's three maps from one list of RAW rows: nearby = every row except the listed lids.
-- objAng is built the way the worker builds it (the patch, left-biased over objRaw).
scene :: [SceneObject] -> [Word32] -> Case
scene rows outside =
  let raw  = mapOf rows
      ang  = Map.union (Map.map spin (Map.filter spinning raw)) raw
      gone = Set.fromList outside
  in Case { cTable = Map.withoutKeys raw gone, cAng = ang, cNear = Map.withoutKeys ang gone }

-- ---------------------------------------------------------------------------
-- Named cases
-- ---------------------------------------------------------------------------

caseOwnAvatar, caseChildren, caseOutside, caseCycle, caseChain, caseParent0, caseNonHudRoot,
  caseScale, caseAvatarRows :: ([SceneObject], [Word32])
-- HUD roots at all 8 HUD points on the own avatar, one non-HUD attachment root, one world prim.
caseOwnAvatar =
  ( obj 100 pcAv 0 0
    : [ obj (100 + fromIntegral p - 30) pcPrim 100 (attach p) | p <- [31 .. 38] ]
    ++ [ obj 109 pcPrim 100 (attach 2), obj 110 pcPrim 0 0 ]
  , [] )
-- Multi-prim HUD linkset: children with the root's state byte and with state 0, two levels deep.
caseChildren =
  ( [ obj 300 pcAv 0 0, obj 301 pcPrim 300 (attach 35), obj 302 pcPrim 301 (attach 35)
    , obj 303 pcPrim 301 0, obj 304 pcPrim 303 0, obj 305 pcPrim 304 (attach 35) ]
  , [] )
-- Parents OUTSIDE the table: the avatar (in objAng only), a HUD root in objAng only with children in
-- the table, and parents in neither map (HUD state = accepted as a root; non-HUD = nothing).
caseOutside =
  ( [ obj 400 pcAv 0 0, obj 401 pcPrim 400 (attach 33), obj 402 pcPrim 401 0
    , obj 411 pcPrim 400 (attach 34), obj 412 pcPrim 411 0, obj 413 pcPrim 412 0
    , obj 420 pcPrim 999 (attach 31), obj 421 pcPrim 999 0, obj 422 pcPrim 998 (attach 3) ]
  , [400, 411] )
-- Cycles: a 2-cycle with HUD state, a 2-cycle without, self-parents both ways, a child of a cycle.
caseCycle =
  ( [ obj 501 pcPrim 502 (attach 32), obj 502 pcPrim 501 (attach 32)
    , obj 503 pcPrim 504 0, obj 504 pcPrim 503 0
    , obj 505 pcPrim 505 (attach 36), obj 506 pcPrim 506 0, obj 507 pcPrim 501 0 ]
  , [] )
-- A 66-row chain under one HUD root: rows 601 (depth 0) .. 666 (depth 65), children state 0. The
-- Haskell walk's 64 cap accepts depth <= 63 only; the engine's hop cap must still list 665 and 666.
caseChain =
  ( obj 600 pcAv 0 0 : obj 601 pcPrim 600 (attach 31) : [ obj l pcPrim (l - 1) 0 | l <- [602 .. 666] ]
  , [] )
-- parentId 0: a HUD-state root with no parent (accepted), its child, and non-HUD rows (nothing).
caseParent0 =
  ( [ obj 701 pcPrim 0 (attach 37), obj 702 pcPrim 0 0, obj 703 pcPrim 701 0, obj 704 pcPrim 0 (attach 4) ]
  , [] )
-- Avatar-parented NON-HUD roots and their children (the world path's business; nothing here).
caseNonHudRoot =
  ( [ obj 200 pcAv 0 0, obj 201 pcPrim 200 (attach 5), obj 202 pcPrim 201 (attach 5), obj 203 pcPrim 202 0 ]
  , [] )
-- The 0.005 scale floor: below (filtered), exactly at (kept), zero, one axis above, and the child of
-- a filtered root (kept: the floor tests the row, not its chain).
caseScale =
  ( [ obj 800 pcAv 0 0
    , scaled (0.004, 0.004, 0.004) (obj 801 pcPrim 800 (attach 31)), obj 802 pcPrim 801 0
    , scaled (0.005, 0.005, 0.005) (obj 803 pcPrim 800 (attach 32))
    , scaled (0.0049, 0.0049, 0.0049) (obj 804 pcPrim 800 (attach 33))
    , scaled (0, 0, 0) (obj 805 pcPrim 800 (attach 34))
    , scaled (0.001, 0.001, 0.006) (obj 806 pcPrim 800 (attach 35)) ]
  , [] )
-- Avatar rows carrying a HUD state byte (dropped by both sides) and a HUD root under one.
caseAvatarRows =
  ( [ obj 901 pcAv 0 (attach 31), obj 902 pcPrim 901 (attach 31), obj 903 pcAv 901 (attach 38) ]
  , [] )

namedBase :: [(String, ([SceneObject], [Word32]))]
namedBase =
  [ ("hud-roots-own-avatar", caseOwnAvatar), ("multi-prim-hud-children", caseChildren)
  , ("parent-outside-table", caseOutside), ("cycles", caseCycle), ("chain-66", caseChain)
  , ("parentid-0", caseParent0), ("avatar-parented-non-hud", caseNonHudRoot)
  , ("scale-floor", caseScale), ("avatar-rows-hud-state", caseAvatarRows) ]

-- | Every named case in one table (their lids are disjoint).
allInOne :: Case
allInOne = scene (concatMap (fst . snd) namedBase) (concatMap (snd . snd) namedBase)

namedCases :: [(String, Case)]
namedCases = [ (n, uncurry scene c) | (n, c) <- namedBase ] ++ [("all-in-one-table", allInOne)]

-- | D1: objAng holds lid 0, a HUD root on the avatar; row 5 (parentId 0, state 0) is that root's
-- child in the Haskell walk, but the engine stops at parentId 0. Lid 0 is in objAng only.
caseD1 :: Case
caseD1 = scene [ obj 0 pcPrim 50 (attach 31), obj 50 pcAv 0 0, obj 5 pcPrim 0 0 ] [0]

-- | SPLIT: row 702 (parentId 0, state 0) sits in the engine table as is, but its walk copy carries a
-- HUD state, as it would if the patch ever wrote soState. The engine does not list 702 (a root that
-- is not a HUD point); the full scan over the walk records accepts it as a HUD root.
caseSplit :: Case
caseSplit =
  let c = scene (fst caseParent0) []
      hudState = Map.adjust (\so -> so { soState = attach 31 }) 702
  in c { cAng = hudState (cAng c), cNear = hudState (cNear c) }

-- | The rows a case holds with a DIFFERENT rotation in the engine table and in the walk's nearby map
-- (same lid). > 0 = the case is fed split records, the worker's shape; 0 = one map handed out twice.
splitRows :: Case -> Int
splitRows c = Map.size (Map.filter id (Map.intersectionWith rotDiffers (cTable c) (cNear c)))
  where rot so = (soRotX so, soRotY so, soRotZ so, soRotW so)
        rotDiffers a b = rot a /= rot b

-- ---------------------------------------------------------------------------
-- The engine side, through the shipped exports
-- ---------------------------------------------------------------------------

-- | The worker's two marshal spellings, both over the RAW records: 'pokeResolveInputFrom' (the
-- INC-5 fast lane, the default) and the Storable poke of 'sceneObjectToResolveInput' (the
-- OPENGIRL_INC5_MARSHAL=0 lane). Same bytes by construction; running both keeps that honest here.
data Marshal = FastLane | LegacyLane

pokeRow :: Marshal -> Ptr ResolveInput -> Int -> SceneObject -> IO ()
pokeRow FastLane   inP i so = pokeResolveInputFrom (inP `plusPtr` (i * resolveInputSize)) so
pokeRow LegacyLane inP i so =
  poke (inP `plusPtr` (i * resolveInputSize) :: Ptr ResolveInput) (sceneObjectToResolveInput so)

-- | Resolve @table@ into @st@ (the worker's marshal, lid-ascending) and read the candidate lids.
engineCands :: Ptr () -> Marshal -> Objs -> IO (Either String [Word32])
engineCands st how table =
  let sos = Map.elems table
      n   = length sos
  in allocaBytes (max 1 n * resolveInputSize) $ \inP -> allocaBytes (max 1 n * outXformSize) $ \outP -> do
       forM_ (zip [0 ..] sos) $ \(i, so) -> pokeRow how inP i so
       nOut <- c_scene_resolve_transforms_ex st inP (fromIntegral n) nullPtr 0 nullPtr nullPtr 0
                 outP (fromIntegral n)
       total <- c_scene_resolve_hud_candidates_ex st nullPtr 0
       if nOut == 0xFFFFFFFF then pure (Left "resolve bailed (sentinel)")
       else if total == 0xFFFFFFFF then pure (Left "candidates not available (engine pass off or early-out)")
       else allocaArray (max 1 (fromIntegral total)) $ \buf -> do
         k <- c_scene_resolve_hud_candidates_ex st buf total
         if k /= total then pure (Left ("candidate total moved " ++ show total ++ " -> " ++ show k))
           else Right <$> peekArray (fromIntegral k) buf

strictlyAscending :: [Word32] -> Bool
strictlyAscending xs = and (zipWith (<) xs (drop 1 xs))

-- | One case: two resolves on the same state (the fast-lane marshal, then the legacy marshal, which
-- takes the topology-reuse arm), each judged against the full scan over the walk records.
-- Right (candidates, accepted HUD rows).
checkCase :: Ptr () -> Case -> IO (Either String (Int, Int))
checkCase st c
  | Map.null (cNear c) = pure (Right (0, 0))   -- the engine early-outs; the worker then scans nothing
  | otherwise = do
      r1 <- engineCands st FastLane (cTable c)
      r2 <- engineCands st LegacyLane (cTable c)
      let ref = buildHudResolved (cAng c) (cNear c)
          judge tag r = case r of
            Left e -> Left (tag ++ ": " ++ e)
            Right cs
              | not (strictlyAscending cs) -> Left (tag ++ ": candidates not lid-ascending")
              | otherwise ->
                  let (mism, fl) = sdbwHudCompare ref (buildHudResolvedFrom (cAng c) (cNear c) cs)
                  in if mism == 0 then Right (length cs, length ref)
                     else Left (tag ++ ": mism=" ++ show mism ++ " firstLid=" ++ show fl
                                ++ " refN=" ++ show (length ref) ++ " candN=" ++ show (length cs))
      pure $ case (judge "call1-fastlane" r1, judge "call2-legacy-reuse" r2) of
        (Left e, _) -> Left e
        (_, Left e) -> Left e
        (Right a, Right _)
          | r1 /= r2  -> Left "call1 and call2-reuse gave different candidates"
          | otherwise -> Right a

-- ---------------------------------------------------------------------------
-- Export contract: early-outs and maxOut
-- ---------------------------------------------------------------------------

-- | A value no candidate lid in these tables takes, to see what the export wrote.
sentinel :: Word32
sentinel = 0xA5A5A5A5

-- | The two early-out shapes of the resolve (scene_resolve.cpp, the @!in || !out || count == 0@
-- arm): an empty frame with real buffers, then a null input. Each returns the rows written (0).
earlyOuts :: [(String, Ptr () -> IO Word32)]
earlyOuts =
  [ ("empty-frame", \st -> allocaBytes resolveInputSize $ \inP -> allocaBytes outXformSize $ \outP ->
        c_scene_resolve_transforms_ex st inP 0 nullPtr 0 nullPtr nullPtr 0 outP 1)
  , ("null-input",  \st -> allocaBytes outXformSize $ \outP ->
        c_scene_resolve_transforms_ex st nullPtr 1 nullPtr 0 nullPtr nullPtr 0 outP 1) ]

-- | F3 (a): an early-out on a state that held candidates. Right = a short detail for the case line.
checkEarlyOut :: Ptr () -> Case -> IO (Either String String)
checkEarlyOut st c = do
  rs <- forM earlyOuts $ \(tag, earlyOut) -> do
    held <- engineCands st FastLane (cTable c)
    case held of
      Left e   -> pure (Left (tag ++ ": setup: " ++ e))
      Right [] -> pure (Left (tag ++ ": setup held no candidates"))
      Right cs -> do
        let k = length cs
        nOut <- earlyOut st
        totNull <- c_scene_resolve_hud_candidates_ex st nullPtr 0
        (totBuf, wrote) <- allocaArray k $ \buf -> do
          pokeArray buf (replicate k sentinel)
          t <- c_scene_resolve_hud_candidates_ex st buf (fromIntegral k)
          w <- peekArray k buf
          pure (t, w)
        next <- checkCase st c
        pure $ if nOut /= 0 then Left (tag ++ ": the early-out returned " ++ show nOut ++ " rows")
          else if totNull /= 0xFFFFFFFF
            then Left (tag ++ ": served " ++ show totNull ++ " candidates after an early-out (held " ++ show k ++ ")")
          else if totBuf /= 0xFFFFFFFF || any (/= sentinel) wrote
            then Left (tag ++ ": wrote lids after an early-out (returned " ++ show totBuf ++ ")")
          else case next of
            Left e  -> Left (tag ++ ": the next full resolve: " ++ e)
            Right _ -> Right (tag ++ " held=" ++ show k)
  pure $ case [ e | Left e <- rs ] of
    (e : _) -> Left e
    []      -> Right (unwords [ d | Right d <- rs ])

-- | F3 (b): past maxOut. Right = a short detail for the case line.
checkMaxOut :: Ptr () -> Case -> IO (Either String String)
checkMaxOut st c = do
  full <- engineCands st FastLane (cTable c)
  case full of
    Left e -> pure (Left ("setup: " ++ e))
    Right cs
      | length cs < 2 -> pure (Left ("setup needs at least 2 candidates, got " ++ show (length cs)))
      | otherwise -> do
          let total = length cs
              room  = total + 4
              caps  = [0, 1, total - 1, total, room]
          rs <- forM caps $ \cap -> allocaArray room $ \buf -> do
            pokeArray buf (replicate room sentinel)
            k <- c_scene_resolve_hud_candidates_ex st buf (fromIntegral cap)
            got <- peekArray room buf
            let w = min total cap
            pure $ if fromIntegral k /= total
                     then Left ("maxOut=" ++ show cap ++ ": returned " ++ show k ++ ", the total is " ++ show total)
                   else if take w got /= take w cs
                     then Left ("maxOut=" ++ show cap ++ ": wrote the wrong lids")
                   else if any (/= sentinel) (drop w got)
                     then Left ("maxOut=" ++ show cap ++ ": wrote past maxOut")
                   else Right ()
          kNull <- c_scene_resolve_hud_candidates_ex st nullPtr (fromIntegral total)
          pure $ case [ e | Left e <- rs ] of
            (e : _) -> Left e
            [] | fromIntegral kNull /= total ->
                   Left ("null buffer: returned " ++ show kNull ++ ", the total is " ++ show total)
               | otherwise ->
                   Right ("total=" ++ show total ++ " maxOut=" ++ show caps ++ " + a null buffer")

-- ---------------------------------------------------------------------------
-- Random scenes
-- ---------------------------------------------------------------------------

-- | One random row: lid, avatar?, state, parent (0 / a lid of this scene / missing / self), scale,
-- in nearby?, spinning? Lids are 1..80 (never 0: lid 0 is the D1 guard's case, tested on its own).
data RRow = RRow Word32 Bool Word8 Word32 Float Bool Bool deriving (Show)

genScene :: Gen [RRow]
genScene = do
  n <- choose (1, 60)
  lids <- take n <$> shuffle [1 .. 80]
  forM lids $ \lid -> do
    av <- frequency [(1, pure True), (6, pure False)]
    st <- frequency [ (3, pure 0), (4, attach <$> choose (31, 38)), (2, attach <$> choose (1, 30))
                    , (1, arbitrary) ]
    par <- frequency [(2, pure 0), (7, elements lids), (1, choose (81, 90)), (1, pure lid)]
    sc <- elements [1, 0.5, 0.0049, 0.005, 0.004, 0]
    keep <- frequency [(7, pure True), (3, pure False)]
    spins <- arbitrary
    pure (RRow lid av st par sc keep spins)

sceneOf :: [RRow] -> Case
sceneOf rows =
  scene [ angVel spins (scaled (sc, sc, sc) (obj lid (if av then pcAv else pcPrim) par st))
        | RRow lid av st par sc _ spins <- rows ]
        [ lid | RRow lid _ _ _ _ keep _ <- rows, not keep ]
 where
  angVel True  so = so { soAngVelX = 0.3, soAngVelY = -0.7, soAngVelZ = 1.1 }
  angVel False so = so { soAngVelX = 0, soAngVelY = 0, soAngVelZ = 0 }

prop_randomScenes :: Ptr () -> IORef (Int, Int, Int) -> Property
prop_randomScenes st acc = forAll genScene $ \rows -> ioProperty $ do
  let c = sceneOf rows
  r <- checkCase st c
  case r of
    Left e -> pure (counterexample e False)
    Right (nc, h) -> do
      modifyIORef' acc (\(a, b, k) -> (a + nc, b + h, k + Map.size (cNear c)))
      pure (property True)

-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  st <- cullStateCreate
  when (st == nullPtr) $ do
    putStrLn "[SDBW-HUD-SELFTEST] FAIL scene_cull_state_create returned null"
    exitFailure
  -- Named cases.
  named <- forM namedCases $ \(name, c) -> do
    r <- checkCase st c
    case r of
      Left e  -> putStrLn ("[SDBW-HUD-SELFTEST] case " ++ name ++ " FAIL " ++ e)
      Right (nc, h) -> putStrLn ("[SDBW-HUD-SELFTEST] case " ++ name ++ " ok candN=" ++ show nc
                                 ++ " hudN=" ++ show h ++ " rows=" ++ show (Map.size (cNear c)))
    pure (name, r)
  let namedOk = length [ () | (_, Right _) <- named ]
      namedFails = [ n | (n, Left _) <- named ]
  -- The export contract (F3): an early-out after candidates, and past maxOut.
  early <- checkEarlyOut st allInOne
  putStrLn ("[SDBW-HUD-SELFTEST] case early-out-after-candidates " ++ either ("FAIL " ++) ("ok " ++) early)
  maxo <- checkMaxOut st allInOne
  putStrLn ("[SDBW-HUD-SELFTEST] case past-maxout " ++ either ("FAIL " ++) ("ok " ++) maxo)
  -- SPLIT: the engine (raw table) must not list 702, and the compare must see the miss.
  splitFired <- do
    r <- engineCands st FastLane (cTable caseSplit)
    pure $ case r of
      Left _   -> False
      Right cs -> 702 `notElem` cs
                  && fst (sdbwHudCompare (buildHudResolved (cAng caseSplit) (cNear caseSplit))
                                         (buildHudResolvedFrom (cAng caseSplit) (cNear caseSplit) cs)) >= 1
  -- splitRows + UNSPLIT: the all-in-one table is FED split records (> 0 rows differ in rotation),
  -- and the same table fed unsplit (cTable = cNear) must read 0, so the count can tell them apart.
  let nSplit       = splitRows allInOne
      unsplitFired = splitRows (allInOne { cTable = cNear allInOne }) == 0
  -- NEG: drop the first accepted row's lid from the engine candidates; the compare MUST trip.
  let negC   = scene (fst caseOwnAvatar ++ fst caseChildren) []
      negRef = buildHudResolved (cAng negC) (cNear negC)
  negFired <- case negRef of
    [] -> pure False
    ((so0, _, _, _) : _) -> do
      r <- engineCands st FastLane (cTable negC)
      pure $ case r of
        Left _   -> False
        Right cs -> fst (sdbwHudCompare negRef
                           (buildHudResolvedFrom (cAng negC) (cNear negC)
                              (filter (/= soLocalID so0) cs))) >= 1
  -- D1: with lid 0 in objAng the candidate path, unguarded, must disagree with the full scan
  -- (and the guard's own predicate must see lid 0).
  d1Fired <- do
    r <- engineCands st FastLane (cTable caseD1)
    pure $ Map.member 0 (cAng caseD1) && case r of
      Left _   -> False
      Right cs -> fst (sdbwHudCompare (buildHudResolved (cAng caseD1) (cNear caseD1))
                                      (buildHudResolvedFrom (cAng caseD1) (cNear caseD1) cs)) >= 1
  -- Random scenes.
  acc <- newIORef (0, 0, 0)
  qr <- quickCheckWithResult stdArgs { maxSuccess = 500, chatty = False } (prop_randomScenes st acc)
  (candSum, hudSum, rowSum) <- readIORef acc
  unless (isSuccess qr) $
    putStrLn ("[SDBW-HUD-SELFTEST] random FAIL " ++ unwords (lines (output qr)))
  cullStateDestroy st
  let pass = null namedFails && isRight early && isRight maxo && isSuccess qr
             && splitFired && nSplit > 0 && unsplitFired && negFired && d1Fired
      fired b = if b then "FIRED" else "SILENT"
      okFail e = if isRight e then "ok" else "FAIL"
      summary = " named=" ++ show namedOk ++ "/" ++ show (length named)
             ++ " random=" ++ (if isSuccess qr then show (numTests qr) ++ "/500" else "FAIL")
             ++ " randRows=" ++ show rowSum ++ " randCand=" ++ show candSum ++ " randHud=" ++ show hudSum
             ++ " splitRows=" ++ show nSplit
             ++ " early=" ++ okFail early ++ " maxout=" ++ okFail maxo
             ++ " SPLIT=" ++ fired splitFired ++ " UNSPLIT=" ++ fired unsplitFired
             ++ " NEG=" ++ fired negFired ++ " D1=" ++ fired d1Fired
             ++ (if null namedFails then "" else " failed=" ++ unwords namedFails)
  putStrLn ("[SDBW-HUD-SELFTEST] " ++ (if pass then "PASS" else "FAIL") ++ summary)
  unless pass exitFailure
