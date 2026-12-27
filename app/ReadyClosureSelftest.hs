-- readyclosure-selftest (item 88, r2 2026-12-20 for item 151, [READY-PIPE-CLOSURE]). No viewer needed.
--
-- The mechanism: under the avatar closure (default ON) the render thread's readiness
-- population is every object of the bundle's objRaw (DrawLoopBody 'readinessObjects' =
-- Map.elems dlfObjectsRaw), while the SDB worker grouped only the camera-visible rows, so
-- the render thread vetoed the worker's pre-groups and re-folded the whole objRaw on every
-- due frame. The patch makes the worker group 'readinessPopulation' and lets the render
-- thread use the pre-groups again ('readyPreUsable'). Both are the REAL functions from
-- Viewer.Frame.AvatarClosure; the grouping itself (part -> avatar root by parent walk) is
-- modelled here identically for both sides, as the real worker and render folds share it.
--
-- POS:   random scenes (avatars, attached mesh parts, some parts off camera, plain prims):
--        the worker's groups over readinessPopulation == the render thread's groups over
--        Map.elems objRaw, and readyPreUsable says use them. Witness: off-camera parts
--        grouped > 0 AND pre-groups used (frames with no render-side refold) > 0.
-- NEG:   the old worker population (visible rows only) under the closure must mismatch the
--        render population (a missing off-camera part), and the old usability rule vetoes
--        the pre-groups (every due frame refolds on the render thread).
--        Witness: render refolds > 0 AND mismatches > 0.
-- MOCK:  a broken population that drops one attached object must make the suite FAIL.
--        `readyclosure-selftest --mock` swaps it in for readinessPopulation: exit 1.
module Main (main) where

import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word32)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import Test.QuickCheck
import Viewer.Frame.AvatarClosure (readinessPopulation, readyPreUsable)

-- A scene record: lid, parent lid (0 = none), is-avatar, has a mesh.
data Obj = Obj { oLid :: !Word32, oParent :: !Word32, oAv :: !Bool, oMesh :: !Bool }
  deriving (Eq, Show)

type Population = Bool -> (Obj -> Obj) -> Map.Map Word32 Obj -> [Obj] -> IntMap.IntMap Obj
               -> ([Obj], IntMap.IntMap Obj)

-- findAvatarParent model: walk parents to an avatar (bounded).
avatarOf :: Map.Map Word32 Obj -> Obj -> Maybe Word32
avatarOf objs = go (64 :: Int)
  where
    go 0 _ = Nothing
    go n o
      | oAv o = Just (oLid o)
      | oParent o == 0 = Nothing
      | otherwise = maybe Nothing (go (n - 1)) (Map.lookup (oParent o) objs)

-- Phase A grouping: mesh parts -> their avatar root (root -> set of part lids).
groupReady :: Map.Map Word32 Obj -> [Obj] -> Map.Map Word32 (Set.Set Word32)
groupReady objs pop = Map.fromListWith Set.union
  [ (root, Set.singleton (oLid o)) | o <- pop, oMesh o, Just root <- [avatarOf objs o] ]

-- A scene: n avatars, each with k mesh parts (some off camera), plus plain prims.
data Scene = Scene (Map.Map Word32 Obj) (Set.Set Word32)   -- objects, camera-visible lids
  deriving Show

instance Arbitrary Scene where
  arbitrary = do
    nAv <- choose (1, 8 :: Int)
    parts <- vectorOf nAv (choose (0, 6 :: Int))
    prims <- choose (0, 20 :: Int)
    let avs = [ Obj (fromIntegral (100 * i)) 0 True False | i <- [1 .. nAv] ]
        ps  = [ Obj (fromIntegral (100 * i + j)) (fromIntegral (100 * i)) False True
              | (i, k) <- zip [1 .. nAv] parts, j <- [1 .. k] ]
        pr  = [ Obj (fromIntegral (5000 + j)) 0 False True | j <- [1 .. prims] ]
        objs = Map.fromList [ (oLid o, o) | o <- avs ++ ps ++ pr ]
    vis <- sublistOf (Map.keys objs)
    pure (Scene objs (Set.fromList vis))

-- One due frame: (worker groups == render groups, pre-groups used, off-camera parts grouped)
frame :: Population -> (Bool -> Bool -> Bool -> Bool) -> Scene -> (Bool, Bool, Int)
frame pop usable (Scene objs vis) =
  let visRows = [ o | o <- Map.elems objs, Set.member (oLid o) vis ]
      visIdx  = IntMap.fromList [ (fromIntegral (oLid o), o) | o <- visRows ]
      (workerPop, workerIdx) = pop True id objs visRows visIdx
      workerGroups = groupReady objs workerPop
      renderGroups = groupReady objs (Map.elems objs)        -- readinessObjects under the closure
      idxOk = IntMap.keys workerIdx == map (fromIntegral . oLid) workerPop
      used = usable True True True
      offCam = length [ () | ps <- Map.elems workerGroups, l <- Set.toList ps, not (Set.member l vis) ]
  in (workerGroups == renderGroups && idxOk, used, offCam)

-- The pre-item-88 worker population and usability rule.
oldPop :: Population
oldPop _ _ _ visible visIdx = (visible, visIdx)

oldUsable :: Bool -> Bool -> Bool -> Bool
oldUsable pipeOn closureOn _ = pipeOn && not closureOn

-- Broken mechanism: the closure population without its first attached object (the
-- lowest lid that has a parent).
mockPop :: Population
mockPop c mk objs visible visIdx =
  let (l, i) = readinessPopulation c mk objs visible visIdx
  in case [ o | o <- l, oParent o /= 0 ] of
       (d : _) -> (filter (/= d) l, IntMap.delete (fromIntegral (oLid d)) i)
       []      -> (l, i)

-- A fixed scene: avatar 100 with parts 101 (visible) and 102 (off camera), a plain prim.
fixedScene :: Scene
fixedScene = Scene (Map.fromList [ (oLid o, o) | o <- objs ]) (Set.fromList [100, 101, 5001])
  where objs = [ Obj 100 0 True False, Obj 101 100 False True, Obj 102 100 False True
               , Obj 200 0 True False, Obj 201 200 False True, Obj 5001 0 False True ]

suite :: String -> Population -> (Bool -> Bool -> Bool -> Bool) -> IO (Bool, Int, Int, Int)
suite arm pop usable = do
  scenes <- generate (vectorOf 300 arbitrary)
  let rs = map (frame pop usable) (fixedScene : scenes)
      mism = length [ () | (eq, _, _) <- rs, not eq ]
      refolds = length [ () | (_, used, _) <- rs, not used ]
      offCam = sum [ n | (_, _, n) <- rs ]
      ok = mism == 0 && refolds == 0
  putStrLn ("[READY-CLOSURE-SELFTEST] " ++ arm ++ " frames=" ++ show (length rs)
            ++ " mismatches=" ++ show mism ++ " renderRefolds=" ++ show refolds
            ++ " offCameraPartsGrouped=" ++ show offCam
            ++ " -> " ++ (if ok then "checks pass" else "checks FAIL"))
  pure (ok, mism, refolds, offCam)

-- closure off: the population is exactly the visible rows (master's behaviour)
prop_offIsVisible :: Scene -> Bool
prop_offIsVisible (Scene objs vis) =
  let visRows = [ o | o <- Map.elems objs, Set.member (oLid o) vis ]
      visIdx  = IntMap.fromList [ (fromIntegral (oLid o), o) | o <- visRows ]
      (l, i) = readinessPopulation False id objs visRows visIdx
  in l == visRows && i == visIdx && readyPreUsable True False False && not (readyPreUsable True True False)

main :: IO ()
main = do
  args <- getArgs
  let mock = "--mock" `elem` args
      live = if mock then mockPop else readinessPopulation
  (posOk, _, pRef, pOff) <- suite (if mock then "POS(MOCK SWAPPED IN)" else "POS") live readyPreUsable
  (negOk, nMis, nRef, _) <- suite "NEG(visible-only worker, old veto)" oldPop oldUsable
  (mockOk, _, _, _) <- suite "MOCK(drops one attached object)" mockPop readyPreUsable
  q1 <- quickCheckWithResult stdArgs { maxSuccess = 2000, chatty = False }
          (\sc -> let (eq, _, _) = frame live readyPreUsable sc in eq)
  q2 <- quickCheckWithResult stdArgs { maxSuccess = 2000, chatty = False } prop_offIsVisible
  let verdicts =
        [ ("POS passes", posOk)
        , ("POS witness offCameraPartsGrouped>0 AND preGroupsUsed (refolds==0)", pOff > 0 && pRef == 0)
        , ("NEG old worker population / veto fails", not negOk)
        , ("NEG witness renderRefolds>0 AND mismatches>0", nRef > 0 && nMis > 0)
        , ("MOCK is caught (suite fails on it)", not mockOk)
        , ("QC worker groups == render groups x 2000", isSuccess q1)
        , ("QC closure off = visible rows, old veto kept x 2000", isSuccess q2) ]
  mapM_ (\(n, b) -> putStrLn ("[READY-CLOSURE-SELFTEST] " ++ n ++ ": " ++ (if b then "PASS" else "FAIL"))) verdicts
  if all snd verdicts
    then putStrLn "[READY-CLOSURE-SELFTEST] RESULT PASS" >> exitSuccess
    else putStrLn "[READY-CLOSURE-SELFTEST] RESULT FAIL" >> exitFailure
