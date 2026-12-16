-- | RUNG C3 equivalence proof (2026-09-23): the incremental bento meta recompute the viewer now
-- runs ('Viewer.BentoMeta.bentoIncrWalk') returns the SAME bakedMeshSizes as the historical full
-- walk ('bentoFullWalk') on every recompute of every generated session.
--
-- A session is a sequence of recomputes over a synthetic mesh world:
--   * mesh UUIDs with a rigged flag and a joint count (0 / 70 / 74 / 110) -- asset properties;
--   * per recompute, a resident map UUID -> handle; a handle carries a LOD whose index count
--     differs per LOD (arrivals, evictions, re-arrivals and LOD swaps all happen between steps);
--   * a variant where the rigged flag is a property of the HANDLE, not the UUID, so the proof
--     does not lean on the asset-property assumption for bakedMeshSizes;
--   * objects (meshed or not) whose texture lists mix ordinary textures and baked sentinels,
--     changing between steps (objects arrive, leave, re-texture).
-- The incremental cache is threaded across the whole session exactly as app/OpenGirl.hs does.
-- Coverage is checked: a large share of sessions must contain non-empty bakedMeshSizes.
module Main (main) where

import qualified OpenGirl.Env
import Data.Functor.Identity (Identity, runIdentity)
import qualified Data.Map.Strict as Map
import Data.Word (Word32)
import System.Exit (exitFailure, exitSuccess)
import Test.QuickCheck
import Viewer.BentoMeta

data Tex = Plain Int | Sent Int deriving (Show, Eq)

data World = World
  { wResident :: Map.Map Int (Int, Int)   -- uuid -> (handle id, lod)
  , wObjs     :: [(Maybe Int, [Tex])]
  } deriving Show

data Session = Session
  { sRig       :: Map.Map Int Bool        -- asset rigged flag
  , sJoints    :: Map.Map Int Int
  , sRigPerHdl :: Bool                    -- variant: rigged depends on the handle
  , sSteps     :: [World]
  } deriving Show

nMeshes :: Int
nMeshes = 24

genTex :: Gen Tex
genTex = frequency [(3, Plain <$> choose (0, 30)), (2, Sent <$> choose (0, 10))]

genObj :: Gen (Maybe Int, [Tex])
genObj = do
  m <- frequency [(1, pure Nothing), (6, Just <$> choose (0, nMeshes - 1))]
  n <- choose (0, 5)
  ts <- vectorOf n genTex
  pure (m, ts)

-- one step of world evolution: evict / arrive / LOD-swap some meshes, churn some objects
evolve :: (Int, World) -> Gen (Int, World)
evolve (nextH, World res objs) = do
  ops <- choose (0, 8)
  (h', res') <- go ops (nextH, res)
  keep <- sublistOf objs
  newN <- choose (0, 6)
  new  <- vectorOf newN genObj
  retex <- mapM (\(m, ts) -> frequency [(4, pure (m, ts)), (1, (\t -> (m, t : ts)) <$> genTex)]) keep
  pure (h', World res' (retex ++ new))
  where
    go :: Int -> (Int, Map.Map Int (Int, Int)) -> Gen (Int, Map.Map Int (Int, Int))
    go 0 acc = pure acc
    go k (h, r) = do
      u <- choose (0, nMeshes - 1)
      act <- choose (0 :: Int, 2)
      lod <- choose (0, 3)
      let r' = case act of
                 0 -> Map.delete u r                    -- eviction
                 1 -> Map.insert u (h, lod) r           -- (re-)arrival, fresh handle
                 _ -> if Map.member u r then Map.insert u (h, lod) r else r   -- LOD swap
      go (k - 1) (h + 1, r')

genSession :: Gen Session
genSession = do
  rig <- Map.fromList <$> mapM (\u -> (,) u <$> frequency [(3, pure True), (1, pure False)]) [0 .. nMeshes - 1]
  js  <- Map.fromList <$> mapM (\u -> (,) u <$> elements [0, 70, 74, 110]) [0 .. nMeshes - 1]
  perH <- arbitrary
  n0  <- choose (0, 20)
  objs0 <- vectorOf n0 genObj
  steps <- choose (2, 40)
  let w0 = World Map.empty objs0
  ws <- iter steps (0, w0)
  pure (Session rig js perH (w0 : ws))
  where
    iter :: Int -> (Int, World) -> Gen [World]
    iter 0 _ = pure []
    iter k s = do
      s'@(_, w) <- evolve s
      rest <- iter (k - 1) s'
      pure (w : rest)

opsFor :: Session -> World -> BentoOps Identity Int (Int, Int, Int) Tex
opsFor s w = BentoOps
  { boPeek     = \u -> pure (fmap (\(hid, lod) -> (u, hid, lod)) (Map.lookup u (wResident w)))
  , boIsRigged = \(u, hid, _) -> pure $ if sRigPerHdl s then (hid + u) `mod` 3 /= 0 else Map.findWithDefault False u (sRig s)
  , boJoints   = \(u, _, _) -> pure (Map.findWithDefault 0 u (sJoints s))
  , boIndexCnt = \(u, _, lod) -> pure (fromIntegral (1000 * (u + 1) + 97 * lod) :: Word32)
  , boBakedIdx = \t -> case t of Sent b -> Just b; Plain _ -> Nothing
  }

-- negCtl=True gives the INCREMENTAL walk a stale index count (the first LOD ever seen for the
-- UUID -- the bug a per-UUID index-count cache would have). The property must catch it.
prop_equiv :: Bool -> Property
prop_equiv negCtl = forAll genSession $ \s ->
  let run (cache, acc) w =
        let ops = opsFor s w
            opsI = if negCtl then ops { boIndexCnt = \(u, _, _) -> pure (fromIntegral (1000 * (u + 1)) :: Word32) } else ops
            (fHba, fBms) = runIdentity (bentoFullWalk ops (wObjs w))
            (cache', _iHba, iBms, _, _) = runIdentity (bentoIncrWalk opsI cache (wObjs w))
        in (cache', acc ++ [(fBms, iBms, fHba)])
      (_, results) = foldl run (Map.empty, []) (sSteps s)
      bad = [ (i, f, g) | (i, (f, g, _)) <- zip [0 :: Int ..] results, f /= g ]
      nonEmpty = length [ () | (f, _, _) <- results, not (Map.null f) ]
  in cover 50 (nonEmpty > 0) "session has a recompute with non-empty bakedMeshSizes" $
     cover 20 (sRigPerHdl s) "rigged is a per-handle property" $
     tabulate "non-empty bakedMeshSizes recomputes per session" [bucket nonEmpty] $
     counterexample ("mismatching recomputes: " ++ show (take 3 bad)) (null bad)
  where
    bucket n | n == 0 = "0" | n < 5 = "1-4" | n < 15 = "5-14" | otherwise = "15+"

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  putStrLn "[BENTO-META-SELFTEST] property: incremental bakedMeshSizes == full walk on every recompute"
  r <- quickCheckWithResult stdArgs { maxSuccess = 5000, chatty = True } (checkCoverage (prop_equiv False))
  putStrLn "[BENTO-META-SELFTEST] negative control: a stale per-UUID index count MUST be caught"
  n <- quickCheckWithResult stdArgs { maxSuccess = 5000, chatty = True } (expectFailure (prop_equiv True))
  case (r, n) of
    (Success {}, Success {}) -> putStrLn "[BENTO-META-SELFTEST] PASS (property holds; negative control fires)" >> exitSuccess
    _                        -> putStrLn "[BENTO-META-SELFTEST] FAIL" >> exitFailure
