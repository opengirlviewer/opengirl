-- | viscore-selftest — QuickCheck of the VISCORE C++ kernel (engine/frame_core_vis.cpp, compiled standalone into
-- this exe) against the LEGACY Haskell semantics it replaces (Viewer.Frame.VisCore.hystStepRef = the
-- applyCullHystSticky set logic, visFPRef = visFPHs under TIERHOLD, IntSet differences = thisVisLIDs/v2Delta).
--
-- Each session drives the kernel exactly the way app/OpenGirl.hs does:
--   * bundle frames      : vcFrame raw effK prevEmpty; commit (gate) at the end of the frame
--   * no-bundle frames   : resetHyst; legacy final = raw; seedCommitted at commit
--   * fallback frames    : C++ not called; legacy step on the model; absentMap must equal the model's absent
--                          BEFORE the step; seedHyst with the model's result; seedCommitted at commit
--   * teleport clears    : the caller's committed set is emptied (prevEmpty on the next bundle frame)
-- effK follows the legacy schedule (0 on fno mod 240 == 0 and when K == 0). Every per-frame output is compared:
-- held, nSticky, nAbsorbed, final count + hash, visFP, entered, departed.
--
-- NEGATIVE CONTROL: with the kernel's output control armed (mode 1 drops a held lid, mode 2 an entered lid) the
-- same property MUST fail (expectFailure). Exit code 0 only when the property passes with coverage AND both
-- controls are caught.
module Main (main) where

import qualified OpenGirl.Env
import Control.Monad (forM, when, unless)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import Data.IORef
import System.Exit (exitFailure, exitSuccess)
import Test.QuickCheck

import qualified Viewer.Frame.VisCore as VC

data Kind = KBundle | KNoBundle | KFallback deriving (Eq, Show)

data FrameIn = FrameIn
  { fRaw    :: ![Int]      -- ascending, distinct
  , fKind   :: !Kind
  , fCommit :: !Bool
  , fTp     :: !Bool       -- caller clears its committed set before this frame (teleport)
  } deriving Show

data Session = Session { sK :: !Int, sFno0 :: !Int, sFrames :: ![FrameIn] } deriving Show

-- A raw visible set that evolves like a moving camera: per-frame boundary flicker, occasional turns (bursts),
-- occasional empty frames. Lid base 0 or near 2^32 (unsigned ordering must agree with Int ordering).
genSession :: Gen Session
genSession = do
  k     <- elements [0, 1, 2, 3, 4, 6]
  fno0  <- choose (0, 239)
  n     <- choose (2, 400)
  uni   <- choose (8, 400)
  base  <- elements [0, 1, 4294967295 - 401]
  dens  <- choose (0.2, 0.9 :: Double)
  flick <- choose (0.0, 0.15 :: Double)
  let lids = [ base + i | i <- [0 .. uni - 1] ]
      pick d = fmap (map fst . filter snd) (mapM (\l -> (,) l <$> ((< d) <$> choose (0, 1 :: Double))) lids)
  raw0 <- pick dens
  let step prev = do
        r <- choose (0, 1 :: Double)
        if r < 0.03 then pure []                          -- empty frame
        else if r < 0.10 then pick dens                   -- camera turn: a fresh set
        else do                                           -- boundary flicker around the previous set
          let prevS = IntSet.fromList prev
          fmap (map fst . filter snd) $ mapM (\l -> do
            f <- (< flick) <$> choose (0, 1 :: Double)
            let inPrev = IntSet.member l prevS
            pure (l, if f then not inPrev else inPrev)) lids
      go 0 _ = pure []
      go m prev = do
        raw  <- step prev
        kr   <- choose (0, 1 :: Double)
        let kind | kr < 0.04  = KNoBundle
                 | kr < 0.08  = KFallback
                 | otherwise  = KBundle
        com  <- (< 0.9) <$> choose (0, 1 :: Double)
        tp   <- (< 0.02) <$> choose (0, 1 :: Double)
        rest <- go (m - 1 :: Int) raw
        pure (FrameIn raw kind com tp : rest)
  frames <- go n raw0
  pure (Session k fno0 frames)

-- The model's state = what the Haskell legacy path keeps.
data Model = Model
  { mPrevFinal :: !IntSet.IntSet, mAbsent :: !(IntMap.IntMap Int), mCommitted :: !IntSet.IntSet, mFno :: !Int }

data Tally = Tally { tHeld, tAbsorbed, tNoCommit, tTp, tFallback, tResyncDep, tEntered :: !Int }

runSession :: Session -> IO (Either String Tally)
runSession (Session k fno0 frames) = do
  -- fresh kernel state for the session: hysteresis cleared, committed = valid empty
  VC.resetHyst
  VC.seedCommitted []
  st  <- newIORef (Model IntSet.empty IntMap.empty IntSet.empty fno0)
  tal <- newIORef (Tally 0 0 0 0 0 0 0)
  res <- forM (zip [0 :: Int ..] frames) $ \(fi, fr) -> do
    m0 <- readIORef st
    let m = if fTp fr then m0 { mCommitted = IntSet.empty } else m0
        raw = IntSet.fromList (fRaw fr)
        kOn = k > 0
        effK | kOn && mFno m `mod` 240 /= 0 = k
             | otherwise = 0
        fno' = if kOn then mFno m + 1 else mFno m
        bump f = modifyIORef' tal f
    when (fTp fr) $ bump (\t -> t { tTp = tTp t + 1 })
    unless (fCommit fr) $ bump (\t -> t { tNoCommit = tNoCommit t + 1 })
    case fKind fr of
      KNoBundle -> do
        VC.resetHyst
        when (fCommit fr) $ VC.seedCommitted (IntSet.toAscList raw)
        writeIORef st m { mPrevFinal = IntSet.empty, mAbsent = IntMap.empty
                        , mCommitted = if fCommit fr then raw else mCommitted m }
        pure (Right ())
      KFallback -> do
        bump (\t -> t { tFallback = tFallback t + 1 })
        cAbs <- VC.absentMap
        let (held, abs', _, _, _) = VC.hystStepRef effK (mPrevFinal m) (mAbsent m) raw
            final = IntSet.union raw (IntSet.fromList held)
        VC.seedHyst (IntSet.toAscList final) (IntMap.toAscList abs')
        when (fCommit fr) $ VC.seedCommitted (IntSet.toAscList final)
        writeIORef st m { mPrevFinal = final, mAbsent = abs', mFno = fno'
                        , mCommitted = if fCommit fr then final else mCommitted m }
        pure $ if cAbs /= mAbsent m
          then Left ("frame " ++ show fi ++ ": C++ absent map /= model absent before a fallback frame")
          else Right ()
      KBundle -> do
        let prevEmpty = IntSet.null (mCommitted m)
        vl <- VC.packVisLids (IntSet.size raw) (IntMap.fromSet (const ()) raw)
        mo <- case vl of
                Nothing -> pure Nothing
                Just v  -> VC.vcFrame v effK prevEmpty
        let (held, abs', nSticky, nAbsorbed, nDepH) = VC.hystStepRef effK (mPrevFinal m) (mAbsent m) raw
            final   = IntSet.union raw (IntSet.fromList held)
            finalL  = IntSet.toAscList final
            entered = IntSet.toAscList (IntSet.difference final (mCommitted m))
            departed = IntSet.toAscList (IntSet.difference (mCommitted m) final)
            fp      = VC.visFPRef (IntSet.size final) finalL
        when (not (null held)) $ bump (\t -> t { tHeld = tHeld t + 1 })
        when (nAbsorbed > 0) $ bump (\t -> t { tAbsorbed = tAbsorbed t + 1 })
        when (effK == 0 && kOn && nDepH > 0) $ bump (\t -> t { tResyncDep = tResyncDep t + 1 })
        when (not (null entered)) $ bump (\t -> t { tEntered = tEntered t + 1 })
        VC.commit (fCommit fr)
        writeIORef st m { mPrevFinal = final, mAbsent = abs', mFno = fno'
                        , mCommitted = if fCommit fr then final else mCommitted m }
        pure $ case mo of
          Nothing -> Left ("frame " ++ show fi ++ ": kernel refused a valid input")
          Just o
            | VC.vcHeld o /= held -> Left ("frame " ++ show fi ++ ": held " ++ show (VC.vcHeld o) ++ " /= " ++ show held)
            | VC.vcNSticky o /= nSticky || VC.vcNAbsorbed o /= nAbsorbed || VC.vcNDepH o /= nDepH ->
                Left ("frame " ++ show fi ++ ": counts sticky/absorbed/depH "
                      ++ show (VC.vcNSticky o, VC.vcNAbsorbed o, VC.vcNDepH o) ++ " /= "
                      ++ show (nSticky, nAbsorbed, nDepH))
            | VC.vcNFinal o /= IntSet.size final || VC.vcFinalHash o /= VC.fnvLids finalL ->
                Left ("frame " ++ show fi ++ ": final set differs")
            | VC.vcVisFP o /= fp -> Left ("frame " ++ show fi ++ ": visFP differs")
            | not (VC.diffValid o) -> Left ("frame " ++ show fi ++ ": diff not valid (committed mirror lost)")
            | VC.vcEntered o /= entered -> Left ("frame " ++ show fi ++ ": entered " ++ show (VC.vcEntered o) ++ " /= " ++ show entered)
            | VC.vcDeparted o /= departed -> Left ("frame " ++ show fi ++ ": departed differs")
            | VC.vcCommittedHash o /= VC.fnvLids (IntSet.toAscList (mCommitted m)) ->
                Left ("frame " ++ show fi ++ ": committed-mirror hash differs")
            | otherwise -> Right ()
  t <- readIORef tal
  pure $ case [ e | Left e <- res ] of
    (e:_) -> Left e
    []    -> Right t

-- | The core property, no coverage requirement (the negative controls run THIS one, so a control can only be
-- "caught" by an actual output mismatch, never by a coverage shortfall).
prop_core :: Bool -> Property
prop_core withCover = forAll genSession $ \s -> ioProperty $ do
  r <- runSession s
  pure $ case r of
    Left e  -> counterexample e False
    Right t
      | withCover ->
          cover 50 (tHeld t > 0)      "session with held lids"
          . cover 30 (tAbsorbed t > 0)  "session with absorbed flickers"
          . cover 30 (tNoCommit t > 0)  "session with a no-commit frame"
          . cover 20 (tTp t > 0)        "session with a teleport clear"
          . cover 30 (tFallback t > 0)  "session with a fallback (seeded) frame"
          . cover 10 (tResyncDep t > 0) "session with a resync (effK=0) frame that had departures"
          $ property True
      | otherwise -> property True

prop_viscore :: Property
prop_viscore = checkCoverage (prop_core True)

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  putStrLn "[viscore-selftest] property: C++ kernel == legacy Haskell semantics, every frame"
  r1 <- quickCheckWithResult stdArgs { maxSuccess = 2000 } prop_viscore
  -- negative controls: each must be CAUGHT (the property must fail)
  VC.setNegctl 1
  r2 <- quickCheckWithResult stdArgs { maxSuccess = 2000 } (expectFailure (prop_core False))
  VC.setNegctl 2
  r3 <- quickCheckWithResult stdArgs { maxSuccess = 2000 } (expectFailure (prop_core False))
  VC.setNegctl 0
  let ok = isSuccess r1 && isSuccess r2 && isSuccess r3
  putStrLn ("[viscore-selftest] property=" ++ verdict r1 ++ " negctl1(held)=" ++ caught r2
            ++ " negctl2(entered)=" ++ caught r3 ++ " => " ++ (if ok then "PASS" else "FAIL"))
  if ok then exitSuccess else exitFailure
  where
    verdict r = if isSuccess r then "PASS" else "FAIL"
    caught r  = if isSuccess r then "CAUGHT" else "NOT-CAUGHT"
