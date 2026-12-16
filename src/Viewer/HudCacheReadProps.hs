{-# LANGUAGE ScopedTypeVariables #-}
-- | [HUDCACHE-RD] oracle (lane-HPSCENE 2026-12-13, Envy READ amendment A3): the PIN_SEQ drain check of
-- "Viewer.HudCacheRead", run by the QC properties suite ('Viewer.Properties').
--
-- THE MODEL. One content key. Its truth is the SmallFileWriter's queued save / delete if one is queued, else the disk.
-- Events: REQ (hs-render asks, only on a memo miss with nothing in flight: 'Viewer.HudCache.requestRead'), READ (the
-- reader thread reads the truth NOW: 'SFW.swReadBytes' semantics), WRITE (a save is queued, the memo is refreshed and
-- the key's disk-op version bumps: 'writeHudFile'), DELETE (a delete is queued, the version bumps, the memo records
-- absent: 'decodeHudBytes' on a corrupt file), FLUSH (the writer reaches the disk), EPOCH (TP-complete), DRAIN (the
-- reply is judged by the PRODUCTION 'readVerdict' against the drain-time view; accepted = it goes in the memo).
--
-- THE ORACLE. After every event: if the memo holds the key, it holds the truth. And progress: after any history, a
-- quiet READ DRAIN REQ READ DRAIN leaves the truth in the memo. Three cases, each with a NEG control that must FAIL:
--   write-between  (REQ ... READ ... WRITE ... DRAIN)  NEG: the drain skips the recheck (request-time memo + version);
--   delete-between (REQ ... READ ... DELETE ... DRAIN) NEG: the same skip;
--   epoch-between  (REQ ... READ ... EPOCH ... DRAIN)  NEG: the drain skips the epoch half of the tag (A2). The
--     epoch oracle is A2 itself: no reply asked in an earlier epoch is ever accepted.
-- Plus one real-thread case ('prop_hudRead_realReader'): the real reader and the real SmallFileWriter on temp files.
module Viewer.HudCacheReadProps
  ( prop_hudRead_writeBetween
  , prop_hudRead_writeBetween_negctl
  , prop_hudRead_deleteBetween
  , prop_hudRead_deleteBetween_negctl
  , prop_hudRead_epochBetween
  , prop_hudRead_epochBetween_negctl
  , prop_hudRead_realReader
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as LBS
import Data.List (isInfixOf)
import Data.Maybe (isJust)
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory (createDirectoryIfMissing, doesFileExist, getTemporaryDirectory, removeDirectoryRecursive)
import System.FilePath ((</>))
import Test.QuickCheck

import Viewer.HudCacheRead
import Viewer.SafeFile (ReadFail(..))
import qualified Viewer.SmallFileWriter as SFW

-- ---------------------------------------------------------------------------------------------------------------
-- The interleaving model
-- ---------------------------------------------------------------------------------------------------------------

data Ev = EReq | ERead | EWrite | EDelete | EFlush | EEpoch | EDrain
  deriving (Eq, Show)

-- | How the drain builds its view. 'Real' = production; the others are the NEG controls.
data View = Real | SkipRecheck | SkipEpoch
  deriving (Eq, Show)

data M = M
  { mDisk   :: Maybe Int               -- file content on disk (Nothing = absent)
  , mPend   :: Maybe (Maybe Int)       -- queued save (Just v) / delete (Nothing)
  , mMemo   :: Maybe (Maybe Int)       -- the HudCache memo for the key
  , mVer    :: Int                     -- disk-op version
  , mEpoch  :: Int
  , mNext   :: Int                     -- next content value
  , mSeq    :: Int
  , mFlight :: Maybe (ReadTag, Maybe (Maybe Int))   -- in flight; the reply once READ ran
  , mStale  :: Bool                    -- an accepted reply was asked in an earlier epoch (A2 violated)
  }

key0 :: Integral a => a
key0 = 1

initial :: M
initial = M (Just 0) Nothing Nothing 0 0 1 0 Nothing False

truth :: M -> Maybe Int
truth m = maybe (mDisk m) id (mPend m)

step :: View -> M -> Ev -> M
step view m ev = case ev of
  EReq | Nothing <- mMemo m, Nothing <- mFlight m ->
    m { mFlight = Just (ReadTag 1 (mEpoch m) 7 key0 (mVer m) (mSeq m), Nothing), mSeq = mSeq m + 1 }
  EReq -> m
  ERead | Just (t, Nothing) <- mFlight m -> m { mFlight = Just (t, Just (truth m)) }
  ERead -> m
  EWrite -> let v = mNext m
            in m { mPend = Just (Just v), mMemo = Just (Just v), mVer = mVer m + 1, mNext = v + 1 }
  EDelete -> m { mPend = Just Nothing, mMemo = Just Nothing, mVer = mVer m + 1 }
  EFlush -> m { mDisk = truth m, mPend = Nothing }
  EEpoch -> m { mEpoch = mEpoch m + 1 }   -- the memo is content-keyed: it survives a TP (as in production)
  EDrain | Just (t, Just reply) <- mFlight m ->
    let now = ReadNow
          { rnSession = 1
          , rnEpoch   = if view == SkipEpoch then rtEpoch t else mEpoch m
          , rnAvatar  = 7
          , rnWanted  = True
          , rnMemoHas = if view == SkipRecheck then False else isJust (mMemo m)
          , rnKeyVer  = if view == SkipRecheck then rtKeyVer t else mVer m }
        m' = m { mFlight = Nothing }
    in case readVerdict now t of
         Accept -> m' { mMemo = Just reply, mStale = mStale m || rtEpoch t /= mEpoch m }
         Drop _ -> m'
  EDrain -> m

-- | The memo never disagrees with the truth, no stale-epoch reply is ever accepted, and a quiet suffix fills the memo.
oracle :: View -> [Ev] -> Property
oracle view evs =
  let ms     = scanl (step view) initial evs
      bad    = [ (i, mMemo s, truth s) | (i, s) <- zip [0 :: Int ..] ms, Just v <- [mMemo s], v /= truth s ]
      stale  = [ i | (i, s) <- zip [0 :: Int ..] ms, mStale s ]
      final  = foldl (step view) (last ms) [ERead, EDrain, EReq, ERead, EDrain]
  in counterexample ("memo /= truth at " ++ show (take 1 bad)) (null bad)
     .&&. counterexample ("stale-epoch reply accepted at " ++ show (take 1 stale)) (null stale)
     .&&. counterexample "quiet suffix did not fill the memo" (mMemo final == Just (truth final))

genEvs :: [Ev] -> Gen [Ev]
genEvs extra = do
  n <- choose (4, 40)
  vectorOf n (elements ([EReq, ERead, EFlush, EDrain] ++ extra))

-- | write-between: a write queued between the request and the drain must win.
prop_hudRead_writeBetween :: Property
prop_hudRead_writeBetween = withMaxSuccess 2000 $ forAll (genEvs [EWrite]) (oracle Real)

-- | NEGCTL: a drain that skips the recheck installs the pre-write bytes. Must FAIL.
prop_hudRead_writeBetween_negctl :: Property
prop_hudRead_writeBetween_negctl =
  withMaxSuccess 2000 $ expectFailure (forAll (genEvs [EWrite]) (oracle SkipRecheck))

-- | delete-between: a delete queued between the request and the drain must win.
prop_hudRead_deleteBetween :: Property
prop_hudRead_deleteBetween = withMaxSuccess 2000 $ forAll (genEvs [EDelete]) (oracle Real)

-- | NEGCTL: a drain that skips the recheck resurrects a deleted file. Must FAIL.
prop_hudRead_deleteBetween_negctl :: Property
prop_hudRead_deleteBetween_negctl =
  withMaxSuccess 2000 $ expectFailure (forAll (genEvs [EDelete]) (oracle SkipRecheck))

-- | epoch-between: a reply asked before a TP is never accepted after it (writes in the mix too).
prop_hudRead_epochBetween :: Property
prop_hudRead_epochBetween = withMaxSuccess 2000 $ forAll (genEvs [EEpoch, EWrite]) (oracle Real)

-- | NEGCTL: a drain that skips the epoch check accepts a pre-TP reply. Must FAIL.
prop_hudRead_epochBetween_negctl :: Property
prop_hudRead_epochBetween_negctl =
  withMaxSuccess 2000 $ expectFailure (forAll (genEvs [EEpoch]) (oracle SkipEpoch))

-- ---------------------------------------------------------------------------------------------------------------
-- The real reader thread + the real SmallFileWriter, on temp files
-- ---------------------------------------------------------------------------------------------------------------

-- | (1) a held reader never holds the sender: 'hcrSubmit' returns at once and 'hcrTake' is empty while the read is
-- held; (2) the reply is the file's bytes; (3) a read asked after a queued save returns the save; (4) a read asked
-- after a queued delete reads absent; (5) the listing has the saved name and not the deleted one; (6) the witness:
-- no disk call ran on the thread registered as hs-render.
prop_hudRead_realReader :: Property
prop_hudRead_realReader = once $ ioProperty $ do
  tmp <- getTemporaryDirectory
  stamp <- getMonotonicTimeNSec
  let dir = tmp </> ("hudrd-selftest-" ++ show stamp)
      pathA = dir </> "a.bin"
      pathB = dir </> "b.bin"
      tag k s = ReadTag 1 0 7 k 0 s
  createDirectoryIfMissing True dir
  BS.writeFile pathA (BC.pack "AAAA")
  hcrNoteRenderThread
  gate <- newEmptyMVar
  r <- newReaderWith (\_ -> readMVar gate)
  installReader r
  t0 <- getMonotonicTimeNSec
  hcrSubmit (ReqFile (tag 1 0) pathA)
  t1 <- getMonotonicTimeNSec
  threadDelay 20000
  held <- hcrTake
  putMVar gate ()
  ra <- waitOne
  SFW.swReplaceBytes pathB SFW.NoMkDir (LBS.fromStrict (BC.pack "BBBB"))
  hcrSubmit (ReqFile (tag 2 1) pathB)
  rb <- waitOne
  SFW.swDelete pathA
  hcrSubmit (ReqFile (tag 1 2) pathA)
  ra2 <- waitOne
  hcrSubmit (ReqList (tag 0 3) dir)
  rl <- waitOne
  onR <- hcrOnRenderCount
  settled <- waitDisk pathA pathB (200 :: Int)   -- let the writer land before the temp dir goes
  if "hudrd-selftest-" `isInfixOf` dir then removeDirectoryRecursive dir else pure ()
  let submitMs = fromIntegral (t1 - t0) / 1e6 :: Double
  pure $ counterexample ("submit held the sender: " ++ show submitMs ++ " ms") (submitMs < 50)
    .&&. counterexample "a reply arrived while the reader was held" (null held)
    .&&. counterexample "file bytes" (fileRes ra == Just (Right (BC.pack "AAAA")))
    .&&. counterexample "queued save not seen" (fileRes rb == Just (Right (BC.pack "BBBB")))
    .&&. counterexample ("queued delete not seen as absent: " ++ show (fileRes ra2)) (fileRes ra2 == Just (Left ReadAbsent))
    .&&. counterexample ("listing " ++ show (listNames rl))
           (fmap (elem "b.bin") (listNames rl) == Just True && fmap (elem "a.bin") (listNames rl) == Just False)
    .&&. counterexample ("onRender=" ++ show onR) (onR == 0)
    .&&. counterexample "the writer never landed" settled
  where
    waitOne = go (500 :: Int)
      where go 0 = pure Nothing
            go n = do
              rs <- hcrTake
              case rs of
                (x:_) -> pure (Just x)
                []    -> threadDelay 10000 >> go (n - 1)
    fileRes (Just (ResFile _ e _)) = Just e
    fileRes _                      = Nothing
    listNames (Just (ResList _ ns _)) = Just ns
    listNames _                       = Nothing
    waitDisk a b n
      | n <= 0 = pure False
      | otherwise = do
          ea <- doesFileExist a
          eb <- doesFileExist b
          if not ea && eb then pure True else threadDelay 10000 >> waitDisk a b (n - 1)
