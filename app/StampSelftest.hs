{-# LANGUAGE ForeignFunctionInterface #-}
-- | stamp-selftest — QuickCheck of the STAMP C++ store (engine/frame_core_stamp.cpp, compiled standalone into this
-- exe) against the LEGACY Haskell semantics it replaces (MeshEviction.hs visSet + MeshCache.hs mcTouchedRef):
--
--   * visSet at a pass   = the current window's vis inserts  ∪  the last K pushed windows (the FIFO of Sets);
--                          the pass then pushes the window and starts a new one (drop the head past K).
--   * the touch batch    = every touch insert since the last flush, as a Set (deduped), drained per flush.
--   * the kept vector    = Set.fromList of the visible list's mesh ids (sort + unique).
--   * the warm-half cand = kept ∪ fp (skip lane) / fp \ kept (rebuild lane), ascending.
--
-- Every pass compares visSet, the window's own stamps and the pending touch list; every kept build compares the
-- kept vector's size; every cand compares the exact ascending list. UUIDs are random 16-byte strings (so bytes
-- ≥ 0x80 exercise the unsigned memcmp order that Data.Set LLUUID uses). Universes up to 3000 force rehashes.
--
-- NEGATIVE CONTROL: with fcst_negctl_set 1 (the vis materialisation drops its smallest member) the same property
-- MUST fail. Exit 0 only when the property passes with coverage AND the control is caught.
module Main (main) where

import Control.Monad (forM, when)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BU
import Data.IORef
import qualified Data.Set as Set
import Data.Word (Word8, Word32, Word64)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Ptr (Ptr, FunPtr, castPtr, nullPtr, plusPtr, freeHaskellFunPtr)
import Foreign.Storable (pokeByteOff)
import Foreign.Storable (peek)
import Foreign.Marshal.Utils (with)
import System.Exit (exitFailure, exitSuccess)
import Test.QuickCheck

foreign import ccall unsafe "fcst_config"          c_config   :: Word32 -> IO ()
foreign import ccall unsafe "fcst_stamp"           c_stamp    :: Ptr Word8 -> Word32 -> Word32 -> IO Word32
foreign import ccall unsafe "fcst_vis_advance"     c_advance  :: IO ()
foreign import ccall unsafe "fcst_vis_size"        c_visSize  :: IO Word32
foreign import ccall unsafe "fcst_vis_members"     c_visMem   :: Ptr Word8 -> Word32 -> IO Word32
foreign import ccall unsafe "fcst_window_members"  c_winMem   :: Ptr Word8 -> Word32 -> IO Word32
foreign import ccall unsafe "fcst_pending_members" c_pendMem  :: Ptr Word8 -> Word32 -> IO Word32
foreign import ccall unsafe "fcst_touch_flush"     c_flush    :: Word64 -> IO Word32
foreign import ccall unsafe "fcst_kept_set"        c_keptSet  :: Ptr Word8 -> Word32 -> IO Word32
foreign import ccall unsafe "fcst_kept_stamp"      c_keptStamp :: Word32 -> IO Word32
foreign import ccall unsafe "fcst_kept_cand"       c_cand     :: Ptr Word8 -> Word32 -> Word32 -> Ptr (Ptr Word8) -> IO Word32
foreign import ccall unsafe "fcst_negctl_set"      c_negctl   :: Word32 -> IO ()
foreign import ccall unsafe "fcst_stats"           c_stats    :: Ptr Word64 -> Word32 -> IO Word32
foreign import ccall unsafe "fcst_reset_all"       c_resetAll :: IO ()

-- The warm half calls back into the filter, so this import is SAFE (a callback from an unsafe call is illegal).
type WarmFilter = Ptr Word8 -> Word32 -> Ptr Word8 -> Ptr () -> IO ()
foreign import ccall "wrapper" mkWarmFilter :: WarmFilter -> IO (FunPtr WarmFilter)
foreign import ccall safe "fcst_kept_warm_core"
  c_keptWarm :: Ptr Word8 -> Word32 -> Word32 -> FunPtr WarmFilter -> Ptr () -> Ptr Word8 -> Word32 -> Ptr Word32
             -> IO Word32

type U = BS.ByteString   -- 16 bytes

withFlat :: [U] -> (Ptr Word8 -> Word32 -> IO a) -> IO a
withFlat us k
  | null us = k nullPtr 0
  | otherwise = BU.unsafeUseAsCStringLen (BS.concat us) $ \(p, n) -> k (castPtr p) (fromIntegral (n `div` 16))

readSet :: (Ptr Word8 -> Word32 -> IO Word32) -> IO [U]
readSet reader = do
  n <- fromIntegral <$> reader nullPtr 0
  if n == 0 then pure [] else allocaBytes (n * 16) $ \buf -> do
    m <- fromIntegral <$> reader buf (fromIntegral n)
    forM [0 .. min n m - 1] $ \i -> BS.packCStringLen (castPtr (buf `plusPtr` (i * 16)), 16)

data Op
  = OStamp !Word32 ![Int]          -- flags (1 touch, 2 vis, 3 both), universe indices (dups allowed)
  | OKept ![Int] !Word32           -- kept build from a list with dups, then stamp with flags (0 = no stamp)
  | OCand ![Int] !Bool             -- fp subset (indices), skip lane
  | OWarm ![Int] !Bool ![Int]      -- fp subset, skip lane, the universe members whose tier is WARM (the model filter)
  | OFlush
  deriving Show

data Session = Session { sK :: !Int, sUni :: ![U], sWindows :: ![[Op]] }

instance Show Session where
  show (Session k u w) = "Session K=" ++ show k ++ " uni=" ++ show (length u) ++ " windows=" ++ show (length w)
                         ++ " ops=" ++ show (sum (map length w))

genSession :: Gen Session
genSession = do
  k     <- choose (1, 20)
  uniN  <- frequency [(3, choose (8, 60)), (4, choose (61, 500)), (2, choose (2500, 3000))]
  bytes <- vectorOf (uniN + 64) (BS.pack <$> vectorOf 16 (choose (0, 255)))
  let uni = take uniN (Set.toList (Set.fromList bytes))
      n = length uni
  nWin  <- choose (2, if n > 1000 then 40 else 120)
  hot   <- choose (0.05, 0.6 :: Double)                -- fraction of the universe stamped per window
  let pickIdx = do
        m <- choose (0, max 1 (round (hot * fromIntegral n)))
        vectorOf m (choose (0, n - 1))
      genOp = frequency
        [ (5, OStamp <$> elements [1, 2, 3] <*> pickIdx)
        , (2, OKept <$> pickIdx <*> elements [0, 3, 3, 2])
        , (2, OCand <$> pickIdx <*> arbitrary)
        , (2, OWarm <$> pickIdx <*> arbitrary <*> pickIdx)
        , (2, pure OFlush) ]
      genWin = do
        e <- (< 0.05) <$> choose (0, 1 :: Double)       -- empty window
        if e then pure [] else do
          m <- choose (1, 6)
          vectorOf m genOp
  wins <- vectorOf nWin genWin
  pure (Session k uni wins)

data Tally = Tally { tHist, tRehash, tEmptyWin, tDupFlush, tCandSkip, tCandRebuild, tWarmNonEmpty :: !Int }

runSession :: Word32 -> Session -> IO (Either String Tally)
runSession neg (Session k uni wins) = do
  c_resetAll                 -- a fresh store per session (this also clears the NEGCTL mask: re-arm it)
  c_config (fromIntegral k)
  c_negctl neg
  let uniM = IntMap.fromList (zip [0 ..] uni)
      u i = uniM IntMap.! i
  -- model
  histRef    <- newIORef ([] :: [Set.Set U])   -- pushed windows, newest first, at most K
  winRef     <- newIORef Set.empty             -- current window's vis inserts
  touchRef   <- newIORef Set.empty             -- the legacy touch batch
  touchedN   <- newIORef (0 :: Int)            -- raw touch inserts since flush (dup detection)
  keptRef    <- newIORef Set.empty
  tal <- newIORef (Tally 0 0 0 0 0 0 0)
  let bump f = modifyIORef' tal f
  res <- forM (zip [0 :: Int ..] wins) $ \(wi, ops) -> do
    when (null ops) $ bump (\t -> t { tEmptyWin = tEmptyWin t + 1 })
    opRes <- forM ops $ \op -> case op of
      OStamp fl is -> do
        let us = map u is
        _ <- withFlat us $ \p n -> c_stamp p n fl
        when (fl `mod` 2 == 1) $ do modifyIORef' touchRef (Set.union (Set.fromList us))
                                    modifyIORef' touchedN (+ length us)
        when (fl >= 2) $ modifyIORef' winRef (Set.union (Set.fromList us))
        pure (Right ())
      OKept is fl -> do
        let us = map u is
            s = Set.fromList us
        n <- withFlat us c_keptSet
        writeIORef keptRef s
        when (fl /= 0) $ do
          _ <- c_keptStamp fl
          when (fl `mod` 2 == 1) $ do modifyIORef' touchRef (Set.union s)
                                      modifyIORef' touchedN (+ Set.size s)
          when (fl >= 2) $ modifyIORef' winRef (Set.union s)
        pure $ if fromIntegral n /= Set.size s
          then Left ("window " ++ show wi ++ ": kept unique " ++ show n ++ " /= " ++ show (Set.size s))
          else Right ()
      OCand is skip -> do
        kept <- readIORef keptRef
        let fp = Set.fromList (map u is)
            want | skip      = Set.toAscList (Set.union kept fp)
                 | otherwise = Set.toAscList (Set.difference fp kept)
        bump (\t -> if skip then t { tCandSkip = tCandSkip t + 1 } else t { tCandRebuild = tCandRebuild t + 1 })
        got <- withFlat (Set.toAscList fp) $ \p n -> with nullPtr $ \pp -> do
          m <- fromIntegral <$> c_cand p n (if skip then 1 else 0) pp
          q <- peek pp
          if m == 0 || q == nullPtr then pure [] else
            forM [0 .. m - 1] $ \i -> BS.packCStringLen (castPtr (q `plusPtr` (i * 16)), 16)
        pure $ if got /= want
          then Left ("window " ++ show wi ++ ": cand (skip=" ++ show skip ++ ") " ++ show (length got)
                     ++ " /= " ++ show (length want))
          else Right ()
      OWarm is skip ws -> do
        -- legacy: cand = visMidSet u frustSet (skip) / frustSet \ visMidSet (rebuild); WARM = the tier filter over it,
        -- in cand order; each WARM member is touchMesh'd (the touch batch) and lookupMesh'd (not modelled here).
        kept <- readIORef keptRef
        let fp = Set.fromList (map u is)
            warmSet = Set.fromList (map u ws)
            cand | skip      = Set.toAscList (Set.union kept fp)
                 | otherwise = Set.toAscList (Set.difference fp kept)
            want = filter (`Set.member` warmSet) cand
        when (not (null want)) $ bump (\t -> t { tWarmNonEmpty = tWarmNonEmpty t + 1 })
        modifyIORef' touchRef (Set.union (Set.fromList want))
        modifyIORef' touchedN (+ length want)
        let filt p n flags _ = do
              xs <- forM [0 .. fromIntegral n - 1] $ \i -> BS.packCStringLen (castPtr (p `plusPtr` (i * 16)), 16)
              mapM_ (\(i, x) -> pokeByteOff flags i (if Set.member x warmSet then 1 else 0 :: Word8)) (zip [0 ..] xs)
        fptr <- mkWarmFilter filt
        (got, nc) <- withFlat (Set.toAscList fp) $ \p n -> allocaBytes (max 16 (length cand * 16)) $ \out ->
          with (0 :: Word32) $ \pc -> do
            m <- fromIntegral <$> c_keptWarm p n (if skip then 1 else 0) fptr nullPtr out (fromIntegral (length cand)) pc
            c <- peek pc
            xs <- forM [0 .. min m (length cand) - 1] $ \i -> BS.packCStringLen (castPtr (out `plusPtr` (i * 16)), 16)
            pure (xs, fromIntegral c :: Int)
        freeHaskellFunPtr fptr
        pure $ if got /= want || nc /= length cand
          then Left ("window " ++ show wi ++ ": warm (skip=" ++ show skip ++ ") " ++ show (length got) ++ "/cand "
                     ++ show nc ++ " /= " ++ show (length want) ++ "/cand " ++ show (length cand))
          else Right ()
      OFlush -> do
        pend <- readSet c_pendMem
        want <- readIORef touchRef
        raw  <- readIORef touchedN
        when (raw > Set.size want) $ bump (\t -> t { tDupFlush = tDupFlush t + 1 })
        n <- c_flush 0
        writeIORef touchRef Set.empty
        writeIORef touchedN 0
        pure $ if pend /= Set.toAscList want || fromIntegral n /= Set.size want
          then Left ("window " ++ show wi ++ ": pending touch " ++ show (length pend) ++ "/" ++ show n
                     ++ " /= " ++ show (Set.size want))
          else Right ()
    -- the eviction pass for this window: visSet, the window's own stamps, pending, then push + advance
    hist <- readIORef histRef
    win  <- readIORef winRef
    let visWant = Set.unions (win : hist)
        histOnly = Set.difference (Set.unions hist) win
    when (not (Set.null histOnly)) $ bump (\t -> t { tHist = tHist t + 1 })
    visGot <- readSet c_visMem
    visN   <- c_visSize
    winGot <- readSet c_winMem
    pend   <- readSet c_pendMem
    tWant  <- readIORef touchRef
    writeIORef histRef (take k (win : hist))
    writeIORef winRef Set.empty
    c_advance
    let passRes
          | visGot /= Set.toAscList visWant =
              Left ("window " ++ show wi ++ ": visSet " ++ show (length visGot) ++ " /= " ++ show (Set.size visWant))
          | fromIntegral visN /= Set.size visWant = Left ("window " ++ show wi ++ ": vis size differs")
          | winGot /= Set.toAscList win = Left ("window " ++ show wi ++ ": window stamps differ")
          | pend /= Set.toAscList tWant = Left ("window " ++ show wi ++ ": pending differs at the pass")
          | otherwise = Right ()
    pure (sequence_ (opRes ++ [passRes]))
  st <- allocaArray 22 $ \p -> c_stats p 22 >>= \n -> peekArray (fromIntegral n) p
  when (length st > 14 && st !! 14 > 0) $ bump (\t -> t { tRehash = tRehash t + 1 })
  t <- readIORef tal
  let refusals = if length st > 21 then st !! 21 else 0
  pure $ case [ e | Left e <- res ] of
    (e:_) -> Left e
    [] | refusals /= 0 -> Left ("refusals=" ++ show refusals)
       | otherwise -> Right t

prop_core :: Word32 -> Bool -> Property
prop_core neg withCover = forAll genSession $ \s -> ioProperty $ do
  r <- runSession neg s
  pure $ case r of
    Left e -> counterexample e False
    Right t
      | withCover ->
          cover 60 (tHist t > 0)        "session where visSet needed an older window"
          . cover 5  (tRehash t > 0)     "session that rehashed the table"
          . cover 30 (tEmptyWin t > 0)   "session with an empty window"
          . cover 40 (tDupFlush t > 0)   "session flushing a batch with duplicate touches"
          . cover 40 (tCandSkip t > 0)   "session with a skip-lane cand"
          . cover 40 (tCandRebuild t > 0) "session with a rebuild-lane cand"
          . cover 50 (tWarmNonEmpty t > 0) "session with a non-empty WARM list (warm writer family)"
          $ property True
      | otherwise -> property True

main :: IO ()
main = do
  putStrLn "[stamp-selftest] property: C++ stamp store == legacy FIFO visSet / touch batch / kept / cand / warm half"
  r1 <- quickCheckWithResult stdArgs { maxSuccess = 2000 } (checkCoverage (prop_core 0 True))
  r2 <- quickCheckWithResult stdArgs { maxSuccess = 2000 } (expectFailure (prop_core 1 False))
  r3 <- quickCheckWithResult stdArgs { maxSuccess = 2000 } (expectFailure (prop_core 4 False))
  let ok = isSuccess r1 && isSuccess r2 && isSuccess r3
  putStrLn ("[stamp-selftest] property=" ++ (if isSuccess r1 then "PASS" else "FAIL")
            ++ " negctl1(vis drop-min)=" ++ (if isSuccess r2 then "CAUGHT" else "NOT-CAUGHT")
            ++ " negctl4(warm drop-first)=" ++ (if isSuccess r3 then "CAUGHT" else "NOT-CAUGHT")
            ++ " => " ++ (if ok then "PASS" else "FAIL"))
  if ok then exitSuccess else exitFailure
