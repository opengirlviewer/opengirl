{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE BangPatterns #-}
-- | PIN_RENDER: one stage call per reconcile pass; only <=96 acts cross normally.
-- All heavy oracle/readback code is in this separate module (FrustSplit precedent).
-- PIN_SEQ(lod-dispatch): callers append the returned jobs in order in one STM action.
module Viewer.EvictStageRun where

import Control.Monad (forM, when)
import Data.IORef
import Data.Int
import Data.Word
import Foreign
import qualified Data.ByteString as BS
import qualified Data.Set as Set
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)
import LLCommon.UUID (LLUUID(..), uuidBytes)
import Viewer.MeshKey
import qualified Viewer.EvictStageOracle as O

{-# NOINLINE enabled #-}
enabled :: Bool
enabled = unsafePerformIO $ (/= Just "0") <$> lookupEnv "OPENGIRL_EVICT_STAGE"
{-# NOINLINE oracle #-}
oracle :: Bool
oracle = unsafePerformIO $ (== Just "1") <$> lookupEnv "OPENGIRL_EVICT_STAGE_ORACLE"
{-# NOINLINE negctl #-}
negctl :: Word32
negctl = unsafePerformIO $ do
  e <- lookupEnv "OPENGIRL_EVICT_STAGE_NEGCTL"
  pure $ case e of Just "1" -> 1; Just "2" -> 2; Just "3" -> 3; Just "4" -> 4; _ -> 0

foreign import ccall unsafe "engine_evict_stage_run"
  runC :: Ptr Word8 -> Ptr Word8 -> IO Int32
foreign import ccall unsafe "engine_evict_stage_configure"
  configureC :: Ptr Word8 -> IO ()
foreign import ccall unsafe "engine_evict_stage_query"
  query :: IO ()
foreign import ccall unsafe "engine_evict_stage_entered"
  enteredC :: Ptr Word32 -> Word32 -> IO ()
foreign import ccall unsafe "engine_evict_stage_attach"
  attachC :: Ptr Word8 -> Word32 -> IO ()
foreign import ccall unsafe "engine_evict_stage_debug"
  debugC :: Word32 -> Ptr Word32 -> IO (Ptr Word8)
foreign import ccall unsafe "engine_evict_stage_commit"
  commitC :: Ptr Word8 -> Word32 -> Ptr Word8 -> Word32 -> Word64 -> IO Int32
foreign import ccall unsafe "engine_evict_stage_fixture"
  fixtureC :: Word32 -> Ptr Word8 -> IO ()
foreign import ccall unsafe "engine_evict_stage_cache_put"
  cachePut :: Ptr Word8 -> Ptr a -> Word32 -> Ptr Word16 -> Word32 -> Ptr b -> Word32 -> Word64 -> Word64 -> IO ()
foreign import ccall unsafe "engine_evict_stage_cache_clear"
  cacheClear :: IO ()

{-# NOINLINE configured #-}
configured :: IORef Bool
configured = unsafePerformIO (newIORef False)
{-# NOINLINE attachmentMemo #-}
attachmentMemo :: IORef (Set.Set LLUUID)
attachmentMemo = unsafePerformIO (newIORef Set.empty)
{-# NOINLINE pendingCount #-}
pendingCount :: IORef Int
pendingCount = unsafePerformIO (newIORef 0)
{-# NOINLINE reportLine #-}
reportLine :: IORef String
reportLine = unsafePerformIO (newIORef "")
{-# NOINLINE passCount #-}
passCount :: IORef Int
passCount = unsafePerformIO (newIORef 0)

{-# INLINE attach #-}
attach :: Set.Set LLUUID -> IO ()
attach s = do
  old <- readIORef attachmentMemo
  when (s /= old) $ do
    let bytes=BS.concat (map uuidBytes (Set.toAscList s))
    BS.useAsCString bytes $ \p -> attachC (castPtr p) (fromIntegral (Set.size s))
    writeIORef attachmentMemo s
{-# INLINE entered #-}
entered :: [Word32] -> IO ()
entered xs = withArray xs $ \p -> enteredC p (fromIntegral (length xs))

{-# INLINE configure #-}
configure :: O.Config -> Int -> Bool -> Word64 -> IO ()
configure (O.Config near radius cap budget cool selfEvery repBudget repEnabled) applyBudget synthEnabled synthCap = do
  done <- readIORef configured
  when (not done) $ allocaBytes 56 $ \p -> do
    fillBytes p 0 56
    pokeByteOff p 0 near; pokeByteOff p 4 radius
    pokeByteOff p 8 (fromIntegral cap :: Word32); pokeByteOff p 12 (fromIntegral budget :: Word32)
    pokeByteOff p 16 cool
    pokeByteOff p 24 (fromIntegral selfEvery :: Word32); pokeByteOff p 28 (fromIntegral repBudget :: Word32)
    pokeByteOff p 32 (if repEnabled then 1 else 0 :: Word32)
    pokeByteOff p 36 (fromIntegral applyBudget :: Word32)
    pokeByteOff p 40 (if synthEnabled then 1 else 0 :: Word32)
    pokeByteOff p 48 synthCap
    configureC p
    writeIORef configured True

{-# INLINE peekKey #-}
peekKey :: Ptr Word8 -> Int -> IO MeshKey
peekKey p off = toMeshKey . LLUUID <$> BS.packCStringLen (castPtr (p `plusPtr` off),16)
{-# INLINE pokeKey #-}
pokeKey :: Ptr Word8 -> Int -> MeshKey -> IO ()
pokeKey p off key = BS.useAsCString (uuidBytes (fromMeshKey key)) $ \q -> copyBytes (p `plusPtr` off) (castPtr q) 16
{-# INLINE peekI #-}
peekI :: Ptr Word8 -> Int -> IO Int
peekI p o = fromIntegral <$> (peekByteOff p o :: IO Int32)
{-# INLINE peekB #-}
peekB :: Ptr Word8 -> Int -> IO Bool
peekB p o = (/=0) <$> (peekByteOff p o :: IO Word32)
{-# INLINE peekAct #-}
peekAct :: Ptr Word8 -> IO O.Act
peekAct p = O.Act <$> peekKey p 0 <*> peekI p 16 <*> peekI p 20 <*> peekByteOff p 24 <*> peekB p 32
{-# INLINE pokeAct #-}
pokeAct :: Ptr Word8 -> O.Act -> IO ()
pokeAct p (O.Act m l h e inline) = do
  fillBytes p 0 40; pokeKey p 0 m
  pokeByteOff p 16 (fromIntegral l :: Int32); pokeByteOff p 20 (fromIntegral h :: Int32)
  pokeByteOff p 24 e; pokeByteOff p 32 (if inline then 1 else 0 :: Word32)

{-# INLINE readView #-}
readView :: Word32 -> Int -> (Ptr Word8 -> IO a) -> IO [a]
readView which stride f = alloca $ \nP -> do
  p <- debugC which nP
  n <- peek nP
  forM [0 .. fromIntegral n-1] $ \i -> f (p `plusPtr` (i*stride))
{-# INLINE peekObj #-}
peekObj :: Ptr Word8 -> IO O.Obj
peekObj p = O.Obj <$> peekByteOff p 0 <*> peekByteOff p 4 <*> peekKey p 8 <*> peekKey p 24
  <*> peekByteOff p 40 <*> peekByteOff p 44 <*> peekByteOff p 48
  <*> peekByteOff p 52 <*> peekByteOff p 56 <*> peekByteOff p 60
  <*> peekByteOff p 64 <*> peekB p 68 <*> peekB p 72 <*> peekB p 76 <*> peekB p 80
{-# INLINE peekState #-}
peekState :: Ptr Word8 -> IO O.State
peekState p = do
  u <- peekKey p 0; l <- peekI p 16; h <- peekI p 20; b <- peekI p 24
  k <- peekByteOff p 28 :: IO Word8; i <- peekByteOff p 29 :: IO Word8
  valid <- peekByteOff p 30 :: IO Word8; f <- peekByteOff p 32
  e <- peekByteOff p 40; t <- peekByteOff p 48
  cached <- peekB p 52
  pure (O.State u l h b (k/=0) (i/=0) (if valid==0 then Nothing else Just f) e t cached)
{-# INLINE peekSpine #-}
peekSpine :: Ptr Word8 -> IO O.Spine
peekSpine p = O.Spine <$> peekByteOff p 0 <*> peekKey p 4 <*> peekByteOff p 20 <*> peekByteOff p 24
{-# INLINE peekSurvivor #-}
peekSurvivor :: Ptr Word8 -> IO O.Survivor
peekSurvivor p = O.Survivor <$> peekKey p 0 <*> peekByteOff p 16 <*> peekI p 20 <*> peekI p 24 <*> peekI p 28
-- EvictMemo is {EvictUuid uuid; int32_t band;} == 20 bytes.
{-# INLINE peekMemo #-}
peekMemo :: Ptr Word8 -> IO (MeshKey,Int)
peekMemo p = (,) <$> peekKey p 0 <*> peekI p 16
{-# INLINE readSnapshot #-}
readSnapshot :: IO O.Snapshot
readSnapshot = do
  objects <- readView 0 84 peekObj
  parents <- readView 1 8 (\p -> (,) <$> peekByteOff p 0 <*> peekByteOff p 4)
  self <- readView 2 4 (\p -> peekByteOff p 0)
  pend <- readView 3 4 (\p -> peekByteOff p 0)
  states <- readView 4 56 peekState
  live <- readView 10 4 (\p -> peekByteOff p 0)
  passes <- readView 11 4 peekPass
  fp <- readView 12 16 (\p -> peekKey p 0)
  attachSet <- map toMeshKey . Set.toList <$> readIORef attachmentMemo
  pure (O.Snapshot objects parents self pend states live (case passes of p:_ -> p; _ -> 0) fp attachSet)
  where peekPass p = fromIntegral <$> (peekByteOff p 0 :: IO Word32)
{-# INLINE selfMemo #-}
selfMemo :: IO (Set.Set Word32)
selfMemo = Set.fromList <$> readView 13 4 (\p -> peekByteOff p 0)

{-# INLINE commitReference #-}
commitReference :: Word64 -> O.Result -> IO [O.Act]
commitReference frame r =
  allocaBytes (length (O.actRows r)*40) $ \ap ->
  allocaBytes (length (O.memoRows r)*20) $ \mp -> do
    sequence_ [pokeAct (ap `plusPtr` (i*40)) a | (i,a) <- zip [0..] (O.actRows r)]
    sequence_ [do pokeKey mp (i*20) m; pokeByteOff mp (i*20+16) (fromIntegral b :: Int32)
              | (i,(m,b)) <- zip [0..] (O.memoRows r)]
    rc <- commitC ap (fromIntegral (length (O.actRows r))) mp (fromIntegral (length (O.memoRows r))) frame
    when (rc/=0) $ ioError (userError "engine_evict_stage_commit failed")
    forM [0 .. length (O.actRows r)-1] $ \i -> peekAct (ap `plusPtr` (i*40))

-- Return the five drift columns with their witnesses; ordered, exact bit comparisons.
{-# INLINE drift #-}
drift :: O.Result -> [Word32] -> [O.Spine] -> [O.Survivor] -> [O.Act] -> (Int,Int,Int,Int) -> (Int,Int,Int,Int,Int)
drift r self spine surv acts cnt =
  (O.setDrift (O.selfRows r) self, O.orderedDrift (map O.spineBits (O.spineRows r)) (map O.spineBits spine)
  ,O.orderedDrift (map O.survivorBits (O.survivorRows r)) (map O.survivorBits surv)
  ,O.orderedDrift (O.actRows r) acts, length [() | (a,b) <- zip (tuple (O.counts r)) (tuple cnt), a/=b])
  where tuple (a,b,c,d)=[a,b,c,d]

{-# INLINE run #-}
run :: O.Config -> Int -> Bool -> Word64 -> O.Input -> IO ([O.Act],(Int,Int,Int,Int),(Int,Int,Int,Int),[Word64])
run cfg applyBudget synthEnabled synthCap input@(O.Input frame x y z root jump) = do
  configure cfg applyBudget synthEnabled synthCap
  allocaBytes 40 $ \ip -> allocaBytes 3976 $ \op -> do
    fillBytes ip 0 40
    pokeByteOff ip 0 frame; pokeByteOff ip 8 x; pokeByteOff ip 12 y; pokeByteOff ip 16 z
    pokeByteOff ip 20 root; pokeByteOff ip 24 (if jump then 1 else 0 :: Word32)
    pokeByteOff ip 28 (if enabled then 0 else 1 :: Word32)
    pokeByteOff ip 32 (if oracle || not enabled then 1 else 0 :: Word32)
    pass <- readIORef passCount
    let sabotage = if not oracle then 0 else if negctl==1 then 2+fromIntegral (pass `mod` 3) else negctl
    pokeByteOff ip 36 sabotage
    rc <- runC ip op
    when (rc/=0) $ ioError (userError "engine_evict_stage_run failed (no empty-list fallback)")
    cnt@(e,s,c,d) <- (,,,) <$> peekI op 0 <*> peekI op 4 <*> peekI op 8 <*> peekI op 12
    sizes <- (,,,) <$> peekI op 16 <*> peekI op 20 <*> peekI op 24 <*> peekI op 28
    spans <- forM [0..7] $ \i -> peekByteOff op (56+i*8)
    acts <- forM [0..d-1] $ \i -> peekAct (op `plusPtr` (120+i*40))
    let (_,_,pn,_) = sizes
    writeIORef pendingCount pn
    hs <- if oracle || not enabled then Just . O.reference cfg input <$> readSnapshot else pure Nothing
    when oracle $ case hs of
      Nothing -> pure ()
      Just r -> do
        self <- readView 5 4 (\p -> peekByteOff p 0)
        spine <- readView 6 28 peekSpine
        -- D8: post-dedup rows. Same stride/peek/bits as the spine view; the only
        -- column that can observe the nearest-instance tie-break polarity.
        near <- readView 14 28 peekSpine
        -- D9/D10/D11: admitted rows, the band memo, and the post-admission pending
        -- set. fold.memo is COMMITTED TO REAL ENGINE STATE (h->lod_band_memo,
        -- evict_stage.cpp:69) and had no drift column at all -- it was written
        -- unverified on every cpp-arm pass. Admission was covered only indirectly.
        adm <- readView 8 28 peekSpine
        memo <- readView 9 20 peekMemo
        pend <- readView 15 4 (\p -> peekByteOff p 0)
        surv <- readView 7 32 peekSurvivor
        passes <- (+1) <$> readIORef passCount
        waitTicks <- peekByteOff op 3960 :: IO Word64
        holdTicks <- peekByteOff op 3968 :: IO Word64
        let (sd,pd,vd,ad,cd)=drift r self spine surv acts cnt
            nd=O.orderedDrift (map O.spineBits (O.nearRows r)) (map O.spineBits near)
            amd=O.orderedDrift (map O.spineBits (O.admitRows r)) (map O.spineBits adm)
            md=O.orderedDrift (O.memoRows r) memo
            pdd=O.orderedDrift (O.pendingRows r) pend
            line="[EVSTAGE] f="++show frame++" passes="++show passes++" mode="++(if enabled then "cpp" else "hs")
              ++" selfD="++show sd++" selfN="++show (length self)
              ++" spineD="++show pd++" spineN="++show (length spine)
              ++" admD="++show amd++" admN="++show (length adm)
              ++" nearD="++show nd++" nearN="++show (length near)
              ++" memoD="++show md++" memoN="++show (length memo)
              ++" pendD="++show pdd++" pendN="++show (length pend)
              ++" survD="++show vd++" survN="++show s++" ties="++show (O.tieCount r)
              ++" actD="++show ad++" act="++show d++" sortTies="++show (O.sortTieCount r)
              ++" cntD="++show cd++" countN=4 exam="++show e++" cand="++show c++" neg="++show sabotage
              ++" reconcileSceneLocks=1 sceneWaitNs="++show waitTicks++" sceneHoldNs="++show holdTicks
              ++" ran=1"
        writeIORef reportLine line
    case hs of
      Just r | not enabled -> do dispatched <- commitReference frame r; pure (dispatched,O.counts r,sizes,spans)
      _ -> pure (acts,cnt,sizes,spans)

{-# INLINE report #-}
report :: Word64 -> IO ()
report frame = when oracle $ do
  passes <- atomicModifyIORef' passCount (\n -> (n+1,n+1))
  s <- atomicModifyIORef' reportLine (\s -> ("",s))
  putStrLn $ if not (null s) then s else
    "[EVSTAGE] f="++show frame++" passes="++show passes++" mode="++(if enabled then "cpp" else "hs")
    ++" selfD=0 selfN=0 spineD=0 spineN=0 admD=0 admN=0 nearD=0 nearN=0 memoD=0 memoN=0 pendD=0 pendN=0"
    ++" survD=0 survN=0 ties=0 actD=0 act=0 sortTies=0"
    ++" cntD=0 countN=0 exam=0 cand=0 neg=0 reconcileSceneLocks=0 sceneWaitNs=0 sceneHoldNs=0 ran=0"
