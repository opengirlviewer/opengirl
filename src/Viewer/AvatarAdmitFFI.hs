{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE BangPatterns #-}
-- | AV-ADM (lane-HPSCENE 2026-11-19): the engine half of the AVLOAD admit pass's per-root part stats
-- (engine/avatar_admit.h has the contract and row layout). PIN_RENDER: every wrapper is called from
-- 'Viewer.Frame.AvatarResidency.computeAvatarAdmit' on hs-render only; the QC fixture is pure POD.
-- Flags are NOINLINE CAFs; wrappers are INLINE (the "Viewer.EvictStageRun" pattern, CLAUDE.md module rule).
--
-- Default ON; opt-OUT @OPENGIRL_AVADM=0@ = today's Haskell per-part path, byte for byte (the reference arm).
-- The gate-leg diagnostics OPENGIRL_AVADM_ORACLE / OPENGIRL_AVADM_NEGCTL are deleted (git history, last at
-- aab3974dc). The push / stats flags arguments stay (engine API unchanged); production passes 0. The
-- fixture's flags are the QC's sabotage (Viewer.Properties.prop_avadm_rows).
module Viewer.AvatarAdmitFFI
  ( avadmEnabled
  , AvadmRow
  , avadmRowRef
  , avadmPush
  , avadmStats
  , avadmPartBits
  , avadmFixture
  ) where

import qualified Data.ByteString as BS
import qualified Data.Set as Set
import           Data.Word (Word8, Word32)
import           Foreign.Marshal.Alloc (allocaBytes)
import           Foreign.Marshal.Array (allocaArray, peekArray, withArrayLen)
import           Foreign.Ptr (Ptr, castPtr, nullPtr)
import           System.Environment (lookupEnv)
import           System.IO.Unsafe (unsafePerformIO)

import           LLCommon.UUID (LLUUID, uuidBytes)

{-# NOINLINE avadmEnabled #-}
avadmEnabled :: Bool
avadmEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_AVADM"
  pure $! case v of { Just "0" -> False; Just "false" -> False; _ -> True }

-- | (nParts, nRes, inFr, allIn) for one avatar root.
type AvadmRow = (Int, Int, Bool, Bool)

-- | The reference fold: exactly the four per-part expressions of the pre-AV-ADM @mkCand@
-- (AvatarResidency.hs at baa0569a3, :385-:388). The reference arm, the oracle and the QC all use THIS.
{-# INLINE avadmRowRef #-}
avadmRowRef :: Set.Set LLUUID -> Set.Set LLUUID -> [LLUUID] -> AvadmRow
avadmRowRef resolved frustumSet parts =
  let nParts = length parts
      nRes'  = length (filter (`Set.member` resolved) parts)
      inFr   = any (`Set.member` frustumSet) parts
      allIn  = nParts > 0 && all (`Set.member` frustumSet) parts
  in (nParts, nRes', inFr, allIn)

foreign import ccall unsafe "engine_avadm_push"
  c_avadm_push :: Ptr Word32 -> Word32 -> Ptr Word32 -> Ptr Word8 -> Word32 -> Word32 -> IO Word32
foreign import ccall unsafe "engine_avadm_stats"
  c_avadm_stats :: Ptr Word32 -> Word32 -> Word32 -> Ptr Word32 -> IO Word32
foreign import ccall unsafe "engine_avadm_part_bits"
  c_avadm_part_bits :: Ptr Word8 -> Word32 -> Ptr Word8 -> IO Word32
foreign import ccall unsafe "engine_avadm_fixture"
  c_avadm_fixture :: Ptr Word32 -> Word32 -> Ptr Word32 -> Ptr Word8 -> Word32
                  -> Ptr Word32 -> Word32 -> Ptr Word8 -> Word32 -> Ptr Word8 -> Word32
                  -> Word32 -> Ptr Word32 -> IO Word32

-- | Marshal a table (lids strictly ascending, as from a Map / Set) and hand it to @k@.
{-# INLINE withTable #-}
withTable :: [(Word32, [LLUUID])] -> (Ptr Word32 -> Word32 -> Ptr Word32 -> Ptr Word8 -> Word32 -> IO a) -> IO a
withTable rows k =
  withArrayLen (map fst rows) $ \nR pL ->
    withArrayLen (map (fromIntegral . length . snd) rows) $ \_ pC -> do
      let !flat = BS.concat [ uuidBytes u | (_, ps) <- rows, u <- ps ]
          !nP = BS.length flat `div` 16
      BS.useAsCStringLen flat $ \(pP, _) ->
        k pL (fromIntegral nR) pC (castPtr pP) (fromIntegral nP)

{-# INLINE withUuids #-}
withUuids :: [LLUUID] -> (Ptr Word8 -> Word32 -> IO a) -> IO a
withUuids us k = do
  let !flat = BS.concat (map uuidBytes us)
  BS.useAsCStringLen flat $ \(p, len) -> k (castPtr p) (fromIntegral (len `div` 16))

{-# INLINE peekRows #-}
peekRows :: Int -> Ptr Word32 -> IO [AvadmRow]
peekRows n p = do
  ws <- peekArray (4 * n) p
  let go (a:b:c:d:rest) = (fromIntegral a, fromIntegral b, c /= 0, d /= 0) : go rest
      go _ = []
  pure (go ws)

-- | Replace the engine table. Returns the parts stored, or -1 on malformed input (table left empty).
{-# INLINE avadmPush #-}
avadmPush :: [(Word32, [LLUUID])] -> Word32 -> IO Int
avadmPush rows flags = withTable rows $ \pL nR pC pP nP -> do
  r <- c_avadm_push pL nR pC pP nP flags
  pure (if r == maxBound then -1 else fromIntegral r)

-- | One row per requested lid, request order. Also returns the parts tested.
{-# INLINE avadmStats #-}
avadmStats :: [Word32] -> Word32 -> IO ([AvadmRow], Int)
avadmStats [] _ = pure ([], 0)
avadmStats lids flags = withArrayLen lids $ \n pL -> allocaArray (4 * n) $ \out -> do
  t <- c_avadm_stats pL (fromIntegral n) flags out
  rows <- peekRows n out
  pure (rows, fromIntegral t)

-- | bit 0 = resolved, bit 1 = in fp, per uuid, same order. No crossing for an empty list.
{-# INLINE avadmPartBits #-}
avadmPartBits :: [LLUUID] -> IO [Word8]
avadmPartBits [] = pure []
avadmPartBits us = withUuids us $ \p n -> allocaBytes (fromIntegral n) $ \out -> do
  _ <- c_avadm_part_bits p n out
  peekArray (fromIntegral n) out

-- | QC fixture: the production parse + gather + tally over a local table and the given sets.
-- 'Nothing' = the engine refused the table (malformed).
{-# INLINE avadmFixture #-}
avadmFixture :: [(Word32, [LLUUID])] -> [Word32] -> [LLUUID] -> [LLUUID] -> Word32 -> IO (Maybe [AvadmRow])
avadmFixture rows req res fp flags =
  withTable rows $ \pL nR pC pP nP ->
    withArrayLen req $ \nQ pQ ->
      withUuids res $ \pRes nRes ->
        withUuids fp $ \pFp nFp ->
          allocaArray (max 4 (4 * nQ)) $ \out -> do
            r <- c_avadm_fixture pL nR pC pP nP (if nQ == 0 then nullPtr else pQ) (fromIntegral nQ)
                                 pRes nRes pFp nFp flags out
            if r == maxBound then pure Nothing else Just <$> peekRows nQ out
