{-# LANGUAGE BangPatterns #-}
-- | Default-on, read-only instruments for the standing-avatar delivery path.
--
-- This module deliberately does not feed values back into scene insertion.  It
-- preserves the compressed ParentID field-presence distinction that SceneObject
-- cannot represent, and keeps a diagnostic-only per-LID packet history so a
-- bit-clear update can be compared with an earlier/later authoritative parent.
module Viewer.StandingAvatarInstruments
  ( CompressedParentWire(..)
  , CompressedParentObservation(..)
  , CompressedParentCensus(..)
  , inspectCompressedParent
  , noteCompressedParent
  , noteFullParent
  , forgetParentLIDs
  , resetCompressedParentHistory
  , resetCompressedParentDiagnosticsForTest
  , readCompressedParentCensus
  ) where

import Control.Monad (when)
import Data.Bits ((.|.), shiftL, testBit)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.IORef
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import Data.Word (Word8, Word32, Word64)
import Numeric (showHex)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)
import Viewer.LaunchManifest (maskAvatarId, objectKeyForLog)

-- | The four protocol-relevant ParentID representations, plus a fixed-header
-- failure.  @ParentFieldAbsent@ is semantically parent zero on the SL wire, but
-- remains distinct here from an explicitly transmitted zero.
data CompressedParentWire
  = ParentHeaderShort
  | ParentFieldAbsent
  | ParentFieldTruncated
  | ParentFieldExplicit !Word32
  deriving (Eq, Show)

data CompressedParentObservation = CompressedParentObservation
  { cpoBlobBytes   :: !Int
  , cpoLocalID     :: !Word32
  , cpoFullID      :: !ByteString
  , cpoPCode       :: !Word8
  , cpoState       :: !Word8
  , cpoOwnerID     :: !ByteString
  , cpoSpecialCode :: !Word32
  , cpoWire        :: !CompressedParentWire
  } deriving (Eq, Show)

data CompressedParentCensus = CompressedParentCensus
  { cpcBlocks              :: !Word64
  , cpcHeaderShort         :: !Word64
  , cpcFieldAbsent         :: !Word64
  , cpcExplicitZero        :: !Word64
  , cpcExplicitParent      :: !Word64
  , cpcFieldTruncated      :: !Word64
  , cpcAbsentAttachment    :: !Word64
  , cpcAbsentPriorParent   :: !Word64
  , cpcAbsentRecoveredLater :: !Word64
  } deriving (Eq, Show)

zeroCensus :: CompressedParentCensus
zeroCensus = CompressedParentCensus 0 0 0 0 0 0 0 0 0

data LastParent
  = LastKnown !Word32
  | LastFieldAbsent !CompressedParentObservation

data ParentDiagState = ParentDiagState
  { pdsCensus          :: !CompressedParentCensus
  , pdsLastParent      :: !(IntMap.IntMap LastParent)
  , pdsEmittedAbsent   :: !IntSet.IntSet
  , pdsEmittedAbsentPrior :: !IntSet.IntSet
  , pdsEmittedTruncated :: !IntSet.IntSet
  , pdsShortPrinted    :: !Word64
  }

emptyState :: ParentDiagState
emptyState = ParentDiagState zeroCensus IntMap.empty IntSet.empty IntSet.empty
  IntSet.empty 0

{-# NOINLINE parentDiagRef #-}
parentDiagRef :: IORef ParentDiagState
parentDiagRef = unsafePerformIO (newIORef emptyState)

getU32LE :: ByteString -> Int -> Word32
getU32LE bs off =
      fromIntegral (BS.index bs off)
  .|. (fromIntegral (BS.index bs (off + 1)) `shiftL` 8)
  .|. (fromIntegral (BS.index bs (off + 2)) `shiftL` 16)
  .|. (fromIntegral (BS.index bs (off + 3)) `shiftL` 24)

-- | Inspect only the fixed compressed header and the two conditional fields
-- that determine the ParentID offset.  In particular, bit 7 moves ParentID by
-- twelve bytes even when those angular-velocity bytes are truncated; this is
-- the protocol interpretation, not the production parser's fallback offset.
inspectCompressedParent :: ByteString -> CompressedParentObservation
inspectCompressedParent bs
  | BS.length bs < 84 = CompressedParentObservation
      (BS.length bs) 0 BS.empty 0 0 BS.empty 0 ParentHeaderShort
  | otherwise =
      let !lid = getU32LE bs 16
          !pc = BS.index bs 20
          !st = BS.index bs 21
          !spec = getU32LE bs 64
          !parentOff = 84 + if spec `testBit` 7 then 12 else 0
          !wire
            | not (spec `testBit` 5) = ParentFieldAbsent
            | BS.length bs < parentOff + 4 = ParentFieldTruncated
            | otherwise = ParentFieldExplicit (getU32LE bs parentOff)
      in CompressedParentObservation
           (BS.length bs) lid (BS.take 16 bs) pc st
           (BS.take 16 (BS.drop 68 bs)) spec wire

incBase :: CompressedParentCensus -> CompressedParentCensus
incBase c = c { cpcBlocks = cpcBlocks c + 1 }

uuidText :: ByteString -> String
uuidText bs
  | BS.length bs /= 16 = "unknown"
  | otherwise = concat
      [ pad2 (BS.index bs i) ++ if i `elem` [3, 5, 7, 9] then "-" else ""
      | i <- [0 .. 15] ]
  where
    pad2 b = let s = showHex b "" in if length s == 1 then '0' : s else s

-- | The object's key as the run log may show it: a resident's (PCode 47) as av#xxxx, a thing's whole.
fullIDForLog :: CompressedParentObservation -> String
fullIDForLog o = objectKeyForLog (cpoPCode o == 47) (uuidText (cpoFullID o))

recoveryLine :: String -> Word32 -> Word32 -> CompressedParentObservation -> String
recoveryLine src lid parent prior =
  "[COMP-PARENT-RECOVERY] lid=" ++ show lid
    ++ " uuid=" ++ fullIDForLog prior
    ++ " earlierWireParent=0(field-absent)"
    ++ " laterSource=" ++ src
    ++ " laterParent=" ++ show parent

-- | Record one complete outer compressed block before the main parser runs.
-- Returns the observation for tests/callers; production ignores the value.
noteCompressedParent :: ByteString -> IO CompressedParentObservation
noteCompressedParent bs = do
  let !obs = inspectCompressedParent bs
      !lid = cpoLocalID obs
  linesOut <- atomicModifyIORef' parentDiagRef $ \s0 ->
    let !c0 = incBase (pdsCensus s0)
        !old = IntMap.lookup (fromIntegral lid) (pdsLastParent s0)
        recover parent = case old of
          Just (LastFieldAbsent prior) | parent /= 0 ->
            (1, [recoveryLine "compressed-bit-set" lid parent prior])
          _ -> (0, [])
    in case cpoWire obs of
      ParentHeaderShort ->
        let !n = pdsShortPrinted s0 + 1
            !emit = n <= 8 || n `mod` 100 == 0
            !c = c0 { cpcHeaderShort = cpcHeaderShort c0 + 1 }
            !ls = if emit
                    then ["[COMP-PARENT] class=HEADER_SHORT bytes="
                          ++ show (cpoBlobBytes obs) ++ " seen=" ++ show n]
                    else []
        in (s0 { pdsCensus = c, pdsShortPrinted = n }, ls)
      ParentFieldAbsent ->
        let !attachLike = cpoPCode obs == 9 && cpoState obs > 0
            !priorParent = case old of
              Just (LastKnown p) | p /= 0 -> Just p
              _ -> Nothing
            !firstAttach = attachLike &&
              IntSet.notMember (fromIntegral lid) (pdsEmittedAbsent s0)
            !firstPrior = maybe False (const True) priorParent &&
              IntSet.notMember (fromIntegral lid) (pdsEmittedAbsentPrior s0)
            !c = c0
              { cpcFieldAbsent = cpcFieldAbsent c0 + 1
              , cpcAbsentAttachment = cpcAbsentAttachment c0
                  + if attachLike then 1 else 0
              , cpcAbsentPriorParent = cpcAbsentPriorParent c0
                  + maybe 0 (const 1) priorParent
              }
            !hist = IntMap.insert (fromIntegral lid) (LastFieldAbsent obs)
                      (pdsLastParent s0)
            !emitted = if firstAttach
                         then IntSet.insert (fromIntegral lid) (pdsEmittedAbsent s0)
                         else pdsEmittedAbsent s0
            !emittedPrior = if firstPrior
              then IntSet.insert (fromIntegral lid) (pdsEmittedAbsentPrior s0)
              else pdsEmittedAbsentPrior s0
            !ls = if firstAttach || firstPrior then
              [ "[COMP-PARENT] class="
                  ++ (if firstPrior then "ABSENT_AFTER_PARENT" else "ABSENT_ATTACHMENT")
                  ++ " lid=" ++ show lid
                  ++ " uuid=" ++ fullIDForLog obs
                  ++ " pcode=" ++ show (cpoPCode obs)
                  ++ " state=" ++ show (cpoState obs)
                  ++ " wireParent=0(field-absent)"
                  ++ " priorExplicitParent=" ++ maybe "none" show priorParent
                  ++ " ownerAvatarCandidate=" ++ maskAvatarId (uuidText (cpoOwnerID obs))
                  ++ " ownerCandidateIsNotProtocolParent=T" ]
              else []
        in (s0 { pdsCensus = c, pdsLastParent = hist,
                 pdsEmittedAbsent = emitted,
                 pdsEmittedAbsentPrior = emittedPrior }, ls)
      ParentFieldTruncated ->
        let !first = IntSet.notMember (fromIntegral lid) (pdsEmittedTruncated s0)
            !c = c0 { cpcFieldTruncated = cpcFieldTruncated c0 + 1 }
            !emitted = IntSet.insert (fromIntegral lid) (pdsEmittedTruncated s0)
            !ls = if first then
              [ "[COMP-PARENT] class=BITSET_TRUNCATED lid=" ++ show lid
                  ++ " uuid=" ++ fullIDForLog obs
                  ++ " bytes=" ++ show (cpoBlobBytes obs)
                  ++ " specialCode=" ++ show (cpoSpecialCode obs) ]
              else []
        in (s0 { pdsCensus = c, pdsEmittedTruncated = emitted }, ls)
      ParentFieldExplicit parent ->
        let (!recovered, !ls) = recover parent
            !c = c0
              { cpcExplicitZero = cpcExplicitZero c0 + if parent == 0 then 1 else 0
              , cpcExplicitParent = cpcExplicitParent c0 + if parent /= 0 then 1 else 0
              , cpcAbsentRecoveredLater = cpcAbsentRecoveredLater c0 + recovered
              }
            !hist = IntMap.insert (fromIntegral lid) (LastKnown parent)
                      (pdsLastParent s0)
        in (s0 { pdsCensus = c, pdsLastParent = hist }, ls)
  mapM_ putStrLn linesOut
  when (not (null linesOut)) (hFlush stdout)
  pure obs

-- | Full ObjectUpdate carries a fixed ParentID field, so it is an authoritative
-- packet-history witness for a preceding bit-clear compressed interpretation.
noteFullParent :: Word32 -> Word32 -> IO ()
noteFullParent lid parent = do
  linesOut <- atomicModifyIORef' parentDiagRef $ \s0 ->
    let !old = IntMap.lookup (fromIntegral lid) (pdsLastParent s0)
        (!recovered, !ls) = case old of
          Just (LastFieldAbsent prior) | parent /= 0 ->
            (1, [recoveryLine "full" lid parent prior])
          _ -> (0, [])
        !c0 = pdsCensus s0
        !c = c0 { cpcAbsentRecoveredLater =
                    cpcAbsentRecoveredLater c0 + recovered }
        !hist = IntMap.insert (fromIntegral lid) (LastKnown parent)
                  (pdsLastParent s0)
    in (s0 { pdsCensus = c, pdsLastParent = hist }, ls)
  mapM_ putStrLn linesOut
  when (not (null linesOut)) (hFlush stdout)

-- | KillObject retires diagnostic history so local-ID reuse cannot manufacture
-- a false prior-parent recovery inside one region epoch.
forgetParentLIDs :: [Word32] -> IO ()
forgetParentLIDs lids = atomicModifyIORef' parentDiagRef $ \s0 ->
  let ks = map fromIntegral lids
      !hist = foldr IntMap.delete (pdsLastParent s0) ks
      !absent = foldr IntSet.delete (pdsEmittedAbsent s0) ks
      !prior = foldr IntSet.delete (pdsEmittedAbsentPrior s0) ks
      !trunc = foldr IntSet.delete (pdsEmittedTruncated s0) ks
  in (s0 { pdsLastParent = hist, pdsEmittedAbsent = absent,
           pdsEmittedAbsentPrior = prior,
           pdsEmittedTruncated = trunc }, ())

-- | Region-local LIDs collide across teleports.  Keep cumulative counters for
-- the session artifact, but clear history/dedup identity at the epoch boundary.
resetCompressedParentHistory :: IO ()
resetCompressedParentHistory = atomicModifyIORef' parentDiagRef $ \s ->
  (s { pdsLastParent = IntMap.empty, pdsEmittedAbsent = IntSet.empty,
       pdsEmittedAbsentPrior = IntSet.empty,
       pdsEmittedTruncated = IntSet.empty }, ())

readCompressedParentCensus :: IO CompressedParentCensus
readCompressedParentCensus = pdsCensus <$> readIORef parentDiagRef

-- | Forced-case isolation only; production never calls this.
resetCompressedParentDiagnosticsForTest :: IO ()
resetCompressedParentDiagnosticsForTest = writeIORef parentDiagRef emptyState
