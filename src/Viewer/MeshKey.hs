-- | 'MeshKey' — the LOD reconciler's map key: an 'LLUUID' re-encoded as two
-- unboxed big-endian 'Word64's, ORDER-IDENTICAL to the 'LLUUID' it came from.
--
-- == Why this module exists (2026-09-08, lodRecon burst-variance rung)
--
-- @lodReconMs@ measures 1.1 ms typical and 6.0 ms on an arrival-burst frame
-- (@lodPresMs@ 1.5 -> 8.3). That cost is __key-comparison cost, not tree shape__:
-- every per-LOD state map in "Viewer.MeshCache" is keyed by 'LLUUID', whose 'Ord'
-- is @compare@ on a 16-byte strict 'BS.ByteString' ("LLCommon.UUID":75-77). One
-- such comparison is a 'Data.ByteString.ForeignPtr' unwrap plus a @memcmp@ foreign
-- call — order ~10x a machine-word compare, and NOT inlinable into the containers
-- descent. One reconcile pass pays one @Map.fromListWith@ insert per in-frustum
-- mesh INSTANCE plus ~five keyed probes per UNIQUE in-frustum mesh; at burst
-- population that is tens of thousands of @memcmp@ calls in a single pass.
--
-- Re-keying those maps to 'MeshKey' replaces each @memcmp@ with at most two
-- inlined 'Word64' comparisons. The conversion is paid ONCE per boundary crossing
-- (O(n)) instead of once per comparison (O(n log n)).
--
-- == THE KEY-ORDER PROOF (this is the correctness argument; read it before editing)
--
-- Let @a@, @b@ be 'LLUUID's whose byte strings are exactly 16 bytes (the invariant
-- every UUID entering these maps satisfies — see \"Totality\" below).
--
--   (1) 'Ord' 'LLUUID' is @compare@ on 'BS.ByteString', which is bytewise
--       lexicographic comparison with each byte read as an UNSIGNED 'Word8'
--       (@memcmp@ semantics); with both operands the same length the length
--       tiebreak never applies.
--
--   (2) @hi@ is bytes 0..7 read big-endian into a 'Word64' and @lo@ is bytes 8..15
--       read big-endian into a 'Word64'. Big-endian means byte 0 of each group is
--       the MOST significant. For fixed-width big-endian encodings of UNSIGNED
--       integers, numeric order and bytewise lexicographic order are the same
--       order — the standard result, and the reason 'Word64' (unsigned) is used
--       here and 'Data.Int.Int64' would be WRONG (a leading byte >= 0x80 would
--       compare as negative and invert the order for exactly half of all UUIDs).
--
--   (3) Therefore @compare hi_a hi_b@ == bytewise compare of bytes 0..7, and when
--       that is 'EQ' (bytes 0..7 identical) @compare lo_a lo_b@ == bytewise
--       compare of bytes 8..15. Composing them lexicographically — which is
--       exactly what 'compare' on 'MeshKey' does — reproduces bytewise
--       lexicographic comparison over all 16 bytes.
--
--   (4) Hence for all 16-byte @a@, @b@:  @compare a b == compare (toMeshKey a) (toMeshKey b)@.
--       'toMeshKey' is also injective on 16-byte UUIDs ('fromMeshKey' is its exact
--       inverse), so it is an ORDER ISOMORPHISM, not merely order-preserving.
--
-- __What (4) buys, mechanically:__ a 'Data.Map' / 'Data.Set' is a function of the
-- key set and the key ORDER alone. An order isomorphism therefore leaves every
-- observable identical:
--
--   * every @Map.lookup@ / @Set.member@ answer (membership is order-independent);
--   * @Map.fromListWith@'s surviving value — its combining function is applied in
--     LIST order (@f new old@), never in key order, so the @d1 <= d2@ nearest-
--     instance tie-break picks the same instance;
--   * @Map.toList@ / @Map.keys@ ASCENDING ORDER, element for element — which is
--     what the reconcile's @survivors@ cons-fold turns into its descending-key
--     output order, which is in turn the STABILITY INPUT to the @sortBy (comparing
--     (tgt > cur, d))@ dispatch ordering. PIN_SEQ(lod-dispatch) is preserved
--     because the order it carries is preserved, not because the sort was touched.
--
-- So the dispatched job list, the inline-swap list, the four @[EVICTSPLIT]@
-- counters and every rendered consequence are unchanged BY CONSTRUCTION. The
-- change is a pure key-representation swap with no policy content.
--
-- Property-checked in "Viewer.Properties" (@meshKey_orderIso@,
-- @meshKey_roundtrip@, @meshKey_highBitBytes@, @meshKey_equalHiDiffersLo@).
--
-- == Totality
--
-- 'toMeshKey' is total. Every 'LLUUID' that reaches the LOD maps is exactly 16
-- bytes (they are built by 'LLCommon.UUID.uuidFromBytes', which REJECTS any other
-- length, or by 'LLCommon.UUID.nullUUID' / 'LLCommon.UUID.uuidFromString' /
-- 'LLCommon.UUID.generateUUID', all of which produce exactly 16). A shorter
-- byte string — which the mesh path cannot produce — is zero-padded on the right
-- so the function still terminates with a defined value; the proof above is
-- claimed only for the 16-byte case, and that is the only case that occurs.
--
-- == Module-extraction discipline
--
-- ZERO-IMPORT-ADJACENT LEAF, deliberately: "Viewer.Properties" must be able to
-- import this without pulling "Viewer.MeshCache" (and therefore
-- @LLImage.OpenJPEG@) into the test binary's link graph — the same constraint
-- documented on "Viewer.RetryBudget". Every export carries @{-# INLINE #-}@ per
-- the CLAUDE.md module-extraction rule (GHC binary-layout sensitivity breaks TP
-- without them).
module Viewer.MeshKey
  ( MeshKey(..)
  , toMeshKey
  , fromMeshKey
  ) where

import Data.Bits (shiftL, shiftR, (.|.))
import Data.Word (Word64)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BSU

import LLCommon.UUID (LLUUID(..))

-- | A 16-byte UUID as (big-endian bytes 0..7, big-endian bytes 8..15).
--
-- Both fields are strict and unpacked, so a 'MeshKey' is two raw machine words in
-- the constructor — no indirection, no pinned buffer, no 'Foreign.ForeignPtr'
-- touch on the comparison path.
data MeshKey = MeshKey {-# UNPACK #-} !Word64 {-# UNPACK #-} !Word64
  deriving (Eq)

-- | Lexicographic on (hi, lo). See the key-order proof in the module header: this
-- IS bytewise unsigned comparison of the underlying 16 bytes, i.e. the identical
-- total order to 'Ord' 'LLUUID'.
--
-- The relational operators are given explicitly (rather than defaulted through
-- 'compare') so the containers descent gets a branch on two 'Word64's with no
-- 'Ordering' box in the way.
instance Ord MeshKey where
  {-# INLINE compare #-}
  compare (MeshKey h1 l1) (MeshKey h2 l2) =
    case compare h1 h2 of
      EQ -> compare l1 l2
      r  -> r
  {-# INLINE (<) #-}
  MeshKey h1 l1 <  MeshKey h2 l2 = h1 < h2 || (h1 == h2 && l1 <  l2)
  {-# INLINE (<=) #-}
  MeshKey h1 l1 <= MeshKey h2 l2 = h1 < h2 || (h1 == h2 && l1 <= l2)
  {-# INLINE (>) #-}
  MeshKey h1 l1 >  MeshKey h2 l2 = h1 > h2 || (h1 == h2 && l1 >  l2)
  {-# INLINE (>=) #-}
  MeshKey h1 l1 >= MeshKey h2 l2 = h1 > h2 || (h1 == h2 && l1 >= l2)

-- | Renders EXACTLY as the 'LLUUID' it encodes (@show = 'LLCommon.UUID.uuidToString'@
-- via 'fromMeshKey'), so a 'MeshKey' that ever reaches a log line produces the same
-- text a UUID would have. No current call site shows one; this exists so that a
-- future one cannot silently change log format.
instance Show MeshKey where
  show = show . fromMeshKey

-- | 16 bytes, big-endian, into (hi, lo). Total (see \"Totality\" in the module
-- header); allocation-free on the 16-byte path.
{-# INLINE toMeshKey #-}
toMeshKey :: LLUUID -> MeshKey
toMeshKey (LLUUID bs)
  | BS.length bs == 16 = MeshKey (be64 bs 0) (be64 bs 8)
  | otherwise          = let p = BS.take 16 (bs `BS.append` BS.replicate 16 0)
                         in MeshKey (be64 p 0) (be64 p 8)

-- | Read 8 bytes at @o@ big-endian. Caller guarantees @BS.length bs >= o + 8@.
{-# INLINE be64 #-}
be64 :: BS.ByteString -> Int -> Word64
be64 bs o =
      (b  o      `shiftL` 56) .|. (b (o + 1) `shiftL` 48)
  .|. (b (o + 2) `shiftL` 40) .|. (b (o + 3) `shiftL` 32)
  .|. (b (o + 4) `shiftL` 24) .|. (b (o + 5) `shiftL` 16)
  .|. (b (o + 6) `shiftL`  8) .|.  b (o + 7)
  where
    b :: Int -> Word64
    b i = fromIntegral (BSU.unsafeIndex bs i)

-- | Exact inverse of 'toMeshKey' on 16-byte UUIDs. Allocates a fresh 16-byte
-- 'BS.ByteString', so it is used only off the per-frame dispatch path (the
-- reconcile carries the original 'LLUUID' alongside its 'MeshKey' rather than
-- reconstructing one).
{-# INLINE fromMeshKey #-}
fromMeshKey :: MeshKey -> LLUUID
fromMeshKey (MeshKey hi lo) = LLUUID (BS.pack (octets hi ++ octets lo))
  where
    octets w = [ fromIntegral (w `shiftR` s) | s <- [56, 48, 40, 32, 24, 16, 8, 0] ]
