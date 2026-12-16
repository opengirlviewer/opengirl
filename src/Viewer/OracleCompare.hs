-- | THE blessed oracle float-comparator module (oracle-completeness rule 9).
--
-- Rule 9 (memory/feedback_oracle_completeness_rules_2026-07-12.md): float equality
-- in an oracle comparator must be BIT-EXACT ('castFloatToWord32'), never IEEE
-- @(==)@. IEEE equality is non-reflexive for NaN (@NaN /= NaN@) and conflates
-- -0.0/+0.0 — a NaN-carrying but perfectly-cached value reads as PERMANENT drift.
-- Canonical incident: NEARBYFP driftN=29 (2026-07-12→13) — three fix rounds chased
-- a phantom write-path bug; the 29 lids were NaN-degenerate content objects whose
-- cached and recomputed transforms were byte-identical all along. The codebase had
-- ALREADY solved NaN-compare once (the OpenGirl.hs FRAMEPREP-oracle @eqF@) but the
-- lesson didn't propagate to the newer oracle — hence this module: ONE blessed,
-- documented comparator set so future oracles can't recreate ad-hoc IEEE @(==)@.
--
-- WHICH COMPARATOR:
--
--   * 'eqFloatBits' \/ 'eqVec3Bits' \/ 'eqM44Bits' \/ 'sameTransformBits' — THE
--     DEFAULT for oracle equivalence. True byte-identity: same-bits NaN equal,
--     different NaN payloads differ, +0.0 and -0.0 differ. Use these unless the
--     oracle has a documented reason to want IEEE tolerance.
--
--   * 'eqFloatIEEENaNAware' (+ 'eqVec3IEEENaNAware' \/ 'eqM44IEEENaNAware') — the
--     legacy OpenGirl.hs FRAMEPREP-oracle semantics: IEEE @(==)@ patched to treat
--     any-NaN equal to any-NaN. TRADEOFF: payload-blind NaN equality and -0.0/+0.0
--     conflation. Keep ONLY for oracles that deliberately want IEEE tolerance
--     (e.g. two compute paths that may legally produce -0.0 vs +0.0 or different
--     NaN payloads for the same degenerate input).
module Viewer.OracleCompare
  ( -- * Bit-exact comparators (THE DEFAULT for oracle equivalence)
    eqFloatBits
  , eqVec3Bits
  , eqM44Bits
  , sameTransformBits
    -- * IEEE NaN-aware comparators (legacy tolerance — use only deliberately)
  , eqFloatIEEENaNAware
  , eqVec3IEEENaNAware
  , eqM44IEEENaNAware
    -- * NaN detection
  , tupleHasNaN
  ) where

import GHC.Float (castFloatToWord32)
import Linear (V4(..), M44)
import Viewer.Camera (Vec3)

-- | Bit-exact 'Float' equality via IEEE bit-reinterpret ('castFloatToWord32').
-- Same-bits NaN equal, different NaN payloads differ, +0.0 \/= -0.0. THE DEFAULT
-- for oracle equivalence (true byte-identity).
{-# INLINE eqFloatBits #-}
eqFloatBits :: Float -> Float -> Bool
eqFloatBits a b = castFloatToWord32 a == castFloatToWord32 b

-- | Bit-exact equality of a 'Vec3' (component-wise 'eqFloatBits').
{-# INLINE eqVec3Bits #-}
eqVec3Bits :: Vec3 -> Vec3 -> Bool
eqVec3Bits (ax, ay, az) (bx, by, bz) =
  eqFloatBits ax bx && eqFloatBits ay by && eqFloatBits az bz

-- | Bit-exact equality of an @M44 Float@ (all 16 components via 'eqFloatBits').
{-# INLINE eqM44Bits #-}
eqM44Bits :: M44 Float -> M44 Float -> Bool
eqM44Bits (V4 (V4 a0 a1 a2 a3) (V4 a4 a5 a6 a7) (V4 a8 a9 aa ab) (V4 ac ad ae af))
          (V4 (V4 b0 b1 b2 b3) (V4 b4 b5 b6 b7) (V4 b8 b9 ba bb) (V4 bc bd be bf)) =
  and (zipWith eqFloatBits [a0,a1,a2,a3,a4,a5,a6,a7,a8,a9,aa,ab,ac,ad,ae,af]
                           [b0,b1,b2,b3,b4,b5,b6,b7,b8,b9,ba,bb,bc,bd,be,bf])

-- | BIT-EXACT equality of a resolved transform tuple (M44 + world-center Vec3 +
-- world-radius Float), ignoring the first field (identical record on both
-- sides). This is TRUE byte-identity via IEEE bit-reinterpret (castFloatToWord32),
-- NOT IEEE '(==)'. The [NEARBYFP-ORACLE] claims a "byte-identical" bar, but '(==)'
-- on 'Float' is non-reflexive for NaN (NaN /= NaN) and conflates -0.0/+0.0 — so a
-- transform carrying a NaN component (a degenerate scale or an un-normalized
-- quaternion from a malformed ObjectUpdate — e.g. a seated/physical prim re-sent
-- every frame) is byte-identical between the incremental cache and the from-scratch
-- rebuild yet was flagged as "drift" FOREVER by '(==)'. That is the STABLE-29
-- signature: the write DOES land (both sides resolve the same NaN bits), but '(==)'
-- reports them unequal because NaN /= NaN. Comparing the exact bits fixes the false
-- positive while still catching any genuine bit difference (driftN stays live). See
-- the round-5 write-path-disconnect diagnosis (2026-07-13) and oracle-completeness
-- rule 9 (memory/feedback_oracle_completeness_rules_2026-07-12.md).
{-# INLINE sameTransformBits #-}
sameTransformBits
  :: (a, M44 Float, Vec3, Float)
  -> (a, M44 Float, Vec3, Float)
  -> Bool
sameTransformBits (_, mmA, wcA, wrA) (_, mmB, wcB, wrB) =
  eqM44Bits mmA mmB && eqVec3Bits wcA wcB && eqFloatBits wrA wrB

-- | Legacy IEEE NaN-aware 'Float' equality: @a == b || (isNaN a && isNaN b)@
-- (the original OpenGirl.hs FRAMEPREP-oracle @eqF@ semantics). TRADEOFF vs
-- 'eqFloatBits': payload-blind NaN equality (any NaN == any NaN) and -0.0 == +0.0.
-- Kept ONLY for oracles that deliberately want IEEE tolerance.
{-# INLINE eqFloatIEEENaNAware #-}
eqFloatIEEENaNAware :: Float -> Float -> Bool
eqFloatIEEENaNAware a b = a == b || (isNaN a && isNaN b)

-- | IEEE NaN-aware equality of a 'Vec3' (component-wise 'eqFloatIEEENaNAware').
{-# INLINE eqVec3IEEENaNAware #-}
eqVec3IEEENaNAware :: Vec3 -> Vec3 -> Bool
eqVec3IEEENaNAware (ax, ay, az) (bx, by, bz) =
  eqFloatIEEENaNAware ax bx && eqFloatIEEENaNAware ay by && eqFloatIEEENaNAware az bz

-- | IEEE NaN-aware equality of an @M44 Float@ (all 16 components via
-- 'eqFloatIEEENaNAware').
{-# INLINE eqM44IEEENaNAware #-}
eqM44IEEENaNAware :: M44 Float -> M44 Float -> Bool
eqM44IEEENaNAware (V4 (V4 a0 a1 a2 a3) (V4 a4 a5 a6 a7) (V4 a8 a9 aa ab) (V4 ac ad ae af))
                  (V4 (V4 b0 b1 b2 b3) (V4 b4 b5 b6 b7) (V4 b8 b9 ba bb) (V4 bc bd be bf)) =
  and (zipWith eqFloatIEEENaNAware [a0,a1,a2,a3,a4,a5,a6,a7,a8,a9,aa,ab,ac,ad,ae,af]
                                   [b0,b1,b2,b3,b4,b5,b6,b7,b8,b9,ba,bb,bc,bd,be,bf])

-- | True iff ANY component of a resolved transform tuple (all 16 M44 components,
-- the Vec3 world-center, or the world-radius Float) is IEEE NaN. Used to classify
-- legacy-drift lids as the NaN artifact class (STABLE-29).
{-# INLINE tupleHasNaN #-}
tupleHasNaN :: (a, M44 Float, Vec3, Float) -> Bool
tupleHasNaN (_, V4 (V4 a b c d) (V4 e f g h) (V4 i j k l) (V4 m n o p), (x,y,z), wr) =
  any isNaN [a,b,c,d,e,f,g,h,i,j,k,l,m,n,o,p,x,y,z,wr]
