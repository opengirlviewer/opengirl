{-# LANGUAGE BangPatterns #-}
-- | Task #26 -- WITNESSES for the chronic collect-staleness class.
--
-- Two incremental collect oracles have been firing continuously for days with
-- no consumer beyond a scalar count:
--
--   * @[CollectInFrustum]@ -- ref-counted delta over the swap's visible set,
--     drift-checked against a from-scratch build every Nth swap. Observed
--     @driftN=3405 deltaSet=3688 fullSet=283@ = 12x STALE EXTRAS.
--   * @[CollectShard]@ INCR oracle -- @under=@ (a live asset MISSING from the
--     request sets) and @acc=@ (missing from the accumulator).
--
-- A count says the sets drift. It does NOT say WHAT they get wrong. This module
-- turns each existing report site into a mechanism witness: it names, per
-- offending UUID, WHICH object contributed it, whether that object is still
-- visible, and whether the CURRENT sources agree with the stored contribution.
-- Those three bits partition the whole hypothesis space of ref-count staleness.
--
-- COST DISCIPLINE (this ships default-ON, so it is cheap by construction):
--   * every classifier below runs ONLY inside an already-rate-limited dump
--     block that itself only runs when the oracle ALREADY reported drift > 0;
--   * every scan is capped ('cdOwnerScanCap') and early-exits once every
--     sampled UUID has a witness;
--   * every printed list is capped at 'cdMaxPerDir' entries per direction;
--   * the CollectShard watch fold is a no-op when the watch set is empty and
--     touches each object exactly once per oracle CYCLE (~480 frames), not
--     once per frame.
--
-- ASCII only -- these lines are grepped out of a plain stdout log.
module Viewer.Frame.CollectDiag
  ( -- * Caps
    cdMaxPerDir
  , cdOwnerScanCap
  , cdMinDumpSecs
    -- * Formatting
  , cdShort
  , cdDistTag
  , cdClassOf
    -- * Sampling
  , cdSample
    -- * [CollectInFrustum] classification
  , cdInvertContrib
  , cdFindOwners
  , cdRenderExtras
  , cdRenderMissing
    -- * [CollectShard] classification
  , cdShardSplit
  , cdRenderShardSample
  , cdWatchStep
  , cdRenderWitness
  ) where

import Data.List (foldl', intercalate)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Word (Word32)
import Numeric (showFFloat)

import LLCommon.UUID (LLUUID, uuidToString, isNull)
import Viewer.SceneTypes (SceneObject(..))
import Viewer.GLTFMaterialCache (GLTFMatEntry, gltfMatTextureUUIDs)

-- ---------------------------------------------------------------------------
-- Caps (mandatory -- every one of these bounds a default-ON print path)
-- ---------------------------------------------------------------------------

-- | Max UUIDs printed per direction (extras / missing) per dump event.
cdMaxPerDir :: Int
cdMaxPerDir = 12
{-# INLINE cdMaxPerDir #-}

-- | Max objects walked when hunting the owner of a sampled UUID. The scan also
-- early-exits as soon as every sampled UUID has a witness, so this only binds
-- the pathological "the missing UUID belongs to nobody" case.
cdOwnerScanCap :: Int
cdOwnerScanCap = 8192
{-# INLINE cdOwnerScanCap #-}

-- | Minimum wall seconds between two DETAILED dumps (suppressed ones are
-- counted and reported on the next dump, so nothing is silently lost).
cdMinDumpSecs :: Double
cdMinDumpSecs = 20.0
{-# INLINE cdMinDumpSecs #-}

-- ---------------------------------------------------------------------------
-- Formatting
-- ---------------------------------------------------------------------------

-- | First 8 hex chars of a UUID -- enough to cross-grep a log line, short
-- enough that 12 of them fit on one line.
cdShort :: LLUUID -> String
cdShort u = take 8 (uuidToString u)
{-# INLINE cdShort #-}

-- | Distance tag from the collect shard's dist map. csDist stores SQUARED
-- camera distance, so this square-roots it. "?" = the UUID has no published
-- distance at all, which is itself a signal (nothing visible references it).
cdDistTag :: Map LLUUID Float -> LLUUID -> String
cdDistTag distMap u = case Map.lookup u distMap of
  Nothing  -> "?"
  Just d2  -> showFFloat (Just 0) (sqrt (max 0 d2)) ""
{-# INLINE cdDistTag #-}

-- | One-char object class: a=avatar, m=mesh, s=sculpt, p=prim.
cdClassOf :: SceneObject -> Char
cdClassOf so
  | soPCode so == 47                 = 'a'
  | soIsSculpt so                    = 's'
  | Just _ <- soMeshID so            = 'm'
  | otherwise                        = 'p'
{-# INLINE cdClassOf #-}

-- ---------------------------------------------------------------------------
-- Sampling
-- ---------------------------------------------------------------------------

-- | Up to n elements of a set (ascending == deterministic across runs, so two
-- consecutive dumps naming the SAME UUIDs is meaningful evidence of a stuck
-- entry rather than churn).
cdSample :: Int -> Set a -> [a]
cdSample n = take n . Set.toAscList
{-# INLINE cdSample #-}

-- ---------------------------------------------------------------------------
-- [CollectInFrustum] -- extras (in the delta set, absent from ground truth)
-- ---------------------------------------------------------------------------

-- | Invert the per-LID contribution map, restricted to the sampled UUIDs.
-- One pass over the contribution map (size = |visible|); the membership test
-- against a <=12-element set is what keeps it cheap.
cdInvertContrib :: Set LLUUID -> Map Word32 [LLUUID] -> Map LLUUID [Word32]
cdInvertContrib sample contrib
  | Set.null sample = Map.empty
  | otherwise = Map.fromListWith (++)
      [ (u, [lid])
      | (lid, us) <- Map.toList contrib
      , u <- us
      , u `Set.member` sample ]
{-# INLINE cdInvertContrib #-}

-- | Bounded owner hunt: which currently-visible object references each sampled
-- UUID according to the CURRENT ground-truth source. Early-exits once every
-- sampled UUID has an owner.
cdFindOwners
  :: Int                              -- ^ scan cap (objects)
  -> Set LLUUID                       -- ^ sampled UUIDs to attribute
  -> (SceneObject -> [LLUUID])        -- ^ ground-truth per-object texture list
  -> [SceneObject]                    -- ^ candidate objects (the visible set)
  -> Map LLUUID Word32
cdFindOwners cap sample texOf = go 0 Map.empty
  where
    want = Set.size sample
    go !n !acc (so:rest)
      | n >= cap          = acc
      | Map.size acc >= want = acc
      | otherwise =
          let !acc' = foldl' (\a u -> if u `Set.member` sample
                                        then Map.insertWith (\_ old -> old) u (soLocalID so) a
                                        else a) acc (texOf so)
          in go (n + 1) acc' rest
    go _ !acc [] = acc
{-# INLINE cdFindOwners #-}

-- | Render the EXTRAS direction: UUIDs the incremental ref-counted set still
-- publishes that the from-scratch ground truth does not.
--
-- Class vocabulary (this is the whole point of the instrument):
--
--   [@noctrb@]  the ref count holds the UUID but NO LID in the contribution map
--               contributes it -> ref-count arithmetic leak (an increment
--               without a matching stored contribution).
--   [@gone:L@]  the contributing LID is no longer in the visible set -> its
--               contribution entry survived a frustum LEAVE (the decrement
--               path missed it).
--   [@srcmis:L@] the LID is visible, the INCREMENTAL source (S4 asset rows)
--               still lists the UUID but the ground-truth boxed source does
--               NOT -> the two sources disagree; the delta is faithfully
--               carrying a UUID the oracle's source says is gone.
--   [@content:L@] the LID is visible and NEITHER current source lists the UUID
--               -> the object's texture set CHANGED while it stayed visible
--               and the delta never re-scanned it (persistent objects are
--               never re-evaluated; see frustTexDeltaApply).
--   [@phantom:L@] the LID is visible and the boxed source DOES list the UUID,
--               so the UUID should have been in the ground-truth set --
--               ground-truth build and contribution map disagree.
cdRenderExtras
  :: Map LLUUID Float                 -- ^ dist map (squared distances)
  -> Set Word32                       -- ^ current visible LIDs
  -> Map Word32 SceneObject           -- ^ current visible objects by LID
  -> (SceneObject -> [LLUUID])        -- ^ boxed (ground-truth) per-object list
  -> (SceneObject -> [LLUUID])        -- ^ incremental-source per-object list
  -> Map LLUUID [Word32]              -- ^ inverted contribution map
  -> [LLUUID]                         -- ^ sampled extras
  -> String
cdRenderExtras distMap curLids curMap boxedOf srcOf inv us =
  intercalate " " (map one us)
  where
    one u = cdShort u ++ "@" ++ cdDistTag distMap u ++ ":" ++ cls u
    cls u = case Map.lookup u inv of
      Nothing        -> "noctrb"
      Just (lid:_)
        | not (lid `Set.member` curLids) -> "gone:" ++ show lid
        | otherwise -> case Map.lookup lid curMap of
            Nothing -> "gone:" ++ show lid
            Just so
              | u `elem` boxedOf so -> "phantom:" ++ show lid ++ [cdClassOf so]
              | u `elem` srcOf so   -> "srcmis:" ++ show lid ++ [cdClassOf so]
              | otherwise           -> "content:" ++ show lid ++ [cdClassOf so]
      Just []        -> "noctrb"

-- | Render the MISSING direction: UUIDs the ground truth has that the
-- incremental set dropped.
--
--   [@enter:L@]   the owning LID ENTERED the visible set on this delta, so the
--                 delta DID scan it -- and its incremental source produced a
--                 different list than the ground-truth source.
--   [@persist:L@] the owning LID was ALREADY visible last swap -> the object
--                 gained the texture while visible and was never re-scanned.
--   [@stored:L@]  the LID's stored contribution DOES contain the UUID, yet the
--                 published ref-count set does not -> decrement leak.
--   [@noowner@]   no visible object within the scan cap references it.
cdRenderMissing
  :: Map LLUUID Float                 -- ^ dist map (squared distances)
  -> Set Word32                       -- ^ LIDs visible on the PREVIOUS swap
  -> Map Word32 SceneObject           -- ^ current visible objects by LID
  -> Map Word32 [LLUUID]              -- ^ CURRENT stored contribution map
  -> Map LLUUID Word32                -- ^ owner index (from cdFindOwners)
  -> [LLUUID]                         -- ^ sampled missing
  -> String
cdRenderMissing distMap prevLids curMap contrib owners us =
  intercalate " " (map one us)
  where
    one u = cdShort u ++ "@" ++ cdDistTag distMap u ++ ":" ++ cls u
    cls u = case Map.lookup u owners of
      Nothing  -> "noowner"
      Just lid ->
        let ktag = case Map.lookup lid curMap of
                     Just so -> [cdClassOf so]
                     Nothing -> "?"
            stored = maybe False (u `elem`) (Map.lookup lid contrib)
        in if stored
             then "stored:" ++ show lid ++ ktag
             else if lid `Set.member` prevLids
                    then "persist:" ++ show lid ++ ktag
                    else "enter:" ++ show lid ++ ktag

-- ---------------------------------------------------------------------------
-- [CollectShard] -- component split + watch-fold attribution
-- ---------------------------------------------------------------------------

-- | Split one drift direction into its four asset components. The existing
-- oracle line SUMS these into a single scalar, which is precisely the
-- information that made the class unactionable: "under=445" cannot tell you
-- whether the mesh request set or the texture request set is the hole.
cdShardSplit :: (Int, Int, Int, Int) -> String
cdShardSplit (t, m, a, s) =
  "tex=" ++ show t ++ " mesh=" ++ show m ++ " mat=" ++ show a ++ " sculpt=" ++ show s
{-# INLINE cdShardSplit #-}

-- | Render a component-tagged UUID sample, capped by the caller. Component
-- codes: t=texture, m=mesh, a=GLTF material asset, s=sculpt, d=dist key.
cdRenderShardSample :: [(Char, LLUUID)] -> String
cdRenderShardSample us = intercalate " " [ k : ':' : cdShort u | (k, u) <- us ]
{-# INLINE cdRenderShardSample #-}

-- | ONE object step of the CollectShard WATCH fold: if this object references
-- any watched UUID, record it as that UUID's witness (first writer wins, so
-- the witness is stable across re-runs). No-op when the watch set is empty.
--
-- Runs inside the sliced oracle's existing per-frame chunk fold, so each
-- object is visited exactly once per oracle CYCLE (~480 frames), not per
-- frame. The membership test is against a <=2*'cdMaxPerDir' element set.
cdWatchStep
  :: Map LLUUID GLTFMatEntry          -- ^ epoch-snapshotted material view
  -> Set LLUUID                       -- ^ watch set (empty = no-op)
  -> Map LLUUID (Word32, Char, Char)  -- ^ uuid -> (lid, obj class, component)
  -> SceneObject
  -> Map LLUUID (Word32, Char, Char)
cdWatchStep gltf watch !acc so
  | Set.null watch = acc
  | otherwise      = foldl' hit acc cands
  where
    !lid  = soLocalID so
    !kls  = cdClassOf so
    mats  = Map.elems (soRenderMaterials so)
    matT  = [ u | m <- mats, Just e <- [Map.lookup m gltf]
                , u <- gltfMatTextureUUIDs e ]
    cands = [ ('t', u) | u <- soTextureIDs so, not (isNull u) ]
         ++ [ ('t', u) | u <- Map.elems (soGLTFOverrides so), not (isNull u) ]
         ++ [ ('t', u) | u <- matT, not (isNull u) ]
         ++ [ ('m', u) | Just u <- [soMeshID so] ]
         ++ [ ('a', u) | u <- mats ]
         ++ [ ('s', u) | soIsSculpt so, Just u <- [soSculptID so] ]
    hit a (comp, u)
      | u `Set.member` watch = Map.insertWith (\_ old -> old) u (lid, kls, comp) a
      | otherwise            = a

-- | Render the watch-fold witnesses: which object in the ground-truth scan
-- actually owns each previously-reported missing UUID. @NOOWNER@ = the whole
-- scene snapshot was folded and nothing referenced it, which would mean the
-- ground-truth set itself carries an entry no object contributes.
cdRenderWitness :: Set LLUUID -> Map LLUUID (Word32, Char, Char) -> String
cdRenderWitness watch wit = intercalate " "
  [ cdShort u ++ "=" ++ tag | u <- Set.toAscList watch
  , let tag = case Map.lookup u wit of
                Just (lid, k, comp) -> show lid ++ [k] ++ "/" ++ [comp]
                Nothing             -> "NOOWNER" ]
