-- | MESH RE-DRIVE (2026-08-16) — the PURE half of the asset retry budgets.
--
-- Why this is its own module and not three helpers inside the caches that use
-- them: these are the functions that decide whether a failed asset is retried
-- FOREVER-BUT-RARELY (correct) or eventually NEVER (the defect the whole re-drive
-- branch exists to kill, `_R9_LEDGER_ANALYSIS_2026-08-16.md`). They therefore have
-- to be QuickCheck-able from "Viewer.Properties", and "Viewer.Properties" cannot
-- import "Viewer.SculptCache" — that drags LLImage.OpenJPEG into the test-suite
-- link, where two @opj_*@ symbols are missing from the linked openjp2 import lib.
-- A leaf module with ZERO imports keeps ONE authority for each rule (no
-- wrong-copy-at-birth) and keeps the test binary's link graph unchanged.
--
-- "Viewer.MeshCache" and "Viewer.SculptCache" re-export from here, so every call
-- site keeps its existing import.
--
-- All exports carry @{-# INLINE #-}@ per the CLAUDE.md module-extraction rule
-- (GHC binary-layout sensitivity breaks TP without them).
module Viewer.RetryBudget
  ( meshRedrivePeriod
  , meshRedriveBatch
  , meshRedriveMaxBackoff
  , meshRedriveBackoffFrames
  , sculptRetryBackoffFrames
  , meshDecodeReasonIsTerminal
  , meshDecodeReasonIsBadBytes
  ) where

import Data.Int (Int32)

-- | Mesh re-drive sweep cadence in frames. Matches '[ANIMREDRIVE]' exactly
-- (OpenGirl.hs:14366, mod-30) — ~0.5s at 60fps, so a heal lands well inside the
-- "heals within a second" bar, and a pass costs four engine snapshots plus a
-- bounded fold ONCE every 30 frames.
{-# INLINE meshRedrivePeriod #-}
meshRedrivePeriod :: Int
meshRedrivePeriod = 30

-- | Meshes healed per firing pass. Matches '[ANIMREDRIVE]'s @take 8@ and the
-- 8-worker fetch pool: one pass can saturate the pool exactly once, so the sweep
-- can never out-run the Linden 8-concurrency ceiling or starve normal streaming.
{-# INLINE meshRedriveBatch #-}
meshRedriveBatch :: Int
meshRedriveBatch = 8

-- | Mesh backoff ceiling in frames (~30s at 60fps). Deliberately a CEILING and not
-- a retry CAP: capping the NUMBER of re-drives would reintroduce the exact defect
-- this branch kills. A mesh that keeps failing is retried forever, just rarely —
-- one fetch per ~30s is free, permanence is not.
{-# INLINE meshRedriveMaxBackoff #-}
meshRedriveMaxBackoff :: Int
meshRedriveMaxBackoff = 1800

-- | Per-uuid mesh re-drive backoff: frames to wait after the @n@-th re-drive of a
-- uuid before it is eligible again. Doubles from the sweep period and saturates at
-- 'meshRedriveMaxBackoff' (30f, 60, 120, 240, 480, 960, 1800, 1800, ...).
{-# INLINE meshRedriveBackoffFrames #-}
meshRedriveBackoffFrames :: Int -> Int
meshRedriveBackoffFrames n
  | n <= 0    = meshRedrivePeriod
  | otherwise = min meshRedriveMaxBackoff
                    (meshRedrivePeriod * (2 ^ min (20 :: Int) n))

-- | Sculpt 'CEFailed'-expiry backoff: frames to wait after the @n@-th sculpt
-- failure before the key is re-requested. 180f (~3s at 60fps) doubling to a 3600f
-- (~60s) ceiling. Faster first retry than the mesh sweep because the dominant
-- sculpt failure is a momentary 'rendererCreateBuffer' refusal under atlas
-- pressure, which typically clears in seconds. Same CEILING-not-CAP shape.
{-# INLINE sculptRetryBackoffFrames #-}
sculptRetryBackoffFrames :: Int -> Int
sculptRetryBackoffFrames n
  | n <= 0    = 180
  | otherwise = min 3600 (180 * (2 ^ min (20 :: Int) (n - 1)))

-- | The engine decode-failure reasons that are GENUINELY terminal.
-- @engine/mesh_decode.cpp:890@ documents them verbatim: /"Stage granularity:
-- 10=header, 11=skin, 12=no decodable LOD, 13=merge-guard overflow on every LOD
-- (all terminal classes)"/ — those are bad BYTES and a re-fetch cannot help.
--
-- Everything else must NOT be terminal. Reason 2 is atlas capacity (already had
-- its own requeue+backoff). Reason 1 is @g_cpuDecodeFailStage == 0@, i.e. the
-- stage was never set — an UNCLASSIFIED failure such as a truncated body. Reason 3
-- is @mesh_buffers_create_impl@ returning null AFTER both GPU buffers allocated
-- fine — a struct-alloc/resource-state failure. Before the 2026-08-16 narrowing a
-- single one of those killed the mesh for the entire process.
{-# INLINE meshDecodeReasonIsTerminal #-}
meshDecodeReasonIsTerminal :: Int32 -> Bool
meshDecodeReasonIsTerminal r = r == 10 || r == 11 || r == 12 || r == 13

-- | The mesh's bytes are bad: header (10), skin (11), no level that decodes (12). Not 13 (too big for the engine), 2 (no
-- room in the atlas) and 3 (no memory): there the cached file is good and stays.
{-# INLINE meshDecodeReasonIsBadBytes #-}
meshDecodeReasonIsBadBytes :: Int32 -> Bool
meshDecodeReasonIsBadBytes r = r >= 10 && r <= 12
