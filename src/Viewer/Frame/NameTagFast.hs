-- | H1 NAMETAG_FAST (lane B; built 2026-09-24 in the R4 bundle 87e9d233, re-landed alone for VISPHASE 2026-09-28 without
-- R4a/AVPROF). The render thread's name-tag build picks its named avatars from the worker's rbVisAvatars (the avatar
-- entries of rbVisible, in order, filtered + spine-forced on the SDB worker = its sole-forcer domain) plus the held
-- rows, instead of walking the ~14k-row 'visible' list every frame.
-- Default ON under VISPHASE; @OPENGIRL_NAMETAG_FAST=0@ = the legacy walk. @OPENGIRL_NAMETAG_ORACLE=1@ runs the legacy
-- walk on the same frame and compares the (lid, name) lists in order ([NAMETAG-ORACLE], every 240 frames; no inputs =
-- REFUSED). @OPENGIRL_NAMETAG_NEGCTL=1@ drops the first selected avatar (the oracle must fire).
-- PIN: the filter runs inside the SDB worker's PIN_SOLE_FORCER domain; the render-side read is PIN_RENDER.
module Viewer.Frame.NameTagFast
  ( nameTagFastOn
  , nameTagOracleOn
  , nameTagNegctl
  , noteNameTagCompare
  , nameTagReport
  ) where

import Control.Monad (when)
import Data.IORef
import Data.Word (Word32)
import System.Environment (lookupEnv)
import System.IO (hFlush, hPutStrLn, stderr, stdout)
import System.IO.Unsafe (unsafePerformIO)

import Viewer.Frame.VisPhase (visPhaseOn)

{-# NOINLINE nameTagFastOn #-}
nameTagFastOn :: Bool
nameTagFastOn = visPhaseOn && unsafePerformIO ((/= Just "0") <$> lookupEnv "OPENGIRL_NAMETAG_FAST")

{-# NOINLINE nameTagOracleOn #-}
nameTagOracleOn :: Bool
nameTagOracleOn = nameTagFastOn && unsafePerformIO ((== Just "1") <$> lookupEnv "OPENGIRL_NAMETAG_ORACLE")

{-# NOINLINE nameTagNegctl #-}
nameTagNegctl :: Bool
nameTagNegctl = nameTagFastOn && unsafePerformIO ((== Just "1") <$> lookupEnv "OPENGIRL_NAMETAG_NEGCTL")

-- name-tag oracle tallies: compares, mismatches, non-empty compares
{-# NOINLINE ntRef #-}
ntRef :: IORef (Int, Int, Int)
ntRef = unsafePerformIO (newIORef (0, 0, 0))

-- | One same-frame compare of the fast named-avatar list against the legacy walk, (lid, name) in order.
noteNameTagCompare :: Int -> [(Word32, String)] -> [(Word32, String)] -> IO ()
noteNameTagCompare frame legacy fast = do
  let ok = legacy == fast
  modifyIORef' ntRef $ \(c, m, n) -> (c + 1, m + (if ok then 0 else 1), n + (if null legacy then 0 else 1))
  when (not ok) $ do
    let msg = "[NAMETAG-ORACLE] MISM f=" ++ show frame ++ " legacy=" ++ show (length legacy) ++ " fast=" ++ show (length fast)
              ++ " firstDiff=" ++ show (take 1 [ (a, b) | (a, b) <- zip (map fst legacy ++ repeat 0) (map fst fast ++ repeat 0), a /= b ])
              ++ (if nameTagNegctl then " (NEGCTL)" else "")
    putStrLn msg >> hFlush stdout
    hPutStrLn stderr msg >> hFlush stderr

-- | The periodic oracle verdict (every 240 frames, oracle legs only).
{-# INLINE nameTagReport #-}
nameTagReport :: Int -> IO ()
nameTagReport frame =
  when (nameTagOracleOn && frame > 0 && frame `mod` 240 == 0) $ do
    (c, m, n) <- readIORef ntRef
    putStrLn $ "[NAMETAG-ORACLE] f=" ++ show frame ++ " cmp=" ++ show c ++ " mism=" ++ show m ++ " nonEmpty=" ++ show n
      ++ " verdict=" ++ (if n == 0 then "REFUSED(no inputs)" else if m == 0 then "PASS" else "MISM")
      ++ (if nameTagNegctl then " negctl=1" else "")
    hFlush stdout
