-- | Viewer.ILDelete — whether an InterestList "reset" still sends a DELETE before its POST.
--
-- WHY THE DELETE IS GONE (lane B 2026-09-29, Envy GO): every IL reset was DELETE then
-- POST {mode: default}. Timed per request (diag build ILDIAG, pumpprobe_0929\il*.tstdout):
-- the sim never answers the DELETE. http-client's own 60 s response timeout fired on one
-- host, the front proxy returned "502 Proxy Error" at 30.4 s on the other (the ~30.7 s every
-- TP-IL reset and settle-retry took), and no DELETE succeeded in any observed case. The
-- POST alone answers 200 in 75-400 ms with {mode: default, previous_mode: default}. The
-- startup reset alone cost 61 s of hung world window; without the DELETE the first frame
-- comes ~7 s after launch.
--
-- Default: POST only. OPENGIRL_IL_DELETE=1 restores the old DELETE-then-POST (the
-- control arm of the gate, and an escape hatch).
module Viewer.ILDelete (ilDeleteOn) where

import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)

{-# NOINLINE ilDeleteOn #-}
ilDeleteOn :: Bool
ilDeleteOn = unsafePerformIO ((== Just "1") <$> lookupEnv "OPENGIRL_IL_DELETE")
