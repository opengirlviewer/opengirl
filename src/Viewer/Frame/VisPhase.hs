-- | VISPHASE umbrella (lane B, 2026-09-28; P/_SCOPE_CPU_NEXT_CHUNK_2026-09-27.md): the visible-set phase in C++ as one
-- chunk = VISCORE (visible-set algebra) + STAMP (engine mesh stamps) + H1 NAMETAG_FAST (worker-filtered name-tag rows)
-- + the draw-list delta build (defaults to VISCORE). Default ON; @OPENGIRL_VISPHASE=0@ turns the whole chunk off (=
-- the Monday integration's path exactly). The per-part opt-outs stay for isolating a failure:
-- @OPENGIRL_VISCORE=0@, @OPENGIRL_STAMP=0@, @OPENGIRL_NAMETAG_FAST=0@, @OPENGIRL_DRAWLIST_DELTA=0@.
module Viewer.Frame.VisPhase
  ( visPhaseOn
  ) where

import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)

{-# NOINLINE visPhaseOn #-}
visPhaseOn :: Bool
visPhaseOn = unsafePerformIO $ (/= Just "0") <$> lookupEnv "OPENGIRL_VISPHASE"
