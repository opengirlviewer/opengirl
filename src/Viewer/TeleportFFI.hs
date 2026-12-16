{-# LANGUAGE ForeignFunctionInterface #-}
-- | FFI bindings for the C++ teleport state machine.
-- See engine/teleport_handler.h for the C++ side.
module Viewer.TeleportFFI
  ( -- * Phase enum
    tpIdle, tpRequested, tpPending, tpClearing
  , tpReconnecting, tpLoading, tpComplete, tpFailed
    -- * State machine
  , teleportSetRequested
  , teleportSetPending
  , teleportHasPending
  , teleportIsActive
  , teleportGetPhase
  , teleportAdvancePhase
  , teleportClearEngineState
  , teleportReset
    -- * TPMIN readiness probe
  , TpProbe(..)
  , teleportLadderProbe
    -- * TP params
  , teleportGetSimIp
  , teleportGetSimPort
  , teleportGetRegionHandle
  , teleportGetSeedCap
    -- * Diagnostics
  , teleportGetPhaseElapsed
  , teleportGetCount
  ) where

import Foreign.C.Types (CUShort(..), CFloat(..))
import Foreign.C.String (CString, withCString, peekCString)
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Ptr (Ptr)
import Data.Word (Word8, Word16, Word32, Word64)

-- Phase constants (must match TeleportPhase enum in teleport_handler.h)
tpIdle, tpRequested, tpPending, tpClearing :: Word32
tpReconnecting, tpLoading, tpComplete, tpFailed :: Word32
tpIdle         = 0
tpRequested    = 1
tpPending      = 2
tpClearing     = 3
tpReconnecting = 4
tpLoading      = 5
tpComplete     = 6
tpFailed       = 7

-- ================================================================
-- Raw FFI imports
-- ================================================================

foreign import ccall "teleport_set_requested"
  teleportSetRequested :: IO ()

foreign import ccall "teleport_set_pending"
  c_teleport_set_pending :: CString -> CUShort -> Word64 -> CString
                         -> Word8 -> Word32 -> IO ()

foreign import ccall "teleport_has_pending"
  c_teleport_has_pending :: IO Word8

foreign import ccall "teleport_is_active"
  c_teleport_is_active :: IO Word8

foreign import ccall "teleport_get_phase"
  teleportGetPhase :: IO Word32

foreign import ccall "teleport_advance_phase"
  teleportAdvancePhase :: Word32 -> IO ()

foreign import ccall "teleport_clear_engine_state"
  teleportClearEngineState :: IO ()

-- [TPMIN] engine/renderer_c_api.h ladder_tp_probe: out4 = [static, meshOut, meshWanted, meshResolved].
-- PIN_RENDER caller (the TP handover); POD out, no lock.
foreign import ccall unsafe "ladder_tp_probe"
  c_ladder_tp_probe :: Ptr Word32 -> IO ()

foreign import ccall "teleport_get_sim_ip"
  c_teleport_get_sim_ip :: IO CString

foreign import ccall "teleport_get_sim_port"
  c_teleport_get_sim_port :: IO CUShort

foreign import ccall "teleport_get_region_handle"
  teleportGetRegionHandle :: IO Word64

foreign import ccall "teleport_get_seed_cap"
  c_teleport_get_seed_cap :: IO CString

foreign import ccall "teleport_get_phase_elapsed"
  c_teleport_get_phase_elapsed :: IO CFloat

foreign import ccall "teleport_get_count"
  teleportGetCount :: IO Word32

foreign import ccall "teleport_reset"
  teleportReset :: IO ()

-- ================================================================
-- Haskell-friendly wrappers
-- ================================================================

{-# INLINE teleportSetPending #-}
teleportSetPending :: String -> Word16 -> Word64 -> String -> Word8 -> Word32 -> IO ()
teleportSetPending simIp simPort regionHandle seedCap simAccess flags =
  withCString simIp $ \cIp ->
    withCString seedCap $ \cCap ->
      c_teleport_set_pending cIp (fromIntegral simPort) regionHandle
                             cCap simAccess flags

{-# INLINE teleportHasPending #-}
teleportHasPending :: IO Bool
teleportHasPending = (/= 0) <$> c_teleport_has_pending

{-# INLINE teleportIsActive #-}
teleportIsActive :: IO Bool
teleportIsActive = (/= 0) <$> c_teleport_is_active

{-# INLINE teleportGetSimIp #-}
teleportGetSimIp :: IO String
teleportGetSimIp = c_teleport_get_sim_ip >>= peekCString

{-# INLINE teleportGetSimPort #-}
teleportGetSimPort :: IO Word16
teleportGetSimPort = fromIntegral <$> c_teleport_get_sim_port

{-# INLINE teleportGetSeedCap #-}
teleportGetSeedCap :: IO String
teleportGetSeedCap = c_teleport_get_seed_cap >>= peekCString

{-# INLINE teleportGetPhaseElapsed #-}
teleportGetPhaseElapsed :: IO Float
teleportGetPhaseElapsed = realToFrac <$> c_teleport_get_phase_elapsed

-- | [TPMIN] One readiness probe for the teleport screen (Viewer.TeleportSplashPolicy feeds).
-- @tppStatic@ = the ladder load window's static term since this TP; @tppOut@ = in-frustum wanted meshes
-- neither resident nor dropped; @tppWanted@ / @tppResolved@ = the fill's fetched / resolved counts.
data TpProbe = TpProbe
  { tppStatic   :: !Bool
  , tppOut      :: !Word32
  , tppWanted   :: !Word32
  , tppResolved :: !Word32
  } deriving (Eq, Show)

{-# INLINE teleportLadderProbe #-}
teleportLadderProbe :: IO TpProbe
teleportLadderProbe = allocaArray 4 $ \p -> do
  c_ladder_tp_probe p
  vs <- peekArray 4 p
  pure $ case vs of
    [s, o, w, r] -> TpProbe (s /= 0) o w r
    _            -> TpProbe False 0 0 0
