{-# LANGUAGE ForeignFunctionInterface #-}
-- | VoiceFFI — FFI bindings to libdatachannel for WebRTC transport.
--
-- Provides DTLS-SRTP, ICE, and data channel support for SL voice.
-- When libdatachannel is unavailable, all calls are no-ops guarded
-- by 'voiceFFIAvailable'.
--
-- Button ID range: (none — no GUI here)
module Viewer.VoiceFFI
  ( -- * Feature flag
    voiceFFIAvailable
    -- * Peer connection
  , RtcPeerConnection
  , rtcCreatePeerConnection
  , rtcDeletePeerConnection
  , rtcSetLocalDescription
  , rtcGetLocalDescription
  , rtcSetRemoteDescription
  , rtcAddRemoteCandidate
    -- * Data channel
  , RtcDataChannel
  , rtcCreateDataChannel
  , rtcDeleteDataChannel
  , rtcSendMessage
  , rtcSetMessageCallback
    -- * Track (audio)
  , RtcTrack
  , rtcAddTrack
  , rtcDeleteTrack
    -- * Callbacks
  , RtcStateCallback
  , RtcCandidateCallback
  , RtcMessageCallback
  , rtcSetStateCallback
  , rtcSetGatheringStateCallback
  , rtcSetLocalCandidateCallback
    -- * State types
  , RtcState(..)
  , rtcStateFromInt
  ) where

-- NOTE: When libdatachannel is linked, uncomment these imports:
-- import Foreign.Ptr       (Ptr, FunPtr, nullPtr, freeHaskellFunPtr)
-- import Foreign.C.Types   (CInt(..), CChar)
-- import Foreign.C.String  (CString, withCString, peekCString, newCString)
-- import Foreign.Marshal.Alloc (free)
-- import Data.IORef

-- | Whether the FFI bindings are available at runtime.
-- Currently always False (stub mode) since libdatachannel is not linked.
{-# INLINE voiceFFIAvailable #-}
voiceFFIAvailable :: Bool
voiceFFIAvailable = False

-- ============================================================
-- Opaque types
-- ============================================================

-- | Opaque peer connection handle (int ID in libdatachannel).
newtype RtcPeerConnection = RtcPeerConnection { unRtcPC :: Int }
  deriving (Show, Eq)

-- | Opaque data channel handle.
newtype RtcDataChannel = RtcDataChannel { unRtcDC :: Int }
  deriving (Show, Eq)

-- | Opaque track handle.
newtype RtcTrack = RtcTrack { unRtcTrack :: Int }
  deriving (Show, Eq)

-- ============================================================
-- State enum
-- ============================================================

-- | WebRTC connection states (matches libdatachannel rtcState enum).
data RtcState
  = RtcStateNew
  | RtcStateConnecting
  | RtcStateConnected
  | RtcStateDisconnected
  | RtcStateFailed
  | RtcStateClosed
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Convert C int to RtcState.
{-# INLINE rtcStateFromInt #-}
rtcStateFromInt :: Int -> RtcState
rtcStateFromInt 0 = RtcStateNew
rtcStateFromInt 1 = RtcStateConnecting
rtcStateFromInt 2 = RtcStateConnected
rtcStateFromInt 3 = RtcStateDisconnected
rtcStateFromInt 4 = RtcStateFailed
rtcStateFromInt 5 = RtcStateClosed
rtcStateFromInt _ = RtcStateFailed

-- ============================================================
-- Callback types
-- ============================================================

-- | Callback for state changes: (pc, state) -> IO ()
type RtcStateCallback = RtcPeerConnection -> RtcState -> IO ()

-- | Callback for ICE candidates: (pc, candidate, mid) -> IO ()
type RtcCandidateCallback = RtcPeerConnection -> String -> String -> IO ()

-- | Callback for data channel messages: (dc, message) -> IO ()
type RtcMessageCallback = RtcDataChannel -> String -> IO ()

-- ============================================================
-- Stub implementations (used when libdatachannel is not linked)
-- ============================================================

-- All functions are no-op stubs that return safe defaults.
-- When libdatachannel becomes available, these will be replaced
-- with actual foreign imports.

-- | Create a new peer connection. Returns a stub handle.
{-# INLINE rtcCreatePeerConnection #-}
rtcCreatePeerConnection :: [String] -> IO (Maybe RtcPeerConnection)
rtcCreatePeerConnection _iceServers
  | voiceFFIAvailable = pure Nothing  -- Would call C API
  | otherwise = do
      putStrLn "[VoiceFFI] Stub: rtcCreatePeerConnection (libdatachannel not linked)"
      pure Nothing

-- | Destroy a peer connection.
{-# INLINE rtcDeletePeerConnection #-}
rtcDeletePeerConnection :: RtcPeerConnection -> IO ()
rtcDeletePeerConnection _pc
  | voiceFFIAvailable = pure ()
  | otherwise = putStrLn "[VoiceFFI] Stub: rtcDeletePeerConnection"

-- | Set the local SDP description.
{-# INLINE rtcSetLocalDescription #-}
rtcSetLocalDescription :: RtcPeerConnection -> String -> IO Bool
rtcSetLocalDescription _pc _sdp
  | voiceFFIAvailable = pure False
  | otherwise = do
      putStrLn "[VoiceFFI] Stub: rtcSetLocalDescription"
      pure False

-- | Get the local SDP description after ICE gathering.
{-# INLINE rtcGetLocalDescription #-}
rtcGetLocalDescription :: RtcPeerConnection -> IO (Maybe String)
rtcGetLocalDescription _pc
  | voiceFFIAvailable = pure Nothing
  | otherwise = do
      putStrLn "[VoiceFFI] Stub: rtcGetLocalDescription"
      pure Nothing

-- | Set the remote SDP description (answer from server).
{-# INLINE rtcSetRemoteDescription #-}
rtcSetRemoteDescription :: RtcPeerConnection -> String -> IO Bool
rtcSetRemoteDescription _pc _sdp
  | voiceFFIAvailable = pure False
  | otherwise = do
      putStrLn "[VoiceFFI] Stub: rtcSetRemoteDescription"
      pure False

-- | Add a remote ICE candidate.
{-# INLINE rtcAddRemoteCandidate #-}
rtcAddRemoteCandidate :: RtcPeerConnection -> String -> String -> IO Bool
rtcAddRemoteCandidate _pc _candidate _mid
  | voiceFFIAvailable = pure False
  | otherwise = pure False

-- | Create a data channel on the peer connection.
{-# INLINE rtcCreateDataChannel #-}
rtcCreateDataChannel :: RtcPeerConnection -> String -> IO (Maybe RtcDataChannel)
rtcCreateDataChannel _pc _label
  | voiceFFIAvailable = pure Nothing
  | otherwise = do
      putStrLn "[VoiceFFI] Stub: rtcCreateDataChannel"
      pure Nothing

-- | Destroy a data channel.
{-# INLINE rtcDeleteDataChannel #-}
rtcDeleteDataChannel :: RtcDataChannel -> IO ()
rtcDeleteDataChannel _dc
  | voiceFFIAvailable = pure ()
  | otherwise = pure ()

-- | Send a message on a data channel.
{-# INLINE rtcSendMessage #-}
rtcSendMessage :: RtcDataChannel -> String -> IO Bool
rtcSendMessage _dc _msg
  | voiceFFIAvailable = pure False
  | otherwise = pure False

-- | Set a callback for incoming data channel messages.
{-# INLINE rtcSetMessageCallback #-}
rtcSetMessageCallback :: RtcDataChannel -> RtcMessageCallback -> IO ()
rtcSetMessageCallback _dc _cb
  | voiceFFIAvailable = pure ()
  | otherwise = pure ()

-- | Add an audio track (Opus codec).
{-# INLINE rtcAddTrack #-}
rtcAddTrack :: RtcPeerConnection -> String -> IO (Maybe RtcTrack)
rtcAddTrack _pc _sdpMediaDesc
  | voiceFFIAvailable = pure Nothing
  | otherwise = do
      putStrLn "[VoiceFFI] Stub: rtcAddTrack"
      pure Nothing

-- | Delete an audio track.
{-# INLINE rtcDeleteTrack #-}
rtcDeleteTrack :: RtcTrack -> IO ()
rtcDeleteTrack _track
  | voiceFFIAvailable = pure ()
  | otherwise = pure ()

-- | Set a callback for peer connection state changes.
{-# INLINE rtcSetStateCallback #-}
rtcSetStateCallback :: RtcPeerConnection -> RtcStateCallback -> IO ()
rtcSetStateCallback _pc _cb
  | voiceFFIAvailable = pure ()
  | otherwise = pure ()

-- | Set a callback for ICE gathering state changes.
{-# INLINE rtcSetGatheringStateCallback #-}
rtcSetGatheringStateCallback :: RtcPeerConnection -> (RtcPeerConnection -> Int -> IO ()) -> IO ()
rtcSetGatheringStateCallback _pc _cb
  | voiceFFIAvailable = pure ()
  | otherwise = pure ()

-- | Set a callback for local ICE candidates.
{-# INLINE rtcSetLocalCandidateCallback #-}
rtcSetLocalCandidateCallback :: RtcPeerConnection -> RtcCandidateCallback -> IO ()
rtcSetLocalCandidateCallback _pc _cb
  | voiceFFIAvailable = pure ()
  | otherwise = pure ()
