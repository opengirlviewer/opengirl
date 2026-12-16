{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Voice — WebRTC voice signaling state machine for Second Life.
--
-- Implements the SL WebRTC voice protocol:
--   1. POST to ProvisionVoiceAccountRequest cap → get voice server info
--   2. POST SDP offer to VoiceSignalingRequest cap → get SDP answer
--   3. Trickle ICE candidates via VoiceSignalingRequest
--   4. Open "SLData" data channel for spatial/mute/gain messages
--
-- State machine: IDLE → STARTING → REQUESTING → ESTABLISHED
--                     → WAIT_DATA_CHANNEL → UP
--
-- Button ID range: 28000-28099 (voice panel controls)
module Viewer.Voice
  ( -- * Voice manager
    VoiceManager(..)
  , newVoiceManager
    -- * Lifecycle
  , voiceStartSession
  , voiceEndSession
  , voiceIsActive
    -- * State queries
  , voiceGetState
  , voiceGetParticipants
  , voiceGetAudioConfig
    -- * Audio controls
  , voiceSetMicVolume
  , voiceSetSpeakerVolume
  , voiceTogglePushToTalk
  , voiceSetPttActive
  , voiceToggleParticipantMute
  , voiceSetParticipantGain
    -- * Signaling (called by caps/EQG)
  , voiceHandleProvisionResponse
  , voiceHandleSdpAnswer
  , voiceHandleIceCandidate
  , voiceHandleParticipantJoin
  , voiceHandleParticipantLeave
  , voiceHandleSpeakingUpdate
    -- * Cap names
  , voiceProvisionCapName
  , voiceSignalingCapName
    -- * Provision request
  , buildProvisionRequest
  , parseProvisionResponse
  , ProvisionInfo(..)
    -- * Signaling request (SDP)
  , buildSdpOfferRequest
  , buildIceCandidateRequest
  ) where

import Data.IORef
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Map.Strict as Map
import System.IO (hFlush, stdout)

import LLCommon.LLSD
import Viewer.VoiceWebRTC

-- ============================================================
-- Voice Manager
-- ============================================================

-- | Central voice manager holding all voice state.
data VoiceManager = VoiceManager
  { vmSession       :: !(IORef (Maybe VoiceSession))  -- ^ Active voice session
  , vmEnabled       :: !(IORef Bool)                   -- ^ Voice enabled in prefs
  , vmMicMuted      :: !(IORef Bool)                   -- ^ Microphone muted
  , vmMicVolume     :: !(IORef Float)                  -- ^ Mic volume 0-1
  , vmSpeakerVolume :: !(IORef Float)                  -- ^ Speaker volume 0-1
  , vmPushToTalk    :: !(IORef Bool)                   -- ^ PTT mode
  , vmPttActive     :: !(IORef Bool)                   -- ^ PTT key currently held
  , vmVoiceServer   :: !(IORef Text)                   -- ^ Voice server URL
  , vmChannelUri    :: !(IORef Text)                   -- ^ Current voice channel
  , vmLastError     :: !(IORef Text)                   -- ^ Last error message
  }

-- | Create a new voice manager with defaults.
{-# INLINE newVoiceManager #-}
newVoiceManager :: IO VoiceManager
newVoiceManager = do
  sessRef    <- newIORef Nothing
  enabledRef <- newIORef True
  micMuted   <- newIORef False
  micVol     <- newIORef 0.5
  spkVol     <- newIORef 0.5
  pttRef     <- newIORef False
  pttActive  <- newIORef False
  serverRef  <- newIORef ""
  chanRef    <- newIORef ""
  errRef     <- newIORef ""
  putStrLn "[Voice] Voice manager initialized"
  hFlush stdout
  return VoiceManager
    { vmSession       = sessRef
    , vmEnabled       = enabledRef
    , vmMicMuted      = micMuted
    , vmMicVolume     = micVol
    , vmSpeakerVolume = spkVol
    , vmPushToTalk    = pttRef
    , vmPttActive     = pttActive
    , vmVoiceServer   = serverRef
    , vmChannelUri    = chanRef
    , vmLastError     = errRef
    }

-- ============================================================
-- Capability names
-- ============================================================

-- | Capability name for voice account provisioning.
{-# INLINE voiceProvisionCapName #-}
voiceProvisionCapName :: String
voiceProvisionCapName = "ProvisionVoiceAccountRequest"

-- | Capability name for voice signaling (SDP + ICE).
{-# INLINE voiceSignalingCapName #-}
voiceSignalingCapName :: String
voiceSignalingCapName = "VoiceSignalingRequest"

-- ============================================================
-- Session lifecycle
-- ============================================================

-- | Start a voice session for a region/parcel.
-- Caller should POST to ProvisionVoiceAccountRequest cap after this.
{-# INLINE voiceStartSession #-}
voiceStartSession :: VoiceManager -> Text -> Text -> Int -> IO ()
voiceStartSession vm regionId channelUri parcelId = do
  enabled <- readIORef (vmEnabled vm)
  if not enabled
    then do
      putStrLn "[Voice] Voice disabled, not starting session"
      hFlush stdout
    else do
      -- Clean up any existing session
      existing <- readIORef (vmSession vm)
      case existing of
        Just oldSession -> destroyVoiceSession oldSession
        Nothing -> pure ()
      -- Create new session
      sess <- newVoiceSession
                "voice-session-1"
                SpatialSession
                channelUri
                regionId
                parcelId
      writeIORef (vsState sess) SessionStarting
      writeIORef (vmSession vm) (Just sess)
      writeIORef (vmChannelUri vm) channelUri
      putStrLn $ "[Voice] Starting voice session for region " ++ T.unpack regionId
      hFlush stdout

-- | End the current voice session.
{-# INLINE voiceEndSession #-}
voiceEndSession :: VoiceManager -> IO ()
voiceEndSession vm = do
  msess <- readIORef (vmSession vm)
  case msess of
    Nothing -> pure ()
    Just sess -> do
      destroyVoiceSession sess
      writeIORef (vmSession vm) Nothing
      putStrLn "[Voice] Voice session ended"
      hFlush stdout

-- | Check if voice is currently active.
{-# INLINE voiceIsActive #-}
voiceIsActive :: VoiceManager -> IO Bool
voiceIsActive vm = do
  msess <- readIORef (vmSession vm)
  case msess of
    Nothing -> return False
    Just sess -> do
      st <- readIORef (vsState sess)
      return $ st == SessionUp || st == SessionEstablished
                || st == SessionWaitDataChan

-- ============================================================
-- State queries
-- ============================================================

-- | Get the current voice session state.
{-# INLINE voiceGetState #-}
voiceGetState :: VoiceManager -> IO SessionState
voiceGetState vm = do
  msess <- readIORef (vmSession vm)
  case msess of
    Nothing -> return SessionIdle
    Just sess -> readIORef (vsState sess)

-- | Get the list of participants in the current session.
{-# INLINE voiceGetParticipants #-}
voiceGetParticipants :: VoiceManager -> IO [VoiceParticipant]
voiceGetParticipants vm = do
  msess <- readIORef (vmSession vm)
  case msess of
    Nothing -> return []
    Just sess -> do
      parts <- readIORef (vsParticipants sess)
      return (Map.elems parts)

-- | Get the current audio configuration.
{-# INLINE voiceGetAudioConfig #-}
voiceGetAudioConfig :: VoiceManager -> IO AudioConfig
voiceGetAudioConfig vm = do
  msess <- readIORef (vmSession vm)
  case msess of
    Nothing -> return defaultAudioConfig
    Just sess -> readIORef (vsAudioConfig sess)

-- ============================================================
-- Audio controls
-- ============================================================

-- | Set microphone volume (0.0 - 1.0).
{-# INLINE voiceSetMicVolume #-}
voiceSetMicVolume :: VoiceManager -> Float -> IO ()
voiceSetMicVolume vm vol = do
  let clamped = max 0 (min 1 vol)
  writeIORef (vmMicVolume vm) clamped
  msess <- readIORef (vmSession vm)
  case msess of
    Nothing -> pure ()
    Just sess ->
      modifyIORef' (vsAudioConfig sess) (\c -> c { acMicVolume = clamped })

-- | Set speaker volume (0.0 - 1.0).
{-# INLINE voiceSetSpeakerVolume #-}
voiceSetSpeakerVolume :: VoiceManager -> Float -> IO ()
voiceSetSpeakerVolume vm vol = do
  let clamped = max 0 (min 1 vol)
  writeIORef (vmSpeakerVolume vm) clamped
  msess <- readIORef (vmSession vm)
  case msess of
    Nothing -> pure ()
    Just sess ->
      modifyIORef' (vsAudioConfig sess) (\c -> c { acSpeakerVolume = clamped })

-- | Toggle push-to-talk mode.
{-# INLINE voiceTogglePushToTalk #-}
voiceTogglePushToTalk :: VoiceManager -> IO ()
voiceTogglePushToTalk vm = do
  old <- readIORef (vmPushToTalk vm)
  writeIORef (vmPushToTalk vm) (not old)
  msess <- readIORef (vmSession vm)
  case msess of
    Nothing -> pure ()
    Just sess ->
      modifyIORef' (vsAudioConfig sess) (\c -> c { acPushToTalk = not old })
  putStrLn $ "[Voice] Push-to-talk: " ++ if old then "OFF (voice-activated)" else "ON"
  hFlush stdout

-- | Set PTT key state (held/released).
{-# INLINE voiceSetPttActive #-}
voiceSetPttActive :: VoiceManager -> Bool -> IO ()
voiceSetPttActive vm active = do
  writeIORef (vmPttActive vm) active
  msess <- readIORef (vmSession vm)
  case msess of
    Nothing -> pure ()
    Just sess ->
      modifyIORef' (vsAudioConfig sess) (\c -> c { acPttActive = active })

-- | Toggle mute for a specific participant.
{-# INLINE voiceToggleParticipantMute #-}
voiceToggleParticipantMute :: VoiceManager -> Text -> IO ()
voiceToggleParticipantMute vm agentId = do
  msess <- readIORef (vmSession vm)
  case msess of
    Nothing -> pure ()
    Just sess -> do
      parts <- readIORef (vsParticipants sess)
      case Map.lookup agentId parts of
        Nothing -> pure ()
        Just p -> setParticipantMuted sess agentId (not (vpIsMuted p))

-- | Set volume for a specific participant.
{-# INLINE voiceSetParticipantGain #-}
voiceSetParticipantGain :: VoiceManager -> Text -> Float -> IO ()
voiceSetParticipantGain vm agentId gain = do
  msess <- readIORef (vmSession vm)
  case msess of
    Nothing -> pure ()
    Just sess -> updateParticipantGain sess agentId gain

-- ============================================================
-- Signaling handlers (called when caps/EQG responses arrive)
-- ============================================================

-- | Provisioning response data.
data ProvisionInfo = ProvisionInfo
  { piVoiceServer   :: !Text    -- ^ Voice server URL
  , piChannelUri    :: !Text    -- ^ Channel URI
  , piUsername      :: !Text    -- ^ SIP-like username
  , piPassword      :: !Text    -- ^ Auth credential
  } deriving (Show, Eq)

-- | Handle provision response from ProvisionVoiceAccountRequest.
{-# INLINE voiceHandleProvisionResponse #-}
voiceHandleProvisionResponse :: VoiceManager -> ProvisionInfo -> IO ()
voiceHandleProvisionResponse vm prov = do
  writeIORef (vmVoiceServer vm) (piVoiceServer prov)
  msess <- readIORef (vmSession vm)
  case msess of
    Nothing -> putStrLn "[Voice] Provision response but no session"
    Just sess -> do
      st <- readIORef (vsState sess)
      if st == SessionStarting
        then do
          writeIORef (vsState sess) SessionRequesting
          putStrLn $ "[Voice] Provisioned: server=" ++ T.unpack (piVoiceServer prov)
          hFlush stdout
        else putStrLn "[Voice] Provision response in unexpected state"

-- | Handle SDP answer from VoiceSignalingRequest.
{-# INLINE voiceHandleSdpAnswer #-}
voiceHandleSdpAnswer :: VoiceManager -> Text -> IO ()
voiceHandleSdpAnswer vm sdpAnswer = do
  msess <- readIORef (vmSession vm)
  case msess of
    Nothing -> putStrLn "[Voice] SDP answer but no session"
    Just sess -> do
      ok <- parseSdpAnswer sess sdpAnswer
      if ok
        then do
          writeIORef (vsState sess) SessionWaitDataChan
          putStrLn "[Voice] SDP answer applied, waiting for data channel"
          hFlush stdout
        else do
          writeIORef (vmLastError vm) "SDP answer parsing failed"
          putStrLn "[Voice] SDP answer parsing failed"
          hFlush stdout

-- | Handle an ICE candidate from the server.
{-# INLINE voiceHandleIceCandidate #-}
voiceHandleIceCandidate :: VoiceManager -> Text -> IO ()
voiceHandleIceCandidate vm candidate = do
  msess <- readIORef (vmSession vm)
  case msess of
    Nothing -> pure ()
    Just sess -> addIceCandidate sess candidate

-- | Handle a participant joining voice.
{-# INLINE voiceHandleParticipantJoin #-}
voiceHandleParticipantJoin :: VoiceManager -> Text -> Text -> IO ()
voiceHandleParticipantJoin vm agentId name = do
  msess <- readIORef (vmSession vm)
  case msess of
    Nothing -> pure ()
    Just sess -> addParticipant sess agentId name False

-- | Handle a participant leaving voice.
{-# INLINE voiceHandleParticipantLeave #-}
voiceHandleParticipantLeave :: VoiceManager -> Text -> IO ()
voiceHandleParticipantLeave vm agentId = do
  msess <- readIORef (vmSession vm)
  case msess of
    Nothing -> pure ()
    Just sess -> removeParticipant sess agentId

-- | Handle speaking energy update for a participant.
{-# INLINE voiceHandleSpeakingUpdate #-}
voiceHandleSpeakingUpdate :: VoiceManager -> Text -> Float -> IO ()
voiceHandleSpeakingUpdate vm agentId energy = do
  msess <- readIORef (vmSession vm)
  case msess of
    Nothing -> pure ()
    Just sess -> updateParticipantSpeaking sess agentId energy

-- ============================================================
-- LLSD request builders (for caps POSTs)
-- ============================================================

-- | Build LLSD XML body for ProvisionVoiceAccountRequest.
{-# INLINE buildProvisionRequest #-}
buildProvisionRequest :: String
buildProvisionRequest = concat
  [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
  , "<llsd>\n"
  , "  <map>\n"
  , "    <key>voice_server_type</key>\n"
  , "    <string>webrtc</string>\n"
  , "  </map>\n"
  , "</llsd>\n"
  ]

-- | Parse an LLSD provision response.
{-# INLINE parseProvisionResponse #-}
parseProvisionResponse :: LLSD -> Maybe ProvisionInfo
parseProvisionResponse llsd =
  let server  = asString (mapGet "voice_server_url" llsd)
      channel = asString (mapGet "channel_uri" llsd)
      user    = asString (mapGet "username" llsd)
      pass    = asString (mapGet "password" llsd)
  in if null server
       then Nothing
       else Just ProvisionInfo
              { piVoiceServer = T.pack server
              , piChannelUri  = T.pack channel
              , piUsername     = T.pack user
              , piPassword    = T.pack pass
              }

-- | Build LLSD XML body for VoiceSignalingRequest (SDP offer).
{-# INLINE buildSdpOfferRequest #-}
buildSdpOfferRequest :: Text -> Text -> String
buildSdpOfferRequest channelUri sdpOffer = concat
  [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
  , "<llsd>\n"
  , "  <map>\n"
  , "    <key>channel</key>\n"
  , "    <string>", T.unpack channelUri, "</string>\n"
  , "    <key>sdp</key>\n"
  , "    <string>", T.unpack sdpOffer, "</string>\n"
  , "    <key>viewer</key>\n"
  , "    <string>opengirlH</string>\n"
  , "  </map>\n"
  , "</llsd>\n"
  ]

-- | Build LLSD XML body for VoiceSignalingRequest (ICE trickle).
{-# INLINE buildIceCandidateRequest #-}
buildIceCandidateRequest :: Text -> Text -> String
buildIceCandidateRequest channelUri candidate = concat
  [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
  , "<llsd>\n"
  , "  <map>\n"
  , "    <key>channel</key>\n"
  , "    <string>", T.unpack channelUri, "</string>\n"
  , "    <key>candidate</key>\n"
  , "    <string>", T.unpack candidate, "</string>\n"
  , "  </map>\n"
  , "</llsd>\n"
  ]
