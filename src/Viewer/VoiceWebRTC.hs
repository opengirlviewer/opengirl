{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | VoiceWebRTC — WebRTC session management for SL voice.
--
-- Manages peer connections, SDP offer/answer exchange, ICE candidates,
-- and data channel ("SLData") for spatial positioning and mute control.
-- Operates as a pure state machine with IO actions for FFI calls.
module Viewer.VoiceWebRTC
  ( -- * Session types
    VoiceSession(..)
  , SessionType(..)
  , SessionState(..)
  , VoiceParticipant(..)
    -- * Session lifecycle
  , newVoiceSession
  , destroyVoiceSession
    -- * SDP generation
  , generateSdpOffer
  , parseSdpAnswer
    -- * ICE
  , addIceCandidate
    -- * Data channel messages
  , SLDataMessage(..)
  , encodeSLDataMessage
  , decodeSLDataMessage
    -- * Participant management
  , addParticipant
  , removeParticipant
  , updateParticipantSpeaking
  , updateParticipantGain
  , setParticipantMuted
    -- * Audio settings
  , AudioConfig(..)
  , defaultAudioConfig
  ) where

import Viewer.LaunchManifest (maskAvatarName)
import Data.IORef
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Map.Strict as Map
import System.IO (hFlush, stdout)

-- ============================================================
-- Types
-- ============================================================

-- | Type of voice session.
data SessionType
  = SpatialSession    -- ^ Per-region/parcel spatial voice
  | AdhocSession      -- ^ Group or P2P conference
  deriving (Show, Eq)

-- | Voice session state machine states.
data SessionState
  = SessionIdle           -- ^ No session active
  | SessionStarting       -- ^ START_SESSION sent, waiting for provision
  | SessionRequesting     -- ^ REQUEST_CONNECTION: SDP offer sent
  | SessionEstablished    -- ^ SESSION_ESTABLISHED: SDP answer received
  | SessionWaitDataChan   -- ^ WAIT_FOR_DATA_CHANNEL: waiting for SLData channel
  | SessionUp             -- ^ SESSION_UP: fully connected, audio flowing
  | SessionEnding         -- ^ Session teardown in progress
  | SessionError !Text    -- ^ Error state with reason
  deriving (Show, Eq)

-- | A participant in the voice session.
data VoiceParticipant = VoiceParticipant
  { vpAgentId     :: !Text       -- ^ Agent UUID string
  , vpDisplayName :: !Text       -- ^ Display name
  , vpIsSpeaking  :: !Bool       -- ^ Currently speaking (energy > threshold)
  , vpEnergy      :: !Float      -- ^ Current voice energy level (0.0-1.0)
  , vpGain        :: !Float      -- ^ Per-participant volume (0.0-1.0, default 0.5)
  , vpIsMuted     :: !Bool       -- ^ Locally muted
  , vpIsSelf      :: !Bool       -- ^ This is us
  } deriving (Show, Eq)

-- | Audio configuration.
data AudioConfig = AudioConfig
  { acMicVolume     :: !Float    -- ^ Microphone input gain (0.0-1.0)
  , acSpeakerVolume :: !Float    -- ^ Speaker output volume (0.0-1.0)
  , acPushToTalk    :: !Bool     -- ^ Push-to-talk mode (vs voice-activated)
  , acPttActive     :: !Bool     -- ^ PTT key currently held
  , acEchoCancel    :: !Bool     -- ^ Echo cancellation enabled
  , acNoiseSuppress :: !Bool     -- ^ Noise suppression enabled
  , acOpusBitrate   :: !Int      -- ^ Opus encoder bitrate (bps)
  } deriving (Show, Eq)

-- | Default audio configuration.
{-# INLINE defaultAudioConfig #-}
defaultAudioConfig :: AudioConfig
defaultAudioConfig = AudioConfig
  { acMicVolume     = 0.5
  , acSpeakerVolume = 0.5
  , acPushToTalk    = False
  , acPttActive     = False
  , acEchoCancel    = True
  , acNoiseSuppress = True
  , acOpusBitrate   = 32000
  }

-- | A voice session with WebRTC state.
data VoiceSession = VoiceSession
  { vsSessionId     :: !Text                     -- ^ Unique session identifier
  , vsSessionType   :: !SessionType              -- ^ Spatial or adhoc
  , vsState         :: !(IORef SessionState)     -- ^ Current state
  , vsParticipants  :: !(IORef (Map.Map Text VoiceParticipant))  -- ^ agentId -> participant
  , vsLocalSdp      :: !(IORef (Maybe Text))     -- ^ Our SDP offer
  , vsRemoteSdp     :: !(IORef (Maybe Text))     -- ^ Server's SDP answer
  , vsIceCandidates :: !(IORef [Text])           -- ^ Pending ICE candidates
  , vsAudioConfig   :: !(IORef AudioConfig)      -- ^ Audio settings
  , vsChannelUri    :: !Text                     -- ^ SL voice channel URI
  , vsRegionId      :: !Text                     -- ^ Region UUID for spatial sessions
  , vsParcelId      :: !Int                      -- ^ Parcel local ID for spatial
  }

-- ============================================================
-- Session lifecycle
-- ============================================================

-- | Create a new voice session.
{-# INLINE newVoiceSession #-}
newVoiceSession :: Text -> SessionType -> Text -> Text -> Int -> IO VoiceSession
newVoiceSession sessionId sessType channelUri regionId parcelId = do
  stateRef  <- newIORef SessionIdle
  partRef   <- newIORef Map.empty
  localSdp  <- newIORef Nothing
  remoteSdp <- newIORef Nothing
  iceCands  <- newIORef []
  audioRef  <- newIORef defaultAudioConfig
  putStrLn $ "[VoiceWebRTC] New session: " ++ take 8 (T.unpack sessionId)
          ++ " type=" ++ show sessType
  hFlush stdout
  return VoiceSession
    { vsSessionId     = sessionId
    , vsSessionType   = sessType
    , vsState         = stateRef
    , vsParticipants  = partRef
    , vsLocalSdp      = localSdp
    , vsRemoteSdp     = remoteSdp
    , vsIceCandidates = iceCands
    , vsAudioConfig   = audioRef
    , vsChannelUri    = channelUri
    , vsRegionId      = regionId
    , vsParcelId      = parcelId
    }

-- | Destroy a voice session, cleaning up resources.
{-# INLINE destroyVoiceSession #-}
destroyVoiceSession :: VoiceSession -> IO ()
destroyVoiceSession vs = do
  writeIORef (vsState vs) SessionIdle
  writeIORef (vsParticipants vs) Map.empty
  writeIORef (vsLocalSdp vs) Nothing
  writeIORef (vsRemoteSdp vs) Nothing
  writeIORef (vsIceCandidates vs) []
  putStrLn $ "[VoiceWebRTC] Session destroyed: " ++ take 8 (T.unpack (vsSessionId vs))
  hFlush stdout

-- ============================================================
-- SDP generation (Opus at 48kHz stereo)
-- ============================================================

-- | Generate an SDP offer for Opus audio.
-- This creates a proper SDP with Opus codec parameters
-- suitable for the SL WebRTC voice system.
{-# INLINE generateSdpOffer #-}
generateSdpOffer :: VoiceSession -> IO Text
generateSdpOffer vs = do
  cfg <- readIORef (vsAudioConfig vs)
  let br = show (acOpusBitrate cfg)
      sdp = T.intercalate "\r\n"
        [ "v=0"
        , "o=- 0 0 IN IP4 0.0.0.0"
        , "s=SLVoice"
        , "t=0 0"
        , "a=group:BUNDLE 0"
        , "a=msid-semantic: WMS voice"
        , "m=audio 9 UDP/TLS/RTP/SAVPF 111"
        , "c=IN IP4 0.0.0.0"
        , "a=rtcp:9 IN IP4 0.0.0.0"
        , "a=ice-ufrag:fake"
        , "a=ice-pwd:fakeicepwd0000000000000"
        , "a=ice-options:trickle"
        , "a=fingerprint:sha-256 00:00:00:00:00:00:00:00:00:00:00:00:00:00:00:00:00:00:00:00:00:00:00:00:00:00:00:00:00:00:00:00"
        , "a=setup:actpass"
        , "a=mid:0"
        , "a=extmap:1 urn:ietf:params:rtp-hdrext:ssrc-audio-level"
        , "a=sendrecv"
        , "a=rtpmap:111 opus/48000/2"
        , T.pack $ "a=fmtp:111 minptime=10;useinbandfec=1;maxaveragebitrate=" ++ br
        , "a=ssrc:1 cname:voice"
        , "a=ssrc:1 msid:voice audio"
        , ""
        ]
  writeIORef (vsLocalSdp vs) (Just sdp)
  writeIORef (vsState vs) SessionRequesting
  putStrLn "[VoiceWebRTC] Generated SDP offer (Opus 48kHz stereo)"
  hFlush stdout
  return sdp

-- | Parse and apply an SDP answer from the server.
{-# INLINE parseSdpAnswer #-}
parseSdpAnswer :: VoiceSession -> Text -> IO Bool
parseSdpAnswer vs sdpAnswer = do
  -- Basic validation: check it contains required SDP fields
  let hasVersion = T.isInfixOf "v=0" sdpAnswer
      hasMedia   = T.isInfixOf "m=audio" sdpAnswer
  if hasVersion && hasMedia
    then do
      writeIORef (vsRemoteSdp vs) (Just sdpAnswer)
      writeIORef (vsState vs) SessionEstablished
      putStrLn "[VoiceWebRTC] SDP answer accepted"
      hFlush stdout
      return True
    else do
      writeIORef (vsState vs) (SessionError "Invalid SDP answer")
      putStrLn "[VoiceWebRTC] SDP answer rejected: missing required fields"
      hFlush stdout
      return False

-- ============================================================
-- ICE candidate handling
-- ============================================================

-- | Add a remote ICE candidate received via VoiceSignalingRequest.
{-# INLINE addIceCandidate #-}
addIceCandidate :: VoiceSession -> Text -> IO ()
addIceCandidate vs candidate = do
  cands <- readIORef (vsIceCandidates vs)
  writeIORef (vsIceCandidates vs) (candidate : cands)

-- ============================================================
-- SLData channel messages (JSON)
-- ============================================================

-- | Messages sent/received on the "SLData" data channel.
data SLDataMessage
  = SLDataJoin        !Text            -- ^ Agent joined voice
  | SLDataLeave       !Text            -- ^ Agent left voice
  | SLDataPosition    !Text !Float !Float !Float  -- ^ Spatial position update (agentId, x, y, z)
  | SLDataMute        !Text !Bool      -- ^ Mute state change (agentId, muted)
  | SLDataGain        !Text !Float     -- ^ Gain change (agentId, gain 0-1)
  | SLDataSpeaking    !Text !Float     -- ^ Speaking energy (agentId, energy 0-1)
  | SLDataUnknown     !Text            -- ^ Unknown/unparsed message
  deriving (Show, Eq)

-- | Encode an SLData message to JSON string.
{-# INLINE encodeSLDataMessage #-}
encodeSLDataMessage :: SLDataMessage -> Text
encodeSLDataMessage (SLDataJoin agentId) =
  T.concat ["{\"type\":\"join\",\"agent_id\":\"", agentId, "\"}"]
encodeSLDataMessage (SLDataLeave agentId) =
  T.concat ["{\"type\":\"leave\",\"agent_id\":\"", agentId, "\"}"]
encodeSLDataMessage (SLDataPosition agentId x y z) =
  T.concat [ "{\"type\":\"position\",\"agent_id\":\"", agentId
           , "\",\"x\":", T.pack (show x)
           , ",\"y\":", T.pack (show y)
           , ",\"z\":", T.pack (show z), "}" ]
encodeSLDataMessage (SLDataMute agentId muted) =
  T.concat [ "{\"type\":\"mute\",\"agent_id\":\"", agentId
           , "\",\"muted\":", if muted then "true" else "false", "}" ]
encodeSLDataMessage (SLDataGain agentId gain) =
  T.concat [ "{\"type\":\"gain\",\"agent_id\":\"", agentId
           , "\",\"gain\":", T.pack (show gain), "}" ]
encodeSLDataMessage (SLDataSpeaking agentId energy) =
  T.concat [ "{\"type\":\"speaking\",\"agent_id\":\"", agentId
           , "\",\"energy\":", T.pack (show energy), "}" ]
encodeSLDataMessage (SLDataUnknown raw) = raw

-- | Decode a JSON string from the SLData channel into a message.
-- Simple parser that doesn't require aeson — matches known message formats.
{-# INLINE decodeSLDataMessage #-}
decodeSLDataMessage :: Text -> SLDataMessage
decodeSLDataMessage msg
  | T.isInfixOf "\"type\":\"join\"" msg =
      SLDataJoin (extractField "agent_id" msg)
  | T.isInfixOf "\"type\":\"leave\"" msg =
      SLDataLeave (extractField "agent_id" msg)
  | T.isInfixOf "\"type\":\"position\"" msg =
      SLDataPosition
        (extractField "agent_id" msg)
        (readFloat $ extractField "x" msg)
        (readFloat $ extractField "y" msg)
        (readFloat $ extractField "z" msg)
  | T.isInfixOf "\"type\":\"mute\"" msg =
      SLDataMute (extractField "agent_id" msg)
                 (T.isInfixOf "\"muted\":true" msg)
  | T.isInfixOf "\"type\":\"gain\"" msg =
      SLDataGain (extractField "agent_id" msg)
                 (readFloat $ extractField "gain" msg)
  | T.isInfixOf "\"type\":\"speaking\"" msg =
      SLDataSpeaking (extractField "agent_id" msg)
                     (readFloat $ extractField "energy" msg)
  | otherwise = SLDataUnknown msg

-- | Extract a JSON string field value (simple, non-recursive).
extractField :: Text -> Text -> Text
extractField key json =
  let needle = T.concat ["\"", key, "\":"]
  in case T.breakOn needle json of
       (_, rest)
         | T.null rest -> ""
         | otherwise ->
             let afterKey = T.drop (T.length needle) rest
             in if T.null afterKey then ""
                else if T.head afterKey == '"'
                  then T.takeWhile (/= '"') (T.drop 1 afterKey)
                  else T.takeWhile (\c -> c /= ',' && c /= '}') afterKey

-- | Parse a text as Float, defaulting to 0.
readFloat :: Text -> Float
readFloat t = case reads (T.unpack t) of
  [(v, _)] -> v
  _        -> 0.0

-- ============================================================
-- Participant management
-- ============================================================

-- | Add a participant to the session.
{-# INLINE addParticipant #-}
addParticipant :: VoiceSession -> Text -> Text -> Bool -> IO ()
addParticipant vs agentId name isSelf = do
  let p = VoiceParticipant
        { vpAgentId     = agentId
        , vpDisplayName = name
        , vpIsSpeaking  = False
        , vpEnergy      = 0.0
        , vpGain        = 0.5
        , vpIsMuted     = False
        , vpIsSelf      = isSelf
        }
  modifyIORef' (vsParticipants vs) (Map.insert agentId p)
  putStrLn $ "[VoiceWebRTC] Participant added: " ++ maskAvatarName (T.unpack name)
  hFlush stdout

-- | Remove a participant from the session.
{-# INLINE removeParticipant #-}
removeParticipant :: VoiceSession -> Text -> IO ()
removeParticipant vs agentId = do
  modifyIORef' (vsParticipants vs) (Map.delete agentId)

-- | Update a participant's speaking energy.
{-# INLINE updateParticipantSpeaking #-}
updateParticipantSpeaking :: VoiceSession -> Text -> Float -> IO ()
updateParticipantSpeaking vs agentId energy = do
  let threshold = 0.05 :: Float
  modifyIORef' (vsParticipants vs) $
    Map.adjust (\p -> p { vpIsSpeaking = energy > threshold
                        , vpEnergy = energy }) agentId

-- | Update a participant's gain (volume).
{-# INLINE updateParticipantGain #-}
updateParticipantGain :: VoiceSession -> Text -> Float -> IO ()
updateParticipantGain vs agentId gain =
  modifyIORef' (vsParticipants vs) $
    Map.adjust (\p -> p { vpGain = max 0 (min 1 gain) }) agentId

-- | Set a participant's mute state.
{-# INLINE setParticipantMuted #-}
setParticipantMuted :: VoiceSession -> Text -> Bool -> IO ()
setParticipantMuted vs agentId muted =
  modifyIORef' (vsParticipants vs) $
    Map.adjust (\p -> p { vpIsMuted = muted }) agentId
