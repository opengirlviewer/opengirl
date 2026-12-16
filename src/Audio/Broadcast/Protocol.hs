{-# LANGUAGE DeriveGeneric, DeriveAnyClass, OverloadedStrings #-}
-- Private bounded viewer/worker protocol. Never log a Command: Start contains
-- a credential. Public profiles deliberately contain no password.
module Audio.Broadcast.Protocol where
import Data.Aeson
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import qualified Data.ByteString as B
import System.IO
import Control.Exception (throwIO)

data Profile = Profile
  { profileName :: !Text, profileHost :: !Text, profilePort :: !Int
  , profileMount :: !Text, profileUser :: !Text, profileListenerURL :: !Text
  , profileTls :: !Bool, profileProtocol :: !Text
  } deriving (Eq, Show, Generic, ToJSON, FromJSON)
defaultProfile :: Profile
defaultProfile = Profile "New Icecast profile" "" 8000 "/live.mp3" "source" "" False "Icecast"
data Endpoint = Endpoint { kind :: !Text, endpointId :: !Text, name :: !Text }
  deriving (Eq, Show, Generic)
instance ToJSON Endpoint where
  toJSON x = object ["kind" .= kind x, "id" .= endpointId x, "name" .= name x]
instance FromJSON Endpoint where
  parseJSON = withObject "Endpoint" $ \o ->
    Endpoint <$> o .: "kind" <*> o .: "id" <*> o .:? "name" .!= "Audio endpoint"
data Source = Source { sourceKind :: !Text, sourceId :: !Text }
  deriving (Eq, Show, Generic, ToJSON, FromJSON)
data Mix = Mix { micEnabled :: !Bool, micEndpoint :: !Text, micGainDb :: !Double
               , micMuted :: !Bool, sourceGainDb :: !Double }
  deriving (Eq, Show, Generic, ToJSON, FromJSON)
defaultMix :: Mix
defaultMix = Mix False "" (-6) False 0
data Command = Enumerate | Start !Int !Bool !Source !Mix !Profile !Text
             | Stop !Int | SetTitle !Int !Text | SetMix !Int !Mix | ResetClip !Int | Quit
  deriving (Generic, ToJSON, FromJSON)
-- Bool in Start = preview (local capture only). Enumerate never opens capture.
data Meter = Meter { peakL :: !Double, peakR :: !Double, rmsL :: !Double
                   , rmsR :: !Double, clipped :: !Bool }
  deriving (Eq, Show, Generic, ToJSON, FromJSON)
silentMeter :: Meter
silentMeter = Meter 0 0 0 0 False
-- Session health is public worker status: no endpoints, credentials or payloads.
data StreamHealth = StreamHealth
  { sourceFramesCaptured :: !Integer, sourceIdleFrames :: !Integer
  , sourceSilentCapturedFrames :: !Integer, pcmFramesQueued :: !Integer
  , sourcePacketCount :: !Integer, sourceDiscontinuities :: !Integer
  , sourceStartupDiscontinuities :: !Integer, sourceTimestampErrors :: !Integer
  , sourceRateHz :: !Int, sourceChannels :: !Int
  , pcmPeakBytes :: !Int, mp3PeakBytes :: !Int
  } deriving (Eq, Show, Generic, ToJSON, FromJSON)
emptyStreamHealth :: StreamHealth
emptyStreamHealth = StreamHealth 0 0 0 0 0 0 0 0 0 0 0 0
data Snapshot = Snapshot
  { sessionId :: !Int, phaseName :: !Text, elapsedSeconds :: !Int
  , inputMeter :: !Meter, mixMeter :: !Meter
  , bytesSent :: !Integer, fault :: !Text, snapshotHealth :: !StreamHealth
  } deriving (Eq, Show, Generic, ToJSON, FromJSON)
idleSnapshot :: Snapshot
idleSnapshot = Snapshot 0 "Idle" 0 silentMeter silentMeter 0 "" emptyStreamHealth
data Notice = State !Snapshot | Devices !Int ![Endpoint]
            | Audience !Int !(Maybe Int) | TitleResult !Int !Bool
  deriving (Eq, Show, Generic, ToJSON, FromJSON)
active :: Snapshot -> Bool
active s = elem (phaseName s) ["Preparing","Connecting","Live","Preview","Stopping","Uncertain"]
broadcastVisible :: Snapshot -> Bool
broadcastVisible s = elem (phaseName s) ["Preparing","Connecting","Live","Stopping","Uncertain"]
  || (phaseName s=="Failed" && sessionId s>0)
validMix :: Mix -> Bool
validMix m = all (\x -> not (isNaN x || isInfinite x) && x >= -60 && x <= 12)
  [micGainDb m,sourceGainDb m] && (not (micEnabled m) || not (T.null (micEndpoint m)))
-- Checked against our WndProc table. Constrained rebinding cannot steal
-- reserved system chords or existing viewer commands.
hotkeyChoices :: [Text]
hotkeyChoices = ["Alt+D","Alt+Shift+D","Ctrl+Alt+D"]
validHotkey :: Int -> Int
validHotkey n | n >= 0 && n < length hotkeyChoices = n
              | otherwise = 0
hotkeyMatches :: Int -> Int -> Bool -> Bool -> Bool -> Bool
hotkeyMatches choice key ctrl alt shift =
  key == 68 && case validHotkey choice of
    0 -> alt && not ctrl && not shift
    1 -> alt && not ctrl && shift
    _ -> alt && ctrl && not shift
-- At most 64 KiB per private record; EOF is a stop, never a reconnect.
readRecord :: Handle -> IO (Maybe B.ByteString)
readRecord h = go 0 []
  where
    go n chunks
      | n > 65536 = throwIO (userError "DJ protocol record too large")
      | otherwise = do
          b <- B.hGet h 1
          if B.null b then
            if n == 0 then pure Nothing else throwIO (userError "DJ incomplete record")
          else if b == B.singleton 10 then pure (Just (B.concat (reverse chunks)))
          else go (n+1) (b:chunks)

-- A worker version/protocol fault must never make a possibly live broadcast
-- disappear. Invalid meter values are not allowed into native draw geometry.
normaliseSnapshot :: Snapshot -> Snapshot
normaliseSnapshot s
  | elem (phaseName s) ["Idle","Preparing","Connecting","Live","Preview","Stopping","Uncertain","Failed"]
    && elapsedSeconds s>=0 && bytesSent s>=0 && valid (inputMeter s) && valid (mixMeter s)
    && validHealth (snapshotHealth s) = s
  | otherwise = s{phaseName="Uncertain",inputMeter=silentMeter,mixMeter=silentMeter
                  ,fault="Invalid worker status; broadcast may still be active"}
  where
    validHealth h=all (>=0) [sourceFramesCaptured h,sourceIdleFrames h,sourceSilentCapturedFrames h,pcmFramesQueued h,sourcePacketCount h
      ,sourceDiscontinuities h,sourceStartupDiscontinuities h,sourceTimestampErrors h
      ,fromIntegral (sourceRateHz h),fromIntegral (sourceChannels h),fromIntegral (pcmPeakBytes h),fromIntegral (mp3PeakBytes h)]
    valid meter=all (\v->not (isNaN v || isInfinite v) && v>=0 && v<=1)
      [peakL meter,peakR meter,rmsL meter,rmsR meter]
