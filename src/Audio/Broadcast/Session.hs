-- | Pure broadcast lifecycle. Effects belong to ONE dedicated worker owner.
-- The driver must feed ResourcesClosed only when all owned resources are gone.
-- Reconnect requires closure first and gets a new generation, including encoder
-- and queues. Incoming parcel playback respawn never starts this controller.
module Audio.Broadcast.Session
  ( Session, Generation, Phase(..), Fault(..), Event(..), Effect(..)
  , initialSession, phase, generation, wantsBroadcast, lastFault
  , begin, stop, advance, StartError(..)
  ) where

type Generation = Integer
data Phase = Idle | Preparing | Connecting | Authenticating | Broadcasting
           | Stopping | Reconnecting | Failed deriving (Eq, Show)
data Fault = SourceLost | EncoderFailed | AuthenticationRejected | MountBusy
           | NetworkLost | NetworkTimeout | WorkerLost | ProtocolRejected
           | CleanupFailed deriving (Eq, Show)
data StartError = AlreadyActive deriving (Eq, Show)

data Session = Session
  { phase :: !Phase
  , generation :: !Generation
  , wantsBroadcast :: !Bool
  , lastFault :: !(Maybe Fault)
  , accepted :: !Bool
  , retryAfterClose :: !Bool
  } deriving (Eq, Show)

data Event = PipelineReady | SocketConnected | StreamAccepted | AudioWritten !Int
           | FailedWith !Fault | ResourcesClosed | RetryDue
  deriving (Eq, Show)
data Effect = Prepare !Generation | Connect !Generation | Authenticate !Generation
            | CloseResources !Generation | ScheduleRetry !Generation
  deriving (Eq, Show)

initialSession :: Session
initialSession = Session Idle 0 False Nothing False False

begin :: Session -> Either StartError (Session, [Effect])
begin s
  | elem (phase s) [Idle, Failed] =
      let g = generation s + 1
      in Right (Session Preparing g True Nothing False False, [Prepare g])
  | otherwise = Left AlreadyActive

stop :: Session -> (Session, [Effect])
stop s
  | elem (phase s) [Idle, Failed, Reconnecting] =
      (s {phase=Idle, wantsBroadcast=False, retryAfterClose=False, accepted=False}, [])
  | phase s == Stopping =
      (s {wantsBroadcast=False, retryAfterClose=False}, [])
  | otherwise =
      (s {phase=Stopping, wantsBroadcast=False, retryAfterClose=False, accepted=False},
       [CloseResources (generation s)])

advance :: Generation -> Event -> Session -> (Session, [Effect])
advance g ev s
  | g /= generation s = (s, []) -- stale worker/socket/timer, including late STOP
  | otherwise = case (phase s, ev) of
      (Preparing, PipelineReady) -> move Connecting [Connect g]
      (Connecting, SocketConnected) -> move Authenticating [Authenticate g]
      (Authenticating, StreamAccepted) -> (s {accepted=True}, [])
      (Authenticating, AudioWritten n)
        | accepted s && n > 0 -> move Broadcasting []
      (Broadcasting, AudioWritten _) -> (s, [])
      (Stopping, ResourcesClosed)
        | retryAfterClose s && wantsBroadcast s ->
            (s {phase=Reconnecting, accepted=False}, [ScheduleRetry g])
        | wantsBroadcast s -> move Failed []
        | otherwise -> move Idle []
      (Reconnecting, RetryDue)
        | wantsBroadcast s ->
            let next = g + 1
            in (Session Preparing next True Nothing False False, [Prepare next])
      (_, FailedWith f)
        | elem (phase s) [Preparing,Connecting,Authenticating,Broadcasting] ->
            (s {phase=Stopping, accepted=False, lastFault=Just f,
                retryAfterClose=retryable f}, [CloseResources g])
      -- Cleanup failure cannot be waved away by a delayed close event.
      (Stopping, FailedWith _) ->
            (s {lastFault=Just CleanupFailed, retryAfterClose=False}, [])
      _ -> (s, [])
  where move p effects = (s {phase=p}, effects)

retryable :: Fault -> Bool
retryable NetworkLost = True
retryable NetworkTimeout = True
retryable _ = False
