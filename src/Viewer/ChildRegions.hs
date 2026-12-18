{-# LANGUAGE ScopedTypeVariables #-}
module Viewer.ChildRegions (startChildRegions) where
import Viewer.ChildScene
import Viewer.ChildRegionState
import LLMessage.ChildRegionOffer
import LLMessage.ChildRegionWire
import LLMessage.ChildRegionSend
import LLMessage.ChildRegionCapture
import LLCommon.LLSD
import LLCommon.LLSDSerialize(serializeBinary,deserialize)
import LLCommon.UUID
import Viewer.UdpCircuit
import Viewer.SceneTypes
import Viewer.TextureEntry(parseTextureEntryWithIDs)
import Viewer.ChildRegionHTTP(runChildEQ,childEQFailureReason)
import qualified Viewer.NetworkCapture as Cap
import qualified Viewer.NetworkReplay as Replay
import qualified Viewer.ReplaySocket as N
import qualified Viewer.ReplaySocketByteString as NB
import qualified Viewer.ReplayHttpClient as H
import qualified Network.HTTP.Client.TLS as TLS
import qualified Data.ByteString as B
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Viewer.SessionDeath as SD
import Data.Maybe(isJust)
import Data.IORef
import Data.Word
import Data.Bits
import Control.Concurrent
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import GHC.Clock(getMonotonicTimeNSec)
import System.Timeout(timeout)
import System.Environment(lookupEnv)
import Text.Read(readMaybe)

data Child=Child !Lease !(IORef Bool) !(MVar (Maybe String)) !(MVar ()) !(MVar ThreadId)
-- The home binding is mutable because a teleport replaces it. The last three refs
-- are, in order: the admission epoch (bumped on every re-home so no old lease can
-- be revalidated), and the circuit's region-entry generation this binding was
-- armed at (so a re-arm waits for a genuinely NEW region entry).
data Manager=Manager !ChildScene !UdpConfig !(IORef Word64) !(IORef N.Socket) !(IORef (M.Map Word64 Child))
                     !(IORef B.ByteString) !(IORef Bool) !H.Manager !(IORef (M.Map Endpoint (Word64,String)))
                     !(IORef Word64) !(IORef Word64) !(IORef (M.Map Word64 Word64))
-- The last ref: per neighbour-region handle, when a dead child of it was last RE-admitted (monotonic ns). Reset
-- on every re-home. See the EnableSimulator case in liveEvent.
type Binding=(Word64,Word64,N.Socket)
failIO=ioError.userError
record home lease action payload=Cap.captureEqgEvent childRecordName(encodeChildRecord(ChildRecord home lease action payload))

-- Neighbour (child) regions are ON by default; OPENGIRL_CHILD_REGIONS=0 opts out.
-- One home binding is live at a time. When the home ends -- teleport, reconnect,
-- circuit reset -- every child it carried is dropped (receivers stopped, leases
-- retired, objects removed from the native scene) and the manager re-arms on the
-- new home, so an old seed, local ID or queued callback can never become current
-- again: the admission epoch is bumped past it.
startChildRegions :: H.Manager -> UdpConfig -> Word64 -> IO (IO ())
startChildRegions _homeHTTP cfg home=do
 disabled<-(==Just "0") <$> lookupEnv "OPENGIRL_CHILD_REGIONS"
 replayMode<-Replay.isReplayActive
 configured<-if replayMode then lookupEnv "OPENGIRL_CHILD_HOME_HANDLE" else pure Nothing
 -- A replay can only bind to the home handle its capture was taken under. When a
 -- replay does not name one, child regions stay out of that run rather than
 -- aborting it -- otherwise every bench replay would fail to start.
 let replayHome=configured >>= readMaybe :: Maybe Word64
 if disabled || (replayMode && maybe True (==0) replayHome) then pure(pure()) else do
  let selectedHome=if replayMode then maybe home id replayHome else home
  -- Child long polls never occupy the home EQ or asset-loader manager.
  http<-H.newManager TLS.tlsManagerSettings {H.managerConnCount=8}
  scene<-newChildScene 1 selectedHome (ucPrimLights cfg) `onException` H.closeManager http
  socket<-readIORef(ucSocketRef cfg)
  homeRef<-newIORef selectedHome
  sockRef<-newIORef socket
  epochRef<-newIORef (1::Word64)
  armedGen<-regionEntryGen>>=newIORef
  children<-newIORef M.empty
  camera<-newIORef B.empty
  active<-newIORef True
  seeds<-newIORef M.empty
  readmits<-newIORef M.empty
  let manager=Manager scene cfg homeRef sockRef children camera active http seeds epochRef armedGen readmits
  commands<-newTBQueueIO 128
  -- Capture the active initial-home binding in this closure. The manager also
  -- checks the actual socket and circuit state before consuming each command.
  writeIORef(ucChildEvent cfg) $ \name value->do
   okay<-readIORef active
   when okay $ do
    replay<-Replay.isReplayActive
    if replay then replayEvent manager name value else do
     inserted<-atomically $ do
      full<-isFullTBQueue commands
      if full then pure False else writeTBQueue commands(name,value)>>pure True
     unless inserted $ writeIORef active False>>putStrLn "[ChildRegion] event queue128 overflow; admission stopped"
  writeIORef(ucChildAgentWire cfg)(writeIORef camera)
  replay<-Replay.isReplayActive
  managerDone<-newEmptyMVar
  witnessAt<-newIORef (0::Word64)
  let -- AgentMovementComplete bumps the circuit's region-entry generation a few
      -- instructions BEFORE it writes the new region handle, so a candidate home
      -- binding is only adopted once it has repeated unchanged across one poll.
      candidate :: IO (Maybe Binding)
      candidate = do
       alive<-readTVarIO(ucCircuitAlive cfg)
       gen<-regionEntryGen
       observed<-readIORef(ucRegionHandle cfg)
       sock<-readIORef(ucSocketRef cfg)
       armed<-readIORef armedGen
       pure(if alive && gen>armed && observed/=0 then Just(gen,observed,sock) else Nothing)
      managerLoop :: Maybe Binding -> IO ()
      managerLoop settled = do
       okay <- readIORef active
       when okay $ do
        live <- homeLive manager
        if live
         then do
          event <- timeout 100000 (atomically (readTBQueue commands))
          -- One bad event (a malformed offer, a re-sent seed) costs that event only. It used to escape
          -- here and end the manager for the rest of the session: no child agents -> no region crossing.
          forM_ event $ \(name,value) -> liveEvent manager name value `catchSync` \e ->
           putStrLn("[ChildRegion] event "++name++" failed: "++take 160 (show e)++"; manager continues")
          -- Witness, once a minute: children now live as long as their home, so their count is watched.
          t <- getMonotonicTimeNSec
          lastW <- readIORef witnessAt
          when (t - lastW >= 60000000000) $ do
           writeIORef witnessAt t
           cs <- M.elems <$> readIORef children
           liveN <- length . filter id <$> mapM (\(Child _ alive _ _ _) -> readIORef alive) cs
           h <- readIORef homeRef
           e <- readIORef epochRef
           (reg, _) <- childSceneSnapshot scene
           -- objects = neighbour-region objects currently mapped into the scene (alias count), per region handle
           let perRegion = M.fromListWith (+) [ (rh, 1::Int) | ((rh, _), _) <- M.toList (aliases reg) ]
           putStrLn("[ChildRegion] live home="++show h++" epoch="++show e++" children="++show (length cs)++" alive="++show liveN
                    ++" objects="++show (M.size (aliases reg))++" perRegion="++show (M.toList perRegion))
          managerLoop Nothing
         else do
          -- The home region ended. Everything we carry belongs to the region we
          -- just left, so drop it before anything from a new home is admitted.
          carried <- readIORef homeRef
          when (carried/=0) $ do
           writeIORef homeRef 0
           putStrLn("[ChildRegion] home "++show carried++" ended; dropping child regions")
           dropChildren manager
          now <- candidate
          case settled of
           Just before | Just before==now -> do
            let (gen,newHome,sock)=before
            epoch<-atomicModifyIORef' epochRef(\e->(e+1,e+1))
            rehomeChildScene scene epoch newHome
            writeIORef sockRef sock
            writeIORef homeRef newHome
            writeIORef armedGen gen
            putStrLn("[ChildRegion] re-armed home="++show newHome++" epoch="++show epoch)
            managerLoop Nothing
           _ -> threadDelay 100000 >> managerLoop now
      managerFailure (e::SomeException) = case fromException e of
       Just ThreadKilled -> putStrLn "[ChildRegion] manager stopped (session shutdown)"
       _ -> putStrLn("[ChildRegion] manager operational failure: "++take 200 (show e)++"; child delivery unavailable")
  mtid <- if replay then pure Nothing else do
   tid <- forkIO $ (managerLoop Nothing `catch` managerFailure)
                   `finally` (shutdown manager `finally` putMVar managerDone ())
   pure (Just tid)
  pure $ mask_ $ do
   writeIORef active False
   writeIORef(ucChildEvent cfg)(\_ _->pure())
   writeIORef(ucChildAgentWire cfg)(\_->pure())
   case mtid of
    Nothing->shutdown manager
    Just tid->do
     _<-forkIO(killThread tid)
     closed<-timeout 12000000(readMVar managerDone)
     when (maybe True (const False) closed)(failIO "child manager shutdown deadline; cleanup unavailable")

-- Handle SYNCHRONOUS failures only; an asynchronous one (the shutdown's killThread) still ends the caller.
catchSync :: IO () -> (SomeException -> IO ()) -> IO ()
catchSync act handler = act `catch` \e -> case fromException e of
 Just (_::SomeAsyncException) -> throwIO e
 Nothing -> handler e

-- The request history only throttles re-requests (2 s / 20 s windows, 4 attempts), so an entry older than a minute
-- carries nothing. Past 8192 entries those are dropped instead of ending the child, which a long stay beside a
-- busy neighbour reaches now that a child lives as long as its home (it used to end at 900 s).
pruneRequestHistory :: Word64 -> M.Map Word32 (Word32,Word64,Int) -> IO (M.Map Word32 (Word32,Word64,Int))
pruneRequestHistory now m
 | M.size m<=8192 = pure m
 | otherwise = let kept=M.filter (\(_,t,_)->now-t<60000000000) m
               in if M.size kept>8192 then failIO "child request history8192 capacity within one minute" else pure kept

homeLive (Manager _ cfg homeRef sockRef _ _ active _ _ _ _ _)=do
 a<-readIORef active
 alive<-readTVarIO(ucCircuitAlive cfg)
 home<-readIORef homeRef
 own<-readIORef sockRef
 current<-readIORef(ucSocketRef cfg)
 observed<-readIORef(ucRegionHandle cfg)
 pure(a&&alive&&home/=0&&current==own&&(observed==0||observed==home))

-- Drop every child region the current home carries: stop its receivers, retire
-- its leases, and remove its objects from the native scene. Used both when the
-- home ends mid-session (teleport / reconnect) and at session shutdown, so no
-- child object and no child circuit outlives the region it belonged to.
dropChildren (Manager scene _ _ _ ref _ _ _ seeds _ _ readmits)=mask_ $ do
 writeIORef readmits M.empty
 writeIORef seeds M.empty
 xs<-atomicModifyIORef' ref(\m->(M.empty,M.elems m))
 forM_ xs $ \(Child _ alive _ _ _)->writeIORef alive False
 -- Signal every worker before joining any; EQ final done polls have a5s bound.
 forM_ xs $ \(Child _ _ _ _ tid)->readMVar tid >>= \t->void(forkIO(killThread t))
 -- A dead session (SessionDeath fired) has nobody left to release the child EQ queues to: the workers only sit in
 -- their release HTTP timeout, which cost 10 s of the dead-session -> login-chooser budget (T1 live 10-01).
 dead<-isJust <$> SD.firedReason
 joined<-timeout (if dead then 1000000 else 10000000)(mapM_ (\(Child _ _ _ done _)->readMVar done) xs)
 -- A worker still finishing after 10 s is waiting on its child EQ long poll, which a kill cannot interrupt
 -- (a blocked socket read on Windows). It is harmless: stopChildScene below empties the registry, so its lease
 -- is no longer valid (no insert, no retire can land) and the next home's epoch is newer still. This used to be
 -- a failIO, which escaped managerLoop and ended the manager for the session at the first teleport
 -- (live BoxName 09-30 xM1: "manager operational failure" 10 s after the TP; no child agents after it, so a
 -- border walk never crossed).
 when (maybe True (const False) joined) $
  putStrLn("[ChildRegion] "++show(length xs)++" child worker(s) still finishing after 10 s; retired by epoch, continuing")
 stopChildScene scene

shutdown m@(Manager _ _ homeRef _ _ _ active http _ _ _ _)=(do
 writeIORef active False
 writeIORef homeRef 0
 dropChildren m) `finally` H.closeManager http

liveEvent manager@(Manager scene cfg homeRef _ ref _ _ _ seeds epochRef _ readmits) name value
 | name=="EnableSimulator"=case decodeEnableSimulator value of
    Left _->putStrLn "[ChildRegion] rejected malformed simulator offer"
    Right offers->forM_ offers $ \offer->do
     previous<-M.lookup(offerHandle offer) <$> readIORef ref
     -- Nothing = admit (a live child's duplicate offer comes back fresh=False: no restart); Just = refuse.
     refusal<-case previous of
      Nothing->pure Nothing
      Just(Child oldLease alive _ done _)->do
       a<-readIORef alive
       valid<-childLeaseActive scene oldLease
       finished<-not <$> isEmptyMVar done
       if a&&valid then pure Nothing
       else if valid || not finished then pure(Just "dead child still cleaning up; a later re-offer re-admits it")
       else do
        -- RE-ADMISSION of a dead child (2026-09-30, lane D). e938ead2 refused every re-offer of a dead child
        -- ("no automatic rearm") so a neighbour that dies at once cannot loop create/destroy workers. With every
        -- child dying ~30 s after admission (the child-EQ bug, fixed in ChildRegionHTTP), that left each
        -- neighbour region empty for the rest of the stay. The purpose is kept as a RATE LIMIT: a dead child is
        -- re-admitted at most once per region per 120 s per home (reset on every re-home); its worker has
        -- finished and its lease is retired, so the fresh lease starts clean.
        now<-getMonotonicTimeNSec
        lastR<-M.lookup (offerHandle offer) <$> readIORef readmits
        case lastR of
         Just t|now-t<120000000000->pure(Just "dead child re-admitted under 120 s ago; rate-limited")
         _->do
          modifyIORef' readmits (M.insert (offerHandle offer) now)
          modifyIORef' ref (M.delete (offerHandle offer))
          putStrLn("[ChildRegion] re-admitting dead child region="++show(offerHandle offer))
          pure Nothing
     epoch<-readIORef epochRef
     admitted<-case refusal of
      Just reason->pure(Left reason)
      Nothing->admitSceneOffer scene epoch offer
     case admitted of
      Left reason->putStrLn("[ChildRegion] offer rejected: "++reason)
      Right(lease,False)->pure()
      Right(lease,True)->do
       mask_ $ do
        now<-getMonotonicTimeNSec
        available<-atomicModifyIORef' seeds $ \m->
         let freshSeeds=M.filter (\(at,_)->now-at<=30000000000) m
         in (M.delete (offerEndpoint offer) freshSeeds,M.lookup(offerEndpoint offer)freshSeeds)
        alive<-newIORef True
        seed<-newMVar(snd <$> available)
        done<-newEmptyMVar;tidCell<-newEmptyMVar
        let child=Child lease alive seed done tidCell
        readIORef homeRef >>= \h->record h lease "open" B.empty
        tid<-forkIOWithUnmask $ \unmask->unmask(worker manager child) `finally` putMVar done()
        putMVar tidCell tid
        modifyIORef' ref(M.insert(offerHandle offer)child)
 | name=="EstablishAgentCommunication"=case decodeAgentCommunication value of
    Left _->putStrLn "[ChildRegion] rejected malformed communication"
    Right communication
     | communicationAgent communication/=ucAgentId cfg->putStrLn "[ChildRegion] rejected communication account mismatch"
     | otherwise->do
      xs<-M.elems <$> readIORef ref
      let matched=[seed|Child lease _ seed _ _<-xs,offerEndpoint(leaseOffer lease)==communicationEndpoint communication]
      case matched of
       [seed]->modifyMVar_ seed $ \old->case old of
          Nothing->pure(Just(communicationSeed communication))
          Just previous|previous==communicationSeed communication->pure old
          _->failIO "child seed replacement requires new lease"
       []->do
        now<-getMonotonicTimeNSec
        old<-M.filter (\(at,_)->now-at<=30000000000) <$> readIORef seeds
        let ep=communicationEndpoint communication;url=communicationSeed communication
        case M.lookup ep old of
         Just(_,previous)|previous/=url->failIO "pending child seed changed before offer"
         _->do
          when(M.notMember ep old && M.size old>=8)(failIO "pending child seed capacity8")
          writeIORef seeds(M.insert ep(now,url)old)
       _->failIO "child endpoint matched multiple leases"
 | otherwise=pure()

worker manager@(Manager scene cfg homeRef _ _ camera _ http _ _ _ _) (Child lease alive seed _ _)=do
 -- The home this lease was admitted under. A re-home kills this worker, so the
 -- binding read here stays the correct capture provenance for its whole life.
 home<-readIORef homeRef
 let Offer region (Endpoint ip port)=leaseOffer lease
     live=do a<-readIORef alive;h<-homeLive manager;l<-childLeaseActive scene lease;pure(a&&h&&l)
 seqRef<-newIORef(1::Word32)
 let next=atomicModifyIORef' seqRef(\n->(n+1,n))
 eqThread<-newIORef Nothing
 handshakeSeen<-newIORef False
 eqKinds<-newIORef M.empty
 unknown<-newIORef M.empty
 stage<-newIORef "socket-open"
 pending<-newIORef(M.empty::M.Map Word32 (B.ByteString,Word64,Int))
 requests<-newIORef(M.empty::M.Map Word32 (Word32,Word64,Int))
 waitingFull<-newIORef S.empty
 bornAt<-getMonotonicTimeNSec
 putStrLn("[ChildRegion] child region="++show region++" admitted")
 let cleanup=do
      -- Lifetime census (the child-EQ gate: no death at ~30 s any more).
      endedAt<-getMonotonicTimeNSec
      putStrLn("[ChildRegion] child region="++show region++" ended after "++show((endedAt-bornAt) `div` 1000000000)++" s")
      writeIORef alive False
      mt<-readIORef eqThread
      forM_ mt $ \(tid,finished)->do
       _<-forkIO(killThread tid)
       joined<-timeout 6000000(readMVar finished)
       when(maybe True(const False)joined)(putStrLn "[ChildRegion] EQ cleanup deadline; release unavailable")
      retireSceneLease scene lease
      record home lease "close" B.empty
 (bracket (N.socket N.AF_INET N.Datagram N.defaultProtocol) N.close $ \socket->do
   writeIORef stage "socket-connect"
   N.connect socket(N.SockAddrInet(fromIntegral port)(N.tupleToHostAddress(fromIntegral(ip `shiftR` 24),fromIntegral(ip `shiftR` 16),fromIntegral(ip `shiftR` 8),fromIntegral ip)))
   let transmit packet reliable=do
        okay<-live
        unless okay(failIO "child lease ended before send")
        NB.sendAll socket packet
        record home lease "sent" packet
        when reliable $ do
         now<-getMonotonicTimeNSec
         let n=foldl(\v b->(v `shiftL` 8).|.fromIntegral b)0(B.unpack(B.take 4(B.drop 1 packet)))
         outstanding<-readIORef pending
         when(M.size outstanding>=1024)(failIO "child reliable pending1024 capacity")
         modifyIORef' pending(M.insert n(packet,now,1))
       send build reliable=next>>= \n->transmit(build n)reliable
       request []=pure()
       request ids=do
        let (batch,rest)=splitAt 255 ids
        n<-next
        packet<-either failIO pure(requestPacket n(ucAgentId cfg)(ucSessionId cfg)batch)
        transmit packet True
        request rest
       requestParent ids=do
        waiting<-readIORef waitingFull
        let queued=S.union waiting(S.fromList(filter(/=0)ids))
        when(S.size queued>8192)(failIO "child missing-parent queue8192 capacity")
        writeIORef waitingFull queued
        now<-getMonotonicTimeNSec
        old<-readIORef requests
        let wanted=filter (/=0) ids
            eligible=[lid|lid<-wanted,case M.lookup lid old of
                       Nothing->True
                       Just(_,at,n)->n<4 && now-at>=2000000000]
            updated=foldl (\m lid->M.insert lid(0,now,maybe 1(\(_,_,n)->n+1)(M.lookup lid old))m) old eligible
        pruneRequestHistory now updated >>= writeIORef requests
        unless(null eligible)$putStrLn("[ChildRegion] parent unresolved; requesting actual full rows="++show eligible)
        request eligible
       handle seqNo message=case message of
        Ping p->send(\n->pingReplyPacket n p)False
        Handshake _->do
         first<-atomicModifyIORef' handshakeSeen(\v->(True,not v))
         when first $ do
          send(\n->handshakePacket n(ucAgentId cfg)(ucSessionId cfg))True
          send(\n->throttlePacket n(ucAgentId cfg)(ucSessionId cfg)(ucCircuitCode cfg))True
        AckRows ids->modifyIORef' pending(\m->foldr M.delete m ids)
        Disable->writeIORef alive False
        CachedRows h rows->do
         when(h/=region)(failIO "child cached region mismatch")
         now<-getMonotonicTimeNSec
         old<-readIORef requests
         let eligible=[lid|(lid,crc)<-rows,case M.lookup lid old of Nothing->True;Just(c,t,a)->(crc/=c||now-t>20000000000)&&a<4]
             new=foldl(\m(lid,crc)->if lid `elem` eligible then M.insert lid(crc,now,maybe 1(\(_,_,a)->a+1)(M.lookup lid old))m else m)old rows
         pruneRequestHistory now new >>= writeIORef requests
         request eligible
        Unhandled ident->do
         old<-readIORef unknown
         when(M.notMember ident old && M.size old<64)$putStrLn("[ChildRegion] unsupported message="++show ident)
         when(M.member ident old || M.size old<64)$writeIORef unknown(M.insertWith (+) ident (1::Int) old)
        _->applyMessage scene lease seqNo message requestParent (\wire->modifyIORef' waitingFull(S.delete wire))
   writeIORef stage "use-circuit"
   send(\n->useCircuitPacket n(ucAgentId cfg)(ucSessionId cfg)(ucCircuitCode cfg))True
   let loop lastCamera=do
        okay<-live
        when okay $ do
         now<-getMonotonicTimeNSec
         -- (No lifetime cap. The WIP "initial scope" ended every child after 900 s and refused its re-offer, so
         -- after 15 min in any region no neighbour had a child agent and a border walk could not cross.)
         -- Start the private EQ worker once its account/endpoint-bound seed arrives.
         mt<-readIORef eqThread
         when(maybe True(const False)mt)$do
          ms<-readMVar seed
          forM_ ms $ \url->do
           finished<-newEmptyMVar
           tid<-forkIO $ ((runChildEQ http region url live (\name body->do
                    let envelope=LLSDMap(M.fromList[("message",LLSDString name),("body",body)])
                    record home lease "eqg"(serializeBinary envelope)
                    kinds<-readIORef eqKinds
                    when(M.notMember name kinds && M.size kinds<64)$do
                     putStrLn("[ChildRegion] retained but unapplied child EQ event="++name)
                     writeIORef eqKinds(M.insert name () kinds)
                    -- Child capability events never alter home EEP/caps/teleport.
                    -- Material-event support is separately classified at the caller.
                    pure())) `catch` (\(e::SomeException)->do
                      writeIORef alive False
                      -- the child's own cleanup kills this thread: not a failure worth a line
                      case fromException e of
                       Just (_::SomeAsyncException)->pure()
                       Nothing->putStrLn("[ChildRegion] child EQ unavailable ("++childEQFailureReason e++"); circuit stopped"))) `finally` putMVar finished()
           writeIORef eqThread(Just(tid,finished))
         pendingFull<-S.toList <$> readIORef waitingFull
         unless(null pendingFull)(requestParent pendingFull)
         latest<-readIORef camera
         when(now-lastCamera>=500000000 && not(B.null latest))$do
          n<-next
          packet<-either failIO pure(childCameraPacket n home region latest)
          transmit packet False
         outstanding<-readIORef pending
         forM_ (M.toList outstanding)$ \(n,(packet,t,attempt))->when(now-t>=2000000000)$do
          when(attempt>=4)(failIO "child reliable packet unacknowledged after4 sends")
          let resend=B.cons(B.head packet .|. 32)(B.tail packet)
          NB.sendAll socket resend
          record home lease "sent" resend
          modifyIORef' pending(M.insert n(packet,now,attempt+1))
         incoming<-timeout 100000(NB.recv socket 65536)
         forM_ incoming$ \raw->do
          when(B.null raw)(failIO "child socket closed")
          record home lease "recv" raw
          writeIORef stage "datagram-decode"
          datagram<-either failIO pure(decodeDatagram raw)
          modifyIORef' pending(\m->foldr M.delete m(datagramAcks datagram))
          when(datagramReliable datagram)$send(\n->buildAckPacket n[datagramSequence datagram])False
          writeIORef stage "message-decode"
          message<-either failIO pure(decodeMessage(datagramBody datagram))
          writeIORef stage "message-apply"
          handle(datagramSequence datagram)message
         loop(if now-lastCamera>=500000000 then now else lastCamera)
   loop 0)
  `catch` (\(_::SomeException)->do
    whereFailed<-readIORef stage
    putStrLn("[ChildRegion] stopped region="++show region++" stage="++whereFailed++"; delivery unavailable"))
  `finally` cleanup

applyMessage scene lease seqNo message requestMissing accepted = case message of
 ObjectRows h rows->do
  checkRegion h
  forM_ rows$ \(obj,light)->do
   result<-childSceneInsert scene lease seqNo obj light
   case result of
    Right lid->do
     accepted(soLocalID obj)
     when(soFullID obj==target)$putStrLn("[ChildRegion] target UUID="++uuidToString target++" region="++show h++" wire="++show(soLocalID obj)++" scene="++show lid++" parent="++show(soParentID obj)++" position="++show(soPosX obj,soPosY obj,soPosZ obj))
    Left "child parent not ready"->requestMissing[soLocalID obj,soParentID obj]
    Left e->unless(e=="stale/duplicate child object packet")(failIO e)
 TerseRows h rows->do
  checkRegion h
  forM_ rows$ \(Terse lid values te)->do
   let(faces,ids)=if B.null te then([],[])else parseTextureEntryWithIDs te
   _<-childSceneTerse scene lease seqNo lid values ids faces
   pure()
 KillRows ids->childSceneKill scene lease seqNo ids>>=either failIO pure
 _->pure()
 where
 checkRegion h=when(h/=offerHandle(leaseOffer lease))(failIO "child object sender/region mismatch")
 target=maybe nullUUID id(uuidFromString "d7d17df4-a557-278a-9ac2-99d5d20c06e0")

replayEvent (Manager scene _ homeRef _ _ _ _ _ _ _ _ _) name value
 | not(isChildRecordName name)=pure()
 | otherwise=do
  home<-readIORef homeRef
  record0<-either failIO pure(decodeChildRecord value)
  when(childRecordHome record0/=home)(failIO "child replay home mismatch")
  let lease=childRecordLease record0
  case childRecordAction record0 of
   "open"->do
    result<-admitSceneOffer scene(leaseEpoch lease)(leaseOffer lease)
    case result of Right(actual,_)|actual==lease->pure();_->failIO "child replay lease differs"
   "recv"->do
    datagram<-either failIO pure(decodeDatagram(childRecordPayload record0))
    message<-either failIO pure(decodeMessage(datagramBody datagram))
    applyMessage scene lease(datagramSequence datagram)message(\_->pure())(\_->pure())
   "close"->retireSceneLease scene lease
   _->pure()
