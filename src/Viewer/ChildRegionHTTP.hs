{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- Private, bounded child capability client. No global home capability/EEP writes.
module Viewer.ChildRegionHTTP (runChildEQ, childEQFailureReason) where
import qualified Viewer.ReplayHttpClient as H
import qualified Network.HTTP.Types as HT
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import qualified Data.Vector as V
import qualified Data.Map.Strict as M
import Data.IORef
import Data.Word(Word64)
import Control.Concurrent(threadDelay)
import Control.Monad
import Control.Exception
import System.Timeout(timeout)
import System.IO.Error(isUserError,ioeGetErrorString)
import GHC.Clock(getMonotonicTime)
import LLCommon.LLSD
import LLCommon.LLSDSerialize(deserialize)
import Network.URI(parseURI,uriScheme,uriAuthority,uriUserInfo)

-- No capability URLs or exception request values enter diagnostics.
post mgr url body seconds = do
 case parseURI url of
  Just u|uriScheme u=="https:",Just a<-uriAuthority u,null(uriUserInfo a)->pure()
  _->ioError(userError "child capability is not HTTPS")
 req0<-H.parseRequest url
 let req=req0 {H.method="POST",H.requestBody=H.RequestBodyBS body
             ,H.requestHeaders=[("Content-Type","application/llsd+xml"),("Accept","application/llsd+xml")]
             ,H.responseTimeout=H.responseTimeoutMicro(seconds*1000000),H.redirectCount=0}
 H.withResponse req mgr $ \response->do
  let readBound n parts=do
       chunk<-H.brRead(H.responseBody response)
       if B.null chunk then pure(B.concat(reverse parts)) else
        if n+B.length chunk>1048576 then ioError(userError "child capability response exceeds1MiB")
        else readBound(n+B.length chunk)(chunk:parts)
  bytes<-readBound 0 []
  pure(HT.statusCode(H.responseStatus response),bytes)
body ack done=C.pack("<?xml version=\"1.0\"?><llsd><map><key>ack</key>"++(if ack<0 then "<undef/>" else "<integer>"++show ack++"</integer>")++"<key>done</key><boolean>"++(if done then "true" else "false")++"</boolean></map></llsd>")

-- | Why a child EQ ended, for the log, WITHOUT the capability URL: our own userError text (it never holds a URL),
-- or only the constructor of an HTTP exception (its request value holds the URL).
childEQFailureReason :: SomeException -> String
childEQFailureReason e
 | Just (ioe::IOException) <- fromException e, isUserError ioe = take 120 (ioeGetErrorString ioe)
 | Just (H.HttpExceptionRequest _ content) <- fromException e = "http " ++ takeWhile (/=' ') (show content)
 | Just (H.InvalidUrlException _ _) <- fromException e = "http invalid url"
 | otherwise = takeWhile (/=' ') (show e)

-- A long-poll that ran out on OUR side is the normal idle expiry, exactly like the sim's 502.
isResponseTimeout :: SomeException -> Bool
isResponseTimeout e = case fromException e of
 Just (H.HttpExceptionRequest _ H.ResponseTimeout) -> True
 _ -> False

-- Caller owns the worker, stop flag and current-lease predicate. At most one
-- seed request and one outstanding poll per child. No automatic re-seeding.
--
-- 2026-09-30 (lane D): the poll loop now has the home EQ's semantics (Viewer.EventQueue): a response timeout or a
-- 502 (or a 5xx after the sim held the poll >= 20 s) is the normal idle expiry and re-polls; 410 Gone ends it; 404 gets one retry; any other status or exception
-- backs off (3 s steps, at most 30 s) and ends only after 10 in a row. It used to end the child on the first
-- anything-but-200/502, so every child region died ~30 s after admission (live BoxName 09-30: xF1, xL1) and its
-- neighbour-region objects (the Inspire Lava Planet class) vanished. An async kill (the child's cleanup) still wins.
--
-- [SEED404] 2026-12-17 (lane-GUI C1): @region@ (the child's region handle) tags the totals and release lines, and a
-- release that lands now says so ("released (done=true) region=..."). Before, both lines were anonymous, so a leg
-- could not tell WHICH child sent a done=true in the window between the TP's connect and its seed reply.
-- [SEED404] C2: @retired@ True = this child is the TELEPORT DESTINATION and was retired before the root
-- connected (Viewer.ChildRegions.retireDestChild). Its queue is the agent's queue at the sim the root is about
-- to own, so it gets NO done=true (the LL viewer never sends a release to the destination either).
runChildEQ :: H.Manager -> Word64 -> String -> IO Bool -> IO Bool -> (String -> LLSD -> IO ()) -> IO ()
runChildEQ mgr region seed live retired publish = do
 let seedOnce = do
      (status,raw)<-post mgr seed "<llsd><array><string>EventQueueGet</string></array></llsd>" 15
      when(status/=200)(ioError(userError("child seed status "++show status)))
      pure raw
     -- The seed is fetched once; transient failures retry (3 s, 6 s), a 404/410 or a third failure ends the child.
     seedWithRetry n = do
      r<-try seedOnce
      case r of
       Right raw->pure raw
       Left (e::SomeException)
        | Just (_::SomeAsyncException)<-fromException e -> throwIO e
        | n>=3 || terminalSeed e -> throwIO e
        | otherwise -> do
           putStrLn("[ChildRegion] child seed transient failure #"++show n++" ("++childEQFailureReason e++"); retrying")
           threadDelay(n*3000000)
           seedWithRetry(n+1)
     terminalSeed e = childEQFailureReason e `elem` ["child seed status 404","child seed status 410"]
 raw<-seedWithRetry(1::Int)
 caps<-either (const(ioError(userError "child seed LLSD decode"))) pure(deserialize raw)
 eq<-case mapGet "EventQueueGet" caps of
  LLSDString s|not(null s)->pure s
  LLSDURI s|not(null s)->pure s
  _->ioError(userError "child EventQueueGet absent")
 ackRef<-newIORef(-1::Int)
 -- Cumulative, for the census: idle expiries answered with a held 5xx, and real (transient) failures.
 idle5xxN<-newIORef(0::Int)
 failN<-newIORef(0::Int)
 let totals=do
      i<-readIORef idle5xxN
      f<-readIORef failN
      putStrLn("[ChildRegion] child EQ totals: region="++show region++" idleExpiries="++show i++" failures="++show f)
     release=do
      dest<-retired
      if dest then putStrLn("[ChildRegion] child EQ release skipped (TP destination, no done=true) region="++show region) else do
       ack<-readIORef ackRef
       -- Bounded attempted done=true even on worker cancellation. Errors remain
       -- operational failures, not a synthetic successful remote release.
       result<-timeout 5000000 (try(post mgr eq(body ack True)4)::IO(Either SomeException(Int,B.ByteString)))
       case result of
        Just(Right(code,_))|code>=200&&code<300->putStrLn("[ChildRegion] child EQ released (done=true) region="++show region++" status="++show code)
        _->putStrLn("[ChildRegion] queue release unavailable region="++show region)
     -- errCount: consecutive transient failures; notFound: consecutive 404s.
     loop errCount notFound=do
      active<-live
      when active $ do
       ack<-readIORef ackRef
       t0<-getMonotonicTime
       r<-try(post mgr eq(body ack False)65)
       held<-subtract t0<$>getMonotonicTime
       case r of
        Left (e::SomeException)
         | Just (_::SomeAsyncException)<-fromException e -> throwIO e
         | isResponseTimeout e -> loop 0 0
         | otherwise -> transient errCount notFound (childEQFailureReason e)
        Right(code,response)
         | code==502 -> loop 0 0
         | code==410 -> ioError(userError "child EQ gone (410)")
         | code==404 -> if notFound>=1 then ioError(userError "child EQ capability gone (404 twice)")
                        else threadDelay 3000000 >> loop errCount(notFound+1)
         -- A 5xx after the sim HELD the poll is its idle expiry, like 502: the sims answer an idle child queue with
         -- 500 after ~60 s (live BoxName 09-30, cqF1 at Inspire: every poll of both quiet neighbours, so each child
         -- was ended after 10 of them, 561 s). A fast 5xx is still a failure.
         | code>=500 && held>=20 -> do
            n<-(+1)<$>readIORef idle5xxN
            writeIORef idle5xxN n
            when(n==1 || n`mod`10==0)$
             putStrLn("[ChildRegion] child EQ idle expiry #"++show n++": status "++show code++" after "++show(round held::Int)
                      ++" s ("++show(B.length response)++" B); re-polling")
            loop 0 0
         | code/=200 -> transient errCount notFound("child EQ status "++show code)
         | otherwise -> do
            value<-either(const(ioError(userError "child EQ LLSD decode")))pure(deserialize response)
            next<-case mapGet "id" value of LLSDInteger n->pure(fromIntegral n);_->ioError(userError "child EQ id missing")
            events<-case mapGet "events" value of LLSDArray a|V.length a<=1024->pure(V.toList a);_->ioError(userError "child EQ event bound")
            forM_ events $ \event->do
             still<-live
             when still $ case mapGet "message" event of
              LLSDString name|length name<=128->publish name(mapGet "body" event)
              _->ioError(userError "child EQ event name")
            writeIORef ackRef next
            loop 0 0
     transient errCount notFound reason=do
      modifyIORef' failN(+1)
      let ec=errCount+1
      when(ec>=10)(ioError(userError("child EQ: 10 consecutive failures, last: "++reason)))
      when(ec<=3)(putStrLn("[ChildRegion] child EQ transient failure #"++show ec++" ("++reason++"); backing off"))
      threadDelay(min 30000000(ec*3000000))
      loop ec notFound
 loop (0::Int) (0::Int) `finally` (totals>>release)
