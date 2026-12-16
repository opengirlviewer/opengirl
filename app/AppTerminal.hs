{-# LANGUAGE OverloadedStrings, ScopedTypeVariables, ForeignFunctionInterface #-}
module AppTerminal (observeMain) where
import Control.Exception
import System.Environment(lookupEnv)
import System.Exit(ExitCode(..))
import System.IO(hPutStrLn,stderr)
import System.Directory(doesFileExist)
import Data.Aeson
import qualified Data.ByteString.Lazy as L
import GHC.Clock(getMonotonicTimeNSec)
import Data.Word
foreign import stdcall unsafe "GetCurrentProcessId" processID :: IO Word32
foreign import stdcall unsafe "GetCurrentThreadId" threadID :: IO Word32
-- Default off. Rethrow the original exception, including ExitCode/cancellation;
-- diagnostic I/O failure must not replace an original application failure.
observeMain :: IO () -> IO ()
observeMain action=do
 out<-lookupEnv "OA1_APP_TERMINAL_OUTPUT"
 case out of
  Nothing->action
  Just path->do
   exists<-doesFileExist path
   if exists then fail "app terminal output must be fresh" else pure ()
   mask $ \restore->do
    result<-try(restore action)
    let category=case result of
         Right ()->"returned"::String
         Left e | Just ExitSuccess<-fromException e ->"ExitSuccess"
                | Just(ExitFailure _)<-fromException e ->"ExitFailure"
                | Just(_::SomeAsyncException)<-fromException e ->"async-exception"
                | otherwise->"exception"
        detail=case result of Right ()->"";Left(e::SomeException)->take 4096(displayException e)
        exitRequest=case result of
         Left e | Just ExitSuccess<-fromException e->Just(0::Int)
                | Just(ExitFailure n)<-fromException e->Just n
         _->Nothing
    logged<-try $ do
     pid<-processID;tid<-threadID;now<-getMonotonicTimeNSec
     L.writeFile path(encode(object["schema".=("oa-app-terminal-v1"::String),"processID".=pid,"threadID".=tid,
       "monotonicNS".=now,"category".=category,"exceptionPrefix".=detail,"requestedExitCode".=exitRequest,
       "scope".=("Haskell main boundary; actual process exit must be observed through retained process handle"::String)]))
    case logged of
     Left(_::SomeException)->hPutStrLn stderr "OA1 terminal evidence write failed; original outcome retained" `catch` (\(_::SomeException)->pure ())
     Right ()->pure ()
    case result of
     Right ()->pure ()
     Left(e::SomeException)->throwIO e
