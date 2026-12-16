{-# LANGUAGE ForeignFunctionInterface, ScopedTypeVariables #-}
module LifecyclePublication (publish, publishAtomic, publicationMutex, withPublicationLock, readCommand, readCommandOptional, publishOptional) where
import qualified Data.ByteString.Lazy as L
import qualified Data.ByteString as B
import System.IO(withBinaryFile,IOMode(ReadMode))
import System.Directory(doesFileExist)
import System.Environment(lookupEnv)
import Control.Exception(bracket,mask,try,throwIO,SomeException)
import Control.Concurrent(runInBoundThread,threadDelay)
import Control.Monad(unless,when)
import Foreign
import Foreign.C.String(withCWString,CWString)
import Data.Word
import Data.List(isPrefixOf)
import GHC.Clock(getMonotonicTimeNSec)
foreign import stdcall unsafe "CreateMutexW" createMutex :: Ptr () -> Int -> CWString -> IO (Ptr ())
foreign import stdcall unsafe "WaitForSingleObject" waitMutex :: Ptr () -> Word32 -> IO Word32
foreign import stdcall unsafe "ReleaseMutex" releaseMutex :: Ptr () -> IO Int
foreign import stdcall unsafe "CloseHandle" closeMutex :: Ptr () -> IO Int
-- [FZ-R1 (a)] safe: a held rename then stalls only the caller, not every Haskell thread (GC sync). GetLastError stays unsafe.
foreign import stdcall safe "MoveFileExW" moveFileEx :: CWString -> CWString -> Word32 -> IO Int
foreign import stdcall unsafe "GetLastError" getLastError :: IO Word32

-- Complete source is closed before replacement. Retry only Windows access/share/
-- lock violations, at most11 calls within100ms of the first replacement attempt.
-- This budget is inside the existing mutex and enclosing phase/job deadlines.
-- A failed publication remains a failure; callers never acknowledge the .tmp.
replaceBounded :: FilePath -> FilePath -> IO ()
replaceBounded source destination=runInBoundThread $
 withCWString source $ \src->withCWString destination $ \dst->do
  start<-getMonotonicTimeNSec
  let deadline=start+100000000
      attempt n=do
       ok<-moveFileEx src dst 1 -- MOVEFILE_REPLACE_EXISTING; no copy fallback
       if ok/=0 then pure () else do
        err<-getLastError
        now<-getMonotonicTimeNSec
        let original=ioError(userError("MoveFileExW atomic publication failed: source="++show source++
                       " destination="++show destination++" win32="++show err++" attempts="++show n))
        if err `elem` [5,32,33] && n<11 && now<deadline then do
         threadDelay 10000
         resumed<-getMonotonicTimeNSec
         if resumed<deadline then attempt(n+1) else original
        else original
  attempt (1::Int)

-- Shared exact writer used by both the production fixture and CPU controls.
publishAtomic :: FilePath -> L.ByteString -> IO ()
publishAtomic output bytes=do
 L.writeFile(output++".tmp") bytes
 replaceBounded(output++".tmp") output

-- Only the isolated fixture's named mutex, never a fleet/global service lock.
-- A timeout/abandoned owner is a failure, not permission to publish stale state.
publicationMutex :: IO String
publicationMutex=do
 name<-lookupEnv "OA1_LIFECYCLE_PUBLICATION_MUTEX" >>= maybe (fail "missing lifecycle publication mutex") pure
 let prefix="Local\\OA1-Lifecycle-"
 unless(prefix `isPrefixOf` name && length name<=128 && length name>length prefix) $
  fail "invalid lifecycle publication mutex"
 pure name
publish :: FilePath -> L.ByteString -> IO ()
publish output bytes=withPublicationLock(publishAtomic output bytes)

withPublicationLock :: IO a -> IO a
withPublicationLock action=do
 name<-publicationMutex
 runInBoundThread $ mask $ \restore->
  withCWString name $ \wide->
   bracket (do h<-createMutex nullPtr 0 wide;when(h==nullPtr)(fail "CreateMutex lifecycle failed");pure h)
           (\h->closeMutex h >> pure ()) $ \h->do
    status<-waitMutex h 250
    if status==0 then do
     result<-try(restore action)
     released<-releaseMutex h
     case result of
      Left(e::SomeException)->throwIO e
      Right value->unless(released/=0)(fail "ReleaseMutex lifecycle failed") >> pure value
    else do
     when(status==128)(releaseMutex h >> pure ())
     fail("lifecycle publication mutex wait failed: "++show status)

-- Strict bounded acquisition; the handle closes before releasing the mutex.
-- Decoding, identity checks and renderer actions belong to the caller.
readCommand :: Int -> FilePath -> IO (Maybe B.ByteString)
readCommand cap path=withPublicationLock(readBounded cap path)
readBounded :: Int -> FilePath -> IO (Maybe B.ByteString)
readBounded cap path=do
 unless(cap>0 && cap<=8192)(fail "invalid command byte cap")
 exists<-doesFileExist path
 if not exists then pure Nothing else do
  bytes<-withBinaryFile path ReadMode (\h->B.hGet h (cap+1))
  unless(B.length bytes<=cap)(fail "command byte cap")
  pure(Just bytes)

-- Ordinary walk sessions retain their existing protocol. The lifecycle fixture
-- coordinates its camera commands and observations with the same named lock.
fixtureIO :: IO a -> IO a
fixtureIO action=do
 enabled<-lookupEnv "OA1_REFLECTION_LIFECYCLE"
 walk<-lookupEnv "OA1_WALK_PUBLICATION_COORDINATED"
 if enabled==Just "1" || walk==Just "1" then withPublicationLock action else action
readCommandOptional :: Int -> FilePath -> IO (Maybe B.ByteString)
readCommandOptional cap path=fixtureIO(readBounded cap path)
publishOptional :: FilePath -> L.ByteString -> IO ()
publishOptional output bytes=fixtureIO(publishAtomic output bytes)
