{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Mesh.WorkerClient — Viewer-side interface to the mesh worker process.
--
-- Spawns mesh-worker.exe as a child process, sends FETCH commands,
-- receives DONE notifications with temp file paths, reads decoded
-- vertex/index data back into DecodedMesh for GPU promotion.
module Mesh.WorkerClient
  ( MeshWorkerHandle
  , WorkerMeshResult(..)
  , spawnMeshWorker
  , meshWorkerFetch
  , meshWorkerSetCap
  , meshWorkerClear
  , meshWorkerShutdown
  ) where

import Audio.Icy (workerLine)
import Viewer.LaunchManifest (maskUserPath)
import Viewer.ReplayProcess (CreateProcess(..), StdStream(..), ProcessHandle,
                       proc, createProcess, waitForProcess,
                       terminateProcess, getProcessExitCode)
import System.IO (Handle, hSetBuffering, BufferMode(..), hPutStrLn,
                  hFlush, stdout, hGetLine, hClose, withBinaryFile,
                  IOMode(..), hGetBuf)
import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Concurrent.STM
import Control.Exception (SomeException, catch, try)
import Data.IORef
import Data.Word (Word8, Word16, Word32)
import Control.Monad (when, void, forM_)
import System.Timeout (timeout)
import System.Environment (getExecutablePath)
import Text.Read (readMaybe)
import System.Directory (doesFileExist, removeFile, copyFile)
import System.FilePath ((</>), takeDirectory)
import Foreign (Ptr, mallocBytes, castPtr, peekByteOff, free, sizeOf, peekElemOff)
import qualified Data.Map.Strict as Map
import qualified Data.Vector.Storable as VS

import LLCommon.UUID (LLUUID, uuidFromString)
import Renderer.Types (PBRVertex, SkinnedPBRVertex)

-- | Decoded mesh data from the worker (raw arrays, no GPU handles).
data WorkerMeshResult = WorkerMeshResult
  { wmrIsRigged    :: !Bool
  , wmrStaticVerts :: !(VS.Vector PBRVertex)
  , wmrSkinnedVerts :: !(VS.Vector SkinnedPBRVertex)
  , wmrIdxs        :: !(VS.Vector Word16)
  , wmrRanges      :: ![(Int, Int)]
  }

-- | Handle to the mesh worker process.
data MeshWorkerHandle = MeshWorkerHandle
  { mwStdin   :: !Handle
  , mwStdout  :: !Handle
  , mwProcess :: !ProcessHandle
  , mwLock    :: !(MVar ())
  , mwOnDone  :: !(LLUUID -> WorkerMeshResult -> IO ())
  , mwOnFail  :: !(LLUUID -> String -> IO ())
  }

-- | Spawn the mesh worker process.
{-# INLINE spawnMeshWorker #-}
spawnMeshWorker :: (LLUUID -> WorkerMeshResult -> IO ())
               -> (LLUUID -> String -> IO ())
               -> IO (Maybe MeshWorkerHandle)
spawnMeshWorker onDone onFail = do
  exePath <- getExecutablePath
  let exeDir = takeDirectory exePath
      workerSameDir = exeDir </> "mesh-worker.exe"
      xDir = takeDirectory (takeDirectory (takeDirectory exeDir))
      workerCabalDir = xDir </> "mesh-worker" </> "build" </> "mesh-worker" </> "mesh-worker.exe"

  sameExists <- doesFileExist workerSameDir
  workerExe <- if sameExists
    then return workerSameDir
    else do
      cabalExists <- doesFileExist workerCabalDir
      if cabalExists
        then do
          copyFile workerCabalDir workerSameDir
          putStrLn $ "[MeshClient] Copied mesh-worker.exe to " ++ maskUserPath workerSameDir
          hFlush stdout
          return workerSameDir
        else return workerSameDir  -- will fail

  result <- (try $ do
    putStrLn $ "[MeshClient] Spawning worker: " ++ maskUserPath workerExe
    hFlush stdout
    let cp = (proc "cabal" ["exec", "--", workerExe])
          { std_in  = CreatePipe
          , std_out = CreatePipe
          , std_err = Inherit
          , cwd     = Just "LocalDir"
          }
    (Just hin, Just hout, _, ph) <- createProcess cp
    hSetBuffering hin LineBuffering
    hSetBuffering hout LineBuffering
    mReady <- timeout 10000000 $ hGetLine hout
    case mReady of
      Just line | line == "READY" -> do
        putStrLn "[MeshClient] Mesh worker ready"
        hFlush stdout
        lock <- newMVar ()
        let mw = MeshWorkerHandle hin hout ph lock onDone onFail
        -- Start reader thread
        _ <- forkIO $ readerLoop mw
        return (Just mw)
      Just line -> do
        putStrLn $ "[MeshClient] Handshake failed: " ++ line
        hFlush stdout
        terminateProcess ph
        return Nothing
      Nothing -> do
        mec <- getProcessExitCode ph
        case mec of
          Just ec -> putStrLn $ "[MeshClient] Worker exited early: " ++ show ec
          Nothing -> do
            putStrLn "[MeshClient] Worker alive but no READY in 10s"
            terminateProcess ph
        hFlush stdout
        return Nothing
    ) :: IO (Either SomeException (Maybe MeshWorkerHandle))

  case result of
    Left e -> do
      putStrLn $ "[MeshClient] Spawn failed: " ++ show e
      hFlush stdout
      return Nothing
    Right mh -> return mh

-- | Reader thread: processes DONE/FAIL responses from the worker.
readerLoop :: MeshWorkerHandle -> IO ()
readerLoop mw = do
  mLine <- try (hGetLine (mwStdout mw)) :: IO (Either SomeException String)
  case mLine of
    Left _ -> do
      putStrLn "[MeshClient] Worker stdout closed"
      hFlush stdout
    Right line -> do
      case words line of
        -- M16: parse the vert/idx/range counts with readMaybe. A bare `read`
        -- threw `Prelude.read: no parse` on any malformed DONE header, and
        -- since readerLoop has no catch around line processing, that pure
        -- exception killed the reader thread — silently halting ALL further
        -- mesh DONE/FAIL handling for the session. A bad line now drops to
        -- the fallback clause below instead.
        -- M16-followup: the temp PATH is now the LAST field (was mid-line) so a path
        -- containing a space no longer shifts the count fields; take it as the tail token
        -- via unwords. New order: DONE <uuid> <isRigged> <vert> <idx> <range> <joint> <path...>
        ("DONE" : uuidStr : isRiggedStr : vertCountStr : idxCountStr : rangeCountStr : _jointCountStr : pathParts)
          | not (null pathParts)
          , Just vertCount  <- (readMaybe vertCountStr  :: Maybe Int)
          , Just idxCount   <- (readMaybe idxCountStr   :: Maybe Int)
          , Just rangeCount <- (readMaybe rangeCountStr :: Maybe Int) -> do
              let isRigged = isRiggedStr == "1"
                  filepath = unwords pathParts
              mWmr <- readMeshTempFile filepath isRigged vertCount idxCount rangeCount
              case mWmr of
                Just wmr -> case uuidFromString uuidStr of
                  Just uuid -> do
                    mwOnDone mw uuid wmr
                    -- Clean up temp file
                    removeFile filepath `catch` (\(_ :: SomeException) -> pure ())
                  Nothing -> pure ()
                Nothing ->
                  case uuidFromString uuidStr of
                    Just uuid -> mwOnFail mw uuid "temp file read failed"
                    Nothing -> pure ()

        -- Malformed DONE header (non-numeric counts / too few fields): report
        -- a fail for the UUID if we can recover it, otherwise ignore.
        ("DONE" : uuidStr : _) ->
          case uuidFromString uuidStr of
            Just uuid -> mwOnFail mw uuid "malformed DONE header"
            Nothing -> pure ()

        ("FAIL" : uuidStr : rest) -> do
          case uuidFromString uuidStr of
            Just uuid -> mwOnFail mw uuid (unwords rest)
            Nothing -> pure ()

        _ -> pure ()  -- ignore unknown responses

      readerLoop mw

-- | Read decoded mesh data from temp file.
readMeshTempFile :: FilePath -> Bool -> Int -> Int -> Int
                 -> IO (Maybe WorkerMeshResult)
readMeshTempFile filepath isRigged vertCount idxCount rangeCount = do
  result <- (try $ withBinaryFile filepath ReadMode $ \fh -> do
    -- Skip 20-byte header (already parsed from DONE line)
    hdrBuf <- mallocBytes 20 :: IO (Ptr Word8)
    _ <- hGetBuf fh hdrBuf 20
    free hdrBuf

    -- Read vertex data
    let vertSize = if isRigged
          then sizeOf (undefined :: SkinnedPBRVertex)
          else sizeOf (undefined :: PBRVertex)
        vertByteSize = vertCount * vertSize
    vertBuf <- mallocBytes vertByteSize :: IO (Ptr Word8)
    _ <- hGetBuf fh vertBuf vertByteSize

    -- Read index data
    let idxByteSize = idxCount * sizeOf (undefined :: Word16)
    idxBuf <- mallocBytes idxByteSize :: IO (Ptr Word8)
    _ <- hGetBuf fh idxBuf idxByteSize

    -- Read ranges
    let rangeBufSize = rangeCount * 8
    rngBuf <- mallocBytes rangeBufSize :: IO (Ptr Word8)
    _ <- hGetBuf fh rngBuf rangeBufSize
    rangesList <- mapM (\i -> do
      startIdx <- peekByteOff rngBuf (i * 8) :: IO Word32
      idxCnt   <- peekByteOff rngBuf (i * 8 + 4) :: IO Word32
      return (fromIntegral startIdx :: Int, fromIntegral idxCnt :: Int)
      ) [0 .. rangeCount - 1]
    free rngBuf

    -- Convert raw buffers to VS.Vector
    (staticVerts, skinnedVerts) <- if isRigged
      then do
        fp <- VS.generateM vertCount $ \i ->
          peekElemOff (castPtr vertBuf :: Ptr SkinnedPBRVertex) i
        free vertBuf
        return (VS.empty, fp)
      else do
        fp <- VS.generateM vertCount $ \i ->
          peekElemOff (castPtr vertBuf :: Ptr PBRVertex) i
        free vertBuf
        return (fp, VS.empty)

    idxVec <- VS.generateM idxCount $ \i ->
      peekElemOff (castPtr idxBuf :: Ptr Word16) i
    free idxBuf

    return $ WorkerMeshResult isRigged staticVerts skinnedVerts idxVec rangesList
    ) :: IO (Either SomeException WorkerMeshResult)
  case result of
    Left _ -> return Nothing
    Right wmr -> return (Just wmr)

-- | Send a FETCH command to the worker.
{-# INLINE meshWorkerFetch #-}
meshWorkerFetch :: MeshWorkerHandle -> String -> IO ()
meshWorkerFetch mw uuidStr =
  withMVar (mwLock mw) $ \_ -> do
    hPutStrLn (mwStdin mw) (workerLine ("FETCH " ++ uuidStr))
    hFlush (mwStdin mw)

-- | Send CLEAR command (teleport).
{-# INLINE meshWorkerClear #-}
meshWorkerClear :: MeshWorkerHandle -> IO ()
meshWorkerClear mw =
  withMVar (mwLock mw) $ \_ -> do
    hPutStrLn (mwStdin mw) "CLEAR"
    hFlush (mwStdin mw)

-- | Send CAP_MESH command.
{-# INLINE meshWorkerSetCap #-}
meshWorkerSetCap :: MeshWorkerHandle -> String -> IO ()
meshWorkerSetCap mw cap =
  withMVar (mwLock mw) $ \_ -> do
    hPutStrLn (mwStdin mw) (workerLine ("CAP_MESH " ++ cap))
    hFlush (mwStdin mw)

-- | Shutdown the worker.
meshWorkerShutdown :: MeshWorkerHandle -> IO ()
meshWorkerShutdown mw = do
  _ <- try (hPutStrLn (mwStdin mw) "SHUTDOWN") :: IO (Either SomeException ())
  _ <- try (hFlush (mwStdin mw)) :: IO (Either SomeException ())
  _ <- try (hClose (mwStdin mw)) :: IO (Either SomeException ())
  _ <- try (void $ waitForProcess (mwProcess mw)) :: IO (Either SomeException ())
  putStrLn "[MeshClient] Worker shutdown"
  hFlush stdout
