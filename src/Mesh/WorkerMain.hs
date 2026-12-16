{-# LANGUAGE OverloadedStrings #-}
-- | Mesh.WorkerMain — Out-of-process mesh download/decode worker.
--
-- Downloads mesh assets via HTTP, decodes via MeshDecode + MeshCache helpers,
-- writes decoded vertex/index data to temp files as flat binary.
-- Communicates with the viewer via stdin/stdout line protocol.
module Mesh.WorkerMain (meshWorkerMain) where

import System.IO (hSetBuffering, BufferMode(..), hFlush, stdout, stderr, stdin,
                  hPutStrLn, hReady, withBinaryFile, IOMode(..), hPutBuf)
import Data.IORef
import Data.Word (Word8, Word16, Word32)
import Control.Monad (when, forM_)
import Control.Exception (SomeException, try, bracket_)
import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.STM
import Control.Concurrent.QSem
import Foreign (Ptr, mallocBytes, castPtr, pokeByteOff, free, sizeOf)
import System.Directory (createDirectoryIfMissing, renameFile, getTemporaryDirectory,
                         doesFileExist)
import System.FilePath ((</>))
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Vector.Storable as VS
import qualified Viewer.ReplayHttpClient as HC
import qualified Network.HTTP.Client.TLS as TLS
import qualified Network.HTTP.Types as HT

import Viewer.MeshDecode (decodeMeshAsset, SkinInfo(..))
import Viewer.MeshCache (DecodedMesh(..), decodeMeshLOD)
import Viewer.HttpThrottle (readFileOffHeap)
import Renderer.Types (PBRVertex, SkinnedPBRVertex)

-- | Worker state.
data WorkerState = WorkerState
  { wsMgr         :: !HC.Manager
  , wsCap         :: !(IORef String)
  , wsGen         :: !(IORef Int)
  , wsActive      :: !(TVar Int)
  , wsMaxConc     :: !Int
  , wsDecodeSem   :: !QSem
  , wsTempDir     :: !FilePath
  , wsDiskCache   :: !FilePath
  , wsOutputQueue :: !(TQueue String)
  , wsAttempts    :: !(TVar (Map.Map String Int))
  , wsRequested   :: !(TVar (Set.Set String))
  }

{-# INLINE meshWorkerMain #-}
meshWorkerMain :: IO ()
meshWorkerMain = do
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering
  hSetBuffering stdin LineBuffering
  hPutStrLn stderr "[MeshWorker] Starting..."

  mgr <- HC.newManager (TLS.tlsManagerSettings
    { HC.managerConnCount = 16
    , HC.managerResponseTimeout = HC.responseTimeoutMicro (30 * 1000000)
    })

  sysTmp <- getTemporaryDirectory
  let tmpDir = sysTmp </> "opengirl-mesh"
  createDirectoryIfMissing True tmpDir

  let diskCache = "cache/meshes"
  createDirectoryIfMissing True diskCache
  forM_ ("0123456789abcdef" :: String) $ \c ->
    createDirectoryIfMissing True (diskCache </> [c])

  ws <- do
    cap      <- newIORef ""
    gen      <- newIORef 0
    active   <- newTVarIO 0
    sem      <- newQSem 16
    outQ     <- newTQueueIO
    attempts <- newTVarIO Map.empty
    requested <- newTVarIO Set.empty
    pure (WorkerState mgr cap gen active 8 sem tmpDir diskCache outQ attempts requested)

  putStrLn "READY"
  hFlush stdout
  hPutStrLn stderr "[MeshWorker] Ready"

  _ <- forkIO $ outputWriter (wsOutputQueue ws)
  mainLoop ws

outputWriter :: TQueue String -> IO ()
outputWriter q = do
  line <- atomically $ readTQueue q
  putStrLn line
  hFlush stdout
  outputWriter q

mainLoop :: WorkerState -> IO ()
mainLoop ws = do
  ready <- try (hReady stdin) :: IO (Either SomeException Bool)
  case ready of
    Left _ -> hPutStrLn stderr "[MeshWorker] Shutdown complete"
    Right False -> do
      threadDelay 1000
      mainLoop ws
    Right True -> do
      line <- getLine
      case words line of
        ["CAP_MESH", url] -> do
          writeIORef (wsCap ws) url
          hPutStrLn stderr "[MeshWorker] GetMesh cap set"
          mainLoop ws

        ("FETCH" : uuidStr : _) -> do
          alreadyReq <- atomically $ do
            s <- readTVar (wsRequested ws)
            if Set.member uuidStr s then return True
            else do
              modifyTVar' (wsRequested ws) (Set.insert uuidStr)
              return False
          if alreadyReq
            then mainLoop ws
            else do
              cap <- readIORef (wsCap ws)
              _ <- forkIO $ fetchAndDecode ws uuidStr cap
              mainLoop ws

        ["CLEAR"] -> do
          modifyIORef' (wsGen ws) (+1)
          atomically $ writeTVar (wsRequested ws) Set.empty
          atomically $ writeTVar (wsAttempts ws) Map.empty
          hPutStrLn stderr "[MeshWorker] Cleared"
          mainLoop ws

        ["SHUTDOWN"] -> hPutStrLn stderr "[MeshWorker] Shutdown complete"

        _ -> mainLoop ws

fetchAndDecode :: WorkerState -> String -> String -> IO ()
fetchAndDecode ws uuidStr cap = do
  spawnGen <- readIORef (wsGen ws)

  result <- (try $ do
    -- Retry backoff happens BEFORE a download slot is taken, so a sleeping
    -- retry doesn't hold concurrency away from live fetches.
    attempts <- atomically $ Map.findWithDefault 0 uuidStr <$> readTVar (wsAttempts ws)
    when (attempts > 0) $ do
      let delaySec = if attempts == 1 then 5 else 15 :: Int
      threadDelay (delaySec * 1000000)

    curGen <- readIORef (wsGen ws)
    when (curGen /= spawnGen) $ fail "stale"

    -- H6: hold a download slot for the network fetch ONLY, released the
    -- instant the fetch returns or throws. bracket_ guarantees exactly one
    -- decrement. The old code decremented once on the normal path AND again
    -- in the error handler, so a throw in writeMeshToFile (or the post-fetch
    -- staleness check) double-decremented wsActive below zero, permanently
    -- defeating the `a >= wsMaxConc` cap → unbounded worker concurrency.
    meshData <- bracket_
      (atomically $ do
         a <- readTVar (wsActive ws)
         when (a >= wsMaxConc ws) retry
         modifyTVar' (wsActive ws) (+1))
      (atomically $ modifyTVar' (wsActive ws) (subtract 1))
      (fetchMeshBytes ws uuidStr cap)

    -- Decode/write is gated by the separate decode semaphore (not the
    -- download slot) so a slow disk write doesn't block live downloads.
    bracket_ (waitQSem (wsDecodeSem ws)) (signalQSem (wsDecodeSem ws)) $ do
      curGen2 <- readIORef (wsGen ws)
      when (curGen2 /= spawnGen) $ fail "stale"
      writeMeshToFile ws uuidStr meshData
    ) :: IO (Either SomeException ())

  case result of
    Left e -> do
      let msg = take 100 (show e)
      when (msg /= "\"stale\"") $ do
        atomically $ modifyTVar' (wsAttempts ws) (Map.insertWith (+) uuidStr 1)
        atomically $ writeTQueue (wsOutputQueue ws) $ "FAIL " ++ uuidStr ++ " " ++ msg
    Right () -> pure ()

fetchMeshBytes :: WorkerState -> String -> String -> IO BS.ByteString
fetchMeshBytes ws uuidStr cap = do
  let subdir = [head uuidStr]
      cachePath = wsDiskCache ws </> subdir </> uuidStr ++ ".mesh"
  onDisk <- doesFileExist cachePath
  if onDisk
    then do
      d <- readFileOffHeap cachePath
      if BS.length d >= 32 then pure d
      else downloadMesh ws uuidStr cap cachePath
    else downloadMesh ws uuidStr cap cachePath

downloadMesh :: WorkerState -> String -> String -> FilePath -> IO BS.ByteString
downloadMesh ws uuidStr cap cachePath = do
  let url = cap ++ "/?mesh_id=" ++ uuidStr
  req <- HC.parseRequest url
  resp <- HC.httpLbs req (wsMgr ws)
  let body = BS.toStrict (HC.responseBody resp)
      status = HC.responseStatus resp
  when (HT.statusCode status /= 200) $
    fail $ "HTTP " ++ show (HT.statusCode status)
  when (BS.length body < 32) $
    fail "Response too small"
  createDirectoryIfMissing True (wsDiskCache ws </> [head uuidStr])
  BS.writeFile cachePath body
  pure body

-- | Decode mesh and write vertex/index data to temp file.
writeMeshToFile :: WorkerState -> String -> BS.ByteString -> IO ()
writeMeshToFile ws uuidStr meshData = do
  case decodeMeshAsset meshData of
    Nothing -> fail "decodeMeshAsset failed"
    Just lod -> case decodeMeshLOD lod of
      Nothing -> fail "decodeMeshLOD failed"
      Just dm -> do
        let isRigged = dmIsRigged dm
            staticV  = dmStaticVerts dm
            skinnedV = dmSkinnedVerts dm
            idxs     = dmIdxs dm
            ranges   = dmRanges dm
            mSkin    = dmSkinInfo dm

            vertCount = if isRigged then VS.length skinnedV else VS.length staticV
            vertByteSize = if isRigged
              then VS.length skinnedV * sizeOf (undefined :: SkinnedPBRVertex)
              else VS.length staticV * sizeOf (undefined :: PBRVertex)
            idxByteSize = VS.length idxs * sizeOf (undefined :: Word16)
            rangeCount = length ranges
            jointCount = maybe 0 (length . siJointNames) mSkin

            tmpPath = wsTempDir ws </> uuidStr ++ ".mesh.tmp"
            finalPath = wsTempDir ws </> uuidStr ++ ".mesh"

        withBinaryFile tmpPath WriteMode $ \fh -> do
          -- Header: 20 bytes
          hdr <- mallocBytes 20 :: IO (Ptr Word8)
          pokeByteOff hdr 0 (if isRigged then 1 else 0 :: Word8)
          pokeByteOff hdr 1 (0 :: Word8)
          pokeByteOff hdr 2 (0 :: Word8)
          pokeByteOff hdr 3 (0 :: Word8)
          pokeByteOff hdr 4 (fromIntegral vertCount :: Word32)
          pokeByteOff hdr 8 (fromIntegral (VS.length idxs) :: Word32)
          pokeByteOff hdr 12 (fromIntegral rangeCount :: Word32)
          pokeByteOff hdr 16 (fromIntegral jointCount :: Word32)
          hPutBuf fh hdr 20
          free hdr

          -- Vertex data (flat binary, Storable layout)
          if isRigged
            then VS.unsafeWith skinnedV $ \ptr ->
                   hPutBuf fh (castPtr ptr :: Ptr Word8) vertByteSize
            else VS.unsafeWith staticV $ \ptr ->
                   hPutBuf fh (castPtr ptr :: Ptr Word8) vertByteSize

          -- Index data
          VS.unsafeWith idxs $ \ptr ->
            hPutBuf fh (castPtr ptr :: Ptr Word8) idxByteSize

          -- Submesh ranges: rangeCount * 8 bytes
          when (rangeCount > 0) $ do
            rngBuf <- mallocBytes (rangeCount * 8) :: IO (Ptr Word8)
            forM_ (zip [0..] ranges) $ \(i, (startIdx, idxCnt)) -> do
              pokeByteOff rngBuf (i * 8)     (fromIntegral startIdx :: Word32)
              pokeByteOff rngBuf (i * 8 + 4) (fromIntegral idxCnt :: Word32)
            hPutBuf fh rngBuf (rangeCount * 8)
            free rngBuf

        renameFile tmpPath finalPath

        atomically $ writeTQueue (wsOutputQueue ws) $
          -- M16-followup: emit the temp PATH as the LAST field. With the path mid-line, a
          -- space in it (Windows %TEMP% under a username containing a space, e.g.
          -- "C:\Users\John Smith\...") shifted the fixed count fields, so the client's
          -- readMaybe parse failed and the mesh dropped to the "malformed DONE" fallback —
          -- i.e. that user's meshes never loaded. Path-last lets the client take it as the
          -- tail token (unwords) so embedded spaces survive. (Matches Texture/WorkerClient.)
          unwords [ "DONE", uuidStr
                  , if isRigged then "1" else "0"
                  , show vertCount, show (VS.length idxs)
                  , show rangeCount, show jointCount
                  , finalPath ]

