{-# LANGUAGE OverloadedStrings #-}
-- capture-files-selftest: EVERY file of a release recording is searched for the pictures of avatars' looks.
--
-- The program makes one recording as the viewer does: it opens the writer, hands it messages and web answers, closes it, and lets
-- the asset collector (Viewer.AssetVacuum) write the list and the folder of assets beside it, fetched from a small web server on
-- 127.0.0.1. The recording has a folder of its own, and everything that lies there at the end is read.
--   F0  every kind of file is there, and eight assets
--   F1  no picture of a look stands in any file's name or content, as bytes or as text in four spellings
--   F2  the search itself: such an id planted in each file, as content and as a name, in each spelling, is found
--   F3  the list names each picture of a look by a stand-in and each picture of the world by its own id
--   F4  each asset opens under its name in the list and is what the server has for the picture itself
--   F5  a look that stands in the recording has the same stand-ins in the list
-- --neg: the collector is not told which pictures were on avatars, so the one that the recording did not take keeps its name:
--        F1 and F3 must fail, the others must not.
-- The program links the capture-only writer (-DBG_CAPTURE without BG_DEV_TOOLS), like capture-release-selftest.
module Main (main) where

import Control.Concurrent (forkIO)
import Control.Exception (SomeException, finally, try)
import Control.Monad (forM, forever, void, when)
import Data.Char (toUpper)
import Data.IORef
import Data.List (isPrefixOf, isSuffixOf, sort)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Char8 as BS8
import qualified Network.Socket as NS
import qualified Network.Socket.ByteString as NSB
import System.Directory
import System.Environment (getArgs, setEnv)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (hFlush, stdout)
import Test.QuickCheck (generate, vectorOf)

import LLCommon.UUID (LLUUID(..), imgDefaultAvatar)
import qualified Viewer.AssetVacuum as Vacuum
import qualified Viewer.NetCapPrivacy as P
import qualified Viewer.NetworkCapture as NC
import qualified Viewer.ReplayAssets as RA

import NetCapSynth

-- | The text of an id as the viewer writes it.
txt :: Id -> String
txt = BS8.unpack . P.uuidTextLower

-- | An id as bytes, and as text small and big, with and without its dashes.
spellings :: Id -> [BS.ByteString]
spellings p = p : [ BS8.pack (f (g (txt p))) | f <- [id, map toUpper], g <- [id, filter (/= '-')] ]

-- | A web server on 127.0.0.1 that gives this answer to the first line of a request. Its port.
serve :: (BS.ByteString -> BS.ByteString) -> IO Int
serve answer = do
  sock <- NS.socket NS.AF_INET NS.Stream NS.defaultProtocol
  NS.bind sock (NS.SockAddrInet 0 (NS.tupleToHostAddress (127, 0, 0, 1)))
  NS.listen sock 64
  port <- NS.socketPort sock
  void $ forkIO $ forever $ do
    (c, _) <- NS.accept sock
    void $ forkIO $ void (try (talk c `finally` NS.close c) :: IO (Either SomeException ()))
  pure (fromIntegral port)
  where
    talk c = do
      asked <- request c BS.empty
      let b = answer (BS8.takeWhile (/= '\r') asked)
      NSB.sendAll c ("HTTP/1.1 200 OK\r\nContent-Type: image/x-j2c\r\nContent-Length: " <> BS8.pack (show (BS.length b))
                     <> "\r\nConnection: close\r\n\r\n" <> b)
    request c got
      | "\r\n\r\n" `BS.isInfixOf` got = pure got
      | otherwise = do
          more <- NSB.recv c 4096
          if BS.null more then pure got else request c (got <> more)

-- | Every file under this folder: its path from there on, and what is in it.
allFiles :: FilePath -> IO [(FilePath, BS.ByteString)]
allFiles top = go ""
  where
    go rel = do
      names <- sort <$> listDirectory (top </> rel)
      concat <$> forM names (\n -> do
        let here = if null rel then n else rel </> n
        isDir <- doesDirectoryExist (top </> here)
        if isDir then go here else do { b <- BS.readFile (top </> here); pure [(here, b)] })

main :: IO ()
main = do
  neg <- ("--neg" `elem`) <$> getArgs
  tmp <- getTemporaryDirectory
  let root = tmp </> "capture_files_selftest"
      lad  = root </> "localappdata"
      run  = root </> "recording"
      path = run </> "evening.nrpcap"
  there <- doesDirectoryExist run
  when there (removeDirectoryRecursive run)          -- a folder of this program alone, under the temp folder
  mapM_ (createDirectoryIfMissing True) [lad, run]
  -- the seal key store and the place of the files are read from here: set them before anything opens a recording
  setEnv "LOCALAPPDATA" lad
  setEnv "OPENGIRL_NETCAPTURE_PATH" path
  passed <- newIORef (0 :: Int)
  failed <- newIORef (0 :: Int)
  let check name ok = do
        putStrLn ((if ok then "ok   " else "FAIL ") ++ name) >> hFlush stdout
        modifyIORef' (if ok then passed else failed) (+ 1)

  people <- generate (vectorOf 5 genId)
  looksI <- generate (vectorOf 8 genId)
  worldI <- generate (vectorOf 3 genId)
  let who n   = people !! n
      look n  = looksI !! n       -- 0 to 7: the pictures on avatars
      world n = worldI !! n       -- 0 and 1: pictures in the world, 2: a mesh
      LLUUID anyone = imgDefaultAvatar
      picture n = BS.pack [0xFF, 0x4F, 0xFF, 0x51] <> "picture " <> BS8.pack (show (n :: Int))
      pictures  = zip [0 ..] (looksI ++ worldI)
      answer line = case [ n | (n, p) <- pictures, BS8.pack (txt p) `BS.isInfixOf` line ] of
        (n : _) -> picture n
        []      -> "unknown"
  port <- serve answer
  let base      = "http://127.0.0.1:" ++ show port
      bakeOf w p = base ++ "/texture/" ++ txt (who w) ++ "/head/" ++ txt (look p)
      texOf p   = base ++ "/cap/?texture_id=" ++ txt p
      zb n      = B.byteString (BS.replicate n 0)
      frm       = Frm 0 1 []
      te first faces = first <> BS.concat [ m <> p | (m, p) <- faces ] <> "\0" <> BS.pack [255, 254 .. 200]
      one       = BS.pack [0x01]
      two       = BS.pack [0x82, 0x00]
      seenBy w t = datagram frm (low 158 <> bs (who w) <> zb 1 <> v2 t <> zb 4)
      drawn full kind t = datagram frm
        ( high 12 <> zb 10 <> B.word8 1 <> B.word32LE 1234 <> B.word8 0 <> bs full <> B.word32LE 9 <> B.word8 kind <> zb 2
        <> zb 12 <> v1 "" <> zb 4 <> zb 4 <> zb 23 <> v2 t <> v1 "" <> v2 "" <> v2 "" <> v1 "" <> zb 4 <> v1 "" <> v1 "" <> v1 ""
        <> zb 16 <> zb 16 <> zb 10 <> zb 24 )
      moved t   = datagram frm (high 15 <> zb 10 <> B.word8 1 <> v1 (bld (B.word32LE 1234 <> zb 1 <> B.word8 1 <> zb 54))
                                <> v2 (bld (B.word32LE (fromIntegral (BS.length t)) <> bs t)))
      gets u body = do rid <- NC.captureHttpReqAlloc "GET" u ""
                       NC.captureHttpResp rid 200 "image/x-j2c" body
  NC.initCaptureFromEnv
  NC.captureUdpRecv (seenBy 0 (te (look 0) [(one, look 1), (two, look 2), (one, anyone)]))
  NC.captureUdpRecv (drawn (who 1) 47 (te (look 3) []))
  NC.captureUdpRecv (moved (te (look 4) []))                              -- this one has left when the recording ends
  NC.captureUdpRecv (seenBy 2 (BS.take 20 (te (look 5) [(one, look 6)])))   -- cut: the recording does not take its pictures
  NC.captureUdpRecv (drawn (world 2) 9 (te (world 0) [(one, world 1)]))
  gets (bakeOf 0 1) (picture 1)
  gets (bakeOf 3 7) (picture 7)                                           -- somebody of whom only this address is seen
  gets (texOf (look 0)) (picture 0)
  gets (texOf (world 0)) (picture 8)
  NC.captureMeshFetchEvent "request" (txt (world 2)) 1 2 1 "http" 0
  rid <- NC.captureRenderMaterialsRequest "POST" (base ++ "/cap/materials") "application/llsd+xml" "<llsd><undef /></llsd>"
  NC.captureHttpResp rid 200 "application/llsd+xml" "<llsd><undef /></llsd>"
  NC.closeCaptureSingleton
  Vacuum.runAssetVacuum Vacuum.emptyVacuumInputs
    { Vacuum.viBakes         = [ (txt (who w), "head", txt (look p)) | (w, p) <- [(0, 1), (3, 7)] ]
    , Vacuum.viTextures      = map txt (map world [0, 1] ++ map look [0, 3, 4, 5])
    , Vacuum.viLooks         = [ txt (look 5) | not neg ]
    , Vacuum.viGetTexCap     = base ++ "/cap"
    , Vacuum.viAppearanceUrl = base
    }

  files <- allFiles run
  name  <- NC.captureAssetNames []
  let kinds    = [ ".nrpcap", ".idx", ".meshfetch.jsonl", ".rendermaterials.jsonl", RA.manifestSuffix ]
      assets   = [ f | (f, _) <- files, ".assets" `isSuffixOf` takeWhile (`notElem` ("/\\" :: String)) f ]
      found (f, b) = [ (f, n) | (n, p) <- zip [0 :: Int ..] looksI, form <- spellings p
                              , form `BS.isInfixOf` b || form `BS.isInfixOf` BS8.pack f ]
      hits     = concatMap found files
      planted  = [ [ (f, BS.take 7 b <> form <> BS.drop 7 b), (f ++ BS8.unpack form, b) ] | (f, b) <- files, form <- spellings (look 6) ]
      nameOf   = name . txt
      standIn t = take 23 (txt (P.standInBytes 0)) `isPrefixOf` t
      wanted   = [ (nameOf (look p), "bake", p) | p <- [1, 7] ] ++ [ (nameOf (look p), "tex", p) | p <- [0, 3, 4, 5] ]
      ordinary = [ (txt (world n), "tex", 8 + n) | n <- [0, 1] ]
      listed   = [ l | (f, b) <- files, RA.manifestSuffix `isSuffixOf` f, l <- lines (filter (/= '\r') (BS8.unpack b)), take 1 l /= "#" ]
  check ("F0  every kind of file is there, and eight assets (" ++ show (length files) ++ " files, " ++ show (length assets) ++ " assets)")
    (all (\k -> any ((k `isSuffixOf`) . fst) files) kinds && length assets == 8)
  check ("F1  no picture of a look stands in a name or a content; found: " ++ show (take 6 hits)) (null hits)
  check ("F2  one planted in each file, as content and as a name, in each of five spellings, is found (" ++ show (2 * length planted) ++ ")")
    (not (null planted) && all (all (\x -> 6 `elem` map snd (found x))) planted)
  check ("F3  the list: looks by their stand-ins, the world's pictures by their own ids; it says: " ++ show (map (take 40) listed))
    (sort listed == sort [ n ++ " " ++ c | (n, c, _) <- wanted ++ ordinary ] && all (\(n, _, _) -> standIn n) wanted
     && not (any (\(n, _, _) -> standIn n) ordinary))
  seal <- NC.captureSealKey
  opened <- forM (wanted ++ ordinary) $ \(n, c, p) -> do
    b <- RA.lookupBundleAssetIn (Right <$> seal) (path ++ ".assets") (if c == ("bake" :: String) then RA.ACBake else RA.ACTex) n
    pure (b == Just (picture p))
  check ("F4  each asset opens under its name in the list and is the picture itself: " ++ show opened) (and opened && not (null opened))
  recording <- BS.readFile path
  let bodies = case P.parseCapture recording of
        Right (_, recs) -> [ maybe p P.upBody (P.splitUdp p) | P.CRUdp _ _ _ p <- recs ]
        Left _          -> []
      bytesOf t = case [ b | n <- [0 .. 200], let b = P.standInBytes n, txt b == t ] of { (b : _) -> b; [] -> "not a stand-in" }
      s         = bytesOf . nameOf . look
  check "F5  the recording has the stand-ins of the list: a look with three pictures, somebody drawn, somebody who moves"
    (all (\t -> any (t `BS.isInfixOf`) bodies)
         [ te (s 0) [(one, s 1), (two, s 2), (one, anyone)], te (s 3) [], te (s 4) [] ])

  np <- readIORef passed
  nf <- readIORef failed
  if nf == 0
    then putStrLn ("CAPTURE-FILES-SELFTEST PASS " ++ show np ++ "/" ++ show np) >> exitSuccess
    else do
      putStrLn ("CAPTURE-FILES-SELFTEST FAIL " ++ show nf ++ " of " ++ show (np + nf) ++ (if neg then " (NEG run: expected)" else ""))
      exitFailure
