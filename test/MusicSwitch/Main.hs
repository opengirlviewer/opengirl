{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Music off means no connection (2026-12-22). Before, MUS in the menu bar only set the volume to 0 and Stop did
-- nothing while music played: the PC stayed connected to the land's music server, and that server went on seeing the
-- person's address.
--
-- This program is both ends: a small music server on 127.0.0.1 that counts connections and sends silent MP3 frames,
-- and the real audio worker (this program again, with --audio-worker), driven by the viewer's own music code
-- (Viewer.MusicSwitch). Exit 0 = PASS. ~50 s.
module Main (main) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, finally, try)
import Control.Monad (forever, unless, void, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (digitToInt)
import Data.IORef
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import Network.Socket
import Network.Socket.ByteString (recv, sendAll)
import System.Directory (createDirectoryIfMissing, doesFileExist, getTemporaryDirectory, removeFile, setCurrentDirectory)
import System.Environment (getArgs)
import System.Exit (ExitCode(..), exitWith)
import System.IO (BufferMode(..), hSetBuffering, hSetEncoding, stderr, stdout, utf8)
import System.Timeout (timeout)

import Audio.WorkerClient
import Audio.WorkerMain (audioWorkerMain)
import Viewer.GUI.PanelState (GUIState(..), loadPreferences, newGUIState)
import Viewer.MusicSwitch
import Viewer.UITypes (UIEvent(..))

-- | The music server: its port, the path of every connection so far (newest first), how many are open now.
data Server = Server Int (IORef [T.Text]) (IORef Int)

startServer :: IO Server
startServer = do
  sock <- socket AF_INET Stream defaultProtocol
  bind sock (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
  listen sock 16
  port <- socketPort sock
  seen <- newIORef []
  open <- newIORef 0
  void $ forkIO $ forever $ do
    (c, _) <- accept sock
    void $ forkIO $ void (try (serve seen open c) :: IO (Either SomeException ()))
  pure (Server (fromIntegral port) seen open)

serve :: IORef [T.Text] -> IORef Int -> Socket -> IO ()
serve seen open c = do
  atomicModifyIORef' open (\n -> (n + 1, ()))
  body `finally` (atomicModifyIORef' open (\n -> (n - 1, ())) >> close c)
  where
    body = do
      req <- request BS.empty
      let path = case BS8.words req of
            (_ : p : _) -> T.pack (BS8.unpack p)
            _           -> "?"
      atomicModifyIORef' seen (\ps -> (path : ps, ()))
      sendAll c "HTTP/1.0 200 OK\r\nContent-Type: audio/mpeg\r\n\r\n"
      sendAll c (frames 80)
      forever $ threadDelay 200000 >> sendAll c (frames 8)
    request got
      | "\r\n\r\n" `BS.isInfixOf` got = pure got
      | otherwise = recv c 4096 >>= \more -> if BS.null more then pure got else request (got <> more)
    -- 128 kbit/s, 44.1 kHz, stereo, nothing in it: 26 ms of silence each
    frames n = BS.concat (replicate n (BS.pack [0xFF, 0xFB, 0x90, 0x00] <> BS.replicate 413 0))

-- | True as soon as it holds, False when it didn't within that many seconds.
within :: Double -> IO Bool -> IO Bool
within secs cond = go (ceiling (secs * 20) :: Int)
  where go n = cond >>= \ok -> if ok || n <= 0 then pure ok else threadDelay 50000 >> go (n - 1)

-- | It holds during all of that time.
during :: Double -> IO Bool -> IO Bool
during secs cond = not <$> within secs (not <$> cond)

main :: IO ()
main = do
  -- Both ends write UTF-8, as the viewer does at its start. Without it the worker ended at its own log line with an
  -- arrow in it ("Fade-out complete", at a change from one land's music to another's), and this end at a long dash.
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  args <- getArgs
  if "--audio-worker" `elem` args then audioWorkerMain else test

test :: IO ()
test = do
  hSetBuffering stdout LineBuffering
  ended <- timeout 180000000 rows
  when (ended == Nothing) $ putStrLn "MUSIC-SWITCH FAIL gave up after 180 s" >> exitWith (ExitFailure 3)

rows :: IO ()
rows = do
  dir <- (++ "/opengirl-music-switch-test") <$> getTemporaryDirectory
  createDirectoryIfMissing True dir
  setCurrentDirectory dir   -- preferences.txt and audio_worker.log go there
  old <- doesFileExist "preferences.txt"
  when old $ removeFile "preferences.txt"
  fails <- newIORef (0 :: Int)
  Server port seenRef openRef <- startServer
  mWorker <- spawnAudioWorker
  case mWorker of
    Nothing -> putStrLn "FAIL  no audio worker" >> exitWith (ExitFailure 2)
    Just w  -> do
      gs <- newGUIState
      writeIORef (gsParcelMusicMuted gs) False
      let row name ok = do
            seen <- readIORef seenRef
            open <- readIORef openRef
            putStrLn $ (if ok then "ok    " else "FAIL  ") ++ name ++ "   [open " ++ show open ++ ", so far "
              ++ unwords (map T.unpack (reverse seen)) ++ "]"
            unless ok $ modifyIORef' fails (+ 1)
          now n paths = do
            seen <- readIORef seenRef
            open <- readIORef openRef
            pure (open == (n :: Int) && reverse seen == paths)
          -- what the viewer does when a parcel answer comes in, about once a second, and at a teleport
          arrive g path = do
            writeIORef (gsParcelMusicURL g) $! if T.null path then "" else "http://127.0.0.1:" <> T.pack (show port) <> path
            applyMusic g True w
          everySecond g = applyMusic g False w
          teleport g = do
            workerKill w
            writeIORef (gsParcelMusicURL g) ""
            writeIORef (gsMusicPlaying g) False
            workerSetSfx w 0.5   -- the volume lines start the worker again
          click e = musicEvent gs (Just w) e
          mus = click (ButtonClicked 7012)

      arrive gs "/a"
      within 10 (now 1 ["/a"]) >>= row "music on: one connection to the land's server"
      workerSetVolume w 0 >> workerStopStream w
      during 2 (now 1 ["/a"]) >>= row "(witness) the old way, volume 0 and STOP_STREAM, leaves it open"

      mus
      within 3 (now 0 ["/a"]) >>= row "MUS off ends the connection"
      arrive gs "/b" >> everySecond gs
      during 3 (now 0 ["/a"]) >>= row "MUS off, another parcel: no new connection"
      teleport gs
      workerGeneration w >>= row "(witness) the teleport started a new worker" . (== 2)
      arrive gs "/c" >> everySecond gs
      during 4 (now 0 ["/a"]) >>= row "MUS off, after a teleport: no new connection"
      mus
      within 10 (now 1 ["/a", "/c"]) >>= row "MUS on: the music of the land the person is in now"
      click (SliderChanged 19101 0)
      during 2 (now 1 ["/a", "/c"]) >>= row "the volume slider at 0 is only a volume"

      click (ButtonClicked 19100)
      within 3 (now 0 ["/a", "/c"]) >>= row "Stop ends the connection"
      arrive gs "/c" >> arrive gs "" >> arrive gs "/c" >> everySecond gs
      during 3 (now 0 ["/a", "/c"]) >>= row "stopped: the same address again starts nothing"
      arrive gs "/d"
      within 10 (now 1 ["/a", "/c", "/d"]) >>= row "stopped: another land's address plays"
      arrive gs "/c"
      within 10 (now 1 ["/a", "/c", "/d", "/c"]) >>= row "back on the first land: it plays, Stop was used up"
      click (ButtonClicked 19100)
      _ <- within 3 (now 0 ["/a", "/c", "/d", "/c"])
      click (ButtonClicked 19100)
      within 10 (now 1 ["/a", "/c", "/d", "/c", "/c"]) >>= row "Stop, then Play: it plays again"

      click (ButtonClicked 19102)
      within 3 (now 0 ["/a", "/c", "/d", "/c", "/c"]) >>= row "Mute in the music player ends the connection"
      teleport gs
      click (ButtonClicked 19102)
      during 3 (now 0 ["/a", "/c", "/d", "/c", "/c"]) >>= row "Unmute right after a teleport: not the old land's address"
      arrive gs "/e"
      within 10 (now 1 ["/a", "/c", "/d", "/c", "/c", "/e"]) >>= row "and the new land's when it is here"

      modifyIORef' (gsParcelMusicMuted gs) not   -- the settings panel flips the switch itself
      click (CheckboxToggled 19011 True)
      within 3 (now 0 ["/a", "/c", "/d", "/c", "/c", "/e"]) >>= row "the settings' checkbox ends the connection"
      writeIORef (gsParcelMusicMuted gs) False   -- settings loaded: nobody clicked
      everySecond gs
      within 10 (now 1 ["/a", "/c", "/d", "/c", "/c", "/e", "/e"]) >>= row "switched on without a click: plays within the next second"
      writeIORef (gsParcelMusicMuted gs) True
      everySecond gs
      within 3 (now 0 ["/a", "/c", "/d", "/c", "/c", "/e", "/e"]) >>= row "switched off without a click: ended within the next second"

      -- the next start: MUS off is in the file already, although this session never ended properly
      writeIORef (gsParcelMusicMuted gs) False
      mus
      workerKill w
      next <- newGUIState
      writeIORef (gsParcelMusicMuted next) False
      loadPreferences next "preferences.txt"
      readIORef (gsParcelMusicMuted next) >>= row "the next start: music is still off"
      arrive next "/f" >> everySecond next
      during 3 (now 0 ["/a", "/c", "/d", "/c", "/c", "/e", "/e"]) >>= row "the next start: no connection"

      -- The pipe to the worker is UTF-8. In the PC's code page the write threw at a letter the page lacks (a Windows
      -- account name in the path of a sound, a land's music address): the worker was given up, and the next command
      -- started another one. No code page but UTF-8 has all three of these letters.
      let letters = map toEnum [0x0456, 0x00E3, 0x3086] :: String
          plain   = dir ++ "/sound.ogg"
          strange = dir ++ "/sound " ++ letters ++ ".ogg"
          connected n = (== (n :: Int)) <$> readIORef openRef
          -- The whole log, not "what is new since": a worker that is started again writes from the first byte of the file.
          -- This run emptied it (spawnAudioWorker), and only the rows below use these names.
          logText = either (\(_ :: SomeException) -> T.empty) (TE.decodeUtf8With TE.lenientDecode)
                      <$> try (BS.readFile "audio_worker.log")
          logged what path = any (\l -> what `T.isInfixOf` l && T.pack path `T.isInfixOf` l) . T.lines <$> logText
          goesOn txt = let (upTo, rest) = T.breakOnEnd (T.pack strange) txt
                       in not (T.null upTo) && "SFX play #" `T.isInfixOf` rest
      BS.writeFile plain silentOgg
      BS.writeFile strange silentOgg
      workerPlaySfx w 1 plain
      within 5 (logged "SFX play #" plain) >>= row "a sound file goes through the pipe and plays"
      before <- workerGeneration w
      -- What counts here is that the name arrives. The file itself stays shut: its name goes on to the decoder in the
      -- PC's code page (withCString in Audio.Engine), so the sound is silent, and the worker says so.
      workerPlaySfx w 1 strange
      workerLoopStart w "object" 1 strange
      workerPlaySfx w 1 plain
      within 5 (logged "SFX " strange) >>= row "a sound's path with letters outside the code page arrives whole"
      within 5 (logged "LOOP " strange) >>= row "the same for a loop"
      within 5 (goesOn <$> logText) >>= row "the worker lives on: the next sound plays"
      -- The same for music: our own parser wants such letters as %XX and refuses the address.
      writeIORef (gsParcelMusicMuted next) False
      arrive next ("/" <> T.pack letters)
      within 10 (T.isInfixOf "Bad URL" <$> logText) >>= row "a music address with such letters arrives (and is refused there)"
      arrive next "/g"
      within 10 (connected 1) >>= row "the next land's music plays"
      writeIORef (gsParcelMusicMuted next) True
      everySecond next
      within 3 (connected 0) >>= row "and MUS off ends it"
      after <- workerGeneration w
      alive <- workerIsAlive w
      row "one worker did all of that, none was started again" (alive && after == before)

      workerKill w
      n <- readIORef fails
      putStrLn (if n == 0 then "MUSIC-SWITCH PASS" else "MUSIC-SWITCH FAIL rows=" ++ show n)
      exitWith (if n == 0 then ExitSuccess else ExitFailure 1)

-- | A quarter of a second of silence as an Ogg Vorbis file (2707 bytes, written with libsndfile), in hex.
silentOgg :: BS.ByteString
silentOgg = BS.pack (bytes (concat
  [ "4f6767530002000000000000000054c5802600000000ed4a7a59011e01766f726269730000000001401f000000000000b0360000000000009901"
  , "4f6767530000000000000000000054c5802601000000092865640b5affffffffffffffffffb503766f7262697334000000586970682e4f726720"
  , "6c6962566f72626973204920323032303037303420285265647563696e6720456e7669726f6e6d656e74290100000012000000454e434f444552"
  , "3d6c6962736e6466696c650105766f726269731242435601000001000c5214212519534a630895525229051d63505b471d63d439462164105388"
  , "4919a57b4f2a95584ac811525829451d534c534995529629451d631453482153d63165a173144b864909256c4dae74164be899639631461d63ce"
  , "5a4a9d63d631451d63525249a173183a662564143a46c5e8627c303a95a24228bec7de52e92d858a5b8abdd71a53eb2d84184b69c1086173edb5"
  , "d5dc4a6ac518638c31c6c5e2532882d09055000001000040040142435601000a0000c2500c455180d0905500400600800014457114c7711c4792"
  , "24cb024243560100400000020000288ee12892234992645996655996a67996a8b9aa2ffbae2eebaeedeaba0e8486ac0400c8000018862187de49"
  , "cc90539049262955cc3908a1f50e39e51464d252c698628c51ce90530c31053186d0298510d44e39a50c220843489d64ce204b3de8e062e73810"
  , "1ab22200880200008c418c21c690730c4a0621728e49c82044ce39299d944c4a28adb49649092d95d622e79c944e4a26a5b41652cba494d6422b"
  , "050000043800000458088586ac0800a20000108390524829c494624e318794528e29c79052cc39c598728c31e82054cc31c81c844829c518734e"
  , "39e620640c2ae61c840c32010000010e0000011642a1212b02803801008324699aa569a268699a287aa6a8aaa228aaaae579a6e999a6aa7aa2a9"
  , "aaa6aabaaea9aaae6c799e697aa6a8aa9e29aaaaa9aaae6baaaaeb8aaa6acba6abdab6e9aab6eccab26ebbb2acdb9eaacab6a9bab26eaaae6dbb"
  , "b26cebae2cdbbae479aaea99a6eb7aa6e9baaaebdab2eabab2ed99a6eb8aaa2bdba6ebcab2ebcab6adcab2ae6ba6e9baa2abdaaea9bab2edcaae"
  , "6dbbb2acfba6ebeab6eacabaaecab2eedbb6aefbb2ad0bbbe8bab6aecaaeaeabb2acebb22debb66cdb42c9f354d5334dd7f54cd37555d7b56dd5"
  , "756d5b334dd7355d579645d57565d595755d75655bf74cd3754d579565d35565599565dd7665579745d7b56d55967d5d75655f976dddf76559d7"
  , "7dd375755b9565db576559f7655df78559b77ddd53555b375d57d74dd7d57d5bd77d61b66ddf175d57d755d9d685559675dfd67d6598759d30ba"
  , "aeaeabb6ecebaa2cebbeaeebc630ebba30acba6dfcaead0bc3abebc6b1ebbeaedcbe8f6adbbef0eab631bcba6e1cbbb01bbfedfbc6b1a9aa6d9b"
  , "aeabeba62bebba6cebbe6febba718caeabebaa2cfbbaeacabe6febbaf0ebbe2f0ca3ebeaba2acbbab0dab2afcbba2e0cbbae1bc36adbc2eedaba"
  , "70ccb22e0cb7ef2bc7af0b43d5b685e1d575a3abdbc66f0bc3d23776be000080010700800013ca40a1212b02803801000621081563102ac62084"
  , "10520a21a454310621630e4ac61c94104a492194d22ac620648e49c81c93104a68a994d04a28a5a5504a4ba194d6526a2da6d45a0ca1b4144a69"
  , "ad94d25a6a29b6d4526c15631032e7a4648e4928a5b4564a6929734c4ac6a0a40e422aa5a4d24a49ad65ce49c9a0a3d23948a9a4d25249a9b550"
  , "4a6ba194d64a4ab1a5d24a6dadc51a4a692da4d25a49a9b5d4526dadb55a23c620648c41c99c93524a49a994d25ae69c940e3a2a9983924a29a9"
  , "959252ac9893d2412825838c4a49a5b5924a2ba194d64a4ab185525a6badd598524b3594925a49a9c5504a6badb51a532b358550520ba5b4164a"
  , "69adb5566b6a2db650426ba1a4164b2a31b516636dadc5184a69ada4125b29a9c5165b8dadb558534b359692626cadd5d84a2d39d65a6b4a2dd6"
  , "d2528cadb5985b4cb9c5586b0d25b4164a69ad94d25a4aadc5d65aada194d64a2ab195925a6cadd5d85a8c3594d2622929b5904a6cadb5585b6c"
  , "35a696626cb1d558528b31c658734bb5d5945a8badb5584b2b35c6186b6e35e5520000c080030040800965a0d090950040140000600c638c4168"
  , "1472cc39298d52ce392725730e42082965ce410821a5ce3908a5b4d43907a19494422929a5145b2825a5d65a2c0000a0c0010020c0064d89c501"
  , "0a0d59090044010020c628c51884c620a51883d018a31463102aa518730e42a51463ce41c81873ce41291963ce41272584104229a584104228a5"
  , "940200000a1c0000026cd094581ca0d090150140140000600c620c31862074523a2911844c4a27a591125a0b2965964a8a25c6cc5a89adc4d848"
  , "09ad85d6326b25c6d26246adc458622a0000ecc00100ecc04228346425009007004018a31463ce39671062cc390821340831e61c84102ac69c73"
  , "0e42081563ce39072184ce39e720841042e79c73104208a183104208a594d241082184524ae92084104229a574104208a194520a00002a700000"
  , "08b05164738291a0424356020079000080314a392725a54629c620a4145ba3146310526aad620c424aadc558310621a5d662ec20a4d45a8cb576"
  , "10526a2dc65a434aadc5586bce21a5d662ac35d7d45a8cb5e6dc7b6a2dc65a73ceb90000dc050700b0031b45362718092a346425009007004020"
  , "a414638c398794628c31e79c434a31c69873ce29c61873ce39e714638c39e79c738c31e79c73ce39c69873ce39e79c73ce39e7a0839039e79c73"
  , "d041e89c73ce39082174ce39e71c84100a00002a70000008b05164738291a04243560200e10000803194524a29a594524aa8a394524a29a59452"
  , "0221a594524a29a594524a29a594524a29a594524a29a594524a29a594524a29a594524a29a594524a29a594524a29a594524a29a594524a29a5"
  , "94524a29a594524a29a594524a29a594524a29a594524a29a594524a29a594524a29a594524a29a594524a29a594524a2995524a29a594524a29"
  , "a594524a29a50020df0a0700ff071b6758493a2b1c0d2e34642500100e000018c318848c392725a5863108a5744e4a4925358c4128a57312524a"
  , "2983d05a6aa5a4d2524a198494620b2195945a0aa5b4566b29a9b594522829c51a4b4aa9a5d632e724a4925a4badb6983907a5a4d65a6aadc510"
  , "424ab1b5d6526bb175525249adb5d65a6d2da4945a6b2dc6d6626c25a5965a6ba9c5d65a4ca9b5165b4b2dc6d6624badc5d8628b31c61a0b00e0"
  , "6e70008048b0718695a4b3c2d1e0424356020021010004324a39e79c8310420821528a31e7a08310420821444a31e69c8310420821848c31e720"
  , "84104208a1949031e61c841042082184523ae72084504a09a594524ae71c84104208a594524a092184104228a594524a292184104a29a594524a"
  , "292584104228a594524a29a584104228a594524a29a594104228a594524a29a594124208a194524a29a594524208a594524a29a594524a282184"
  , "524a29a594524a092594524a29a594524a292194524a29a594524a29a5000080030700800023e824a3ca226c34e1c203100000000200024c0081"
  , "01828251080284110800000000000800f80000480a80888868e60c0e10121416181a1c1e202224000000000000000000000000044f6767530004"
  , "d00700000000000054c58026020000009576d4de09010101010101010101000000000000000000"
  ]))
  where
    bytes (a : b : more) = fromIntegral (digitToInt a * 16 + digitToInt b) : bytes more
    bytes _              = []
