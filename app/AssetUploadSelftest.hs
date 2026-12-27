-- | asset-upload-selftest (lane-AVATAR, 2026-12-22): Viewer.Avatar.AssetUpload and its hook in
-- Viewer.UdpCircuit. No grid, no GPU. Exit 0 = every check PASS; each NEG is a broken variant that the same
-- check must reject.
--
-- 1. The packets we send, against bytes written here by hand from the public message template.
-- 2. The messages we read, the same way. Every shorter body and one byte more must be refused.
-- 3. The asset id, against MD5 sums made with coreutils md5sum.
-- 4. Whole uploads against a fake server on a network that loses, delays and repeats. The server reads our
--    datagrams by hand and behaves like Linden's own receiver (llxfermanager.cpp:526-627).
--    NEG: no size in front, no last-packet bit, a repeated request under a new sequence number, starting
--    over when RequestXfer is only delivered twice.
-- 5. Single steps: refusals, requests for anything but our asset (NEG: a variant that answers a file name),
--    wrong confirms, a second request, refusal and abort by the server, a result that comes too early.
-- 6. QuickCheck: random sizes and losses; exactly one result, whatever arrives (NEG: one that reports twice).
-- 7. runUpload: the listener comes and goes, one upload at a time, silence and the repeats in it, a send that throws.
-- 8. The hook: whole datagrams through the real handlePacket, then one upload over loopback sockets.
module Main (main) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar, tryPutMVar)
import Control.Exception (IOException, SomeException, bracket, throwIO, try)
import Control.Monad (forM_, unless, void)
import Data.Bits (shiftL, shiftR, (.&.))
import qualified Data.ByteString as BS
import Data.Char (digitToInt)
import Data.IORef
import Data.List (partition)
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Word (Word8, Word32, Word64)
import GHC.Clock (getMonotonicTime)
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import System.Timeout (timeout)
import Test.QuickCheck (Args (..), Gen, Property, Testable, choose, elements, forAll, frequency, isSuccess,
                        oneof, output, quickCheckWithResult, stdArgs, vectorOf)

import LLCommon.UUID (LLUUID, nullUUID, uuidFromString)
import LLMessage.ZeroCoding (setZeroCodingFlag, zeroCodeEncode)
import qualified Viewer.AccountBlockList as ABL
import qualified Viewer.Avatar.AssetUpload as AU
import qualified Viewer.ReplaySocket as NS
import qualified Viewer.ReplaySocketByteString as NSB
import Viewer.Terrain (newTerrainState)
import Viewer.UdpCircuit (UdpConfig (..), assetUploadLink, handlePacket, newUdpConfig)

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

data Tally = Tally { tFails :: !(IORef Int), tAll :: !(IORef Int) }

check :: Tally -> String -> Bool -> IO ()
check t name ok = do
  putStrLn ((if ok then "PASS  " else "FAIL  ") ++ name)
  modifyIORef' (tAll t) (+ 1)
  unless ok (modifyIORef' (tFails t) (+ 1))

law :: Testable p => Tally -> String -> p -> IO ()
law t name p = do
  r <- quickCheckWithResult stdArgs { maxSuccess = 300, chatty = False } p
  check t name (isSuccess r)
  unless (isSuccess r) (putStrLn (output r))

-- | The same law must break on the broken variant.
negLaw :: Testable p => Tally -> String -> p -> IO ()
negLaw t name p = do
  r <- quickCheckWithResult stdArgs { maxSuccess = 300, chatty = False } p
  check t (name ++ " -> REJECTED") (not (isSuccess r))

-- ---------------------------------------------------------------------------
-- Bytes by hand
-- ---------------------------------------------------------------------------

transactionS, sessionS, assetS, swappedS, strangerS :: String
transactionS = "01020304-0506-0708-090a-0b0c0d0e0f10"
sessionS     = "a1a2a3a4-a5a6-a7a8-a9aa-abacadaeafb0"
-- md5sum over the 32 bytes of the two ids in this order, and the other way round.
assetS       = "0f255979-05d5-6718-512a-1bb2859b9331"
swappedS     = "09de8c30-4d00-4968-e822-da358f05769f"
strangerS    = "77777777-1111-2222-3333-444444444444"

uuid :: String -> LLUUID
uuid = fromMaybe nullUUID . uuidFromString

-- | The 16 wire bytes of a UUID, from its text.
textBytes :: String -> [Word8]
textBytes = pairs . filter (/= '-')
  where
    pairs (a : b : rest) = fromIntegral (digitToInt a * 16 + digitToInt b) : pairs rest
    pairs _ = []

-- | A number in so many bytes, little-endian.
little :: Int -> Word64 -> [Word8]
little count w = [ fromIntegral (w `shiftR` (8 * i)) | i <- [0 .. count - 1] ]

-- | The little-endian number at an offset, so many bytes long.
littleAt :: BS.ByteString -> Int -> Int -> Word64
littleAt b o count = sum [ fromIntegral (BS.index b (o + i)) `shiftL` (8 * i) | i <- [0 .. count - 1] ]

-- | Two transfer ids, and the first one as it goes over the wire.
xferA, xferB :: Word64
xferA = 0x1122334455667788
xferB = 0x99

xferABytes :: [Word8]
xferABytes = [0x88, 0x77, 0x66, 0x55, 0x44, 0x33, 0x22, 0x11]

-- | AssetUploadRequest, sequence number 0x01020304, data "abc": the reliable flag, the number (big-endian),
-- no extra header, Low 333, TransactionID, Type 13, Tempfile 0, StoreLocal 0, the length, the data.
requestBytes :: [Word8]
requestBytes = concat
  [ [0x40, 0x01, 0x02, 0x03, 0x04, 0x00], [0xFF, 0xFF, 0x01, 0x4D], textBytes transactionS
  , [13, 0, 0], [3, 0], [0x61, 0x62, 0x63] ]

-- | SendXferPacket, sequence number 5: no flags, High 18, ID, Packet 1 with the top bit, data 9 8.
chunkBytes :: [Word8]
chunkBytes = concat [[0, 0, 0, 0, 5, 0], [0x12], xferABytes, [1, 0, 0, 0x80], [2, 0], [9, 8]]

-- | AbortXfer, sequence number 6: no flags, Low 157, ID, Result -23016 = 0xFFFFA618.
abortBytes :: [Word8]
abortBytes = concat [[0, 0, 0, 0, 6, 0], [0xFF, 0xFF, 0x00, 0x9D], xferABytes, [0x18, 0xA6, 0xFF, 0xFF]]

-- | One byte put in place of another.
patch :: Int -> Word8 -> BS.ByteString -> BS.ByteString
patch i w b = BS.concat [BS.take i b, BS.singleton w, BS.drop (i + 1) b]

-- | An asset whose chunks all differ from each other.
assetOf :: Int -> BS.ByteString
assetOf size = BS.pack [ fromIntegral (i * 31 + i `div` 1000) | i <- [0 .. size - 1] ]

specFor :: BS.ByteString -> AU.UploadSpec
specFor = AU.UploadSpec (uuid transactionS) (uuid sessionS) 13

-- ---------------------------------------------------------------------------
-- 1. The packets we send
-- ---------------------------------------------------------------------------

packetCases :: Tally -> IO ()
packetCases t = do
  let abc = BS.pack [0x61, 0x62, 0x63]
      requestWith = AU.assetUploadRequestPacket 0x01020304 (uuid transactionS) 13
      request = requestWith False False abc
      same want got = BS.unpack got == want
      flagBytes b = BS.unpack (BS.take 3 (BS.drop 26 b))
  check t "AssetUploadRequest with data == the template's layout (Low 333, reliable)" (same requestBytes request)
  check t "AssetUploadRequest without data ends in the length 0"
    (same (take 29 requestBytes ++ [0, 0]) (requestWith False False BS.empty))
  check t "Tempfile and StoreLocal go into their own bytes"
    (flagBytes (requestWith True False abc) == [13, 1, 0] && flagBytes (requestWith False True abc) == [13, 0, 1])
  check t "a repeat is the same packet with the resent flag, same sequence number"
    (same (0x60 : drop 1 requestBytes) (AU.resentPacket request))
  check t "SendXferPacket == the template's layout (High 18, not reliable)"
    (same chunkBytes (AU.sendXferPacketPacket 5 xferA 0x80000001 (BS.pack [9, 8])))
  check t "AbortXfer == the template's layout (Low 157, not reliable)"
    (same abortBytes (AU.abortXferPacket 6 xferA (-23016)))
  check t "NEG: AssetUploadRequest under number 334 -> REJECTED" (not (same requestBytes (patch 9 0x4E request)))
  check t "NEG: AssetUploadRequest without the reliable flag -> REJECTED" (not (same requestBytes (patch 0 0 request)))
  check t "NEG: SendXferPacket with a big-endian transfer id -> REJECTED"
    (not (same chunkBytes (AU.sendXferPacketPacket 5 0x8877665544332211 0x80000001 (BS.pack [9, 8]))))

-- ---------------------------------------------------------------------------
-- 2. The messages we read
-- ---------------------------------------------------------------------------

-- | A message of the server: message number and body, both written by hand.
data Reply = Reply { rpNumber :: [Word8], rpBody :: [Word8] }

-- | RequestXfer (Low 156): ID, Filename, FilePath, DeleteOnCompletion, UseBigPackets, VFileID, VFileType.
requestXfer :: Word64 -> [Word8] -> [Word8] -> Word8 -> Reply
requestXfer xfer fileName asset kind = Reply [0xFF, 0xFF, 0x00, 0x9C]
  (concat [little 8 xfer, [fromIntegral (length fileName)], fileName, [5, 1, 1], asset, [kind, 0]])

-- | ConfirmXferPacket (High 19): ID, Packet.
confirmXfer :: Word64 -> Word32 -> Reply
confirmXfer xfer n = Reply [0x13] (little 8 xfer ++ little 4 (fromIntegral n))

-- | AbortXfer (Low 157): ID, Result -23016.
abortXfer :: Word64 -> Reply
abortXfer xfer = Reply [0xFF, 0xFF, 0x00, 0x9D] (little 8 xfer ++ [0x18, 0xA6, 0xFF, 0xFF])

-- | AssetUploadComplete (Low 334): UUID, Type, Success.
uploadComplete :: [Word8] -> Word8 -> Bool -> Reply
uploadComplete asset kind ok = Reply [0xFF, 0xFF, 0x01, 0x4E] (asset ++ [kind, if ok then 1 else 0])

-- | What our parsers make of it.
eventOf :: Reply -> Maybe AU.UploadEvent
eventOf (Reply number body) = case number of
  [0xFF, 0xFF, 0x00, 0x9C] -> AU.GotRequestXfer <$> AU.parseRequestXfer bytes
  [0x13]                   -> AU.GotConfirmXfer <$> AU.parseConfirmXfer bytes
  [0xFF, 0xFF, 0x00, 0x9D] -> AU.GotAbortXfer <$> AU.parseAbortXfer bytes
  [0xFF, 0xFF, 0x01, 0x4E] -> AU.GotUploadComplete <$> AU.parseAssetUploadComplete bytes
  _                        -> Nothing
  where bytes = BS.pack body

passwords :: [Word8]
passwords = map (fromIntegral . fromEnum) "passwords.txt" ++ [0]

parserCases :: Tally -> IO ()
parserCases t = do
  let named    = requestXfer xferA passwords (textBytes assetS) 13
      nameless = requestXfer xferA [] (textBytes assetS) 13
      confirm  = Reply [0x13] (xferABytes ++ [7, 0, 0, 0x80])
      stop     = Reply [0xFF, 0xFF, 0x00, 0x9D] (xferABytes ++ [0x18, 0xA6, 0xFF, 0xFF])
      stored   = uploadComplete (textBytes assetS) 13 True
      exact (Reply number body) =
        isJust (eventOf (Reply number body))
        && not (any (isJust . eventOf . Reply number) ((body ++ [0]) : [ take k body | k <- [0 .. length body - 1] ]))
  check t "RequestXfer: transfer id, asset id, type; the file name is stepped over"
    (map eventOf [named, nameless] == replicate 2 (Just (AU.GotRequestXfer (AU.RequestXfer xferA (uuid assetS) 13))))
  check t "RequestXfer: the type is an S16"
    (fmap AU.rxVFileType (AU.parseRequestXfer (BS.pack (take 28 (rpBody nameless) ++ [0xFF, 0xFF]))) == Just (-1))
  check t "ConfirmXferPacket: transfer id and packet number, little-endian"
    (eventOf confirm == Just (AU.GotConfirmXfer (AU.ConfirmXfer xferA 0x80000007)))
  check t "AbortXfer: the result is an S32" (eventOf stop == Just (AU.GotAbortXfer (AU.AbortXfer xferA (-23016))))
  check t "AssetUploadComplete: asset id, type, success"
    (map eventOf [stored, uploadComplete (textBytes assetS) 0xFF False]
       == [ Just (AU.GotUploadComplete (AU.AssetUploadComplete (uuid assetS) 13 True))
          , Just (AU.GotUploadComplete (AU.AssetUploadComplete (uuid assetS) (-1) False)) ])
  forM_ [ ("RequestXfer with a file name", named), ("RequestXfer", nameless), ("ConfirmXferPacket", confirm)
        , ("AbortXfer", stop), ("AssetUploadComplete", stored) ] $ \(name, reply) ->
    check t (name ++ ": every shorter body and one byte more are refused") (exact reply)

-- ---------------------------------------------------------------------------
-- 3. The asset id
-- ---------------------------------------------------------------------------

idCases :: Tally -> IO ()
idCases t = do
  check t "asset id = MD5(transaction id ++ secure session id), as md5sum says"
    (AU.assetIdFor (uuid transactionS) (uuid sessionS) == uuid assetS)
  check t "NEG: the ids the other way round -> REJECTED (md5sum's other answer)"
    (AU.assetIdFor (uuid sessionS) (uuid transactionS) == uuid swappedS && uuid swappedS /= uuid assetS)

-- ---------------------------------------------------------------------------
-- 4. Whole uploads: the fake server
-- ---------------------------------------------------------------------------

data Server = Server
  { svSeen   :: [Word32]                              -- reliable sequence numbers it has handled
  , svOpen   :: Maybe (Word64, Int, [BS.ByteString])  -- transfer, the chunk it waits for, chunks (newest first)
  , svSize   :: Word64                                -- the size that came in front of chunk 0
  , svStored :: Maybe BS.ByteString
  , svPuzzle :: [String]                              -- what it could not make sense of
  }

newServer :: Server
newServer = Server [] Nothing 0 Nothing []

-- | One datagram of ours arrives. The answers carry True when the server sends them reliably. The first
-- argument: the server asks for the data even when the request held it.
serve :: Bool -> BS.ByteString -> Server -> (Server, [(Bool, Reply)])
serve asksAnyway pkt before
  | BS.length pkt < 7 = puzzle "a runt"
  | flags .&. 0x20 /= 0 && number `elem` svSeen before = (before, [])
  | BS.take 4 body == BS.pack [0xFF, 0xFF, 0x01, 0x4D] = request
  | BS.take 4 body == BS.pack [0xFF, 0xFF, 0x00, 0x9D] = (sv { svOpen = Nothing }, [])
  | BS.take 1 body == BS.pack [0x12] = chunk
  | otherwise = puzzle "an unknown message"
  where
    flags = BS.index pkt 0
    number = fromIntegral (littleAt (BS.reverse (BS.take 4 (BS.drop 1 pkt))) 0 4) :: Word32
    body = BS.drop 6 pkt
    sv | flags .&. 0x40 /= 0 = before { svSeen = number : svSeen before }
       | otherwise = before
    puzzle why = (before { svPuzzle = why : svPuzzle before }, [])
    fieldLength o = fromIntegral (littleAt body o 2) :: Int

    request
      | BS.length body < 25 || BS.length body /= 25 + fieldLength 23 = puzzle "a request of a wrong length"
      | flags .&. 0x40 == 0 = puzzle "a request that is not reliable"
      | BS.unpack (BS.take 19 (BS.drop 4 body)) /= textBytes transactionS ++ [13, 0, 0] =
          puzzle "a request with wrong fields"
      | isJust (svOpen sv) || isJust (svStored sv) = puzzle "a second request"
      | fieldLength 23 == 0 || asksAnyway =
          (sv { svOpen = Just (xferA, 0, []) }, [(True, requestXfer xferA [] (textBytes assetS) 13)])
      | otherwise =
          (sv { svStored = Just (BS.drop 25 body) }, [(True, uploadComplete (textBytes assetS) 13 True)])

    packetNumber = fromIntegral (littleAt body 9 4) :: Word32
    count = fromIntegral (packetNumber .&. 0x0FFFFFFF) :: Int     -- decodePacketNum, llxfermanager.cpp:383
    bytes = BS.drop 15 body
    size = if count == 0 then littleAt bytes 0 4 else svSize sv   -- the size comes first, :581-589
    part = if count == 0 then BS.drop 4 bytes else bytes
    confirmed xfer = (False, confirmXfer xfer (fromIntegral count))
    chunk
      | BS.length body < 15 || BS.length body /= 15 + fieldLength 13 = puzzle "a chunk of a wrong length"
      | count == 0 && BS.length bytes < 4 = puzzle "a first chunk without a size"
      | otherwise = case svOpen sv of
          Nothing -> (sv, [])                                     -- a transfer it does not have (any more), :554-561
          Just (xfer, want, got)
            | xfer /= littleAt body 1 8 -> (sv, [])
            | count == want - 1 -> (sv, [confirmed xfer])         -- the last one again, :568-571
            | count /= want -> (sv, [])                           -- any other one, :572-576
            | packetNumber .&. 0x80000000 == 0 ->
                (sv { svOpen = Just (xfer, want + 1, part : got), svSize = size }, [confirmed xfer])
            | otherwise ->
                let whole = BS.concat (reverse (part : got))
                    fits = fromIntegral (BS.length whole) == size
                in ( sv { svOpen = Nothing, svSize = size, svStored = Just whole }
                   , [confirmed xfer, (True, uploadComplete (textBytes assetS) 13 fits)] )

-- ---------------------------------------------------------------------------
-- 4. Whole uploads: the network
-- ---------------------------------------------------------------------------

-- | What goes wrong on the way. Our datagrams and the server's messages are both counted from 0.
data Setup = Setup
  { suLoseThere  :: Int -> Bool                      -- this datagram of ours gets lost
  , suLoseBack   :: Int -> Bool                      -- this message of the server gets lost
  , suLate       :: Int -> Double                    -- this message arrives so many seconds late
  , suTwice      :: Int -> [Double]                  -- this message arrives again, so many seconds later
  , suAsksAnyway :: Bool
  , suBend       :: BS.ByteString -> BS.ByteString   -- what a broken sender does to its datagrams
  , suStep       :: Step                             -- our side
  }

smooth :: Setup
smooth = Setup (const False) (const False) (const 0) (const []) False id AU.stepUpload

data Net = Net
  { ntNow     :: !Double
  , ntUpload  :: AU.Upload
  , ntServer  :: Server
  , ntThere   :: [(Double, BS.ByteString)]             -- on the way to the server, with the arrival time
  , ntBack    :: [(Double, Reply)]                     -- on the way to us
  , ntBackN   :: !Int                                  -- messages the server has sent
  , ntSeq     :: !Word32                               -- our next sequence number
  , ntRequest :: !Word32                               -- the number the request went out under
  , ntSent    :: [(Double, BS.ByteString)]             -- all our datagrams, newest first
  , ntEnds    :: [(Double, Either String LLUUID)]      -- all results, newest first
  }

-- | A whole upload, until ten seconds after its result.
upload :: Setup -> BS.ByteString -> Net
upload su asset = go 1 (foldl (act su) net0 actions0)
  where
    (up0, actions0) = AU.startUpload 0 (specFor asset)
    net0 = Net { ntNow = 0, ntUpload = up0, ntServer = newServer, ntThere = [], ntBack = [], ntBackN = 0
               , ntSeq = 100, ntRequest = 0, ntSent = [], ntEnds = [] }
    go :: Int -> Net -> Net
    go k net
      | now > 400 = net
      | (ended, _) : _ <- ntEnds net, now > ended + 10 = net
      | otherwise = go (k + 1) (moment su (k `mod` 5 == 0) net { ntNow = now })
      where now = fromIntegral k / 20

-- | A twentieth of a second: what has arrived is handled, and the clock ticks for us when asked to.
moment :: Setup -> Bool -> Net -> Net
moment su ticks net0 = if ticks then happen su AU.ClockTick net2 else net2
  where
    (there, thereLater) = partition ((<= ntNow net0) . fst) (ntThere net0)
    net1 = foldl atServer net0 { ntThere = thereLater } (map snd there)
    (back, backLater) = partition ((<= ntNow net0) . fst) (ntBack net1)
    net2 = foldl (\net ev -> happen su ev net) net1 { ntBack = backLater } (mapMaybe (eventOf . snd) back)
    atServer net pkt =
      let (server, replies) = serve (suAsksAnyway su) pkt (ntServer net)
      in foldl (answer su) net { ntServer = server } replies

-- | The server sends a message. Its circuit sends a reliable one that got lost again a second later.
answer :: Setup -> Net -> (Bool, Reply) -> Net
answer su net (reliable, reply) =
  net { ntBackN = i + 1, ntBack = ntBack net ++ [ (at, reply) | at <- arrivals ] }
  where
    i = ntBackN net
    first = ntNow net + 0.1 + suLate su i
    arrivals | not (suLoseBack su i) = first : map (first +) (suTwice su i)
             | reliable = [first + 1]
             | otherwise = []

-- | An event for our side, and all that it does about it.
happen :: Setup -> AU.UploadEvent -> Net -> Net
happen su ev net = foldl (act su) net { ntUpload = up } actions
  where (up, actions) = suStep su (ntNow net) ev (ntUpload net)

act :: Setup -> Net -> AU.UploadAction -> Net
act su net action = case action of
  AU.SendNew out ->
    let number = ntSeq net
        request = case out of { AU.OutRequest{} -> number; _ -> ntRequest net }
    in depart (AU.outgoingPacket number out) net { ntSeq = number + 1, ntRequest = request }
  AU.SendAgain out -> depart (AU.resentPacket (AU.outgoingPacket (ntRequest net) out)) net
  AU.UploadDone asset -> net { ntEnds = (ntNow net, Right asset) : ntEnds net }
  AU.UploadFailed why -> net { ntEnds = (ntNow net, Left why) : ntEnds net }
  where
    depart pkt0 from =
      let pkt = suBend su pkt0
          arrives = not (suLoseThere su (length (ntSent from)))
      in from { ntSent = (ntNow from, pkt) : ntSent from
              , ntThere = ntThere from ++ [ (ntNow from + 0.1, pkt) | arrives ] }

-- | What a good upload looks like from outside: the server holds exactly these bytes, nothing we sent
-- puzzled it, every datagram fits the network, and the one result we reported is the right one.
good :: BS.ByteString -> Net -> Bool
good asset net =
  svStored (ntServer net) == Just asset
  && null (svPuzzle (ntServer net))
  && all ((<= 1200) . BS.length . snd) (ntSent net)
  && results net == [Right (uuid assetS)]

results :: Net -> [Either String LLUUID]
results = map snd . ntEnds

isChunk :: BS.ByteString -> Bool
isChunk pkt = BS.take 1 (BS.drop 6 pkt) == BS.pack [0x12]

-- | The chunks we sent, oldest first: the packet number as it went out and the length of the data.
chunksSent :: Net -> [(Word32, Int)]
chunksSent net = [ (fromIntegral (littleAt pkt 15 4), fromIntegral (littleAt pkt 19 2))
                 | (_, pkt) <- reverse (ntSent net), isChunk pkt ]

lastOne :: Word32 -> Word32
lastOne n = 0x80000000 + n

sizeCases :: Tally -> IO ()
sizeCases t = do
  forM_ rows $ \(size, asksAnyway, chunks) -> do
    let asset = assetOf size
        net = upload smooth { suAsksAnyway = asksAnyway } asset
        inRequest = if size <= 1099 then size else 0
        firstLength = [ BS.length pkt | (_, pkt) <- take 1 (reverse (ntSent net)) ]
    check t (show size ++ " bytes: " ++ show inRequest ++ " in the request, " ++ show (length chunks) ++ " chunks"
             ++ (if asksAnyway then " (the server asks anyway)" else ""))
      (good asset net && firstLength == [31 + inRequest] && chunksSent net == chunks)
  let firsts = [ BS.unpack (BS.take 4 (BS.drop 21 pkt)) | (_, pkt) <- ntSent (upload smooth (assetOf 2500)), isChunk pkt
                                                        , littleAt pkt 15 4 == 0 ]
  check t "2500 bytes: chunk 0 begins with C4 09 00 00, the size of the whole asset" (firsts == [[0xC4, 0x09, 0, 0]])
  where
    rows :: [(Int, Bool, [(Word32, Int)])]
    rows =
      [ (1, False, [])
      , (1000, False, [])
      , (1001, False, [])
      , (1098, False, [])
      , (1099, False, [])
      , (1100, False, [(0, 1004), (lastOne 1, 100)])
      , (1000, True, [(lastOne 0, 1004)])
      , (1001, True, [(0, 1004), (lastOne 1, 1)])
      , (1999, False, [(0, 1004), (lastOne 1, 999)])
      , (2000, False, [(0, 1004), (lastOne 1, 1000)])
      , (2001, False, [(0, 1004), (1, 1000), (lastOne 2, 1)])
      , (5000, False, [(0, 1004), (1, 1000), (2, 1000), (3, 1000), (lastOne 4, 1000)])
      , (65536, False, (0, 1004) : [ (n, 1000) | n <- [1 .. 64] ] ++ [(lastOne 65, 536)])
      ]

-- | 5000 bytes = chunks 0 to 4. Our datagrams: 0 is the request, 1 to 5 are the chunks. The server's
-- messages: 0 is RequestXfer, 1 to 5 are the confirms, 6 is AssetUploadComplete.
lossCases :: Tally -> IO ()
lossCases t = do
  let asset = assetOf 5000
      run su = upload su asset
      numbers = map fst . chunksSent
      firstAgain = [0, 0, 1, 2, 3, lastOne 4]
      lostChunk = run smooth { suLoseThere = (== 1) }
      lostConfirm = run smooth { suLoseBack = (== 1) }
      lateConfirm = run smooth { suLate = \i -> if i == 1 then 3.3 else 0 }
      lostEnd = run smooth { suLoseBack = (== 5) }
      slowEnd = run smooth { suLoseBack = (== 5), suLate = \i -> if i == 6 then 45 else 0 }
      lostRequest = run smooth { suLoseThere = (< 3) }
      poorLine = run smooth { suLoseThere = \i -> i `mod` 6 /= 0 }
  check t "chunk 0 gets lost: it goes out again" (good asset lostChunk && numbers lostChunk == firstAgain)
  check t "the confirm of chunk 0 gets lost: chunk 0 goes out again and is confirmed again"
    (good asset lostConfirm && numbers lostConfirm == firstAgain)
  check t "the confirm of chunk 0 comes late, after a second one: no chunk is skipped or sent again"
    (good asset lateConfirm && numbers lateConfirm == firstAgain)
  check t "the last confirm gets lost: the result still counts" (good asset lostEnd)
  check t "the last confirm gets lost and the result takes 45 s: 11 repeats, no failure"
    (good asset slowEnd && numbers slowEnd == [0, 1, 2, 3] ++ replicate 12 (lastOne 4))
  check t "the request gets lost three times: the fourth one starts the upload"
    (good asset lostRequest && numbers lostRequest == [0, 1, 2, 3, lastOne 4])
  check t "every chunk gets lost five times, 75 s in all: each chunk has its own repeats and its own minute"
    (good asset poorLine && numbers poorLine == concatMap (replicate 6) [0, 1, 2, 3, lastOne 4])
  forM_ [0.05, 0.3, 0.7, 2, 8] $ \gap ->
    check t ("RequestXfer comes twice, " ++ show gap ++ " s apart: the server ends with the exact bytes")
      (good asset (run smooth { suTwice = \i -> [ gap | i == 0 ] }))
  check t "every message comes twice" (good asset (run smooth { suTwice = const [0.2] }))
  check t "the result comes three times: one result" (good asset (run smooth { suTwice = \i -> if i == 6 then [1, 5] else [] }))

  let silence = run smooth { suLoseThere = const True }
      cutOff = run smooth { suLoseThere = (> 1) }
      endedAt net = map fst (ntEnds net)
  check t "silence: one failure, after 60 s"
    (results silence == [Left "Second Life did not answer"] && all (\at -> at >= 60 && at <= 60.5) (endedAt silence))
  check t "silence: one request and 11 repeats of the same packet"
    (case reverse (map snd (ntSent silence)) of
       request : repeats -> BS.take 1 request == BS.pack [0x40]
                            && repeats == replicate 11 (BS.cons 0x60 (BS.drop 1 request))
       [] -> False)
  check t "the server goes away after chunk 0: chunk 1 goes out 12 times, then one failure after 36 s"
    (results cutOff == [Left "Second Life stopped answering in the middle of the transfer"]
     && all (\at -> at >= 36 && at <= 38) (endedAt cutOff) && numbers cutOff == 0 : replicate 12 1)
  check t "and the last thing we send is AbortXfer"
    (map (BS.unpack . BS.drop 6 . snd) (take 1 (ntSent cutOff)) == [drop 6 abortBytes])

  -- The same check, 'good', on broken senders.
  let broken bend = run smooth { suBend = bend, suLate = \i -> if i == 0 then 4 else 0 }
      newNumber pkt | BS.take 1 pkt == BS.pack [0x60] = patch 0 0x40 (patch 1 0x77 pkt)
                    | otherwise = pkt
      noSize pkt | isChunk pkt && littleAt pkt 15 4 .&. 0x0FFFFFFF == 0 =
                     BS.concat [BS.take 19 pkt, BS.pack (little 2 (littleAt pkt 19 2 - 4)), BS.drop 25 pkt]
                 | otherwise = pkt
      noLastBit pkt | isChunk pkt = patch 18 (BS.index pkt 18 .&. 0x7F) pkt
                    | otherwise = pkt
  check t "RequestXfer takes 4 s: the request is repeated and the server drops the repeat" (good asset (broken id))
  check t "NEG: no size in front of chunk 0 -> REJECTED" (not (good asset (broken noSize)))
  check t "NEG: no last-packet bit -> REJECTED" (not (good asset (broken noLastBit)))
  check t "NEG: a repeated request under a new sequence number -> REJECTED" (not (good asset (broken newNumber)))
  check t "NEG: starting over when RequestXfer comes twice, 0.7 s apart -> REJECTED"
    (not (good asset (run smooth { suTwice = \i -> [ 0.7 | i == 0 ], suStep = startsOver asset })))

-- | NEG: starts at chunk 0 again at every RequestXfer. The server is further on by then and ignores it.
startsOver :: BS.ByteString -> Step
startsOver asset now ev up = case ev of
  AU.GotRequestXfer _ -> AU.stepUpload now ev (fst (AU.startUpload now (specFor asset)))
  _ -> AU.stepUpload now ev up

-- ---------------------------------------------------------------------------
-- 5. Single steps
-- ---------------------------------------------------------------------------

type Step = Double -> AU.UploadEvent -> AU.Upload -> (AU.Upload, [AU.UploadAction])

-- | Events at their times: the upload at the end, and everything it did.
feedWith :: Step -> [(Double, AU.UploadEvent)] -> AU.Upload -> (AU.Upload, [AU.UploadAction])
feedWith step events up0 = foldl one (up0, []) events
  where one (up, done) (at, ev) = let (up', new) = step at ev up in (up', done ++ new)

feed :: [(Double, AU.UploadEvent)] -> AU.Upload -> (AU.Upload, [AU.UploadAction])
feed = feedWith AU.stepUpload

asks :: Word64 -> AU.UploadEvent
asks xfer = AU.GotRequestXfer (AU.RequestXfer xfer (uuid assetS) 13)

confirms :: Word64 -> Word32 -> AU.UploadEvent
confirms xfer n = AU.GotConfirmXfer (AU.ConfirmXfer xfer n)

aborts :: Word64 -> AU.UploadEvent
aborts xfer = AU.GotAbortXfer (AU.AbortXfer xfer (-39))

completes :: String -> Bool -> AU.UploadEvent
completes asset ok = AU.GotUploadComplete (AU.AssetUploadComplete (uuid asset) 13 ok)

-- | The chunks among some actions: transfer and packet number.
chunksIn :: [AU.UploadAction] -> [(Word64, Word32)]
chunksIn actions = [ (xfer, n) | AU.SendNew (AU.OutChunk xfer n _) <- actions ]

isEnd :: AU.UploadAction -> Bool
isEnd action = case action of
  AU.UploadDone _   -> True
  AU.UploadFailed _ -> True
  _                 -> False

-- | NEG: answers a request that only names a file, with whatever is pending.
byName :: Step
byName now ev up = case ev of
  AU.GotRequestXfer r | AU.rxVFileId r == nullUUID ->
    AU.stepUpload now (AU.GotRequestXfer r { AU.rxVFileId = uuid assetS }) up
  _ -> AU.stepUpload now ev up

stepCases :: Tally -> IO ()
stepCases t = do
  let big = assetOf 3500                                                    -- chunks 0, 1, 2 and the last one, 3
      small = assetOf 40
      start = fst (AU.startUpload 0 (specFor big))
      at1 = fst (feed [(1, asks xferA), (1.2, confirms xferA 0)] start)      -- chunk 1 waits for its confirm
      at3 = fst (feed [(1.4, confirms xferA 1), (1.6, confirms xferA 2)] at1) -- the last chunk waits for its confirm
      untouched up ev = AU.stepUpload 2 ev up == (up, [])
  check t "a big asset: the request goes out without data"
    (snd (AU.startUpload 0 (specFor big)) == [AU.SendNew (AU.OutRequest (uuid transactionS) 13 BS.empty)])
  check t "a small asset: the request carries it"
    (snd (AU.startUpload 0 (specFor small)) == [AU.SendNew (AU.OutRequest (uuid transactionS) 13 small)])
  forM_ [ ("an empty asset", specFor BS.empty)
        , ("65537 bytes", specFor (assetOf 65537))
        , ("a null secure session id", (specFor big) { AU.usSecureSession = nullUUID })
        , ("a null transaction id", (specFor big) { AU.usTransaction = nullUUID }) ] $ \(what, spec) -> do
    let (up, actions) = AU.startUpload 0 spec
        later = [ (at, ev) | at <- [1, 100, 400], ev <- [AU.ClockTick, asks xferA, completes assetS True] ]
    check t (what ++ ": refused with a reason, nothing is sent, nothing follows")
      (case actions of { [AU.UploadFailed why] -> not (null why); _ -> False } && null (snd (feed later up)))

  let strangers = mapMaybe eventOf
        [ requestXfer xferA passwords (replicate 16 0) 13         -- a file by name
        , requestXfer xferA passwords (textBytes strangerS) 13    -- a file by name, with an asset id
        , requestXfer xferA [] (textBytes strangerS) 13           -- another asset
        , requestXfer xferA [] (textBytes assetS) 5 ]             -- our id as another type
      silentWith step = length strangers == 4 && all (\ev -> step 1 ev start == (start, [])) strangers
  check t "RequestXfer for a file name, a foreign asset or another type: nothing is sent" (silentWith AU.stepUpload)
  check t "NEG: a variant that answers a file name -> REJECTED" (not (silentWith byName))

  check t "a confirm for another transfer, of the chunk before, of the chunk after: nothing changes"
    (all (untouched at1) [confirms xferB 1, confirms xferA 0, confirms xferA 2, confirms xferA (lastOne 1)])
  check t "a confirm before any transfer: nothing changes" (untouched start (confirms xferA 0))
  check t "the last confirm may carry the last-packet bit or not"
    (all (\n -> snd (feed [(2, confirms xferA n), (3, completes assetS True)] at3) == [AU.UploadDone (uuid assetS)])
         [3, lastOne 3])
  check t "RequestXfer again under the same id: the waiting chunk goes out again, not chunk 0"
    (chunksIn (snd (feed [(2, asks xferA)] at1)) == [(xferA, 1)])
  check t "RequestXfer again when every chunk is confirmed: nothing changes"
    (untouched (fst (feed [(1.8, confirms xferA 3)] at3)) (asks xferA))
  let moved = snd (feed [ (2, asks xferB), (2.1, confirms xferA 1), (2.2, confirms xferB 0), (2.3, asks xferA)
                        , (2.4, aborts xferA), (2.5, confirms xferB 1) ] at1)
  check t "RequestXfer under a new id: from chunk 0 again, and the old transfer no longer counts"
    (chunksIn moved == [(xferB, 0), (xferB, 1), (xferB, 2)] && not (any isEnd moved))

  check t "AssetUploadComplete for another asset, or for our id as another type: nothing changes"
    (all (untouched at1) [ completes strangerS True, completes strangerS False
                         , AU.GotUploadComplete (AU.AssetUploadComplete (uuid assetS) 5 True) ])
  check t "Success = false: one failure, and a later success does not undo it"
    (snd (feed [(1, completes assetS False), (2, completes assetS True), (3, asks xferA), (400, AU.ClockTick)] start)
       == [AU.UploadFailed "Second Life refused to store it"])
  check t "AbortXfer for our transfer: one failure; for another one: nothing"
    (snd (feed [(2, aborts xferB), (2.1, aborts xferA), (2.2, completes assetS False)] at1)
       == [AU.UploadFailed "Second Life stopped the transfer (code -39)"])
  check t "AbortXfer before any transfer: nothing changes" (untouched start (aborts xferA))
  check t "a success before the last chunk went out: a failure, and the server is told"
    (snd (feed [(2, completes assetS True)] at1)
       == [ AU.SendNew (AU.OutAbort xferA (-23016))
          , AU.UploadFailed "Second Life said it was done before it had everything" ])
  let drip = [ (50 * fromIntegral k, asks (1000 + fromIntegral k)) | k <- [1 .. 5 :: Int] ]
      dripped more = filter isEnd (snd (feed (drip ++ [ (at, AU.ClockTick) | at <- more ]) start))
      cut = [AU.UploadFailed "The transfer to Second Life took too long"]
  check t "a server that asks anew all the time is cut off after 300 s"
    (map dripped [[299], [300], [299, 300, 301]] == [[], cut, cut])
  let over = fst (feed [(1, completes assetS True)] (fst (AU.startUpload 0 (specFor small))))
  check t "after the result nothing comes out any more"
    (all (untouched over) [ AU.ClockTick, asks xferA, confirms xferA 0, aborts xferA, completes assetS True
                          , completes assetS False ])

-- ---------------------------------------------------------------------------
-- 6. QuickCheck
-- ---------------------------------------------------------------------------

-- | True = one of our datagrams, False = one of the server's messages; the early ones more often.
anyLoss :: Gen (Bool, Int)
anyLoss = (,) <$> elements [True, False] <*> frequency [(3, choose (0, 4)), (1, choose (5, 20))]

upTo :: Int -> Gen a -> Gen [a]
upTo most g = choose (0, most) >>= \n -> vectorOf n g

losing :: [(Bool, Int)] -> Setup
losing losses = smooth { suLoseThere = \i -> (True, i) `elem` losses, suLoseBack = \i -> (False, i) `elem` losses }

-- | Seconds since the event before, and what comes: every kind of message, for us and for others.
anyEvent :: Gen (Double, AU.UploadEvent)
anyEvent = (,) <$> choose (0, 4) <*> oneof
  [ pure AU.ClockTick
  , elements [asks xferA, asks xferB, asks 7]
  , confirms <$> elements [xferA, xferB] <*> elements [0, 1, 2, lastOne 2]
  , elements [aborts 5, aborts xferB]
  , elements [completes assetS True, completes assetS False, completes strangerS True]
  ]

-- | Whatever arrives: one result, and it is the last thing that comes out.
oneResult :: Step -> Property
oneResult step =
  forAll (elements [40, 2500]) $ \size -> forAll (upTo 40 anyEvent) $ \story ->
    let times = drop 1 (scanl (+) 0 (map fst story))
        quiet = [ (sum (map fst story) + fromIntegral k, AU.ClockTick) | k <- [1 .. 310 :: Int] ]
        begun = fst (AU.startUpload 0 (specFor (assetOf size)))
        actions = snd (feedWith step (zip times (map snd story) ++ quiet) begun)
    in length (dropWhile (not . isEnd) actions) == 1

-- | NEG: says "done" at every message that says so.
talkative :: Step
talkative now ev up = case ev of
  AU.GotUploadComplete c | AU.acSuccess c && AU.acAssetId c == uuid assetS ->
    (fst (AU.stepUpload now ev up), [AU.UploadDone (uuid assetS)])
  _ -> AU.stepUpload now ev up

lawCases :: Tally -> IO ()
lawCases t = do
  law t "any size from 1 to 8000, up to 3 losses: the server ends with the exact bytes" $
    forAll (choose (1, 8000)) $ \size -> forAll (upTo 3 anyLoss) $ \losses ->
      good (assetOf size) (upload (losing losses) (assetOf size))
  law t "the same with up to 3 messages that come twice and one that comes late" $
    forAll (choose (1, 8000)) $ \size -> forAll (upTo 3 anyLoss) $ \losses ->
    forAll (upTo 3 ((,) <$> choose (0, 10) <*> choose (0, 6))) $ \twice ->
    forAll ((,) <$> choose (0, 10) <*> choose (0, 6)) $ \(which, delay) ->
      good (assetOf size)
        (upload (losing losses) { suTwice = \i -> [ gap | (j, gap) <- twice, j == i ]
                                , suLate = \i -> if i == which then delay else 0 }
                (assetOf size))
  law t "whatever arrives, exactly one result comes out, and nothing after it" (oneResult AU.stepUpload)
  negLaw t "NEG: a variant that reports every success" (oneResult talkative)

-- ---------------------------------------------------------------------------
-- 7. runUpload
-- ---------------------------------------------------------------------------

-- | A link straight into the fake server. Its answers are delivered before 'AU.ulSend' returns. The second
-- argument counts how often a listener was set.
directLink :: IORef Server -> IORef Int -> IO AU.UploadLink
directLink server listens = do
  listener <- newIORef (\_ -> pure ())
  number <- newIORef 1
  pure AU.UploadLink
    { AU.ulNextSeq = atomicModifyIORef' number (\n -> (n + 1, n))
    , AU.ulSend = \pkt -> do
        sv <- readIORef server
        let (sv', replies) = serve False pkt sv
        writeIORef server sv'
        hear <- readIORef listener
        mapM_ hear (mapMaybe (eventOf . snd) replies)
    , AU.ulNow = getMonotonicTime
    , AU.ulListen = \f -> modifyIORef' listens (+ 1) >> writeIORef listener f
    }

runnerCases :: Tally -> IO ()
runnerCases t = do
  let stored = Right (uuid assetS)
      small = assetOf 40
      runFresh asset = do
        server <- newIORef newServer
        listens <- newIORef 0
        link <- directLink server listens
        result <- AU.runUpload link (specFor asset)
        sv <- readIORef server
        n <- readIORef listens
        pure (result == stored && svStored sv == Just asset && null (svPuzzle sv) && n == 2)
  runFresh (assetOf 2500) >>= check t "runUpload, 2500 bytes: the asset id comes back, the listener is set and taken off"
  runFresh small >>= check t "runUpload, 40 bytes: the same"

  -- One that waits for its answer, and a second one meanwhile.
  asked <- newEmptyMVar
  first <- newEmptyMVar
  listener <- newIORef (\_ -> pure ())
  sentBySecond <- newIORef (0 :: Int)
  let waiting = AU.UploadLink
        { AU.ulNextSeq = pure 1
        , AU.ulSend = \_ -> void (tryPutMVar asked ())
        , AU.ulNow = getMonotonicTime
        , AU.ulListen = writeIORef listener
        }
      other = waiting { AU.ulSend = \_ -> modifyIORef' sentBySecond (+ 1), AU.ulListen = \_ -> pure () }
  void (forkIO (AU.runUpload waiting (specFor small) >>= putMVar first))
  takeMVar asked
  second <- AU.runUpload other (specFor small)
  sent <- readIORef sentBySecond
  hear <- readIORef listener
  hear (completes assetS True)
  firstResult <- timeout 10000000 (takeMVar first)
  check t "a second upload while one runs: refused with a reason, nothing is sent"
    (second == Left "Another save is still running" && sent == 0)
  check t "and the first one still ends well" (firstResult == Just stored)

  -- A clock that jumps 5 s at every look, so the minute of silence is over in three seconds.
  clock <- newIORef (0 :: Double)
  number <- newIORef 9
  datagrams <- newIORef []
  silent <- AU.runUpload AU.UploadLink
    { AU.ulNextSeq = atomicModifyIORef' number (\n -> (n + 1, n))
    , AU.ulSend = \pkt -> modifyIORef' datagrams (pkt :)
    , AU.ulNow = atomicModifyIORef' clock (\c -> (c + 5, c))
    , AU.ulListen = \_ -> pure ()
    } (specFor small)
  tries <- reverse <$> readIORef datagrams
  check t "no answer at all: a failure with its reason" (silent == Left "Second Life did not answer")
  check t "and the tries after the first one are the same packet, same number 9, with the resent flag"
    (case tries of
       request : repeats -> BS.take 5 request == BS.pack [0x40, 0, 0, 0, 9] && not (null repeats)
                            && all (== BS.cons 0x60 (BS.drop 1 request)) repeats
       [] -> False)

  thrown <- AU.runUpload waiting { AU.ulSend = \_ -> throwIO (userError "boom"), AU.ulListen = \_ -> pure () } (specFor small)
  check t "a send that throws: a failure with a reason, not an exception"
    (case thrown of { Left why -> not (null why); Right _ -> False })
  runFresh small >>= check t "and the next upload is not refused"

-- ---------------------------------------------------------------------------
-- 8. The hook in Viewer.UdpCircuit
-- ---------------------------------------------------------------------------

-- | A message of the server as a whole datagram. RequestXfer is Zerocoded, the others are not.
datagram :: Word32 -> Bool -> Reply -> BS.ByteString
datagram number reliable reply
  | rpNumber reply == [0xFF, 0xFF, 0x00, 0x9C] = setZeroCodingFlag (zeroCodeEncode plain)
  | otherwise = plain
  where
    plain = BS.pack (concat [ [if reliable then 0x40 else 0], reverse (little 4 (fromIntegral number)), [0]
                            , rpNumber reply, rpBody reply ])

-- | Be the server on this socket until something is stored: what it stored, or Nothing when it heard
-- nothing for some seconds.
serveSocket :: NS.Socket -> (BS.ByteString -> IO ()) -> IO (Maybe BS.ByteString)
serveSocket sock toUs = go newServer 500
  where
    go sv number = do
      r <- timeout 8000000 (try (NSB.recv sock 65536)) :: IO (Maybe (Either IOException BS.ByteString))
      case r of
        Just (Right pkt) -> do
          let (sv', replies) = serve False pkt sv
          forM_ (zip [number ..] replies) $ \(n, (reliable, reply)) -> toUs (datagram n reliable reply)
          case svStored sv' of
            Just whole -> pure (Just whole)
            Nothing -> go sv' (number + fromIntegral (length replies))
        _ -> pure Nothing

hookCases :: Tally -> IO ()
hookCases t = do
  terrain <- newTerrainState
  bracket (NS.socket NS.AF_INET NS.Datagram NS.defaultProtocol) NS.close $ \server ->
    bracket (NS.socket NS.AF_INET NS.Datagram NS.defaultProtocol) NS.close $ \ours -> do
      NS.bind server (NS.SockAddrInet 0 (NS.tupleToHostAddress (127, 0, 0, 1)))
      void (try (NS.setSocketOption server NS.RecvTimeOut 5000000) :: IO (Either IOException ()))
      NS.getSocketName server >>= NS.connect ours
      cfg <- newUdpConfig ours nullUUID nullUUID 0 terrain
      heard <- newIORef []
      let asset = assetOf 2500
          messages = [ requestXfer xferA passwords (textBytes assetS) 13, confirmXfer xferA 2, abortXfer xferA
                     , uploadComplete (textBytes assetS) 13 True ]
          wanted = [ asks xferA, confirms xferA 2, AU.GotAbortXfer (AU.AbortXfer xferA (-23016)), completes assetS True ]
          deliver replies = do
            r <- try (forM_ (zip [1 ..] replies) (\(n, reply) -> handlePacket cfg (datagram n True reply)))
            pure (either (\e -> const False (e :: SomeException)) (const True) r)
      quiet <- deliver messages
      check t "nobody registered: the four messages are ignored without a throw" quiet
      writeIORef (ucOnAssetUpload cfg) (\ev -> modifyIORef' heard (ev :))
      whole <- deliver messages
      events <- reverse <$> readIORef heard
      check t "registered: RequestXfer (zero-coded), ConfirmXferPacket, AbortXfer, AssetUploadComplete arrive as sent"
        (whole && events == wanted)
      writeIORef heard []
      cut <- deliver [ reply { rpBody = drop 1 (rpBody reply) } | reply <- messages ]
      none <- readIORef heard
      check t "the four messages one byte short: dropped, no event, no throw" (cut && null none)

      result <- newEmptyMVar
      void (forkIO (AU.runUpload (assetUploadLink cfg) (specFor asset) >>= putMVar result))
      got <- serveSocket server (handlePacket cfg)
      answered <- timeout 10000000 (takeMVar result)
      check t "a whole upload through our UDP layer: the server has the exact bytes, we have the asset id"
        (got == Just asset && answered == Just (Right (uuid assetS)))
      after <- deliver messages
      left <- readIORef heard
      check t "after it nobody is registered any more" (after && null left)

      -- The account's block list listens for AbortXfer, too (Low 157). Two branches each had a line for it; joined by git
      -- alone, the second was never reached. Last here: the block list asks the server again, on this socket.
      now <- getMonotonicTime
      let step ev = ABL.stepBlocks nullUUID now xferA ev
          waiting = fst (step (ABL.BiUpdate nullUUID (BS.pack passwords)) (fst (step ABL.BiStart ABL.blockFetchStart)))
          takes st = not (null (snd (step (ABL.BiXfer xferA 0 (BS.replicate 8 0)) st)))
      check t "set up: the account's block list waits for the first packet of its file" (takes waiting)
      writeIORef (ucBlocks cfg) waiting
      other <- deliver [abortXfer xferB]
      still <- readIORef (ucBlocks cfg)
      check t "an AbortXfer for another transfer: the block list goes on waiting" (other && takes still)
      writeIORef (ucOnAssetUpload cfg) (\ev -> modifyIORef' heard (ev :))
      sent <- deliver [abortXfer xferA]
      upload <- readIORef heard
      blocks <- readIORef (ucBlocks cfg)
      check t "one AbortXfer: the upload hears it" (sent && upload == [AU.GotAbortXfer (AU.AbortXfer xferA (-23016))])
      check t "the same AbortXfer: the account's block list hears it, too" (sent && not (takes blocks))

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  t <- Tally <$> newIORef 0 <*> newIORef 0
  packetCases t
  parserCases t
  idCases t
  sizeCases t
  lossCases t
  stepCases t
  lawCases t
  runnerCases t
  hookCases t
  bad <- readIORef (tFails t)
  n <- readIORef (tAll t)
  if bad == 0
    then putStrLn ("asset-upload-selftest: ALL PASS (" ++ show n ++ " checks)") >> exitSuccess
    else putStrLn ("asset-upload-selftest: " ++ show bad ++ " of " ++ show n ++ " FAIL") >> exitFailure
