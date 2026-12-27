{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE PatternSynonyms #-}
-- | Viewer.Avatar.AssetUpload (lane-AVATAR, 2026-12-22): store a small file, such as a body shape, as an
-- asset on Second Life's servers, over the UDP circuit of the region we are in.
--
-- Up to 'inlineLimit' bytes travel inside AssetUploadRequest, and the server answers AssetUploadComplete.
-- A bigger file is announced by an AssetUploadRequest without data. The server then asks for it
-- (RequestXfer), we send it in chunks (SendXferPacket), the server confirms each chunk
-- (ConfirmXferPacket), and AssetUploadComplete comes at the end.
--
-- The messages, from the public message template (message_template.msg, with the line of each):
--
-- @
--   7447  AssetUploadRequest   Low 333   NotTrusted Unencoded
--           AssetBlock Single { TransactionID LLUUID, Type S8, Tempfile BOOL, StoreLocal BOOL,
--                               AssetData Variable 2 }
--   7459  AssetUploadComplete  Low 334   NotTrusted Unencoded
--           AssetBlock Single { UUID LLUUID, Type S8, Success BOOL }
--   3546  RequestXfer          Low 156   NotTrusted Zerocoded
--           XferID Single { ID U64, Filename Variable 1, FilePath U8, DeleteOnCompletion BOOL,
--                           UseBigPackets BOOL, VFileID LLUUID, VFileType S16 }
--   3561  SendXferPacket       High 18   NotTrusted Unencoded
--           XferID Single { ID U64, Packet U32 }, DataPacket Single { Data Variable 2 }
--   3575  ConfirmXferPacket    High 19   NotTrusted Unencoded
--           XferID Single { ID U64, Packet U32 }
--   3585  AbortXfer            Low 157   NotTrusted Unencoded
--           XferID Single { ID U64, Result S32 }
-- @
--
-- Numbers in a body are little-endian. The sequence number and the message number are big-endian.
--
-- Ported from Linden's viewer, commit 7cf7086a: indra/llmessage/llxfer.cpp, indra/llmessage/llxfermanager.cpp
-- and indra/newview/llviewerassetstorage.cpp. Copyright (C) 2010, Linden Research, Inc., LGPL 2.1.
-- It differs from Linden's on purpose in these points:
--
-- * No file is ever sent by its name (Linden's viewer can do that, llxfermanager.cpp:805-871). A request is
--   answered only when it asks for the asset we are uploading right now.
-- * A confirm counts only for the chunk that waits for it. Linden's viewer takes any confirm of the
--   transfer (llxfermanager.cpp:1004-1012), so one that comes twice makes it run ahead of the server.
-- * AbortXfer from the server ends the upload. Linden's viewer looks for the transfer only among its
--   downloads (llxfermanager.cpp:1170).
-- * AssetUploadRequest is repeated here, because our UDP layer sends a reliable packet only once and does
--   not read the server's acks ('Viewer.UdpCircuit', handlePacketAckMsg).
-- * RequestXfer with the id of the running transfer is the same message delivered twice, because our UDP
--   layer does not filter repeats. It must not start over: the server is past chunk 0 by then and would
--   ignore it (llxfermanager.cpp:565-577). Only a new id starts over.
-- * When the last chunk stays without a confirm, we go on waiting for the result. The server forgets a
--   transfer with its last chunk (llxfermanager.cpp:621-626), so a lost last confirm never comes again.
-- * "Stored" is believed only after every byte has been sent.
--
-- Threads: 'runUpload' blocks until the upload ends, for up to 'overallLimitSecs'. Call it on a worker
-- thread (forkIO), never on the render thread or the UDP receive thread. The UDP receive thread runs only
-- the listener that 'runUpload' hands to 'ulListen'; that puts the event in a list, wakes the worker and
-- returns at once. The render thread runs nothing from this module. An event is forced before it is
-- handed over and only the worker touches the state, so no thunk is shared (PIN class FREE, no frame work).
module Viewer.Avatar.AssetUpload
  ( -- * Packets we send
    assetUploadRequestPacket
  , sendXferPacketPacket
  , abortXferPacket
  , resentPacket
    -- * Messages the server sends
  , RequestXfer(..)
  , ConfirmXfer(..)
  , AbortXfer(..)
  , AssetUploadComplete(..)
  , parseRequestXfer
  , parseConfirmXfer
  , parseAbortXfer
  , parseAssetUploadComplete
    -- * One upload, pure
  , assetIdFor
  , UploadSpec(..)
  , Upload
  , UploadEvent(..)
  , UploadAction(..)
  , Outgoing(..)
  , outgoingPacket
  , startUpload
  , stepUpload
    -- * Running it
  , UploadLink(..)
  , runUpload
    -- * Limits
  , inlineLimit
  , chunkSize
  , maxAssetSize
  , repeatAfterSecs
  , repeatLimit
  , silenceLimitSecs
  , overallLimitSecs
  ) where

import Control.Concurrent.MVar (MVar, newEmptyMVar, newMVar, putMVar, takeMVar, tryPutMVar, tryTakeMVar)
import Control.Exception (SomeAsyncException, bracket, finally, fromException, throwIO, try)
import Control.Monad (void)
import Data.Bits (shiftL, shiftR, (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Int (Int8, Int16, Int32)
import Data.IORef (IORef, newIORef)
import Data.Word (Word8, Word16, Word32, Word64)
import Numeric (showFFloat)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)
import System.Timeout (timeout)

import LLCommon.UUID (LLUUID(..), isNull, uuidCombine, uuidToString)
import LLMessage.Circuit (pattern LL_RELIABLE_FLAG, pattern LL_RESENT_FLAG)
import LLMessage.PacketAck (pattern LL_ERR_TCP_TIMEOUT)
import Viewer.HttpErrorText (showHttpError)
import Viewer.StrictPublish (atomicModifyIORefForced, atomicModifyIORefForced_)

-- ---------------------------------------------------------------------------
-- Limits
-- ---------------------------------------------------------------------------

-- | The biggest asset that travels inside AssetUploadRequest, in bytes: llviewerassetstorage.cpp:201 puts
-- it there while asset_size + 100 < MTUBYTES, and MTUBYTES is 1200 ("LLMessage.NetConstants").
inlineLimit :: Int
inlineLimit = 1099

-- | Bytes of the asset in one chunk (LL_XFER_CHUNK_SIZE, llxfer.cpp:36). UseBigPackets changes it only for
-- files sent by name (llxfermanager.cpp:794 and :860).
chunkSize :: Int
chunkSize = 1000

-- | The biggest asset we upload, in bytes. This limit is ours; a wearable is far smaller.
maxAssetSize :: Int
maxAssetSize = 65536

-- | A packet without an answer is repeated after this many seconds (LL_PACKET_TIMEOUT, llxfermanager.cpp:41).
repeatAfterSecs :: Double
repeatAfterSecs = 3

-- | A packet that times out with more repeats than this behind it is given up, so it goes out 12 times at
-- most (LL_PACKET_RETRY_LIMIT, llxfermanager.cpp:42 and :1061).
repeatLimit :: Int
repeatLimit = 10

-- | So many seconds without any progress end the upload. Linden's viewer gives the other side the same time
-- to ask for a file (LL_XFER_REGISTRATION_TIMEOUT, llxfermanager.cpp:40).
silenceLimitSecs :: Double
silenceLimitSecs = 60

-- | So many seconds end the upload in any case. Linden's viewer has LL_ASSET_STORAGE_TIMEOUT for its asset
-- requests (llviewerassetstorage.cpp:459).
overallLimitSecs :: Double
overallLimitSecs = 300

-- ---------------------------------------------------------------------------
-- Packets we send
-- ---------------------------------------------------------------------------

-- | AssetUploadRequest: sequence number, transaction id, asset type, Tempfile, StoreLocal, AssetData (empty
-- = the server has to ask for the data). It carries the reliable flag, as in Linden's viewer
-- (sendReliable, llviewerassetstorage.cpp:235): the server acks it and can tell a repeat from a new one.
assetUploadRequestPacket :: Word32 -> LLUUID -> Int8 -> Bool -> Bool -> ByteString -> ByteString
assetUploadRequestPacket seq_ transactionId assetType tempFile storeLocal assetData = BS.concat
  [ packetHead LL_RELIABLE_FLAG seq_ [0xFF, 0xFF, 0x01, 0x4D]        -- Low #333
  , uuidBytes transactionId
  , BS.pack [fromIntegral assetType, boolByte tempFile, boolByte storeLocal]
  , variable2 assetData
  ]

-- | SendXferPacket: sequence number, transfer id, packet number (top bit = the last one), data. It is not
-- reliable, as in Linden's viewer (sendMessage, llxfer.cpp:265): ConfirmXferPacket is its answer, and a
-- chunk that has to go out again is a new packet with a new sequence number.
sendXferPacketPacket :: Word32 -> Word64 -> Word32 -> ByteString -> ByteString
sendXferPacketPacket seq_ xferId packetNumber bytes = BS.concat
  [ packetHead 0 seq_ [0x12]                                         -- High #18
  , BS.pack (u64le xferId ++ u32le packetNumber)
  , variable2 bytes
  ]

-- | AbortXfer: sequence number, transfer id, result code. It is not reliable, as in Linden's viewer
-- (sendMessage, llxfer.cpp:355): when it gets lost, the server's own time limit ends the transfer.
abortXferPacket :: Word32 -> Word64 -> Int32 -> ByteString
abortXferPacket seq_ xferId result = BS.append
  (packetHead 0 seq_ [0xFF, 0xFF, 0x00, 0x9D])                       -- Low #157
  (BS.pack (u64le xferId ++ u32le (fromIntegral result)))

-- | A reliable packet once more: the same bytes with the resent flag. A receiver that already had this
-- sequence number drops it, so a repeated request cannot start a second upload.
resentPacket :: ByteString -> ByteString
resentPacket pkt = case BS.uncons pkt of
  Just (flags, rest) -> BS.cons (flags .|. LL_RESENT_FLAG) rest
  Nothing            -> pkt

-- | Flags, sequence number, no extra header, message number.
packetHead :: Word8 -> Word32 -> [Word8] -> ByteString
packetHead flags seq_ messageNumber = BS.pack (flags : u32be seq_ ++ 0 : messageNumber)

-- | A Variable 2 field: its length, then the bytes, cut at the longest length the field can say.
variable2 :: ByteString -> ByteString
variable2 bytes = BS.append (BS.pack (u16le (fromIntegral (BS.length body)))) body
  where body = BS.take 0xFFFF bytes

boolByte :: Bool -> Word8
boolByte b = if b then 1 else 0

u32be, u32le :: Word32 -> [Word8]
u32be w = [ fromIntegral (w `shiftR` s) | s <- [24, 16, 8, 0] ]
u32le w = [ fromIntegral (w `shiftR` s) | s <- [0, 8, 16, 24] ]

u16le :: Word16 -> [Word8]
u16le w = [fromIntegral w, fromIntegral (w `shiftR` 8)]

u64le :: Word64 -> [Word8]
u64le w = [ fromIntegral (w `shiftR` s) | s <- [0, 8 .. 56] ]

-- ---------------------------------------------------------------------------
-- Messages the server sends
-- ---------------------------------------------------------------------------

-- | RequestXfer: the server asks for the data. Filename, FilePath and the two flags are read only to find
-- the fields behind them and are NOT kept: nothing in this program may send a file because a server named it.
data RequestXfer = RequestXfer
  { rxXferId    :: !Word64
  , rxVFileId   :: !LLUUID   -- ^ The asset it wants.
  , rxVFileType :: !Int16
  } deriving (Eq, Show)

-- | ConfirmXferPacket: the server has this chunk.
data ConfirmXfer = ConfirmXfer
  { cxXferId :: !Word64
  , cxPacket :: !Word32
  } deriving (Eq, Show)

-- | AbortXfer: the server stops the transfer.
data AbortXfer = AbortXfer
  { axXferId :: !Word64
  , axResult :: !Int32
  } deriving (Eq, Show)

-- | AssetUploadComplete: the result.
data AssetUploadComplete = AssetUploadComplete
  { acAssetId   :: !LLUUID
  , acAssetType :: !Int8
  , acSuccess   :: !Bool
  } deriving (Eq, Show)

-- | Each parser takes the body after the message number, already zero-decoded. A body of any other length
-- than the template gives is 'Nothing'. The results are forced and hold no part of the packet buffer.
parseRequestXfer :: ByteString -> Maybe RequestXfer
parseRequestXfer b
  | len < 30 || len /= 30 + nameLen = Nothing
  | otherwise = Just $! RequestXfer
      { rxXferId    = u64At b 0
      , rxVFileId   = uuidAt b (12 + nameLen)
      , rxVFileType = fromIntegral (u16At b (28 + nameLen))
      }
  where
    len = BS.length b
    nameLen = fromIntegral (BS.index b 8) :: Int

parseConfirmXfer :: ByteString -> Maybe ConfirmXfer
parseConfirmXfer b
  | BS.length b /= 12 = Nothing
  | otherwise = Just $! ConfirmXfer { cxXferId = u64At b 0, cxPacket = u32At b 8 }

parseAbortXfer :: ByteString -> Maybe AbortXfer
parseAbortXfer b
  | BS.length b /= 12 = Nothing
  | otherwise = Just $! AbortXfer { axXferId = u64At b 0, axResult = fromIntegral (u32At b 8) }

parseAssetUploadComplete :: ByteString -> Maybe AssetUploadComplete
parseAssetUploadComplete b
  | BS.length b /= 18 = Nothing
  | otherwise = Just $! AssetUploadComplete
      { acAssetId   = uuidAt b 0
      , acAssetType = fromIntegral (BS.index b 16)
      , acSuccess   = BS.index b 17 /= 0
      }

-- The readers below index without a check: every caller has compared the length first.

uuidAt :: ByteString -> Int -> LLUUID
uuidAt b o = LLUUID (BS.copy (BS.take 16 (BS.drop o b)))

u16At :: ByteString -> Int -> Word16
u16At b o = fromIntegral (BS.index b o) .|. (fromIntegral (BS.index b (o + 1)) `shiftL` 8)

u32At :: ByteString -> Int -> Word32
u32At b o = fromIntegral (u16At b o) .|. (fromIntegral (u16At b (o + 2)) `shiftL` 16)

u64At :: ByteString -> Int -> Word64
u64At b o = fromIntegral (u32At b o) .|. (fromIntegral (u32At b (o + 4)) `shiftL` 32)

-- ---------------------------------------------------------------------------
-- One upload, pure
-- ---------------------------------------------------------------------------

-- | The id the server gives the asset: MD5 over the transaction id and then the secure session id
-- (makeAssetID, llviewerwearable.cpp:80). Both sides work it out on their own.
assetIdFor :: LLUUID -> LLUUID -> LLUUID
assetIdFor = uuidCombine

-- | What to upload. It holds the secure session id, so it has no Show instance. Force it before another
-- thread gets it.
data UploadSpec = UploadSpec
  { usTransaction   :: !LLUUID      -- ^ A new random id for every upload.
  , usSecureSession :: !LLUUID      -- ^ The secure session id of the LOGIN; a teleport resume holds a null one.
  , usAssetType     :: !Int8        -- ^ 13 for a body part ("LLCommon.AssetType", AT_BODYPART).
  , usData          :: !ByteString
  } deriving (Eq)

-- | One upload and how far it has come.
data Upload = Upload
  { upSpec     :: !UploadSpec
  , upAssetId  :: !LLUUID
  , upPhase    :: !Phase
  , upReplaced :: ![Word64]   -- ^ Transfers the server gave up by asking again under a new id.
  , upAllSent  :: !Bool       -- ^ Every byte has gone out at least once.
  , upRepeats  :: !Int        -- ^ Repeats so far of the packet that waits for its answer.
  , upRepeatAt :: !Double     -- ^ When it goes out again.
  , upSilentAt :: !Double     -- ^ When the silence has lasted too long.
  , upEndAt    :: !Double     -- ^ When it has all lasted too long.
  } deriving (Eq)

data Phase
  = Asked                     -- ^ The request is out, no answer yet.
  | Sending !Word64 !Int      -- ^ The transfer's id and the chunk that waits for its confirm.
  | Storing !Word64           -- ^ Every chunk is confirmed, the result is still to come.
  | Over                      -- ^ The one result has been reported.
  deriving (Eq)

data UploadEvent
  = GotRequestXfer !RequestXfer
  | GotConfirmXfer !ConfirmXfer
  | GotAbortXfer !AbortXfer
  | GotUploadComplete !AssetUploadComplete
  | ClockTick                 -- ^ Nothing came, but time went by. Send one a few times a second.
  deriving (Eq, Show)

-- | A packet that still lacks its sequence number.
data Outgoing
  = OutRequest !LLUUID !Int8 !ByteString     -- ^ Transaction id, asset type, data.
  | OutChunk !Word64 !Word32 !ByteString     -- ^ Transfer id, packet number, data, both as they go out.
  | OutAbort !Word64 !Int32                  -- ^ Transfer id, result code.
  deriving (Eq, Show)

data UploadAction
  = SendNew !Outgoing         -- ^ Send it under the circuit's next sequence number.
  | SendAgain !Outgoing       -- ^ Send it under the number it had before, through 'resentPacket'.
  | UploadDone !LLUUID        -- ^ The server has stored it under this asset id.
  | UploadFailed !String      -- ^ It is not stored; the reason is for the person to read.
  deriving (Eq, Show)

-- | The bytes of an 'Outgoing' under this sequence number. Tempfile and StoreLocal are False: that is what
-- saveNewAsset leaves them at (llviewerwearable.cpp:555-557).
outgoingPacket :: Word32 -> Outgoing -> ByteString
outgoingPacket seq_ out = case out of
  OutRequest transactionId assetType bytes ->
    assetUploadRequestPacket seq_ transactionId assetType False False bytes
  OutChunk xferId packetNumber bytes -> sendXferPacketPacket seq_ xferId packetNumber bytes
  OutAbort xferId result -> abortXferPacket seq_ xferId result

-- | Start at this time (seconds on a clock that never goes back). A spec that cannot work ends at once with
-- its reason, and nothing is sent.
startUpload :: Double -> UploadSpec -> (Upload, [UploadAction])
startUpload now spec = case refusal spec of
  Just why -> (up { upPhase = Over }, [UploadFailed why])
  Nothing  -> (up, [SendNew (requestFor spec)])
  where
    up = Upload
      { upSpec     = spec
      , upAssetId  = assetIdFor (usTransaction spec) (usSecureSession spec)
      , upPhase    = Asked
      , upReplaced = []
      , upAllSent  = fitsInline spec
      , upRepeats  = 0
      , upRepeatAt = now + repeatAfterSecs
      , upSilentAt = now + silenceLimitSecs
      , upEndAt    = now + overallLimitSecs
      }

-- | One event at this time. Over the whole life of an upload exactly one 'UploadDone' or 'UploadFailed'
-- comes out; after it nothing comes out any more.
stepUpload :: Double -> UploadEvent -> Upload -> (Upload, [UploadAction])
stepUpload now event up = case (upPhase up, event) of
  (Over, _) -> unchanged

  (phase, GotRequestXfer r)
    | not (isOurs up (rxVFileId r) (fromIntegral (rxVFileType r))) -> unchanged
    | rxXferId r `elem` upReplaced up -> unchanged
    | otherwise -> case phase of
        Sending x n | x == rxXferId r -> sendChunk now x n up
        Storing x   | x == rxXferId r -> unchanged
        _ -> sendChunk now (rxXferId r) 0
               (progress now up) { upRepeats = 0, upReplaced = transferOf phase ++ upReplaced up }

  (Sending x n, GotConfirmXfer c)
    | cxXferId c /= x || cxPacket c `notElem` [fromIntegral n, fst (chunkOf asset n)] -> unchanged
    | isLastChunk asset n -> ((progress now up) { upPhase = Storing x }, [])
    | otherwise -> sendChunk now x (n + 1) (progress now up) { upRepeats = 0 }
  (_, GotConfirmXfer _) -> unchanged

  (phase, GotAbortXfer a)
    | axXferId a `elem` transferOf phase ->
        endWith ("Second Life stopped the transfer (code " ++ show (axResult a) ++ ")") up
    | otherwise -> unchanged

  (_, GotUploadComplete c)
    | not (isOurs up (acAssetId c) (fromIntegral (acAssetType c))) -> unchanged
    | not (acSuccess c) -> endWith "Second Life refused to store it" up
    | not (upAllSent up) -> giveUp "Second Life said it was done before it had everything" up
    | otherwise -> (up { upPhase = Over }, [UploadDone (upAssetId up)])

  (phase, ClockTick)
    | now >= upEndAt up -> giveUp "The transfer to Second Life took too long" up
    | now >= upSilentAt up -> giveUp "Second Life did not answer" up
    | now < upRepeatAt up -> unchanged
    | otherwise -> case phase of
        Asked | upRepeats up <= repeatLimit ->
          (up { upRepeats = upRepeats up + 1, upRepeatAt = now + repeatAfterSecs }, [SendAgain (requestFor spec)])
        Sending x n
          | upRepeats up <= repeatLimit -> sendChunk now x n up { upRepeats = upRepeats up + 1 }
          | not (isLastChunk asset n) -> giveUp "Second Life stopped answering in the middle of the transfer" up
        _ -> unchanged
  where
    spec = upSpec up
    asset = usData spec
    unchanged = (up, [])

-- | Is this the asset we are uploading? Its id and its type must both fit.
isOurs :: Upload -> LLUUID -> Int -> Bool
isOurs up assetId assetType = assetId == upAssetId up && assetType == fromIntegral (usAssetType (upSpec up))

-- | Why an upload is not even started.
refusal :: UploadSpec -> Maybe String
refusal spec
  | size == 0 = Just "There is nothing to save"
  | size > maxAssetSize =
      Just ("It is too big: " ++ show size ++ " bytes, and the most is " ++ show maxAssetSize)
  | isNull (usSecureSession spec) =
      Just "OpenGirl no longer has the key of this login. Log out and in again, then save once more"
  | isNull (usTransaction spec) = Just "OpenGirl made no id for this save"
  | otherwise = Nothing
  where size = BS.length (usData spec)

fitsInline :: UploadSpec -> Bool
fitsInline spec = BS.length (usData spec) <= inlineLimit

requestFor :: UploadSpec -> Outgoing
requestFor spec =
  OutRequest (usTransaction spec) (usAssetType spec) (if fitsInline spec then usData spec else BS.empty)

-- | The server did something for us, so the silence starts anew; the overall end stays.
progress :: Double -> Upload -> Upload
progress now up = up { upSilentAt = now + silenceLimitSecs }

-- | The transfer of a phase, if it has one.
transferOf :: Phase -> [Word64]
transferOf phase = case phase of
  Sending x _ -> [x]
  Storing x   -> [x]
  _           -> []

-- | Send chunk n of transfer x and wait for its confirm.
sendChunk :: Double -> Word64 -> Int -> Upload -> (Upload, [UploadAction])
sendChunk now x n up =
  ( up { upPhase    = Sending x n
       , upAllSent  = upAllSent up || isLastChunk asset n
       , upRepeatAt = now + repeatAfterSecs }
  , [SendNew (OutChunk x packetNumber bytes)] )
  where
    asset = usData (upSpec up)
    (packetNumber, bytes) = chunkOf asset n

-- | Chunk n as it goes out: the packet number, with the top bit on the last one (llxfer.cpp:330-337), and
-- the bytes, with the size of the whole asset as an S32 in front of chunk 0 (llxfer.cpp:234-248).
chunkOf :: ByteString -> Int -> (Word32, ByteString)
chunkOf asset n = (packetNumber, if n == 0 then BS.append (BS.pack (u32le size)) part else part)
  where
    part = BS.take chunkSize (BS.drop (n * chunkSize) asset)
    size = fromIntegral (BS.length asset) :: Word32
    packetNumber | isLastChunk asset n = fromIntegral n .|. 0x80000000
                 | otherwise           = fromIntegral n

isLastChunk :: ByteString -> Int -> Bool
isLastChunk asset n = (n + 1) * chunkSize >= BS.length asset

-- | The server ended it.
endWith :: String -> Upload -> (Upload, [UploadAction])
endWith why up = (up { upPhase = Over }, [UploadFailed why])

-- | We end it, and tell the server when it still waits for a chunk.
giveUp :: String -> Upload -> (Upload, [UploadAction])
giveUp why up = (up { upPhase = Over }, abort ++ [UploadFailed why])
  where
    abort = case upPhase up of
      Sending x _ -> [SendNew (OutAbort x LL_ERR_TCP_TIMEOUT)]     -- llxfermanager.cpp:1064
      _           -> []

-- ---------------------------------------------------------------------------
-- Running it
-- ---------------------------------------------------------------------------

-- | What 'runUpload' needs from the circuit. 'Viewer.UdpCircuit' makes one (assetUploadLink).
data UploadLink = UploadLink
  { ulNextSeq :: !(IO Word32)                        -- ^ The circuit's next sequence number.
  , ulSend    :: !(ByteString -> IO ())              -- ^ Send one packet to the region we are in now.
  , ulNow     :: !(IO Double)                        -- ^ Seconds on a clock that never goes back.
  , ulListen  :: !((UploadEvent -> IO ()) -> IO ())  -- ^ Who gets the server's four messages from now on.
  }

-- | Holds () while no upload runs. There is one for the whole program: one listener, one upload.
uploadSlot :: MVar ()
uploadSlot = unsafePerformIO (newMVar ())
{-# NOINLINE uploadSlot #-}

-- | Upload one asset and wait for the result: the asset id, or a reason for the person to read. While an
-- upload runs, a second one is refused and not queued. After a teleport the old region's answers no longer
-- reach us, so an upload that was under way will mostly end by silence. The caller may simply start again
-- with a new transaction id.
runUpload :: UploadLink -> UploadSpec -> IO (Either String LLUUID)
runUpload link spec = bracket (tryTakeMVar uploadSlot) (mapM_ (putMVar uploadSlot)) $ \slot ->
  case slot of
    Nothing -> pure (Left "Another save is still running")
    Just () -> do
      arrived <- newIORef []
      wake <- newEmptyMVar
      let listener event = atomicModifyIORefForced_ arrived (event :) >> void (tryPutMVar wake ())
      result <- try ((ulListen link listener >> drive link arrived wake spec)
                       `finally` ulListen link (\_ -> pure ()))
      case result of
        Right answer -> pure answer
        Left e -> case (fromException e :: Maybe SomeAsyncException) of
          Just _  -> throwIO e
          Nothing -> do
            let why = "OpenGirl ran into an error: " ++ take 200 (showHttpError e)
            logLine ("NOT stored: " ++ why)
            pure (Left why)

-- | The worker's loop: do what the last step asked for, then wait for the next event or tick.
drive :: UploadLink -> IORef [UploadEvent] -> MVar () -> UploadSpec -> IO (Either String LLUUID)
drive link arrived wake spec = do
  began <- ulNow link
  let (up0, actions0) = startUpload began spec
      asset = shortId (upAssetId up0)
  logLine ("start asset=" ++ asset ++ " type=" ++ show (usAssetType spec)
           ++ " bytes=" ++ show (BS.length (usData spec))
           ++ (if fitsInline spec then " in the request" else " in chunks"))
  answer <- perform up0 0 actions0 []
  ended <- ulNow link
  let after = " after " ++ showFFloat (Just 1) (ended - began) " s"
  logLine $ case answer of
    Right _  -> "stored asset=" ++ asset ++ after
    Left why -> "NOT stored asset=" ++ asset ++ after ++ ": " ++ why
  pure answer
  where
    -- The Word32 is the sequence number the request went out under.
    perform :: Upload -> Word32 -> [UploadAction] -> [UploadEvent] -> IO (Either String LLUUID)
    perform !up !requestSeq actions events = case actions of
      [] -> next up requestSeq events
      SendNew out : more -> do
        seq_ <- ulNextSeq link
        ulSend link (outgoingPacket seq_ out)
        perform up (case out of { OutRequest{} -> seq_; _ -> requestSeq }) more events
      SendAgain out : more -> do
        ulSend link (resentPacket (outgoingPacket requestSeq out))
        perform up requestSeq more events
      UploadDone assetId : _ -> pure (Right assetId)
      UploadFailed why : _   -> pure (Left why)

    next :: Upload -> Word32 -> [UploadEvent] -> IO (Either String LLUUID)
    next up requestSeq events = case events of
      [] -> do
        _ <- timeout 250000 (takeMVar wake)
        new <- atomicModifyIORefForced arrived (\evs -> ([], reverse evs))
        next up requestSeq (new ++ [ClockTick])
      event : later -> do
        mapM_ logLine (strangerNote up event)
        now <- ulNow link
        let (up', actions) = stepUpload now event up
        perform up' requestSeq actions later

-- | A line for the log when the server speaks of another asset. The likely cause is a wrong secure session
-- id: the server then works out another asset id than we did, and this upload can only end in silence.
strangerNote :: Upload -> UploadEvent -> Maybe String
strangerNote up event = case event of
  GotRequestXfer r    -> note "RequestXfer" (rxVFileId r) (fromIntegral (rxVFileType r))
  GotUploadComplete c -> note "AssetUploadComplete" (acAssetId c) (fromIntegral (acAssetType c))
  _                   -> Nothing
  where
    note :: String -> LLUUID -> Int -> Maybe String
    note message assetId assetType
      | isOurs up assetId assetType = Nothing
      | otherwise = Just ("ignored: " ++ message ++ " for asset=" ++ shortId assetId ++ " type=" ++ show assetType
                          ++ ", ours is asset=" ++ shortId (upAssetId up))

shortId :: LLUUID -> String
shortId = take 8 . uuidToString

logLine :: String -> IO ()
logLine s = putStrLn ("[ASSETUP] " ++ s) >> hFlush stdout
