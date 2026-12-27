-- | The account's block list, fetched from the grid once per login (lane-NET 2026-12-22, IMC-2 / IMC-0 part 1).
-- Until now a block existed only in this PC's muted_avatars.txt, so a person blocked in another viewer got through.
--
-- The exchange: MuteListRequest (Low 262, reliable). The grid answers with ONE of three:
--   MuteListUpdate (Low 318)      a file name; the file comes by Xfer: RequestXfer (Low 156), SendXferPacket (High 18),
--                                 one ConfirmXferPacket (High 19) per packet, AbortXfer (Low 157) = it will not come
--   GenericMessage (Low 261)      method "emptymutelist": this account blocks nobody. A LOADED, empty list
--   UseCachedMuteList (Low 319)   "your copy is current"; we send CRC 0 and keep no copy, so this is NO list
-- No answer: asked again after 'answerWaitS', 'maxAsks' times, then given up. "Given up" is not "empty": whoever needs
-- the list (the offline-message request) must hold back then. An answer after that is still taken.
--
-- Behaviour from the Second Life Viewer (LGPL 2.1, Linden Research, Inc.; commit 6ecec638: newview/llmutelist.cpp,
-- llmessage/llxfermanager.cpp) and its public message template; written new here, no code copied.
--
-- Pure: 'stepBlocks' takes the time and a fresh transfer id and returns what to send. The caller runs every step on
-- the state's one IORef with atomicModifyIORef' (receive thread: messages; render thread: start + tick).
-- PIN class FREE: POD in, POD out, no scene thunks.
module Viewer.AccountBlockList
  ( BlockKind(..)
  , BlockEntry(..)
  , parseBlockFile
  , blockedPeople
  , BlockFetch
  , blockFetchStart
  , BlockIn(..)
  , BlockOut(..)
  , BlockList(..)
  , blockListNow
  , stepBlocks
  , answerWaitS
  , maxAsks
  , maxFileBytes
    -- * Wire bodies (after the packet header)
  , muteListRequestBody
  , requestXferBody
  , confirmXferBody
  , updateEntryBody
  , removeEntryBody
  , readMuteListUpdate
  , readGenericMethod
  , readXferPacket
  , readAbortXfer
  ) where

import Data.Bits (shiftL, shiftR, testBit, (.&.), (.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (isDigit, isSpace)
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import Data.Word (Word32, Word64, Word8)

import LLCommon.UUID (LLUUID, isNull, uuidBytes, uuidFromBytes, uuidFromString)

-- | The numbers are the file's and the wire's (MuteType).
data BlockKind = BlockByName | BlockAgent | BlockObject | BlockGroup | BlockOther !Int
  deriving (Eq, Show)

data BlockEntry = BlockEntry
  { beKind  :: !BlockKind
  , beId    :: !(Maybe LLUUID)   -- ^ Nothing = blocked by name only
  , beName  :: !T.Text
  , beFlags :: !Word32           -- ^ exceptions: a set bit is NOT blocked (1 text, 2 voice, 4 particles, 8 sounds)
  } deriving (Eq, Show)

-- | One entry per line: @type uuid name|flags@. Never drops a line that names anybody: an entry we cannot read in full
-- is kept by its name with no exceptions. The number returned = lines that carry nothing usable.
parseBlockFile :: BS.ByteString -> ([BlockEntry], Int)
parseBlockFile raw = foldr add ([], 0) (filter (not . BS.null) (map strip (BS8.lines raw)))
  where
    strip = BS8.dropWhile isSpace . BS8.filter (\c -> c /= '\r' && c /= '\0')
    add l (es, bad) = maybe (es, bad + 1) (\e -> (e : es, bad)) (entry l)
    entry l = do
      (n, r1) <- BS8.readInt l
      let (idB, r2) = BS8.break isSpace (BS8.dropWhile isSpace r1)
          (nameB, r3) = BS8.break (== '|') (BS8.dropWhile isSpace r2)
          name = TE.decodeUtf8With TE.lenientDecode nameB
          mId = case uuidFromString (BS8.unpack idB) of
                  Just u | not (isNull u) -> Just u
                  _ -> Nothing
          flags = case BS8.readInteger (BS8.dropWhile (not . isDigit) (BS.drop 1 r3)) of
                    Just (f, _) | f <= 0xFFFFFFFF -> fromInteger f
                    _ -> 0
          kind = case n of
                   0 -> BlockByName
                   1 -> BlockAgent
                   2 -> BlockObject
                   3 -> BlockGroup
                   k -> BlockOther k
      case mId of
        Nothing | T.null name -> Nothing
                | otherwise -> Just (BlockEntry BlockByName Nothing name 0)
        Just _ | kind == BlockByName -> Just (BlockEntry BlockByName Nothing name 0)
               | otherwise -> Just (BlockEntry kind mId name flags)

-- | People whose text is blocked. An entry with the text exception (bit 0) lets their messages through on purpose.
blockedPeople :: [BlockEntry] -> Set.Set LLUUID
blockedPeople es = Set.fromList [u | BlockEntry BlockAgent (Just u) _ f <- es, not (testBit f 0)]

-- ------------------------------------------------------------------ the exchange

data BlockFetch = BlockFetch
  { bfPhase :: !Phase
  , bfAsks  :: !Int
  , bfDone  :: !(Maybe (Word64, Word32))   -- ^ last finished transfer + its last packet: a resend is confirmed again
  }

data Phase
  = NotAsked
  | Asked !Double                                    -- ^ since
  | Transfer !Word64 !Word32 [BS.ByteString] !Int !Double
    -- ^ id, next packet, data so far (newest first), its bytes, last progress
  | Loaded [BlockEntry]
  | NoList String

data BlockIn
  = BiStart                              -- ^ in world: ask, once per login
  | BiTick
  | BiUpdate LLUUID BS.ByteString        -- ^ MuteListUpdate: agent, file name
  | BiEmpty
  | BiUseCached
  | BiXfer Word64 Word32 BS.ByteString   -- ^ transfer id, packet number as sent, data
  | BiAbort Word64

data BlockOut
  = BoAsk                                -- ^ send MuteListRequest
  | BoRequestFile Word64 BS.ByteString
  | BoConfirm Word64 Word32
  | BoLoaded [BlockEntry] Int            -- ^ the list, and how many lines were unreadable
  | BoNoList String                      -- ^ given up (reason for the log)
  deriving (Eq, Show)

data BlockList = BlockListPending | BlockListLoaded [BlockEntry] | BlockListUnavailable String
  deriving (Eq, Show)

blockFetchStart :: BlockFetch
blockFetchStart = BlockFetch NotAsked 0 Nothing

blockListNow :: BlockFetch -> BlockList
blockListNow st = case bfPhase st of
  Loaded es  -> BlockListLoaded es
  NoList why -> BlockListUnavailable why
  _          -> BlockListPending

-- | Without an answer, or without the next packet, for this long: ask again. A lost request or a region change in the
-- middle of the transfer ends here.
answerWaitS :: Double
answerWaitS = 10

maxAsks :: Int
maxAsks = 3

-- | Far above any real list (a line is under 300 bytes).
maxFileBytes :: Int
maxFileBytes = 4 * 1024 * 1024

stepBlocks :: LLUUID -> Double -> Word64 -> BlockIn -> BlockFetch -> (BlockFetch, [BlockOut])
stepBlocks self now freshId ev st = case ev of
  BiStart -> case bfPhase st of
    NotAsked -> ask
    _        -> same
  BiTick -> case bfPhase st of
    Asked since | now - since >= answerWaitS -> askAgain "no answer from the grid"
    Transfer _ _ _ _ since | now - since >= answerWaitS -> askAgain "the list's file stopped coming"
    _ -> same
  BiUpdate agent file
    | agent /= self || BS.null name -> same
    | otherwise -> case bfPhase st of
        Loaded _ -> same
        Transfer {} -> same   -- the same answer again (a resend)
        _ -> (st { bfPhase = Transfer freshId 0 [] 0 now }, [BoRequestFile freshId name])
    where name = baseName file
  BiEmpty -> case bfPhase st of
    Loaded _ -> same
    _        -> (st { bfPhase = Loaded [] }, [BoLoaded [] 0])
  BiUseCached -> case bfPhase st of
    Loaded _    -> same
    Transfer {} -> same
    _           -> giveUp "the grid says our copy is current, but we keep none"
  BiXfer i rawNum body -> case bfPhase st of
    Transfer want next acc size _
      | i == want && num == next -> packet want acc size
      | i == want && num + 1 == next -> (st, [BoConfirm i num])   -- our confirm was lost
    _ | bfDone st == Just (i, num) -> (st, [BoConfirm i num])
      | otherwise -> same
    where
      num = rawNum .&. 0x0FFFFFFF
      lastOne = testBit rawNum 31
      -- The first packet starts with the file's size (4 bytes).
      bytes = if num == 0 then BS.drop 4 body else body
      packet want acc size
        | size' > maxFileBytes = giveUp "the list's file is too large"
        | lastOne =
            let (es, bad) = parseBlockFile (BS.concat (reverse acc'))
            in (st { bfPhase = Loaded es, bfDone = Just (want, num) }, [BoConfirm want num, BoLoaded es bad])
        | otherwise = (st { bfPhase = Transfer want (num + 1) acc' size' now }, [BoConfirm want num])
        where
          acc' = bytes : acc
          size' = size + BS.length bytes
  BiAbort i -> case bfPhase st of
    Transfer want _ _ _ _ | i == want -> askAgain "the grid broke off the list's file"
    _ -> same
  where
    same = (st, [])
    ask = (st { bfPhase = Asked now, bfAsks = bfAsks st + 1 }, [BoAsk])
    askAgain why | bfAsks st < maxAsks = ask
                 | otherwise = giveUp (why ++ " (asked " ++ show (bfAsks st) ++ " times)")
    giveUp why = (st { bfPhase = NoList why }, [BoNoList why])

-- | The name without folders and without the terminating zero.
baseName :: BS.ByteString -> BS.ByteString
baseName = snd . BS8.breakEnd (\c -> c == '/' || c == '\\') . BS8.takeWhile (/= '\0')

-- ------------------------------------------------------------------ wire

le32 :: Word32 -> [Word8]
le32 w = [fromIntegral (w `shiftR` s) | s <- [0, 8, 16, 24]]

le64 :: Word64 -> [Word8]
le64 w = [fromIntegral (w `shiftR` s) | s <- [0, 8 .. 56]]

rd32 :: BS.ByteString -> Int -> Word32
rd32 b o = foldr (\k acc -> (acc `shiftL` 8) .|. fromIntegral (BS.index b (o + k))) 0 [0 .. 3]

rd64 :: BS.ByteString -> Int -> Word64
rd64 b o = fromIntegral (rd32 b o) .|. (fromIntegral (rd32 b (o + 4)) `shiftL` 32)

-- | A Variable-1 string: length byte, text, terminating zero (counted).
var1z :: BS.ByteString -> [Word8]
var1z s = fromIntegral (length bytes) : bytes
  where bytes = BS.unpack (BS.take 254 (BS8.takeWhile (/= '\0') s)) ++ [0]

agentData :: LLUUID -> LLUUID -> [Word8]
agentData agent session = uuidBytesList agent ++ uuidBytesList session

uuidBytesList :: LLUUID -> [Word8]
uuidBytesList = BS.unpack . uuidBytes

-- | Low 262. CRC 0 = we hold no copy.
muteListRequestBody :: LLUUID -> LLUUID -> [Word8]
muteListRequestBody agent session = [0xFF, 0xFF, 0x01, 0x06] ++ agentData agent session ++ le32 0

-- | Low 156: the file from the simulator's cache folder (4), deleted there afterwards, small packets, no asset.
requestXferBody :: Word64 -> BS.ByteString -> [Word8]
requestXferBody i file = [0xFF, 0xFF, 0x00, 0x9C] ++ le64 i ++ var1z file ++ [4, 1, 0] ++ replicate 16 0 ++ [0xFF, 0xFF]

-- | High 19.
confirmXferBody :: Word64 -> Word32 -> [Word8]
confirmXferBody i num = 19 : le64 i ++ le32 num

-- | Low 263: block this person (type 1, no exceptions).
updateEntryBody :: LLUUID -> LLUUID -> LLUUID -> T.Text -> [Word8]
updateEntryBody agent session who name =
  [0xFF, 0xFF, 0x01, 0x07] ++ agentData agent session ++ uuidBytesList who ++ var1z (TE.encodeUtf8 name) ++ le32 1 ++ le32 0

-- | Low 264: unblock.
removeEntryBody :: LLUUID -> LLUUID -> LLUUID -> T.Text -> [Word8]
removeEntryBody agent session who name =
  [0xFF, 0xFF, 0x01, 0x08] ++ agentData agent session ++ uuidBytesList who ++ var1z (TE.encodeUtf8 name)

-- | Low 318 after the message number: agent, file name.
readMuteListUpdate :: BS.ByteString -> Maybe (LLUUID, BS.ByteString)
readMuteListUpdate p
  | BS.length p < 17 || BS.length p < 17 + n = Nothing
  | otherwise = do
      agent <- uuidFromBytes (BS.take 16 p)
      Just (agent, BS.take n (BS.drop 17 p))
  where n = fromIntegral (BS.index p 16) :: Int

-- | Low 261 after the message number: the method's name.
readGenericMethod :: BS.ByteString -> Maybe BS.ByteString
readGenericMethod p
  | BS.length p < 49 || BS.length p < 49 + n = Nothing
  | otherwise = Just (BS8.takeWhile (/= '\0') (BS.take n (BS.drop 49 p)))
  where n = fromIntegral (BS.index p 48) :: Int

-- | High 18 after the message number: transfer id, packet number as sent, data. The first packet must hold the size.
readXferPacket :: BS.ByteString -> Maybe (Word64, Word32, BS.ByteString)
readXferPacket p
  | BS.length p < 14 || BS.length p < 14 + n = Nothing
  | num .&. 0x0FFFFFFF == 0 && n < 4 = Nothing
  | otherwise = Just (rd64 p 0, num, BS.take n (BS.drop 14 p))
  where
    num = rd32 p 8
    n = fromIntegral (BS.index p 12) + 256 * fromIntegral (BS.index p 13) :: Int

-- | Low 157 after the message number: the transfer id.
readAbortXfer :: BS.ByteString -> Maybe Word64
readAbortXfer p | BS.length p < 8 = Nothing
                | otherwise = Just (rd64 p 0)
