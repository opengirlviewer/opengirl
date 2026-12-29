{-# LANGUAGE BangPatterns #-}
-- | recfilter-gate-selftest (Duet item 153, 2026-12-20): the recorder's RELEASE UDP filter, checked over
-- the WHOLE public message template by a machine.
--
-- CLAIM CHECKED. For every message of the template, for every LLUUID field and every Variable
-- (free-text or blob) field of every block instance, a UNIQUE value is planted; the packet is built
-- from the template and run through 'Viewer.NetCapPrivacy.filterUdpRelease' from a FRESH state
-- ('emptyPrivState': nothing learned from earlier records). Each plant must then be either
--   * gone from the written record (no 16-byte form, no 36-char text form in either case, no
--     planted text), or
--   * in a record the filter DROPPED,
-- unless its (message, block, field) is on the checked-in exceptions table
-- (tools/recfilter_gate/exceptions.tsv: object / asset / region ids and opaque blobs, one reason
-- per row, optional "unless Field=v" / "only Field=v" condition). A row that never excuses anything is STALE and
-- fails the gate too, so the table cannot grow wider than the filter needs.
--
-- WHOSE. Every LLUUID field of a written record whose name says Owner, Creator, Group or Buyer must be null (found by the
-- template's own order in the bytes that are written): not even a stand-in may say whose a place or a thing is. The one that is
-- left out is the group the recorder has active (AgentDataUpdate ActiveGroupID, a stand-in).
--
-- Each message is built four times, with every scalar byte = 0x00, 0x01, 0x02 and 0x2F, so the two
-- conditional learners are driven both ways: ChatFromSimulator SourceID (a thing's id only when
-- SourceType = 2) and ObjectUpdate FullID (an agent id only when PCode = 47).
--
-- HOW THE PACKETS ARE BUILT. The template is parsed by OUR 'LLMessage.MessageTemplateParser'
-- (names, numbers, frequencies, Zerocoded, block kinds, field types and sizes). That parser keeps
-- blocks and fields in a Data.Map, i.e. in NAME order, not wire order (the item 142 finding), so the
-- wire order is recovered by a small scan of the same file ('scanOrder') that must agree with the
-- parser on every message, block and field name, or the gate fails. 'TemplateMessageBuilder' at
-- this base holds only the message / block names (it has no add / encode calls), so it is driven for
-- the message and block sequence (and checked to hold the right name), and the bytes are encoded
-- here: message number (1 / 2 / 4 bytes), Single / Multiple N / Variable (count byte, 2 instances)
-- blocks, fixed widths by type, Variable 1 / 2 little-endian length prefix, zero-coding by
-- 'LLMessage.ZeroCoding.zeroCodeEncode' when the template says Zerocoded.
--
-- ARMS (all in this exe; NEG1 / NEG2 need a mutated filter, see tools/recfilter_gate/run_gate.sh):
--   POS               the real filter: must PASS, witness plants > 0, swaps > 0, drops > 0, stand-ins > 0
--   MOCK-NOPLANT      a planter that plants nothing (null ids, empty text): the gate must FAIL
--   MOCK-NOFILTER     a "filter" that writes every record as is: the gate must FAIL
--   SHAPE             (part of POS; Duet 153 rulings, lane-SUITE 2026-12-20) the block shapes the main
--                     run never builds: IM MetaData with 0 and 1 entries, IM without MetaData, IM without
--                     EstateBlock + MetaData, ScriptQuestion without Experience. The real filter must KEEP
--                     every such record (a parse failure drops the whole IM: FAIL-CLOSED, silent loss) and
--                     leave no unexcused plant
--   SHAPE-MOCK-DROP   a "filter" that drops every record: SHAPE must FAIL (the KEPT check discriminates)
--   SHAPE-MOCK-NOFILTER  writes every record as is: SHAPE must FAIL (the leak check discriminates)
-- Exit 0 only when POS (with SHAPE) passes and all four mocks fail. --gate-only runs POS + SHAPE alone
-- (exit 1 = FAIL), for the NEG builds. --crosscheck FILE (optional): every input packet of item 147's vectors.tsv (built
-- by the item 142 Lean-proved encoder) must decode with this file's template order and wire rules,
-- consuming every byte, and re-encode to the same bytes.
--
-- No recordings or captured traffic: only the public template and our code.
module Main (main) where

import Control.Monad (forM, forM_, unless, when)
import Data.Bits (shiftR, testBit)
import Data.Char (isSpace, toUpper)
import Data.IORef
import Data.List (foldl', isInfixOf, isPrefixOf, sort, nub)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.Map.Strict as Map
import Data.Word (Word8, Word32)
import System.Environment (getArgs)
import System.Exit (exitWith, ExitCode(..))
import System.IO (hFlush, stdout)

import LLMessage.MessageTemplate
import LLMessage.MessageTemplateParser (parseTemplateString)
import LLMessage.TemplateMessageBuilder
import LLMessage.ZeroCoding (zeroCodeEncode, zeroCodeDecode)
import LLMessage.PacketHeader (Received (..), decodeReceived)
import Viewer.NetCapPrivacy (PrivState, emptyPrivState, filterUdpRelease, uuidTextLower)

-- ============================================================
-- Template order scan (wire order; checked against our parser)
-- ============================================================

data OMsg = OMsg { omName :: String, omBlocks :: [(String, [String])] }

tokens :: String -> [String]
tokens = concatMap (words . takeWhile (/= '/')) . lines   -- the parser's own comment rule

scanOrder :: String -> Either String [OMsg]
scanOrder = msgs . tokens
  where
    msgs ts = case dropWhile (/= "{") ts of
      [] -> Right []
      (_ : n : rest) -> do
        (bs, rest') <- blocks (skipHdr rest)
        more <- msgs rest'
        Right (OMsg n bs : more)
      _ -> Left "template ends inside a message header"
    skipHdr = dropWhile (\t -> t /= "{" && t /= "}")
    blocks ("}" : r) = Right ([], r)
    blocks ("{" : bn : r) = do
      (vs, r') <- vars (skipHdr r)
      (more, r'') <- blocks r'
      Right ((bn, vs) : more, r'')
    blocks r = Left ("bad block start: " ++ unwords (take 4 r))
    vars ("}" : r) = Right ([], r)
    vars ("{" : vn : r) = do
      let r' = drop 1 (dropWhile (/= "}") r)
      (more, r'') <- vars r'
      Right (vn : more, r'')
    vars r = Left ("bad field start: " ++ unwords (take 4 r))

-- | Our parser's view and the scan must name the same messages (same order), blocks and fields.
crossCheckOrder :: [MessageTemplate] -> [OMsg] -> [String]
crossCheckOrder tpls oms
  | length tpls /= length oms = ["message count: parser " ++ show (length tpls) ++ ", scan " ++ show (length oms)]
  | otherwise = concat (zipWith one tpls oms)
  where
    one t o
      | mtName t /= omName o = ["message name " ++ mtName t ++ " vs " ++ omName o]
      | Map.keys (mtBlocks t) /= sort (map fst (omBlocks o)) || length (omBlocks o) /= Map.size (mtBlocks t) =
          [mtName t ++ ": block names differ"]
      | otherwise = concat [ fieldsOf t bn vs | (bn, vs) <- omBlocks o ]
    fieldsOf t bn vs = case Map.lookup bn (mtBlocks t) of
      Nothing -> [mtName t ++ "." ++ bn ++ ": missing"]
      Just b | Map.keys (mbVariables b) /= sort vs || length vs /= Map.size (mbVariables b) ->
                 [mtName t ++ "." ++ bn ++ ": field names differ"]
             | otherwise -> []

-- ============================================================
-- Template-driven message (wire order)
-- ============================================================

data WField = WField { wfName :: String, wfType :: MsgVariableType, wfSize :: Int }
data WBlock = WBlock { wbName :: String, wbType :: MsgBlockType, wbCount :: Int, wbFields :: [WField] }
data WMsg = WMsg { wmName :: String, wmFreq :: MsgFrequency, wmNum :: Word32, wmZero :: Bool, wmBlocks :: [WBlock] }

toWire :: MessageTemplate -> OMsg -> WMsg
toWire t o = WMsg (mtName t) (mtFrequency t) (mtMessageNumber t) (mtEncoding t == ME_ZEROCODED)
  [ WBlock bn (mbType b) (fromIntegral (mbNumber b))
      [ WField vn (mvType v) (fromIntegral (mvSize v)) | vn <- vs, Just v <- [Map.lookup vn (mbVariables b)] ]
  | (bn, vs) <- omBlocks o, Just b <- [Map.lookup bn (mtBlocks t)] ]

-- | Wire width of a non-Variable field (our parser leaves typed fields' size at 0, so the width
-- comes from the type; Fixed N keeps the template's N).
fixedWidth :: WField -> Int
fixedWidth f = case wfType f of
  MVT_FIXED -> wfSize f
  MVT_U8 -> 1; MVT_S8 -> 1; MVT_BOOL -> 1
  MVT_U16 -> 2; MVT_S16 -> 2; MVT_IP_PORT -> 2
  MVT_U32 -> 4; MVT_S32 -> 4; MVT_F32 -> 4; MVT_IP_ADDR -> 4
  MVT_U64 -> 8; MVT_S64 -> 8; MVT_F64 -> 8
  MVT_LLVector3 -> 12; MVT_LLQuaternion -> 12
  MVT_LLVector3d -> 24; MVT_LLVector4 -> 16
  MVT_LLUUID -> 16
  _ -> 0

isVar :: WField -> Bool
isVar f = wfType f == MVT_VARIABLE

-- | Message number bytes as UdpCircuit / NetCapPrivacy decode them.
msgNumBytes :: WMsg -> BS.ByteString
msgNumBytes m = case wmFreq m of
  MFT_HIGH   -> BS.pack [fromIntegral (wmNum m)]
  MFT_MEDIUM -> BS.pack [0xFF, fromIntegral (wmNum m)]
  _          -> BS.pack [0xFF, 0xFF, b 8, b 0]   -- Low n, and Fixed 0xFFFFFFxx as FF FF FF xx
  where b s = fromIntegral (wmNum m `shiftR` s) :: Word8

instances :: WBlock -> Int
instances b = case wbType b of
  MBT_MULTIPLE -> wbCount b
  MBT_VARIABLE -> 2
  _            -> 1

-- ============================================================
-- Planting and building
-- ============================================================

data PKind = PUuid | PText deriving (Eq, Show)

data Plant = Plant
  { plMsg :: String, plBlock :: String, plField :: String, plInst :: Int
  , plKind :: PKind, plBytes :: BS.ByteString }

data Planter = Planter { pUuid :: Int -> BS.ByteString, pText :: Int -> BS.ByteString }

-- | 16 unique bytes per counter: C3 7E, the counter (4 bytes BE), 10 mixed bytes. Never null, never a
-- stand-in (those start B9 B9 B9 B9).
realPlanter :: Planter
realPlanter = Planter u t
  where
    u k = BS.pack ([0xC3, 0x7E] ++ be32 k ++ [ fromIntegral ((k * 37 + i * 101 + 7) `mod` 251 + 1) | i <- [0 .. 9] ])
    t k = BS8.pack ("PLNT" ++ pad6 k ++ "x\0")
    pad6 n = let s = show n in replicate (6 - length s) '0' ++ s
    be32 n = [ fromIntegral (n `shiftR` s) | s <- [24, 16, 8, 0] ]

-- | MOCK: plants nothing (a null id is "none", an empty text has nothing in it).
noPlanter :: Planter
noPlanter = Planter (const (BS.replicate 16 0)) (const BS.empty)

isPlant :: Plant -> Bool
isPlant p = case plKind p of
  PUuid -> BS.any (/= 0) (plBytes p)
  PText -> not (BS.null (textCore (plBytes p)))

textCore :: BS.ByteString -> BS.ByteString
textCore = fst . BS.spanEnd (== 0)

le :: Int -> Int -> [Word8]
le w n = [ fromIntegral (n `shiftR` (8 * i)) | i <- [0 .. w - 1] ]

-- | One packet for one message: every scalar byte = fill; every LLUUID / Variable field planted.
-- Returns the datagram, the plants, and per block instance the first byte of each scalar field
-- (for the exceptions' "unless Field=v" conditions).
buildMsg :: TemplateMessageBuilder -> Planter -> Hook -> (WBlock -> Int) -> Word8 -> IORef Int -> WMsg
         -> IO (BS.ByteString, [Plant], Map.Map (String, Int) (Map.Map String Word8))
buildMsg tmb pl hook instOf fill ctr m = do
  tmbNewMessage tmb (wmName m)
  parts <- forM (wmBlocks m) $ \b -> do
    tmbNextBlock tmb (wbName b)
    insts <- forM [0 .. instOf b - 1] $ \i -> do
      fs <- forM (wbFields b) $ \f -> do
        k <- atomicModifyIORef' ctr (\c -> (c + 1, c))
        hooked <- hook pl (wmName m) (wbName b) f i fill ctr
        case hooked of
         Just r -> pure r
         Nothing -> if wfType f == MVT_LLUUID then do
            let v = pUuid pl k
            pure (v, [Plant (wmName m) (wbName b) (wfName f) i PUuid v], [])
          else if isVar f then do
            let v = BS.take (if wfSize f == 1 then 255 else 1000) (pText pl k)
            pure (BS.pack (le (wfSize f) (BS.length v)) <> v, [Plant (wmName m) (wbName b) (wfName f) i PText v], [])
          else pure (BS.replicate (fixedWidth f) fill, [], [(wfName f, fill)])
      let scal = Map.fromList (concat [ x | (_, _, x) <- fs ])
      pure (BS.concat [ by | (by, _, _) <- fs ], concat [ ps | (_, ps, _) <- fs ], ((wbName b, i), scal))
    let cnt = if wbType b == MBT_VARIABLE then BS.singleton (fromIntegral (length insts)) else BS.empty
    pure (cnt <> BS.concat [ by | (by, _, _) <- insts ], concat [ ps | (_, ps, _) <- insts ], [ s | (_, _, s) <- insts ])
  name <- tmbGetMessageName tmb
  when (name /= wmName m) $ fail ("TemplateMessageBuilder holds " ++ name ++ ", expected " ++ wmName m)
  let body = msgNumBytes m <> BS.concat [ by | (by, _, _) <- parts ]
      flags = if wmZero m then 0x80 else 0x00 :: Word8
      pkt = BS.pack [flags, 0, 0, 0, 1, 0] <> body
      dg = if wmZero m then zeroCodeEncode pkt else pkt
  tmbClearMessage tmb
  pure (dg, concat [ ps | (_, ps, _) <- parts ], Map.fromList (concat [ s | (_, _, s) <- parts ]))

-- | A field encoder that replaces the default planting for one field: (bytes incl. any length
-- prefix, plants, scalar values for the conditions).
type Hook = Planter -> String -> String -> WField -> Int -> Word8 -> IORef Int
          -> IO (Maybe (BS.ByteString, [Plant], [(String, Word8)]))

-- | ObjectUpdateCompressed's Data is an opaque blob to the template, so a text plant there would only
-- prove the fail-closed drop (the whole record goes). This hook builds instead, in every instance, a blob the release
-- rewriter accepts, laid out by OUR decoder (UdpCircuit.parseCompressedBlob; NetCapPrivacy
-- rewriteObjBlob): 84 fixed bytes with FullID at 0, PCode at 20 (= the fill byte, so 47 = avatar),
-- SpecialCode flags at 64 (bits 2 Text, 9 MediaURL, 8 NameValue), OwnerID at 68; hover text, media
-- URL, an empty ExtraParams count, a NameValue with FirstName / LastName / DisplayName / Title and
-- one unknown key, then a 27-byte tail with a zero TextureEntry length. Plants: FullID, OwnerID,
-- the hover text, the URL and each NameValue value, named Data/<part>.
blobHook :: Hook
blobHook pl msg blk f inst fill ctr
  | msg == "ObjectUpdateCompressed" && blk == "ObjectData" && wfName f == "Data" && inst >= 0 = do
      let next = atomicModifyIORef' ctr (\c -> (c + 1, c))
      [kF, kO, kT, kM, k1, k2, k3, k4, k5] <- mapM (const next) [1 .. 9 :: Int]
      let fullId = pUuid pl kF; owner = pUuid pl kO
          txt k = textCore (pText pl k)
          nv = BS8.intercalate (BS8.pack "\n")
                 [ BS8.pack "FirstName STRING RW SV " <> txt k1, BS8.pack "LastName STRING RW SV " <> txt k2
                 , BS8.pack "DisplayName STRING RW DS " <> txt k3, BS8.pack "Title STRING RW SV " <> txt k4
                 , BS8.pack "SecretNote STRING RW SV " <> txt k5 ]
          flags = (2 ^ (2 :: Int) + 2 ^ (9 :: Int) + 2 ^ (8 :: Int)) :: Int
          fixed84 = BS.concat [ fullId, BS.replicate 4 fill, BS.singleton fill, BS.replicate 43 fill
                              , BS.pack (le 4 flags), owner ]
          blob = BS.concat [ fixed84, txt kT, BS.singleton 0, BS.replicate 4 fill
                           , txt kM, BS.singleton 0, BS.singleton 0, nv, BS.singleton 0
                           , BS.replicate 23 fill, BS.pack [0, 0, 0, 0] ]
          pt part k = Plant msg blk ("Data/" ++ part) inst PText (txt k)
          plants = [ Plant msg blk "Data/FullID" inst PUuid fullId, Plant msg blk "Data/OwnerID" inst PUuid owner
                   , pt "Text" kT, pt "MediaURL" kM, pt "NameValue.FirstName" k1, pt "NameValue.LastName" k2
                   , pt "NameValue.DisplayName" k3, pt "NameValue.Title" k4, pt "NameValue.SecretNote" k5 ]
      when (BS.length fixed84 /= 84) $ fail "blob: fixed part is not 84 bytes"
      pure (Just (BS.pack (le 2 (BS.length blob)) <> blob, plants, [("PCode", fill)]))
  | otherwise = pure Nothing

-- ============================================================
-- Exceptions table
-- ============================================================

data Exc = Exc { exMsg :: String, exBlock :: String, exField :: String, exKind :: String
               , exCond :: Maybe (Bool, String, Word8)   -- True: only when the field holds the value; False: unless it does
               , exReason :: String, exLine :: Int }

parseExceptions :: String -> Either String [Exc]
parseExceptions s = sequence [ row n l | (n, l) <- zip [1 ..] (lines s), not (blank l) ]
  where
    blank l = all isSpace l || "#" `isPrefixOf` dropWhile isSpace l
    row n l = case splitTab l of
      [m, b, f, k, c, r] | not (null r) -> do
        cond <- case c of
          "-" -> Right Nothing
          _ | "unless " `isPrefixOf` c, Just (fld, x) <- equation (drop 7 c) -> Right (Just (False, fld, x))
            | "only " `isPrefixOf` c, Just (fld, x) <- equation (drop 5 c) -> Right (Just (True, fld, x))
          _ -> Left ("exceptions line " ++ show n ++ ": bad condition " ++ show c)
        if k `elem` excKinds then Right (Exc m b f k cond r n)
          else Left ("exceptions line " ++ show n ++ ": unknown kind " ++ show k)
      _ -> Left ("exceptions line " ++ show n ++ ": want 6 tab-separated columns with a reason")
    equation t = case break (== '=') t of
      (fld, '=' : v) | [(x, "")] <- reads v -> Just (fld, fromIntegral (x :: Int))
      _                                     -> Nothing
    splitTab str = case break (== '\t') str of
      (a, []) -> [a]
      (a, _ : rest) -> a : splitTab rest

excKinds :: [String]
excKinds = ["OBJECT", "INVENTORY", "ASSET", "REGION", "QUERY", "BLOB", "SIMTEXT", "CAP", "EXPERIENCE"]

-- ============================================================
-- The gate
-- ============================================================

type Filter = PrivState -> BS.ByteString -> (PrivState, Maybe BS.ByteString)

data Result = Result
  { rPlants, rDroppedPlants, rSwaps, rExcused, rKeptRecs, rDroppedRecs, rStandIns, rBuilt :: !Int
  , rViol :: [(String, String, String, PKind, Word8)]
  , rUsed :: Map.Map Int Int
  , rKeptMsgs :: [String]
  , rWhose :: !Int           -- fields in written records that say whose something is
  , rWhoseOpen :: [String] } -- those of them that are not null

survives :: BS.ByteString -> Plant -> Bool
survives out p = case plKind p of
  PUuid -> let b = plBytes p; tl = uuidTextLower b
           in BS.isInfixOf b out || BS.isInfixOf tl out || BS.isInfixOf (BS8.map toUpper tl) out
  PText -> BS.isInfixOf (textCore (plBytes p)) out

-- | Decoded view of a written datagram (acks stripped, zero-decoded), searched as well as the raw.
decodedView :: BS.ByteString -> BS.ByteString
decodedView raw
  | BS.length raw < 6 = raw
  | otherwise =
      let flags = BS.index raw 0
          stripped = if testBit flags 4 && BS.length raw >= 7
                       then let n = fromIntegral (BS.last raw) in BS.take (BS.length raw - 1 - 4 * n) raw
                       else raw
      in if testBit flags 7 then zeroCodeDecode stripped else stripped

-- | The LLUUID fields of a written datagram whose name says whose a place or a thing is, with what stands in them.
whoseFields :: WMsg -> BS.ByteString -> [(String, BS.ByteString)]
whoseFields m o = blocks (wmBlocks m) (BS.drop (6 + BS.length (msgNumBytes m)) (decodedView o))
  where
    blocks [] _ = []
    blocks (b : more) r = case wbType b of
      MBT_VARIABLE | BS.null r -> []
                   | otherwise -> times b (fromIntegral (BS.head r)) more (BS.drop 1 r)
      _ -> times b (instances b) more r
    times :: WBlock -> Int -> [WBlock] -> BS.ByteString -> [(String, BS.ByteString)]
    times _ 0 more r = blocks more r
    times b k more r = fields b (wbFields b) r (times b (k - 1) more)
    fields _ [] r next = next r
    fields b (f : fs) r next
      | BS.length r < n = []
      | otherwise = [ (wmName m ++ "." ++ wbName b ++ "." ++ wfName f, BS.take n r) | wfType f == MVT_LLUUID, saysWhose (wfName f) ]
                    ++ fields b fs (BS.drop n r) next
      where n | isVar f   = wfSize f + sum [ fromIntegral (BS.index r i) * 256 ^ i | i <- [0 .. min (wfSize f) (BS.length r) - 1] ]
              | otherwise = fixedWidth f
    saysWhose name = any (`isInfixOf` name) ["Owner", "Creator", "Group", "Buyer"]

countStandIns :: BS.ByteString -> Int
countStandIns b = length [ () | i <- [0 .. BS.length b - 16]
                              , BS.take 10 (BS.drop i b) == BS.pack [0xB9, 0xB9, 0xB9, 0xB9, 0x00, 0x00, 0x40, 0x00, 0x80, 0x00] ]

runGate :: Filter -> Planter -> [WMsg] -> [Exc] -> IO Result
runGate = runGateWith [0x00, 0x01, 0x02, 0x2F] instances

-- | 'runGate' with the fills and the instance count of each block chosen by the caller (the SHAPE arm).
runGateWith :: [Word8] -> (WBlock -> Int) -> Filter -> Planter -> [WMsg] -> [Exc] -> IO Result
runGateWith fills instOf flt pl msgs excs = do
  let hook = blobHook
  tmb <- newTemplateMessageBuilder
  ctr <- newIORef 1
  let excMap = Map.fromListWith (++) [ ((exMsg e, exBlock e, exField e), [e]) | e <- excs ]
      r0 = Result 0 0 0 0 0 0 0 0 [] Map.empty [] 0 []
  foldlM' r0 [ (m, f) | m <- msgs, f <- fills ] $ \r (m, fill) -> do
    (dg, plants0, scal) <- buildMsg tmb pl hook instOf fill ctr m
    let plants = filter isPlant plants0
        (_, out) = flt emptyPrivState dg
        r1 = r { rBuilt = rBuilt r + 1, rPlants = rPlants r + length plants }
    case out of
      Nothing -> pure r1 { rDroppedRecs = rDroppedRecs r1 + 1, rDroppedPlants = rDroppedPlants r1 + length plants }
      Just o -> do
        let view = o <> decodedView o
            step acc p
              | not (survives view p) = acc { rSwaps = rSwaps acc + 1 }
              | otherwise =
                  let condHolds e = case exCond e of
                        Nothing -> True
                        Just (only, fld, v) -> (Map.lookup fld (Map.findWithDefault Map.empty (plBlock p, plInst p) scal) == Just v) == only
                      hit = [ e | e <- Map.findWithDefault [] (plMsg p, plBlock p, plField p) excMap, condHolds e ]
                  in case hit of
                       (e : _) -> acc { rExcused = rExcused acc + 1, rUsed = Map.insertWith (+) (exLine e) 1 (rUsed acc) }
                       [] -> acc { rViol = (plMsg p, plBlock p, plField p, plKind p, fill) : rViol acc }
            r2 = foldl' step r1 plants
            whose = whoseFields m o
        pure r2 { rKeptRecs = rKeptRecs r2 + 1, rStandIns = rStandIns r2 + countStandIns (decodedView o)
                , rWhose = rWhose r2 + length whose
                , rWhoseOpen = [ n | (n, v) <- whose, BS.any (/= 0) v, n /= "AgentDataUpdate.AgentData.ActiveGroupID" ] ++ rWhoseOpen r2
                , rKeptMsgs = wmName m : rKeptMsgs r2 }
  where
    foldlM' z xs f = go z xs
      where
        go !a [] = pure a
        go !a (y : ys) = f a y >>= \a' -> go a' ys

-- ============================================================
-- SHAPE: block shapes the main run never builds (Duet 153 rulings, lane-SUITE 2026-12-20)
-- ============================================================

-- | The main run gives every Variable block 2 entries and builds every block. A real IM carries
-- 0..n MetaData entries or stops before EstateBlock / MetaData; a real ScriptQuestion may stop
-- before Experience. (message, block, Just n = that Variable block with n entries | Nothing = that
-- block and every later one left out), and the fills: kinds of instant messages and questions that are written.
shapeCases :: [(String, String, Maybe Int, [Word8])]
shapeCases =
  [ ("ImprovedInstantMessage", "MetaData", Just 0, [0x00, 0x03, 0x29])
  , ("ImprovedInstantMessage", "MetaData", Just 1, [0x00, 0x03, 0x29])
  , ("ImprovedInstantMessage", "MetaData", Nothing, [0x00, 0x03, 0x29])
  , ("ImprovedInstantMessage", "EstateBlock", Nothing, [0x00, 0x03, 0x29])
  , ("ScriptQuestion", "Experience", Nothing, [0x04, 0x10, 0x2F]) ]

-- | Each case (3 fills) must be KEPT in every record and leave no unexcused plant, with the witness
-- plants > 0 and swaps > 0. A case naming no template message / block fails (no vacuous pass).
-- loud = print one line per case (the real arm); the mocks print one summary line.
runShapes :: Bool -> String -> Filter -> [WMsg] -> [Exc] -> IO Bool
runShapes loud arm flt msgs excs = do
  oks <- forM shapeCases $ \(mn, bn, shape, fills) -> do
    let label = arm ++ " " ++ mn ++ " " ++ bn ++ " " ++ maybe "absent" (\n -> 'x' : show n) shape
        found = [ m | m <- msgs, wmName m == mn
                    , any (\b -> wbName b == bn && (shape == Nothing || wbType b == MBT_VARIABLE)) (wmBlocks m) ]
    case found of
      [m] -> do
        let (m', instOf) = case shape of
              Nothing -> (m { wmBlocks = takeWhile ((/= bn) . wbName) (wmBlocks m) }, instances)
              Just n  -> (m, \b -> if wbName b == bn then n else instances b)
        r <- runGateWith fills instOf flt realPlanter [m'] excs
        let viols = nub [ (b, c) | (_, b, c, _, _) <- rViol r ]
            ok = rBuilt r > 0 && rKeptRecs r == rBuilt r && rDroppedRecs r == 0
                 && rPlants r > 0 && rSwaps r > 0 && null viols
        when loud $ do
          putStrLn (label ++ ": built=" ++ show (rBuilt r) ++ " kept=" ++ show (rKeptRecs r) ++ " plants="
                    ++ show (rPlants r) ++ " swaps=" ++ show (rSwaps r) ++ " excused=" ++ show (rExcused r)
                    ++ " violations=" ++ show (length viols) ++ (if ok then " ok" else " FAIL"))
          forM_ viols $ \(b, c) -> putStrLn ("  LEAK " ++ mn ++ " / " ++ b ++ " / " ++ c)
        pure ok
      _ -> putStrLn (label ++ ": FAIL (no such message / Variable block in the template)") >> pure False
  let pass = and oks
  putStrLn (arm ++ ": " ++ show (length (filter id oks)) ++ " of " ++ show (length oks) ++ " cases ok, "
            ++ (if pass then "PASS" else "FAIL"))
  hFlush stdout
  pure pass

-- | Table hygiene: every row names a real LLUUID / Variable field, and is used at least once.
hygiene :: [WMsg] -> [Exc] -> Result -> [String]
hygiene msgs excs r = concatMap one excs
  where
    fieldOf e = [ f | m <- msgs, wmName m == exMsg e, b <- wmBlocks m, wbName b == exBlock e, f <- wbFields b, wfName f == exField e ]
    one e = case fieldOf e of
      [] | "Data/" `isPrefixOf` exField e, exMsg e == "ObjectUpdateCompressed" -> used e   -- blob parts (blobHook)
         | otherwise -> [loc e ++ "names no template field"]
      (f : _) | wfType f /= MVT_LLUUID && not (isVar f) -> [loc e ++ "is not an LLUUID or Variable field"]
              | identityNamed (exField e) -> [loc e ++ "names an identity field: no row may excuse it"]
              | otherwise -> used e
    used e
      | identityNamed (exField e) = [loc e ++ "names an identity field: no row may excuse it"]
      | Map.findWithDefault 0 (exLine e) (rUsed r) == 0 = [loc e ++ "STALE: never excused a surviving plant"]
      | otherwise = []
    loc e = "exceptions line " ++ show (exLine e) ++ " (" ++ exMsg e ++ "." ++ exBlock e ++ "." ++ exField e ++ ") "

-- | Field names that always carry a person's, group's or session's identity (or a person's name):
-- the exceptions table may never name one, whatever its reason says.
identityNamed :: String -> Bool
identityNamed f = last (splitDots f) `elem`
  [ "AgentID", "SessionID", "OwnerID", "GroupID", "CreatorID", "LastOwnerID", "FromAgentID", "ToAgentID"
  , "PartnerID", "AvatarID", "SimOwner", "FirstName", "LastName", "FromName", "FromAgentName"
  , "DisplayName", "Username", "NameValue.FirstName", "NameValue.LastName", "NameValue.DisplayName" ]
  where splitDots x = case break (== '/') x of { (a, []) -> [a]; (_, _ : r) -> splitDots r }

report :: String -> [WMsg] -> [Exc] -> Result -> IO Bool
report arm msgs excs r = do
  let viol = nub (reverse (rViol r))
      viols = nub [ (a, b, c, k) | (a, b, c, k, _) <- viol ]
      hyg = hygiene msgs excs r
      kept = nub (rKeptMsgs r)
      open = nub (sort (rWhoseOpen r))
      witness = rPlants r > 0 && rSwaps r > 0 && rDroppedRecs r > 0 && rKeptRecs r > 0 && rStandIns r > 0 && rWhose r > 0
      pass = null viols && null hyg && null open && witness
  putStrLn (arm ++ ": built=" ++ show (rBuilt r) ++ " kept=" ++ show (rKeptRecs r) ++ " (" ++ show (length kept)
            ++ " messages) dropped=" ++ show (rDroppedRecs r) ++ " plants=" ++ show (rPlants r)
            ++ " swaps=" ++ show (rSwaps r) ++ " droppedPlants=" ++ show (rDroppedPlants r)
            ++ " excused=" ++ show (rExcused r) ++ " standIns=" ++ show (rStandIns r)
            ++ " violations=" ++ show (length viols) ++ " staleOrBadRows=" ++ show (length hyg)
            ++ " whose=" ++ show (rWhose r) ++ " notNull=" ++ show (length open))
  forM_ (take 40 open) (putStrLn . ("  WHOSE " ++))
  forM_ (take 60 viols) $ \(a, b, c, k) ->
    putStrLn ("  LEAK " ++ a ++ " / " ++ b ++ " / " ++ c ++ " (" ++ (if k == PUuid then "LLUUID" else "Variable")
              ++ ", fills " ++ show (sort (nub [ f | (a', b', c', _, f) <- viol, (a', b', c') == (a, b, c) ])) ++ ")")
  when (length viols > 60) $ putStrLn ("  ... and " ++ show (length viols - 60) ++ " more")
  forM_ (take 8 hyg) (putStrLn . ("  TABLE " ++))
  when (length hyg > 8) $ putStrLn ("  ... and " ++ show (length hyg - 8) ++ " more table rows")
  when (rExcused r > 0) $ do
    let usedRows = [ e | e <- excs, Map.findWithDefault 0 (exLine e) (rUsed r) > 0 ]
    putStrLn ("  excused by kind: " ++ unwords [ k ++ "=" ++ show (sum [ Map.findWithDefault 0 (exLine e) (rUsed r) | e <- usedRows, exKind e == k ])
                                                | k <- excKinds, any ((== k) . exKind) usedRows ])
    forM_ [ e | e <- usedRows, "DOUBTFUL" `isPrefixOf` exReason e ] $ \e ->
      putStrLn ("  doubtful row used: " ++ exMsg e ++ " / " ++ exBlock e ++ " / " ++ exField e ++ " (" ++ exKind e ++ ")")
  unless witness $ putStrLn "  WITNESS MISSING: need plants, swaps, dropped records, kept records, stand-ins and whose fields > 0"
  putStrLn (arm ++ ": " ++ (if pass then "PASS" else "FAIL"))
  hFlush stdout
  pure pass

-- ============================================================
-- Optional cross-check against item 147's vectors (item 142 proved encoder)
-- ============================================================

-- | Decode one payload with the template order; Just (re-encoded payload) when every byte is used.
decodePayload :: WMsg -> BS.ByteString -> Maybe BS.ByteString
decodePayload m = go (wmBlocks m) []
  where
    go [] acc r = if BS.null r then Just (BS.concat (reverse acc)) else Nothing
    go (b : bs) acc r = do
      (n, r1, pre) <- case wbType b of
        MBT_VARIABLE -> if BS.null r then Nothing else Just (fromIntegral (BS.head r), BS.drop 1 r, BS.take 1 r)
        _ -> Just (instances b, r, BS.empty)
      (enc, r2) <- insts n (wbFields b) r1 []
      go bs (enc : pre : acc) r2
    insts 0 _ r acc = Just (BS.concat (reverse acc), r)
    insts k fs r acc = fieldsD fs r [] >>= \(e, r') -> insts (k - 1 :: Int) fs r' (e : acc)
    fieldsD [] r acc = Just (BS.concat (reverse acc), r)
    fieldsD (f : fs) r acc
      | isVar f = do
          let w = wfSize f
          if BS.length r < w then Nothing else do
            let l = foldr (\i a -> a * 256 + fromIntegral (BS.index r i)) 0 [0 .. w - 1] :: Int
            if BS.length r < w + l then Nothing else fieldsD fs (BS.drop (w + l) r) (BS.take (w + l) r : acc)
      | otherwise = let w = fixedWidth f in
          if BS.length r < w then Nothing else fieldsD fs (BS.drop w r) (BS.take w r : acc)

crossCheck :: [WMsg] -> FilePath -> IO Bool
crossCheck msgs path = do
  s <- readFile path
  let byNum = Map.fromList [ (msgNumBytes m, m) | m <- msgs ]
      rows = [ ws | l <- lines s, not ("#" `isPrefixOf` l), let ws = splitT l, length ws >= 4 ]
      check ws =
        let name = ws !! 1
            -- the receive path's own split (acks, zero-decode, header, extra header AFTER the number)
            body = either (const BS.empty) rcvBody (decodeReceived (unhex (ws !! 3)))
            hit = [ (m, BS.drop (BS.length k) body) | (k, m) <- Map.toList byNum, k `BS.isPrefixOf` body, wmName m == name ]
        in case hit of
             [(m, pay)] -> decodePayload m pay == Just pay
             _ -> False
      results = [ (ws !! 1, check ws) | ws <- rows ]
      bad = [ n | (n, False) <- results ]
      names = nub (map fst results)
  putStrLn ("CROSSCHECK (item 147 vectors, item 142 proved encoder): rows=" ++ show (length results)
            ++ " messages=" ++ show (length names) ++ " undecodable=" ++ show (length bad))
  forM_ (take 10 (nub bad)) (putStrLn . ("  BAD " ++))
  let ok = not (null results) && null bad && length names == length msgs
  putStrLn ("CROSSCHECK: " ++ (if ok then "PASS" else "FAIL"))
  pure ok
  where
    splitT str = case break (== '\t') str of { (a, []) -> [a]; (a, _ : r) -> a : splitT r }
    unhex (a : b : r) = BS.cons (fromIntegral (hv a * 16 + hv b)) (unhex r)
    unhex _ = BS.empty
    hv c | c >= '0' && c <= '9' = fromEnum c - 48
         | c >= 'a' && c <= 'f' = fromEnum c - 87
         | otherwise = fromEnum c - 55

-- ============================================================
-- Main
-- ============================================================

main :: IO ()
main = do
  args <- getArgs
  let opt k d = case dropWhile (/= k) args of { (_ : v : _) -> v; _ -> d }
      tplPath = opt "--template" "tools/recfilter_gate/data/message_template.msg"
      excPath = opt "--exceptions" "tools/recfilter_gate/exceptions.tsv"
      gateOnly = "--gate-only" `elem` args
  src <- readFile tplPath
  (ver, tpls) <- parseTemplateString src
  oms <- either fail pure (scanOrder src)
  let cc = crossCheckOrder tpls oms
  unless (null cc) $ do
    putStrLn "FAIL: the template order scan disagrees with MessageTemplateParser:"
    mapM_ (putStrLn . ("  " ++)) (take 20 cc)
    exitWith (ExitFailure 1)
  let msgs = zipWith toWire tpls oms
  putStrLn ("template " ++ tplPath ++ ": version " ++ show ver ++ ", " ++ show (length msgs) ++ " messages, "
            ++ show (sum [ length (wbFields b) | m <- msgs, b <- wmBlocks m ]) ++ " fields, "
            ++ show (length [ () | m <- msgs, b <- wmBlocks m, f <- wbFields b, wfType f == MVT_LLUUID ]) ++ " LLUUID, "
            ++ show (length [ () | m <- msgs, b <- wmBlocks m, f <- wbFields b, isVar f ]) ++ " Variable"
            ++ " (parser and order scan agree)")
  excs <- either fail pure . parseExceptions =<< readFile excPath
  putStrLn ("exceptions " ++ excPath ++ ": " ++ show (length excs) ++ " rows")
  okCross <- case dropWhile (/= "--crosscheck") args of
    (_ : p : _) -> do
      ok <- crossCheck msgs p
      -- MOCK: the wire order our parser's Data.Map gives (name order) must NOT decode the proved vectors.
      let byName = [ WMsg (mtName t) (mtFrequency t) (mtMessageNumber t) (mtEncoding t == ME_ZEROCODED)
                       [ WBlock (mbName b) (mbType b) (fromIntegral (mbNumber b))
                           [ WField (mvName v) (mvType v) (fromIntegral (mvSize v)) | v <- Map.elems (mbVariables b) ]
                       | b <- Map.elems (mtBlocks t) ]
                   | t <- tpls ]
      putStrLn "CROSSCHECK-MOCK (wire order = MessageTemplateParser's Data.Map name order) must FAIL:"
      mock <- crossCheck byName p
      putStrLn ("CROSSCHECK-MOCK: " ++ (if mock then "it PASSED (cross-check broken)" else "ok, FAILED"))
      pure (ok && not mock)
    _ -> pure True
  posMain <- runGate filterUdpRelease realPlanter msgs excs >>= report "POS" msgs excs
  shapes <- runShapes True "SHAPE" filterUdpRelease msgs excs
  let pos = posMain && shapes
  if gateOnly
    then exitWith (if pos && okCross then ExitSuccess else ExitFailure 1)
    else do
      mockP <- runGate filterUdpRelease noPlanter msgs excs >>= report "MOCK-NOPLANT" msgs excs
      mockF <- runGate (\st b -> (st, Just b)) realPlanter msgs excs >>= report "MOCK-NOFILTER" msgs excs
      mockSD <- runShapes False "SHAPE-MOCK-DROP" (\st _ -> (st, Nothing)) msgs excs
      mockSF <- runShapes False "SHAPE-MOCK-NOFILTER" (\st b -> (st, Just b)) msgs excs
      let ok = pos && not mockP && not mockF && not mockSD && not mockSF && okCross
      putStrLn ("MOCK-NOPLANT must FAIL: " ++ (if mockP then "it PASSED (gate broken)" else "ok, FAILED"))
      putStrLn ("MOCK-NOFILTER must FAIL: " ++ (if mockF then "it PASSED (gate broken)" else "ok, FAILED"))
      putStrLn ("SHAPE-MOCK-DROP must FAIL: " ++ (if mockSD then "it PASSED (gate broken)" else "ok, FAILED"))
      putStrLn ("SHAPE-MOCK-NOFILTER must FAIL: " ++ (if mockSF then "it PASSED (gate broken)" else "ok, FAILED"))
      putStrLn ("RESULT: " ++ (if ok then "PASS" else "FAIL"))
      exitWith (if ok then ExitSuccess else ExitFailure 1)
