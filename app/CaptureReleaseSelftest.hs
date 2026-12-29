{-# LANGUAGE OverloadedStrings #-}
-- | capture-release-selftest -- the capture-only build's capture writer calls the RELEASE (deny-by-default)
-- privacy filters.
--
-- BUILD: its cabal stanza compiles with -DBG_CAPTURE ONLY (never -DBG_DEV_TOOLS), so 'Viewer.NetworkCapture'
-- below IS the capture-only writer: privacy forced on, seal ON (the DPAPI key is made in a temp LOCALAPPDATA,
-- as capture-seal-selftest does). No network, no engine. A few seconds. Exit 0 = PASS.
--
-- P  PLANTS. One capture through the REAL writer, one made-up name per class. Each class must come out in its
--    release form (record dropped / field empty / txt#N token / NameValue line removed / body empty / body
--    sealed) AND its name must be in none of the four output files. NEG PER CLASS (every run): the SAME input
--    through the INTERNAL filters (NetCapPrivacy filterUdp / filterEqg / filterHttpBody = the dev flavour's
--    writer) must still show the name CLEAR. That is what proves the switch is real: the writer is stricter
--    than the internal filters on exactly these inputs.
--    + C1 ObjectUpdateCompressed blob (hover empty, MediaURL
--    token, NameValue NickName removed, record kept; a truncated blob dropped), + L1 an array under a name key
--    tokened, + B1 group-chat participant ids as LLSD map KEYS and B2 RegionHandshake SimOwner swapped (both
--    filters learn these, so no NEG; B1s: a UUID key that no list names is a stand-in too; scope check B2s: the
--    region CacheID stays clear, which also shows the search sees ids in those records).
--    Every class of the release is shown denying something real in a NEG: + N1 a text-only layout cut inside a text field (Medium 10 Name) DROPPED, + N2 REQUEST bodies (JSON empty,
--    LLSD name tokened; the request call site passes no content type), + N3 an LLSD URI under an unknown key
--    tokened (the URI arm of the token walk).
--    + C1-C5 CHILD-REGION records (a neighbour's raw
--    datagram / child event wrapped in one EQ record) get the same UDP / EQ filters as top-level records:
--    avatar name -> stand-in, unlearned agent id -> stand-in, SessionID -> stand-in, a type the UDP filter
--    drops -> record dropped, a child event's unknown string -> token. NEG each: the same record through
--    the EQ filter alone keeps it clear. + the top-level SessionID -> stand-in (both
--    filters learn it, no NEG).
--    LOOKS. + LK1 to LK10 the pictures on avatars -> stand-ins, in each message, address and file name that has them
--    GROUP IDS. + G1, G2, G4, G5 the group a thing, a piece of land or an item belongs to -> null (the slot itself is checked)
--    in ObjectProperties (Medium 9) / ObjectPropertiesFamily (Medium 10), EQ ParcelProperties, an inventory item's permissions
--    (LLSD HTTP); + G3 AgentDataUpdate ActiveGroupID -> stand-in; the EQ AgentGroupDataUpdate (the recorder's own group list) DROPPED, top-level (P8)
--    and inside a child record (G6). NEG each: the internal filter keeps the group id.
--    The EQ writer has an ALLOW-LIST by event name. The plants that exercise the token walk stand under allowed names (GenericMessage, LargeGenericMessage,
--    ChatterBoxSessionStartReply, TeleportLocal / TeleportFailed, CrossedRegion; child event:
--    EstablishAgentCommunication), since the walk does not depend on the name. + A1 an event off the list
--    (a UUID under an unknown key) DROPPED, + A2 AvatarGroupsReply DROPPED, + A4 a child event off the list
--    -> record DROPPED, + R2 AvatarPropertiesReply (profile photo ids) DROPPED, + R4 a learn-only layout that
--    does not parse DROPPED, + R5 voice URIs TOKENED; NEG each: the internal filter keeps it clear.
--    Standalone: A3 every allowed name KEPT, R2s a record that is not written teaches nothing,
--    SP1 the .meshfetch.jsonl header has a fixed word for the capture, no name of a file or folder (+ its NEG witness).
--    + TP1 TeleportFinish (Low 69) / TP2 TeleportLocal (Low 64) whose AgentID appears in no earlier record -> stand-in in the
--    slot, record kept (TP1: the seed link's id is a stand-in too). Both filters learn it, so no internal-filter NEG.
-- K  KEEP BY LIST. K0: ids, words and a binary under names, parameters, types that no list of the filter has, planted in web
--    answers, a request, an object and a packed materials block: in no output file. K1-K20: the same through the filter
--    functions, each form for itself, the packed block opened; the listed ones stay; NEG with the lists switched off; every
--    message of the table with exactly its fields is written, one byte short is not, a word behind its end is cut away.
--    K21-K40: a web answer, a packed block and a neighbour's event are written anew, so nothing a reader passes over is in
--    them; own items and folders are the same stand-in in every place; the clock and the sun tell the place in the day only.
--    K43: a compressed object with a ScratchPad.
-- H  WHOSE IT IS. Region, land and things stand in a recording as they are, and who goes there can read whose they are. So no
--    owner, maker or group of land or of a thing is written, not even as a stand-in, and nothing that speaks about the recorder
--    beside it. H1 every record that carries one, against what has to be written, field for field. H2 what only an owner hears,
--    and the names asked for, are not written and teach nothing. H3 a home recording: the numbers of the stand-ins stand in it in
--    order and none is missing. H4-H8 names, speakers, numbers, an address, own items. H10 the packet numbers.
-- T  one name planted twice comes out as the same txt#N token both times.
-- S  SESSIONS. NetCapSynth random sessions (names, chat, IM, display names, agent ids, bake fetches) through
--    the writer: no secret in any output file; header byte 24 = 1 (filtered) and seal flag bit0 set; every bake
--    body sealed (content type carries "; x-bg-sealed=1", body not empty).
-- NEG --neg-internal: the per-class leak search of P reads the internal filters' output instead of the writer's
--    files; every class then leaks, and the run must print "FAIL n of m (NEG run: expected)" and exit 1.
module Main (main) where

import Control.Monad (forM, forM_, unless, when)
import Data.IORef
import Data.List (isPrefixOf, isInfixOf, isSuffixOf, mapAccumL, nub, sort)
import Data.Maybe (fromMaybe)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as Map
import qualified Data.Vector as V
import GHC.Float (castWord32ToFloat)
import Numeric (readHex)
import System.Directory
import System.Environment (getArgs, setEnv)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (hFlush, stdout)
import Test.QuickCheck (choose, generate, resize, vectorOf)
import qualified Codec.Compression.Zlib as Zlib

import LLCommon.LLSD (LLDate(..), LLSD(..))
import LLCommon.UUID (LLUUID(..), imgDefaultAvatar, imgUseBakedHead)
import qualified LLCommon.LLSDSerialize as LLSDS
import qualified Viewer.NetCapPrivacy as P
import qualified Viewer.NetworkCapture as NC

import NetCapSynth

outputs :: FilePath -> [FilePath]
outputs p = [ p ++ ext | ext <- ["", ".idx", ".meshfetch.jsonl", ".rendermaterials.jsonl"] ]

readOutputs :: FilePath -> IO [BS.ByteString]
readOutputs p = forM (outputs p) $ \f -> do
  ex <- doesFileExist f
  if ex then BS.readFile f else pure BS.empty

removeOutputs :: FilePath -> IO ()
removeOutputs p = forM_ (outputs p) $ \f -> doesFileExist f >>= \e -> when e (removeFile f)

msgNumOf :: BS.ByteString -> Maybe P.MsgNum
msgNumOf p = fst <$> (P.splitUdp p >>= P.decodeMsgNum . P.upBody)

udpBodyOf :: BS.ByteString -> BS.ByteString
udpBodyOf p = maybe p P.upBody (P.splitUdp p)

llsdStrings :: LLSD -> [String]
llsdStrings v = case v of
  LLSDMap m    -> concatMap llsdStrings (Map.elems m)
  LLSDArray a  -> concatMap llsdStrings (V.toList a)
  LLSDString s -> [s]
  LLSDURI s    -> [s]
  _            -> []

-- | The record's strings carry a txt#N token and not the planted name.
tokened :: BS.ByteString -> Either String LLSD -> Bool
tokened name (Right v) = let ss = llsdStrings v
                         in any ("txt#" `isPrefixOf`) ss && all (\s -> not (BS8.unpack name `isInfixOf` s)) ss
tokened _ (Left _) = False

-- ============================================================
-- K: [KEEP-LIST] only what a list of the filter names is written as it is
-- ============================================================

-- | Sixteen fresh ids and eight made-up words that no list of the filter can know.
data KP = KP { kId :: Int -> Id, kWord :: Int -> BS.ByteString }

kName :: KP -> Int -> String
kName k = BS8.unpack . kWord k

-- | Of the ids: these stand under names no list has (0 to 3, 9, 12), are access links (6, 7) or a particle target (14).
kOffList :: [Int]
kOffList = [0, 1, 2, 3, 6, 7, 9, 12, 14]

-- | A web answer: an id, an id as text, an id as a binary, a binary, a date, an id as a field name and a text, all under names
-- that no list has; then two listed ids and a listed name with an unlisted word.
kBody :: KP -> LLSD
kBody k = LLSDMap (Map.fromList
  [ (kName k 0, uuidV (kId k 0))
  , (kName k 1, str (idText False (kId k 1)))
  , (kName k 2, LLSDBinary (kId k 2))
  , (kName k 3, LLSDBinary "Planted binary, longer than a number")
  , (kName k 4, LLSDDate (LLDate 1766600000))
  , ("itemdata", LLSDMap (Map.fromList [(BS8.unpack (idText False (kId k 3)), str (kWord k 0))]))
  , ("region_id", uuidV (kId k 4))
  , ("sun_id", uuidV (kId k 5))
  , ("type", str (kWord k 5)) ])

-- | The address of one of the session's services: its id opens it.
kLink :: KP -> Int -> BS.ByteString
kLink k i = "https://simhost-0123456789abcdef0.agni.secondlife.io:12043/cap/" <> idText False (kId k i)

kSeed :: KP -> LLSD
kSeed k = LLSDMap (Map.fromList [("GetTexture", str (kLink k 6)), (kName k 0, str (kLink k 7))])

-- | A request to the first of them: a picture the world draws, and a parameter that no list has.
kRequest :: KP -> String
kRequest k = BS8.unpack (kLink k 6 <> "/?texture_id=" <> idText False (kId k 8) <> "&" <> kWord k 1 <> "=" <> idText False (kId k 9))

-- | The materials of a drawn face, packed as the server packs them: the material's id and its picture are listed, the third id is not.
kZipped :: KP -> LLSD
kZipped k = LLSDMap (Map.fromList [("Zipped", LLSDBinary (kPacked inner))])
  where inner = LLSDArray (V.fromList [LLSDMap (Map.fromList
                  [ ("ID", LLSDBinary (kId k 10))
                  , ("Material", LLSDMap (Map.fromList [ ("NormMap", uuidV (kId k 11)), (kName k 2, uuidV (kId k 12))
                                                       , ("AlphaMode", LLSDInteger 2) ])) ])])

-- | A value as the viewer and the server pack it: binary without its header line, then deflated.
kPacked :: LLSD -> BS.ByteString
kPacked v = LBS.toStrict (Zlib.compress (LBS.fromStrict (BS.drop (BS.length LLSDS.binaryHeader) (LLSDS.serializeBinary v))))

kFrm :: Frm
kFrm = Frm 0 1 []

-- | An object (id 13) with these name lines, as a full update and as a compressed one.
kNamed, kNamedSmall :: KP -> BS.ByteString -> BS.ByteString
kNamed k nv = datagram kFrm (high 12 <> zb 8 <> B.word16LE 0 <> B.word8 1
                             <> objectDataBlock (kId k 13) 9 (nv <> "\0") "" (BS.replicate 16 0) (BS.replicate 64 1))
kNamedSmall k nv = datagram kFrm (high 13 <> zb 8 <> B.word16LE 0 <> B.word8 1 <> B.word32LE 0 <> v2 (LBS.toStrict (B.toLazyByteString blob)))
  where blob = bs (kId k 13) <> B.word32LE 77 <> B.word8 9 <> B.word8 0 <> B.word32LE 0 <> B.word8 3 <> B.word8 0 <> zb 36
               <> B.word32LE 256 <> zb 16 <> B.word8 0 <> bs (nv <> "\0") <> zb 23 <> B.word32LE 4 <> zb 4

-- | A little-endian number.
kLe :: BS.ByteString -> Integer
kLe = BS.foldr (\x a -> a * 256 + toInteger x) 0

-- | SimulatorViewerTimeMessage: the clock (millionths of a second), the length of a day, then direction, angle and speed of the sun.
kTime :: [Float] -> Integer -> BS.ByteString
kTime sun t = datagram kFrm (low 150 <> bs (BS.pack [ fromInteger (t `div` 256 ^ i) | i <- [0 .. 7 :: Int] ])
                             <> B.word32LE 14400 <> B.word32LE 5270400 <> foldMap B.floatLE (sun ++ [0.1, 0.2, 0.3]))

zb :: Int -> B.Builder
zb n = B.byteString (BS.replicate n 0)

-- | StartPingCheck with a word behind its last field.
kPing :: KP -> BS.ByteString
kPing k = datagram kFrm (high 1 <> B.word8 7 <> B.word32LE 5 <> B.byteString (kWord k 2))

-- | An object (id 13) with this particle block, these extra parameters and this data.
kObject :: KP -> BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString
kObject k part extra dat = datagram kFrm
  ( high 12 <> zb 8 <> B.word16LE 0 <> B.word8 1
  <> B.word32LE 1234 <> B.word8 0 <> bs (kId k 13) <> B.word32LE 9 <> B.word8 9 <> B.word8 3 <> B.word8 0
  <> zb 12 <> v1 "" <> B.word32LE 0 <> B.word32LE 0 <> zb 23 <> v2 "" <> v1 "" <> v2 "" <> v2 dat
  <> v1 "" <> B.word32LE 0 <> v1 "" <> v1 part <> v1 extra
  <> zb 16 <> zb 16 <> B.word32LE 0 <> B.word8 0 <> B.word32LE 0 <> B.word8 0 <> zb 24 )

-- | The 86-byte particle block with this target.
kParticles :: Id -> BS.ByteString
kParticles target = BS.replicate 52 1 <> target <> BS.replicate 18 1

-- | Two extra parameters: one of a type that no list has, and a shape with its picture (id 15).
kExtra :: KP -> BS.ByteString
kExtra k = kParam 2 0x99 "Planted" <> BS.drop 1 (kParam 1 0x30 (kId k 15 <> "\5"))

kParam :: Int -> Int -> BS.ByteString -> BS.ByteString
kParam n ty d = LBS.toStrict (B.toLazyByteString (B.word8 (fromIntegral n) <> B.word16LE (fromIntegral ty)
                                                  <> B.word32LE (fromIntegral (BS.length d)) <> B.byteString d))

-- | The smallest message with all of its fields, every repeated block once. ('Nothing' for ObjectUpdateCompressed, whose blob is
-- parsed.) A GenericStreamingMessage has the one method that is listed.
kSmallest :: P.MsgNum -> [P.Blk] -> Maybe B.Builder
kSmallest mn blks = case mn of
  P.High 13 -> Nothing
  P.High 31 -> Just (high 31 <> B.word16LE 0x4175 <> v2 "{}")
  P.Low 188 -> Just (low 188 <> zb 32 <> v1 "" <> v1 "" <> B.word32LE 4 <> zb 16)     -- a question for nothing is not written
  _         -> Just (num <> foldMap blk blks)
  where
    num = case mn of { P.High n -> high n; P.Medium n -> med n; P.Low n -> low n }
    blk (P.One fs)  = foldMap fld fs
    blk (P.Many fs) = B.word8 1 <> foldMap fld fs
    fld x = case x of { P.FU8 -> zb 1; P.FFix n -> zb n; P.FZero n -> zb n; P.FMask _ -> zb 4; P.FClock -> zb 8; P.FSun -> zb 28; P.FChan -> zb 4; P.FId _ -> zb 16; P.FV1 _ -> v1 ""; P.FV2 _ -> v2 "" }

keepListRows :: (String -> Bool -> IO ()) -> KP -> IO ()
keepListRows check k = do
  let st0     = P.emptyPrivState
      off     = P.ReleaseRules P.releaseAssetIdKeys False       -- the lists switched off
      web r v = P.filterHttpBodyReleaseWith r st0 "application/llsd+binary" (LLSDS.serializeBinary v)   -- ids stand in it as bytes
      forms i = [kId k i, idText False (kId k i), idText True (kId k i)]
      has b i = any (`BS.isInfixOf` b) (forms i)
      pfxB    = BS.take 10 (P.standInBytes 0)
      pfxT    = BS.take 23 (idText False (P.standInBytes 0))
      mapOf e = case e of { Right (LLSDMap m) -> m; _ -> Map.empty }
      (st1, body) = web P.releaseRules (kBody k)
      out         = mapOf (LLSDS.deserialize body)
      bodyOff     = snd (web off (kBody k))
      strings v   = case v of { LLSDString s -> [BS8.pack s]; LLSDURI s -> [BS8.pack s]; LLSDMap m -> concatMap strings (Map.elems m)
                              ; LLSDArray a -> concatMap strings (V.toList a); _ -> [] }
      names v     = case v of { LLSDMap m -> map BS8.pack (Map.keys m) ++ concatMap names (Map.elems m)
                              ; LLSDArray a -> concatMap names (V.toList a); _ -> [] }
      isId v      = case v of { LLSDUUID (LLUUID b) -> pfxB `BS.isPrefixOf` b; LLSDBinary b -> pfxB `BS.isPrefixOf` b
                              ; LLSDString s -> pfxT `BS.isPrefixOf` BS8.pack s; _ -> False }
      vals        = Map.elems out
  check "K1  web answer: ids under names off the list (LLSD id, text, map key) are stand-ins, a binary one is empty, none is clear"
    (not (any (has body) [0 .. 3]) && length (filter isId vals) == 2 && any (pfxT `BS.isPrefixOf`) (names (LLSDMap out)))
  check "K2  web answer: a binary off the list is empty, a date is 0, a word off the closed set is a token"
    (LLSDBinary BS.empty `elem` vals && LLSDDate (LLDate 0) `elem` vals && not ("Planted" `BS.isInfixOf` body)
     && maybe False (all ("txt#" `BS.isPrefixOf`) . strings) (Map.lookup "type" out) && not (kWord k 5 `BS.isInfixOf` body))
  check "K3  web answer: a field name off the list is a token, the listed ones stay"
    (Map.size out == 9 && not (any ((`BS.isInfixOf` body) . kWord k) [0 .. 4])
     && all (`Map.member` out) ["itemdata", "region_id", "sun_id", "type"])
  check "K4  web answer: the listed ids stay as they are"
    (Map.lookup "region_id" out == Just (uuidV (kId k 4)) && Map.lookup "sun_id" out == Just (uuidV (kId k 5)))
  check "K1  NEG: with the lists off the same answer keeps ids, binary, words and names clear (NEG FIRED)"
    (all (has bodyOff) [0 .. 3] && all ((`BS.isInfixOf` bodyOff) . kWord k) [0 .. 4])
  -- a stand-in for an id that no list names is put where the id stands and nowhere else: an object keeps its id
  let plainObj = datagram kFrm (high 12 <> zb 8 <> B.word16LE 0 <> B.word8 1 <> objectDataBlock (kId k 0) 9 "" "" (BS.replicate 16 0) (BS.replicate 64 1))
  check "K5  an object whose id stood under an unlisted name before keeps its id in the scene"
    (maybe False (`has` 0) (snd (P.filterUdpRelease st1 plainObj)))
  -- access links
  let (st2, seed) = web P.releaseRules (kSeed k)
      (_, req)    = P.filterHttpUrlRelease st2 (kRequest k)
      reqB        = BS8.pack req
      capOf s     = BS.take 36 (BS.drop 5 (snd (BS.breakSubstring "/cap/" s)))
      seedLinks   = concatMap strings (Map.elems (mapOf (LLSDS.deserialize seed)))
  check "K6  seed answer: no id of an access link; the listed service's is a stand-in, the unlisted one's name is a token"
    (not (any (has seed) [6, 7]) && not (kWord k 0 `BS.isInfixOf` seed) && any ((pfxT `BS.isPrefixOf`) . capOf) seedLinks)
  check "K7  a request to that link: the same stand-in as in the seed answer, the drawn picture's id stays"
    (not (has reqB 6) && has reqB 8 && any (\s -> capOf s == capOf reqB) seedLinks && pfxT `BS.isPrefixOf` capOf reqB)
  check "K8  a request parameter off the list: its name and its id are gone; NEG: the internal filter keeps both (NEG FIRED)"
    (let i = BS8.pack (snd (P.filterHttpUrl st0 (kRequest k)))
     in not (has reqB 9) && not (kWord k 1 `BS.isInfixOf` reqB) && has i 9 && kWord k 1 `BS.isInfixOf` i)
  -- the packed block of a materials answer: searched after it is opened
  let opened v = case Map.lookup "Zipped" (mapOf (LLSDS.deserialize v)) of
        Just (LLSDBinary b) | not (BS.null b) -> LBS.toStrict (Zlib.decompress (LBS.fromStrict b))
        _                                     -> BS.empty
      zOut = opened (snd (web P.releaseRules (kZipped k)))
      zOff = opened (snd (web off (kZipped k)))
  check "K9  packed materials block, opened: the material and its picture stay, the unlisted id is a stand-in, its name a token"
    (has zOut 10 && has zOut 11 && not (has zOut 12) && not (kWord k 2 `BS.isInfixOf` zOut) && pfxB `BS.isInfixOf` zOut
     && either (const False) (const True) (LLSDS.deserialize (LLSDS.binaryHeader <> zOut)))
  check "K9  NEG: with the lists off the block keeps both clear (NEG FIRED)" (has zOff 12 && kWord k 2 `BS.isInfixOf` zOff)
  -- messages
  let relU p = snd (P.filterUdpRelease st0 p)
      intU p = fromMaybe BS.empty (snd (P.filterUdp st0 p))
      ping   = datagram kFrm (high 1 <> B.word8 7 <> zb 4)      -- the number that waits is not written
  check "K10 a message with bytes behind its last field is written without them; NEG: the internal filter keeps them (NEG FIRED)"
    (relU (kPing k) == Just ping && kWord k 2 `BS.isInfixOf` intU (kPing k))
  let own     = kId k 13
      target  = kId k 14
      at x p  = BS.take 16 (BS.drop (BS.length (fst (BS.breakSubstring x p))) (fromMaybe BS.empty (relU p)))
      pOther  = kObject k (kParticles target) "" ""
      pOwn    = kObject k (kParticles own) "" ""
      pNull   = kObject k (kParticles (BS.replicate 16 0)) "" ""
  check "K11 particle target: another id is a stand-in in its place, the object's own id and none stay"
    (pfxB `BS.isPrefixOf` at target pOther && relU pOwn == Just pOwn && relU pNull == Just pNull)
  check "K12 extra parameters: an unlisted type is zeros, a shape keeps its picture, the length stays"
    (let p = kObject k "" (kExtra k) ""
     in case relU p of
          Just o -> BS.length o == BS.length p && not ("Planted" `BS.isInfixOf` o) && kId k 15 `BS.isInfixOf` o && "Planted" `BS.isInfixOf` intU p
          _      -> False)
  check "K13 an object's data: a number stays, more than eight bytes are emptied"
    (let p = kObject k "" "" "\3"; q = kObject k "" "" (kWord k 7)
     in relU p == Just p && relU q == Just (kObject k "" "" "") && kWord k 7 `BS.isInfixOf` intU q)
  check "K14 streamed data: the listed method is written, another one is not"
    (let p m = datagram kFrm (high 31 <> B.word16LE m <> v2 "{}") in relU (p 0x4175) == Just (p 0x4175) && relU (p 0x4176) == Nothing)
  check "K15 the circuit code, and region, place, estate and date of an instant message, are zeros"
    (let four  = BS8.pack "Code"
         code  = datagram kFrm (low 3 <> bs four <> bs (kId k 0) <> bs (kId k 1))
         im    = datagram kFrm (low 254 <> bs (kId k 0) <> bs (kId k 1) <> B.word8 0 <> bs (kId k 2) <> bs four <> bs (kId k 3)
                                <> bs "PlaceXPlaceY" <> B.word8 0 <> B.word8 0 <> bs (kId k 9) <> bs four <> v1 "" <> v2 "" <> v2 "" <> bs four <> B.word8 0)
         gone p xs = maybe False (\o -> BS.length o == BS.length p && not (any (`BS.isInfixOf` o) xs)) (relU p)
     in gone code [four, kId k 0, kId k 1] && gone im [four, kId k 3, "PlaceXPlaceY"] && all (`BS.isInfixOf` intU im) [four, kId k 3, "PlaceXPlaceY"])
  let everyNum = map P.High [0 .. 254] ++ map P.Medium [0 .. 254] ++ map P.Low ([0 .. 1023] ++ [0xFFFA .. 0xFFFF])
      listed   = [ (mn, datagram kFrm b, blks) | mn <- everyNum, Just blks <- [P.releaseLayoutFor mn], Just b <- [kSmallest mn blks] ]
      never    = map P.Low [367, 59, 171, 235, 236, 218, 219]     -- in the internal filter's table, never written
      written  = [ x | x@(mn, _, _) <- listed, mn `notElem` never ]
  check ("K16 every listed message is written with exactly its fields (" ++ show (length written) ++ " numbers), seven never")
    (length written >= 40 && all (\(_, p, _) -> relU p == Just p) written && all (\(mn, p, _) -> mn `notElem` never || relU p == Nothing) listed)
  -- a message may end early between two fields; the bytes of a field that is cut are not written
  let oneWide bl = case last (case last bl of { P.One fs -> fs; P.Many fs -> fs }) of { P.FU8 -> True; P.FV1 _ -> True; _ -> False }
      cutBad     = [ mn | (mn, p, bl) <- written, not (null bl), Just o <- [relU (BS.init p)]
                        , not (oneWide bl || (o `BS.isPrefixOf` p && BS.length o < BS.length p - 1)) ]
  check ("K17 one byte short: not written, or written without the field that is cut" ++ concatMap ((" " ++) . show) cutBad) (null cutBad)
  check "K18 a word behind the last field: written without it" (all (\(_, p, _) -> relU (p <> kWord k 3) == Just p) written)
  check "K19 no other number is written, whatever it holds"
    (and [ relU (datagram kFrm (kNum mn <> bs (kWord k 3) <> zb 200)) == Nothing | mn <- everyNum, Nothing <- [P.releaseLayoutFor mn] ])
  check "K20 content type of an answer: a listed one without its parameters, any other one by its kind"
    (map P.filterCtypeRelease ["application/llsd+xml; charset=" <> kWord k 0, "application/x-" <> kWord k 0, ""]
       == ["application/llsd+xml", "application/octet-stream", ""])
  -- what a reader passes over: a web answer is written anew from what it says
  let xmlSt s b   = P.filterHttpBodyRelease s "application/llsd+xml" b
      xml         = snd . xmlSt st0
      word        = kWord k 3
      clear4      = idText False (kId k 4)
      regionOf b  = "<llsd><map>" <> b <> "<key>region_id</key><uuid>" <> clear4 <> "</uuid></map></llsd>"
      passed      = [ regionOf "" <> word                                              -- behind the end
                    , regionOf ("<key>region_id</key><string>" <> word <> "</string>")   -- the first of two equal keys
                    , regionOf ("<key>type</key><integer>" <> word <> "</integer>") ]
      noAnswer    = [ "The object of " <> word, "<llsd><date>" <> word <> "</date></llsd>" ]   -- a sentence that reads as "true"
  check "K21 web answer: words a reader passes over (behind the end, the first of two equal keys, in a number, a sentence) are gone"
    (not (any ((word `BS.isInfixOf`) . xml) (passed ++ noAnswer)) && all ((clear4 `BS.isInfixOf`) . xml) passed)
  check "K22 the viewer's request for materials is written byte for byte as it was sent: a replay finds the answer by it"
    (let req = LLSDS.serializeXML (LLSDMap (Map.singleton "Zipped" (LLSDBinary (kPacked (LLSDArray (V.fromList (map (LLSDBinary . kId k) [10, 11])))))))
     in xml req == req)
  let m0     = LLSDMap . Map.fromList
      arr    = LLSDArray . V.fromList
      worded = snd (web P.releaseRules (m0 [("Zipped", LLSDBinary (kPacked (arr [m0 [ ("ID", LLSDBinary (kId k 10)), ("name", str (kWord k 4))
                                                                                    , ("message", str (kWord k 5)) ]]) <> kWord k 6))]))
      plain  = snd (web P.releaseRules (m0 [("Zipped", LLSDBinary (kPacked (arr [LLSDBinary (kId k 10)]) <> kWord k 6))]))
  check "K23 packed materials block: a name and a message in it are gone, and so is what stands behind it"
    (let o = opened worded in kId k 10 `BS.isInfixOf` opened plain && not (kWord k 6 `BS.isInfixOf` plain) && kId k 10 `BS.isInfixOf` o && not (any (`BS.isInfixOf` o) [kWord k 4, kWord k 5]) && not (kWord k 6 `BS.isInfixOf` worded))
  -- one own item (0), one own folder (1) and the folder it lies in (2), in every place that names them
  let under key v = case v of { LLSDMap m -> [ x | (n, x) <- Map.toList m, n == key ] ++ concatMap (under key) (Map.elems m)
                              ; LLSDArray a -> concatMap (under key) (V.toList a); _ -> [] }
      idOf v      = case v of { LLSDUUID (LLUUID b) -> idText False b; LLSDString s -> BS8.pack s; _ -> BS.empty }
      worn        = "AttachItemID STRING RW SV "
      wornIn p    = BS.take 36 (BS.drop (BS.length worn) (snd (BS.breakSubstring worn (fromMaybe BS.empty p))))
      (sA, big)   = P.filterUdpRelease st0 (kNamed k (worn <> idText False (kId k 0)))
      (sB, small) = P.filterUdpRelease sA (kNamedSmall k (worn <> idText False (kId k 0)))
      (sC, fetch) = xmlSt sB (LLSDS.serializeXML (m0 [("folders", arr [m0
                      [ ("folder_id", uuidV (kId k 1)), ("parent_id", uuidV (kId k 2))
                      , ("categories", arr [m0 [("category_id", uuidV (kId k 1)), ("parent_id", str (idText False (kId k 2)))]])
                      , ("items", arr [ m0 [("item_id", uuidV (kId k 0)), ("parent_id", uuidV (kId k 1)), ("type", LLSDInteger 5)]
                                      , m0 [("asset_id", uuidV (kId k 0)), ("linked_id", str (idText False (kId k 0))), ("type", LLSDInteger 24)] ]) ]])]))
      (sD, bulk)  = P.filterEqgReleaseM sC "BulkUpdateInventory" (m0
                      [ ("FolderData", arr [m0 [("FolderID", uuidV (kId k 1)), ("ParentID", uuidV (kId k 2))]])
                      , ("ItemData", arr [m0 [("ItemID", uuidV (kId k 0)), ("FolderID", uuidV (kId k 1))]]) ])
      (_, asked)  = P.filterHttpUrlRelease sD (BS8.unpack (kLink k 6 <> "/category/" <> idText False (kId k 2) <> "/children"))
      fetchV      = either (const LLSDUndefined) id (LLSDS.deserialize fetch)
      bulkV       = fromMaybe LLSDUndefined bulk
      ids v ks    = map idOf (concatMap (`under` v) ks)
      items       = [wornIn big, wornIn small] ++ ids fetchV ["item_id", "linked_id", "asset_id"] ++ ids bulkV ["ItemID"]
      folders     = ids fetchV ["folder_id", "category_id"] ++ ids bulkV ["FolderID"]
      parents     = ids bulkV ["ParentID"] ++ [BS.take 36 (BS.drop 10 (snd (BS.breakSubstring "/category/" (BS8.pack asked))))]
      oneOf xs    = case xs of { x : more -> pfxT `BS.isPrefixOf` x && all (== x) more; [] -> False }
      places      = [fromMaybe BS.empty big, fromMaybe BS.empty small, fetch, LLSDS.serializeBinary bulkV, BS8.pack asked]
  check "K24 an own item: one stand-in for what an object is worn from (full, compressed), item, link, link's target, update"
    (length items == 6 && oneOf items && not (or [ has p 0 | p <- places ]))
  check "K25 an own folder and the one it lies in: one stand-in each, in answers, updates and addresses"
    (length folders == 4 && oneOf folders && oneOf parents && take 1 folders /= take 1 parents
     && length (ids fetchV ["parent_id"]) == 3 && all (`elem` take 1 folders ++ take 1 parents) (ids fetchV ["parent_id"])
     && length (filter (`elem` parents) (ids fetchV ["parent_id"])) == 2 && not (or [ has p i | p <- places, i <- [1, 2] ]))
  check "K26 a line that says what an object is worn from, with a word in it: the word is gone"
    (let i0 = idText False (kId k 0)
         gone p = maybe False (not . (kWord k 5 `BS.isInfixOf`)) (relU p)
     in and [ gone (kNamed k l) && gone (kNamedSmall k l) | l <- [worn <> kWord k 5, worn <> i0 <> " " <> kWord k 5, "AttachItemID " <> kWord k 5 <> " RW SV " <> i0] ])
  -- the region's clock and sun
  let sec       = 1000000 :: Integer
      day       = 14400 * sec
      sun       = [ fromIntegral b / 128 - 0.997 | b <- BS.unpack (BS.take 4 (kId k 1)) ] :: [Float]
      clocks    = go st0 where go _ [] = []
                               go s (t : ts) = let (s', p) = P.filterUdpRelease s (kTime sun t) in maybe (-1) (kLe . BS.take 8 . BS.drop 10) p : go s' ts
      place     = kLe (BS.take 6 (kId k 0)) `mod` day
      t0        = 122600 * day + place
      onMinute x p = x `mod` (60 * sec) == 0 && abs (x - p) <= 30 * sec
  check "K27 the region's clock: the first value is the place in the day to a minute, the later ones keep their distance, another clock starts anew"
    (case clocks [t0, t0 + 7 * sec + 3, t0 - 2 * sec, t0 + 6 * day, 5 * day + place] of
       [a, b, c, d, e] -> onMinute a place && b == a + 7 * sec + 3 && c - (a - 2 * sec) `elem` [0, day] && c >= 0 && d == a + 6 * day && e == a
       _               -> False)
  check "K28 the region's clock: two recordings a whole number of days apart begin with the same value; NEG: the internal filter keeps both (NEG FIRED)"
    (clocks [t0] == clocks [t0 + 1234 * day] && intU (kTime sun t0) == kTime sun t0)
  check "K29 the region's sun: direction and angle to a 64th, its speed zeros, the length of the day stays"
    (case relU (kTime sun t0) of
       Just p  -> let got = [ castWord32ToFloat (fromInteger (kLe (BS.take 4 (BS.drop o p)))) | o <- [26, 30, 34, 38] ]
                  in and [ abs (g - x) <= 1 / 128 && g * 64 == fromIntegral (round (g * 64) :: Int) && g /= x | (g, x) <- zip got sun ]
                     && BS.take 8 (BS.drop 18 p) == BS.take 8 (BS.drop 18 (kTime sun t0)) && BS.drop 42 p == BS.replicate 12 0
       Nothing -> False)
  check "K30 a place whose day is not four hours long: the recorder has a line for it; four hours: none"
    (let line n = P.otherDaysLine (fst (web P.releaseRules (m0 [("environment", m0 [("day_length", LLSDInteger n), ("day_offset", LLSDInteger 57600)])])))
     in maybe False ("86400" `isInfixOf`) (line 86400) && line 14400 == Nothing)
  check "K31 dates and numbers: an item's date is 0, a number under a name that no list has is 0, a listed number stays"
    (let v = mapOf (LLSDS.deserialize (snd (web P.releaseRules (m0 [ ("created_at", LLSDInteger 1766600000), (kName k 1, LLSDInteger 424242)
                                                                   , (kName k 2, LLSDReal 4.5), ("inv_type", LLSDInteger 7) ]))))
     in Map.lookup "created_at" v == Just (LLSDInteger 0) && Map.lookup "inv_type" v == Just (LLSDInteger 7) && Map.size v == 4
        && length (filter (== LLSDInteger 0) (Map.elems v)) == 2 && length (filter (== LLSDReal 0) (Map.elems v)) == 1)
  check "K32 an object's date is zeros; the start of a recording is told to the day"
    (maybe False (\b -> let p = datagram kFrm b in relU (BS.take 73 p <> "DateDate" <> BS.drop 81 p) == Just p)
                 (P.releaseLayoutFor (P.Medium 9) >>= kSmallest (P.Medium 9))
     && (let d = 20446 * 86400 * 1000000000 in P.releaseStartNs (d + 61234567890123) == d))
  check "K33 the region's name is a token"
    (maybe False (\o -> not (kWord k 0 `BS.isInfixOf` o) && "txt#" `BS.isInfixOf` o)
                 (relU (datagram kFrm (low 148 <> zb 5 <> v1 (kWord k 0 <> "\0") <> zb 229))))
  -- a neighbour's traffic
  let child act p  = m0 [("action", str act), ("payload", LLSDBinary p)]
      event n b xs = LLSDS.serializeBinary (m0 ([("message", str n), ("body", b)] ++ xs))
      childOut     = snd . P.filterChildRecordWith P.filterUdpReleaseOn P.filterEqgReleaseM st0 "__OpenGirlChildRegionV1"
      payload v    = case v of { Just (LLSDMap m) | Just (LLSDBinary b) <- Map.lookup "payload" m -> b; _ -> BS.empty }
  check "K34 a neighbour's record inside a neighbour's event is not written"
    (all (\n -> childOut (child "eqg" (event n (child "recv" (kWord k 0)) [])) == Nothing) ["__OpenGirlChildRegionV1", "__BabygirlChildRegionV1"])
  check "K35 a neighbour's event is its name and its body, nothing else; the first and the last record of a neighbour have no payload"
    (let o = payload (childOut (child "eqg" (event "TeleportLocal" (m0 []) [(kName k 0, str (kWord k 1))])))
     in "TeleportLocal" `BS.isInfixOf` o && not (any (`BS.isInfixOf` o) [kWord k 0, kWord k 1])
        && and [ childOut (child a (kWord k 2)) == Just (child a "") | a <- ["open", "close"] ])
  -- the rest of a datagram
  check "K36 a sound: the object it comes from is a stand-in (a person can wear it), the sound stays"
    (let p = datagram kFrm (high 29 <> bs (kId k 1) <> zb 16 <> bs (kId k 0) <> zb 16 <> zb 24)
     in maybe False (\o -> BS.length o == BS.length p && has o 1 && not (has o 0) && pfxB `BS.isPrefixOf` BS.drop 39 o) (relU p))
  check "K37 the numbers of received datagrams behind a datagram are not written, nor the flag for them"
    (relU (datagram (Frm 0x10 1 [0x01020304, 0x05060708]) (high 1 <> B.word8 7 <> B.word32LE 5)) == Just ping)
  check "K38 a datagram that ends before its message: not written, and counted"
    (and [ o == Nothing && P.psDropped s == 1 | n <- [0 .. 6], let (s, o) = P.filterUdpRelease st0 (BS.take n (kWord k 3)) ])
  check "K39 an address: a short word is a token, the known parts and a small number stay"
    (let u = snd (P.filterHttpUrlRelease st0 "https://bake-texture.agni.lindenlab.com/cap/Jane/head/12") in not ("Jane" `isInfixOf` u) && "/head/12" `isSuffixOf` u)
  let note v   = let s = LLSDS.serializeNotation v in if "<?" `BS.isPrefixOf` s then BS.drop 1 (BS8.dropWhile (/= '\n') s) else s
      over b   = datagram kFrm (high 31 <> B.word16LE 0x4175 <> v2 b)
      readOver = either (const Nothing) Just . LLSDS.deserializeNotation . BS.drop 11
      faces ws = m0 ([ ("id", LLSDInteger 1234), ("te", arr [LLSDInteger 0])
                     , ("od", arr [m0 ([("tex", arr [uuidV (kId k 8)]), ("bc", arr (map LLSDReal [1, 0.5, 0.25, 1])), ("mf", LLSDReal 0.5)
                                            , ("ti", arr [m0 [("o", arr [LLSDReal 0.25, LLSDReal 0.5]), ("s", arr [LLSDReal 2, LLSDReal 3]), ("r", LLSDReal 1.5)]])] ++ ws)]) ] ++ ws)
  check "K40 the materials of drawn faces read as they came; a word among them is gone; what is no map is not written"
    ((relU (over (note (faces []))) >>= readOver) == Just (faces [])
     && maybe False (\o -> has o 8 && not (any (`BS.isInfixOf` o) [kWord k 0, kWord k 1])) (relU (over (note (faces [(kName k 0, str (kWord k 1)), ("name", str (kWord k 1))]))))
     && relU (over (kWord k 2)) == Nothing)
  check "K41 a chat channel: a small number, the same in what is said and in a dialog, and its sign stays; 0 stays 0"
    (let said c = datagram kFrm (low 80 <> bs (kId k 0) <> bs (kId k 1) <> v2 "" <> B.word8 1 <> B.word32LE c)
         asks c = datagram kFrm (low 190 <> bs (kId k 8) <> v1 "" <> v1 "" <> v1 "" <> v2 "" <> B.word32LE c <> zb 16 <> zb 2)
         (_, outs) = mapAccumL P.filterUdpRelease st0 [said 0xA1B2C3D4, asks 0xA1B2C3D4, said 0, asks 0x2A2B2C2D, said 0x2A2B2C2D, asks 0]
         channel n o = BS.unpack (BS.take 4 (BS.drop (BS.length o - n) o))
         (first, second, open) = (replicate 4 0xFF, [2, 0, 0, 0], replicate 4 0)
     in zipWith (fmap . channel) (cycle [4, 22]) outs == map Just [first, first, open, second, second, open])
  check "K42 materials of drawn faces that are listed by their ids: the ids stay, the faces find them; elsewhere such an id does not"
    (let byId = m0 [(BS8.unpack (P.uuidTextLower (kId k 10)), m0 [("NormMap", uuidV (kId k 8))])]
         kept = BS.isInfixOf (P.uuidTextLower (kId k 10))
     in kept (opened (snd (web P.releaseRules (m0 [("Zipped", LLSDBinary (kPacked byId))])))) && not (kept (snd (web P.releaseRules byId))))

  -- a compressed object with a ScratchPad: flags 1 (ScratchPad), 4 (hover text), 256 (name lines)
  let padded n pad = datagram kFrm (high 13 <> zb 8 <> B.word16LE 0 <> B.word8 1 <> B.word32LE 0 <> v2 (LBS.toStrict (B.toLazyByteString
                       ( bs (kId k 13) <> B.word32LE 77 <> B.word8 9 <> B.word8 0 <> B.word32LE 0 <> B.word8 3 <> B.word8 0 <> zb 36
                         <> B.word32LE 261 <> zb 16 <> B.word32LE (fromIntegral (BS.length pad)) <> B.word32LE n <> bs pad
                         <> bs (kWord k 2 <> "\0") <> B.word32LE 0xFFCCDDEE <> B.word8 0
                         <> bs ("FirstName STRING RW SV " <> kWord k 3 <> "\0") <> zb 23 <> B.word32LE 4 <> zb 4 ))))
      fits pad     = padded (fromIntegral (BS.length pad)) pad
      pads         = [ kWord k 1, BS.take 5 (kWord k 1), kWord k 1 <> BS.replicate 300 7, "" ]
      emptied      = BS.pack [5, 1, 0, 0] <> BS.replicate 25 0 <> BS.pack [0xEE, 0xDD, 0xCC, 0xFF]   -- owner 16, pad 8, text 1
      readable pad = (if BS.null pad then id else (BS.take 5 pad :)) [kWord k 2, kWord k 3]
  check "K43 a compressed object with a ScratchPad: the pad is empty at any length, hover text and name are gone, the record stays"
    (and [ all (`BS.isInfixOf` fits pad) (readable pad)
           && maybe False (\o -> emptied `BS.isInfixOf` o && not (any (`BS.isInfixOf` o) (readable pad))) (relU (fits pad)) | pad <- pads ])
  check "K43   a ScratchPad whose length does not fit: the record is dropped"
    (all (\n -> relU (padded n (kWord k 1)) == Nothing) [0xFFFFFFFF, 0x80000000, 60000])
  where kNum mn = case mn of { P.High n -> high n; P.Medium n -> med n; P.Low n -> low n }

-- ============================================================
-- H: whose a place or a thing is
-- ============================================================

-- | What a recording is made of: a received message, an event, the answer to a web request.
data Went = Udp BS.ByteString | Event String LLSD | Answer LLSD

hMsg :: B.Builder -> Went
hMsg = Udp . datagram kFrm

hMap :: [(String, LLSD)] -> LLSD
hMap = LLSDMap . Map.fromList

hList :: [LLSD] -> LLSD
hList = LLSDArray . V.fromList

-- | What the release filter writes of it, if anything.
through :: P.PrivState -> Went -> (P.PrivState, Maybe BS.ByteString)
through st w = case w of
  Udp p     -> P.filterUdpRelease st p
  Event n v -> fmap (fmap LLSDS.serializeBinary) (P.filterEqgReleaseM st n v)
  Answer v  -> fmap Just (P.filterHttpBodyRelease st "application/llsd+binary" (LLSDS.serializeBinary v))

-- | The same through the internal filter.
throughInternal :: P.PrivState -> Went -> (P.PrivState, Maybe BS.ByteString)
throughInternal st w = case w of
  Udp p     -> P.filterUdp st p
  Event n v -> fmap (Just . LLSDS.serializeBinary) (P.filterEqg st n v)
  Answer v  -> fmap Just (P.filterHttpBody st "application/llsd+binary" (LLSDS.serializeBinary v))

-- | Does the file say just this?
saysJust :: Went -> Maybe BS.ByteString -> Bool
saysJust w o = case w of
  Udp p     -> o == Just p
  Event _ v -> fmap LLSDS.deserialize o == Just (Right v)
  Answer v  -> fmap LLSDS.deserialize o == Just (Right v)

-- | The numbers of the stand-ins in these bytes, written as bytes or as text.
standInsIn :: BS.ByteString -> [Int]
standInsIn b = [ n | at <- hits (BS.take 10 (P.standInBytes 0)), Just n <- [P.standInIndexOf (BS.take 16 at)] ]
            ++ [ n | at <- hits (BS.take 24 (idText False (P.standInBytes 0))), (n, "") <- readHex (BS8.unpack (BS.take 12 (BS.drop 24 at))) ]
  where
    hits pat = go b
      where go s = let r = snd (BS.breakSubstring pat s) in if BS.null r then [] else r : go (BS.drop 1 r)

-- | The same in a record of the written file, a packed block and a neighbour's datagram opened.
standInsOf :: P.CapRec -> [Int]
standInsOf r = case r of
  P.CRUdp _ _ _ p          -> standInsIn (maybe p P.upBody (P.splitUdp p))
  P.CRHttpReq _ _ _ _ u b  -> standInsIn u ++ standInsIn b
  P.CRHttpResp _ _ _ _ c b -> standInsIn c ++ standInsIn b ++ inPacked b
  P.CREqg _ _ _ b          -> standInsIn b ++ inDatagram b
  P.CRFrame _ _            -> []
  where
    inDatagram b = case LLSDS.deserializeBinary (if "<?" `BS.isPrefixOf` b then BS.drop 1 (BS8.dropWhile (/= '\n') b) else b) of
      Right (LLSDMap m) | Just (LLSDBinary p) <- Map.lookup "payload" m, Map.lookup "action" m /= Just (LLSDString "eqg") -> standInsIn (maybe p P.upBody (P.splitUdp p))
      _ -> []
    inPacked b = case LLSDS.deserialize b of
      Right (LLSDMap m) | Just (LLSDBinary z) <- Map.lookup "Zipped" m, not (BS.null z) -> standInsIn (LBS.toStrict (Zlib.decompress (LBS.fromStrict z)))
      _                                                                                -> []

-- | Each record brings the numbers that follow the ones before it, and none is left out.
numbersInOrder :: [[Int]] -> Bool
numbersInOrder = go 0
  where
    go _ []         = True
    go n (r : more) = let new = sort (nub (filter (> n) r)) in new == take (length new) [n + 1 ..] && go (n + length new) more

-- | An object, or somebody (13th field 47), with these flags, this owner of its sound and these name lines.
hObject :: Id -> Int -> B.Builder -> B.Builder -> BS.ByteString -> Went
hObject = hObjectWith ""

-- | The same with these pictures on it.
hObjectWith :: BS.ByteString -> Id -> Int -> B.Builder -> B.Builder -> BS.ByteString -> Went
hObjectWith pictures full pcode flags owner nv = hMsg
  ( high 12 <> zb 10 <> B.word8 1 <> B.word32LE 1234 <> B.word8 0 <> bs full <> B.word32LE 9 <> B.word8 (fromIntegral pcode) <> zb 2
  <> zb 12 <> v1 "" <> zb 4 <> flags <> zb 23 <> v2 pictures <> v1 "" <> v2 nv <> v2 "" <> v1 "" <> zb 4 <> v1 "" <> v1 "" <> v1 ""
  <> zb 16 <> owner <> zb 10 <> zb 24 )

-- | Somebody who walks by.
hWalker :: Id -> Went
hWalker p = hObject p 47 (zb 4) (zb 16) "FirstName STRING RW SV Home\nLastName STRING RW SV Owner\0"

-- | A line of chat of this kind of speaker and this kind of chat.
hChat :: Id -> Id -> Int -> Int -> Went
hChat speaker owner source kind = hMsg
  (low 139 <> v1 "" <> bs speaker <> bs owner <> B.word8 (fromIntegral source) <> B.word8 (fromIntegral kind) <> B.word8 1 <> zb 12 <> v2 "")

-- | Every message, event and web answer that says whose a piece of land or a thing is, or speaks about the recorder beside it: as it
-- comes, or (True) as it has to be written. The people: 0 the recorder, 2 the estate's owner, 3 a maker, 4 the last owner, 5 a
-- group, 6 a buyer, 7 somebody next door; 9 to 11 are a region's id, a thing and a sound.
whose :: (Int -> Id) -> Bool -> [(String, Went)]
whose i written =
  [ ("region (148)", hMsg (low 148 <> zb 5 <> v1 "" <> who 2 <> B.word8 (if written then 0 else 1) <> zb 8 <> bs (i 9) <> zb 184
                           <> v1 "" <> v1 "" <> v1 "" <> zb 1))
  , ("object", hObject (i 10) 9 flags (who 0) "")
  , ("compressed object", hMsg (high 13 <> zb 10 <> B.word8 1 <> flags <> v2 (bld
      ( bs (i 10) <> B.word32LE 77 <> B.word8 9 <> zb 5 <> zb 2 <> zb 36 <> zb 4 <> who 0 <> zb 1 <> zb 23 <> B.word32LE 4 <> zb 4 ))))
  , ("object from the cache", hMsg (high 14 <> zb 10 <> B.word8 1 <> B.word32LE 5 <> B.word32LE 9 <> flags))
  , ("object's properties", hMsg (med 9 <> B.word8 1 <> bs (i 10) <> who 3 <> who 0 <> who 5 <> zb 8 <> zb 20 <> zb 9 <> zb 3 <> zb 6
                                  <> who 11 <> who 12 <> who 13 <> who 4 <> foldMap v1 ["", "", "", "", ""]))
  , ("object's properties, short", hMsg (med 10 <> zb 4 <> bs (i 10) <> who 0 <> who 5 <> zb 33 <> who 4 <> v1 "" <> v1 ""))
  , ("sound of a thing", hMsg (med 13 <> bs (i 11) <> bs (i 10) <> who 0 <> zb 5))
  , ("sound", hMsg (high 29 <> bs (i 11) <> who 0 <> zb 32 <> zb 24))
  , ("chat of a thing", hChat (i 10) (whoB 0) 2 1)
  , ("dialog of a thing", hMsg (low 190 <> bs (i 10) <> v1 "" <> v1 "" <> v1 "" <> v2 "" <> zb 4 <> zb 16 <> zb 1 <> B.word8 1 <> who 7))
  , ("address of a thing", hMsg (low 194 <> v1 "" <> bs (i 10) <> who 5 <> B.word8 (if written then 0 else 1) <> v1 "" <> v1 ""))
  , ("question of a thing", hMsg (low 188 <> bs (i 10) <> zb 16 <> v1 "" <> v1 "" <> B.word32LE (if written then 0x9C34 else 0xFFFFFFFF) <> zb 16))
  , ("start of a teleport", hMsg (low 73 <> B.word32LE (if written then 0 else 0x1010)))
  , ("land", Event "ParcelProperties" (hMap [("ParcelData", hList [hMap
      [ ("OwnerID", whoV 0), ("GroupID", whoV 5), ("AuthBuyerID", whoV 6), ("SelfCount", number 7), ("OtherCount", number 3)
      , ("PublicCount", number 2), ("TotalPrims", LLSDInteger 12), ("LocalID", LLSDInteger 4) ]])]))
  , ("web answer", Answer (hMap [("permissions", hMap
      [ ("creator_id", whoV 3), ("owner_id", whoV 0), ("last_owner_id", str (idText False (whoB 4))), ("group_id", whoV 5)
      , ("creatorid", hList [whoV 2]), ("lastownerid", whoV 7), ("auth_buyer_id", whoV 6) ])]))
  ]
  where
    whoB n   = if written then BS.replicate 16 0 else i n
    who      = bs . whoB
    whoV     = uuidV . whoB
    flags    = B.word32LE (if written then 0x480 else 0xFFFFFFFF)
    number n = LLSDInteger (if written then 0 else n)

packetNumber :: BS.ByteString -> Int
packetNumber = BS.foldl' (\n b -> n * 256 + fromIntegral b) 0 . BS.take 4 . BS.drop 1

-- | What is left out of a recording leaves no trace in the packet numbers beside it.
numberRows :: (String -> Bool -> IO ()) -> (Int -> Id) -> IO ()
numberRows check i = do
  let me      = P.Way True ""
      sim     = P.Way False ""
      sends again n body = LBS.toStrict (B.toLazyByteString (B.word8 (if again then 0x20 else 0) <> B.word32BE n <> B.word8 0 <> body))
      dg      = sends False
      pong    = B.word8 2 <> B.word8 9                      -- CompletePingCheck: written
      asks    = low 235 <> B.word8 1 <> bs (i 7)            -- "who is this": not written, and the answer neither
      says    = low 236 <> B.word8 1 <> bs (i 7) <> v1 "Home\0" <> v1 "Owner\0"
      acks ns = low 0xFFFB <> B.word8 (fromIntegral (length ns)) <> foldMap B.word32LE ns
      run f   = concat . snd . mapAccumL (\st (w, d) -> let (st', m) = f w st d in (st', [ (w, o) | Just o <- [m] ])) P.emptyPrivState
      numbers w os = [ packetNumber o | (w', o) <- os, w' == w ]
      told os = [ BS.unpack (BS.drop 10 o) | (_, o) <- os, BS.take 4 (BS.drop 6 o) == BS.pack [255, 255, 255, 251] ]
      seen os = (numbers me os, numbers sim os, told os)
      came    = seen . run P.filterUdpReleaseOn
      naming ns = fromIntegral (length ns) : concat [ [n, 0, 0, 0] | n <- ns ]     -- an acknowledgement of these new numbers
      story   = [ (me, dg 3 pong), (me, dg 4 pong), (sim, dg 1 pong), (me, dg 5 asks), (me, dg 6 pong), (sim, dg 2 (acks [4, 5, 6]))
                , (sim, dg 3 (acks [5])), (sim, dg 4 says), (sim, dg 5 pong), (me, sends True 6 pong), (me, dg 7 pong) ]
      whole   = came story
      holes   = seen (run (\_ -> P.filterUdpRelease) story)
  check ("H10 a question that is not written leaves no hole in the numbers, no number in an acknowledgement and no empty one; got " ++ show whole)
    (whole == ([1, 2, 3, 3, 4], [1, 2, 3], [naming [2, 3]]))
  check "H10n NEG: with the numbers as they came the holes are there (NEG FIRED)"
    (let (mine, its, ackd) = holes in mine == [3, 4, 6, 6, 7] && its == [1, 2, 3, 5] && length ackd == 2)
  check "H10b a ping does not say which number waits"
    (map (BS.unpack . BS.drop 6 . snd) (run P.filterUdpReleaseOn [ (w, dg 1 (B.word8 1 <> B.word8 5 <> B.word32LE 77)) | w <- [me, sim] ])
     == replicate 2 [1, 5, 0, 0, 0, 0])
  -- two regions one after the other: the viewer's numbers begin again at 3, the region's at 1. In the second story number 3 never came.
  check "H10c another region: an acknowledgement does not find the numbers of the region before, on neither way"
    (map came
       [ [(me, dg 3 pong), (me, dg 4 pong), (me, dg 3 asks), (me, dg 4 asks), (me, dg 5 pong), (sim, dg 1 (acks [3, 4, 5]))]
       , [(me, dg 4 pong), (me, dg 99 pong), (me, dg 4 asks), (me, dg 5 pong), (sim, dg 1 (acks [4, 5]))]
       , [(sim, dg 1 pong), (sim, dg 2 pong), (me, dg 3 pong), (me, dg 3 pong), (sim, dg 1 says), (sim, dg 2 pong), (me, dg 4 (acks [1, 2]))] ]
     == [ ([1, 2, 3], its, [naming [3]]) | its <- [[1], [1], [1, 2, 3]] ])
  let beside g act p = hMap [("generation", LLSDBinary (BS.pack [g])), ("action", str act), ("payload", LLSDBinary p)]
      child st (g, act, p) = P.filterChildRecordWith P.filterUdpReleaseOn P.filterEqgReleaseM st "__OpenGirlChildRegionV1" (beside g act p)
      payload v = case v of { Just (LLSDMap m) | Just (LLSDBinary b) <- Map.lookup "payload" m -> b; _ -> BS.empty }
      kids      = map payload . snd . mapAccumL child P.emptyPrivState
      two       = kids [ (1, "sent", dg 50 pong), (1, "sent", dg 51 asks), (1, "sent", dg 52 pong), (2, "sent", dg 9 pong), (1, "recv", dg 1 (acks [50, 51, 52])) ]
      late ns   = map packetNumber (kids [ (1, "recv", dg n pong) | n <- ns ])
  check ("H10d each neighbour counts for itself; got " ++ show (map packetNumber two))
    (map packetNumber two == [1, 0, 2, 1, 1] && BS.unpack (BS.drop 10 (last two)) == naming [1, 2])
  check "H10e what a region sends again keeps its number; sent again and seen for the first time: the next one"
    (came [(sim, dg 7 pong), (sim, dg 8 pong), (sim, sends True 7 pong), (sim, sends True 5 pong), (sim, dg 9 pong), (me, dg 9 (acks [5, 7, 9]))]
     == ([1], [1, 2, 1, 3, 4], [naming [3, 1, 4]]))
  check "H10f a recording that begins in the middle begins at 1; where the numbers run over the top end the count goes on"
    (and [ came ([ (sim, dg n pong) | n <- ns ] ++ [(sim, sends True (ns !! 1) pong), (me, dg 90 (acks ns))]) == ([1], [1, 2, 3, 2], [naming [1, 2, 3]])
           && late ns == [1, 2, 3]
         | ns <- [[5000, 5001, 5003], [0xFFFFFFFF, 0, 1]] ])
  check "H10g the numbers behind a datagram are gone on both ways, and it has its new number"
    (run P.filterUdpReleaseOn [ (w, datagram (Frm 0x10 77 [3, 4]) pong) | w <- [me, sim] ] == [ (w, dg 1 pong) | w <- [me, sim] ])
  check "H10h an acknowledgement and a datagram that is sent again find what came a thousand datagrams ago"
    (let (_, its, ackd) = came ([ (sim, dg n pong) | n <- [3 .. 1032] ] ++ [(sim, sends True 1022 pong), (me, dg 9 (acks [3, 1022]))])
     in drop 1030 its == [1020] && ackd == [[2, 1, 0, 0, 0, 252, 3, 0, 0]])
  check ("H10i a neighbour's datagram that comes late has the number of the next one above it; got " ++ show (late [10, 12, 11, 12, 13]))
    (late [10, 12, 11, 12, 13] == [1, 2, 2, 2, 3])
  let step st e = case e of { Left (w, d) -> P.filterUdpReleaseOn w st d; Right k -> let (st', v) = child st k in (st', Just (payload v)) }
      told1     = Right (1, "recv", dg 1 (acks [50]))
  check "H10j another region of the recorder's: the numbers of the neighbours stay"
    (map (maybe [] BS.unpack . fmap (BS.drop 10)) (drop 4 (snd (mapAccumL step P.emptyPrivState
       [Right (1, "sent", dg 50 pong), Left (me, dg 3 pong), Left (me, dg 4 pong), Left (me, dg 3 pong), told1]))) == [naming [1]])
  check "H10k a neighbour that is closed takes its numbers along"
    (map packetNumber (kids [ (1, "sent", dg 50 pong), (1, "sent", dg 51 pong), (1, "close", BS.empty), (1, "sent", dg 52 pong) ]) == [1, 2, 0, 1])
  check "H10l late is not new: what is marked as sent again, or no more than 64 numbers late, begins no other region"
    (map came [ (me, dg a pong) : (me, dg b pong) : (me, sends again c pong) : [(sim, dg 1 (acks [a, b]))]
              | (a, b, again, c) <- [(3, 99, True, 3), (80, 82, False, 18), (80, 82, False, 17)] ]
     == [([1, 2, 1], [1], [naming [1, 2]]), ([1, 2, 3], [1], [naming [1, 2]]), ([1, 2, 3], [], [])])

whoseRows :: (String -> Bool -> IO ()) -> (Int -> Id) -> IO ()
whoseRows check i = do
  let st0      = P.emptyPrivState
      asCame   = whose i False
      pairs st = [ (n, e, w, through st w) | ((n, w), (_, e)) <- zip asCame (whose i True) ]
      wrong st = [ " -- " ++ n | (n, e, _, (s, o)) <- pairs st, not (saysJust e o && P.psLearned s == P.psLearned st) ]
      forms p  = [i p, idText False (i p), idText True (i p)]
      out w    = fromMaybe BS.empty (snd (through st0 w))
      has b p  = any (`BS.isInfixOf` b) (forms p)
      written  = maybe False (const True) . snd . through st0
      somebody = [0, 2, 3, 4, 6, 7, 8]
      near     = hMsg (med 6 <> B.word8 7 <> zb 21 <> zb 4 <> B.word8 7 <> foldMap (bs . i) somebody)
      stAll    = fst (through st0 near)       -- everybody has a number
  check ("H1  whose land or a thing is: null; the flags and counts about the recorder: 0; all else as it came; nobody gets a number (" ++ show (length asCame) ++ " records)"
         ++ concat (wrong st0)) (null (wrong st0))
  check ("H1b the same when all of them have a stand-in already" ++ concat (wrong stAll)) (P.psLearned stAll == 7 && null (wrong stAll))
  check "H1n NEG: the internal filter writes each of them another way (NEG FIRED)"
    (and [ not (saysJust e (snd (throughInternal st0 w))) | (_, e, w, _) <- pairs st0 ])
  let named ks  = Answer (hMap ([("id", uuidV (i 10)), ("owner_id", uuidV (i 7))] ++ [ (k, str "Home Owner") | k <- ks ]))
      script    = named ["owner_name", "OwnerName"]
      thing     = hObject (i 10) 9 (zb 4) (zb 16) ""
      after f   = fromMaybe BS.empty (snd (through (fst (f st0 script)) thing))
  check "H1c an owner's name in a web answer is not written, and the thing's id beside it stays a thing's; NEG: the internal filter takes it for a person's (NEG FIRED)"
    (written script && out script == out (named []) && null (standInsIn (after through)) && has (after through) 10
     && not (has (after throughInternal) 10))

  -- what only an owner or the recorder hears, and what the viewer asks about owners
  let im d     = hMsg (low 254 <> bs (i 7) <> bs (i 1) <> B.word8 0 <> bs (i 0) <> zb 4 <> zb 16 <> zb 12 <> B.word8 0 <> B.word8 (fromIntegral d)
                       <> bs (i 10) <> zb 4 <> v1 "" <> v2 "" <> v2 "" <> zb 4 <> zb 1)
      kinds    = [0, 1, 2, 4, 5] :: [Int]
      dialogs  = [0, 3, 4, 5, 6] ++ [13 .. 18] ++ [20, 22, 23, 24, 26, 32] ++ [38 .. 42] :: [Int]
      known    = [ ("names asked for", hMsg (low 235 <> B.word8 2 <> bs (i 0) <> bs (i 7)))
                 , ("names", hMsg (low 236 <> B.word8 1 <> bs (i 7) <> v1 "Home\0" <> v1 "Owner\0"))
                 , ("a land's traffic asked for", hMsg (low 218 <> bs (i 0) <> bs (i 1) <> zb 4 <> bs (i 7)))
                 , ("a land's traffic", hMsg (low 219 <> bs (i 0) <> zb 4 <> bs (i 7) <> zb 4)) ]
                 ++ [ ("chat of kind " ++ show t, hChat (i 10) (i 0) 2 t) | t <- [0 .. 255], t `notElem` kinds ]
                 ++ [ ("instant message of kind " ++ show d, im d) | d <- [0 .. 255], d `notElem` dialogs ]
      unknown  = [ ("a message that no list knows, with a link in it", hMsg (low 999 <> bs ("https://simhost.example.invalid/cap/" <> idText False (i 12))))
                 , ("covenant", hMsg (low 204 <> zb 20 <> v1 "" <> bs (i 2)))
                 , ("access list", hMsg (low 215 <> bs (i 0) <> zb 12 <> B.word8 1 <> bs (i 7) <> zb 8))
                 , ("owners of the things on land", hMsg (low 57 <> B.word8 1 <> bs (i 7) <> zb 6))
                 , ("estate", hMsg (low 260 <> bs (i 0) <> bs (i 1) <> zb 16 <> v1 "setaccess\0" <> zb 16 <> B.word8 1 <> v1 (i 7))) ]
                 ++ [ ("event " ++ n, Event n (hMap [("Data", hList [hMap [("AgentID", uuidV (i 0)), ("OwnerID", uuidV (i 7))]])]))
                    | n <- ["ParcelObjectOwnersReply", "AgentGroupDataUpdate", "AvatarGroupsReply", "UUIDNameReply"] ]
      silent w = let (s, o) = through st0 w in o == Nothing && P.psLearned s == 0
      heard    = [ " -- " ++ n | (n, w) <- known ++ unknown, not (silent w) ]
  check ("H2  chat and messages that only an owner or the recorder gets, names asked for, lists of owners: not written, nothing learned ("
         ++ show (length (known ++ unknown)) ++ ")" ++ concat (take 5 heard)) (null heard)
  check "H2b what everybody near hears and the messages of persons and groups are written"
    ([ t | t <- [0 .. 255], written (hChat (i 10) (i 0) 2 t) ] == kinds && [ d | d <- [0 .. 255], written (im d) ] == dialogs)
  check "H2n NEG: the internal filter learns somebody from each of the known ones (NEG FIRED)"
    (and [ P.psLearned (fst (throughInternal st0 w)) > 0 | (_, w) <- known ])

  -- access links: in the region's list of its services, two of them under names that no list has, and in texts that are not written
  let linkOf p = "https://simhost.example.invalid:12043/cap/" <> idText False (i p)
      services = Answer (hMap [("GetTexture", str (linkOf 16)), ("ViewerMetrics", str (linkOf 17)), ("ViewerStats", str (linkOf 18))])
      worded   = [ ("what a thing says", hMsg (low 139 <> v1 "" <> bs (i 10) <> zb 16 <> B.word8 2 <> B.word8 1 <> B.word8 1 <> zb 12 <> v2 (linkOf 19)))
                 , ("the music of the land", Event "ParcelProperties" (hMap [("ParcelData", hList [hMap [("MusicURL", str (linkOf 20))]])]))
                 , ("services without a name", Answer (hMap [("ViewerMetrics", str (linkOf 17)), ("ViewerStats", LLSDURI (BS8.unpack (linkOf 18)))])) ]
      teaching = [ " -- " ++ n | (n, w) <- worded, not (written w) || P.psLearned (fst (through st0 w)) /= 0 ]
  check ("H3c a text with an access link in it that is not written as an address teaches nothing (" ++ show (length worded) ++ ")" ++ concat teaching)
    (null teaching && and [ not (has (out w) p) | (_, w) <- worded, p <- [17 .. 20] ])
  check "H3d what is no web address is one word and teaches nothing"
    (and [ P.psLearned s == 0 && u == "txt%231" | (s, u) <- [ P.filterHttpUrlRelease st0 (BS8.unpack (w <> idText False (i 17) <> "/?ids=" <> idText False (i 18)))
                                                            | w <- ["/cap/", "cap/", "ftp://simhost.example.invalid/cap/", "HTTP:/texture/"] ] ])
  check "H3e the id of a link that was written is a stand-in in every later record, wherever it stands; one that was not written is not known"
    (let after p = fromMaybe BS.empty (snd (through (fst (through st0 services)) (hObject (i p) 9 (zb 4) (zb 16) "")))
     in standInsIn (after 16) == [1] && not (has (after 16) 16) && has (after 17) 17)

  -- the recorder at home: everything about the place, then the people walk by one at a time, and the place again after each
  let arrival  = hMsg (low 3 <> zb 4 <> bs (i 1) <> bs (i 0))
      place    = map snd (asCame ++ known ++ unknown ++ worded) ++ [services]
      home     = [arrival] ++ place ++ concat [ hWalker (i p) : place | p <- somebody ] ++ [near]
      file     = [ o | Just o <- snd (mapAccumL through st0 home) ]
      numbers  = map standInsIn file
      holed    = let s1 = fst (through st0 arrival)
                     s2 = fst (throughInternal s1 (snd (head asCame)))          -- the estate's owner gets a number that is not written
                 in map standInsIn [ o | (s, w) <- [(st0, arrival), (s2, hWalker (i 3))], Just o <- [snd (through s w)] ]
  check "H3  a recording at home: no id of the people, the group, the session or a link in it"
    (length file > 100 && not (or [ has o p | o <- file, p <- [0 .. 8] ++ [16 .. 20] ]))
  check ("H3b the numbers of the stand-ins stand in it in order, none is missing: 9 (the session's, the recorder's, a service's, six people); got "
         ++ show (take 12 (nub (concat numbers)))) (numbersInOrder numbers && sort (nub (concat numbers)) == [1 .. 9])
  check "H3n NEG: a number that was given out for a record without being written is seen (NEG FIRED)" (not (numbersInOrder holed))

  -- names, speakers, numbers
  let dialogOf p first lst = hMsg (low 190 <> bs (i 10) <> v1 (first <> "\0") <> v1 (lst <> "\0") <> v1 "" <> v2 "" <> zb 4 <> zb 16 <> zb 1 <> B.word8 1 <> bs (i p))
      question name        = hMsg (low 188 <> bs (i 10) <> zb 16 <> v1 "" <> v1 (name <> "\0") <> B.word32LE 0x10 <> zb 16)
  check "H4  the owner's name in a dialog and in a question of a thing: the same words for two owners, no number"
    (let a = out (dialogOf 0 "Home" "Owner"); b = out (dialogOf 7 "Next" "Door"); c = out (question "Home Owner"); d = out (question "Next Door")
     in a == b && c == d && not (BS.null a || BS.null c) && null (standInsIn (a <> c)) && not (any (`BS.isInfixOf` (a <> c)) ["Home", "Owner", "P000"]))
  let asks q = hMsg (low 188 <> bs (i 10) <> bs (i 11) <> v1 "" <> v1 "Home Owner\0" <> B.word32LE q <> bs (i 12))
  check "H4c a question that is asked only of a thing's owner is not written and teaches nothing; what is asked of anybody beside it stays alone"
    (and [ not (written (asks q)) && P.psLearned (fst (through st0 (asks q))) == 0 | q <- [0, 0x2, 0x80, 0x4000, 0x10000, 0xFFFF63CB] ]
     && and [ written (asks q) | q <- [0x4, 0x10, 0x20, 0x400, 0x800, 0x1000, 0x8000] ] && out (asks 0x12) == out (asks 0x10))
  check "H4b a replay makes a person's name out of the stand-in: the form of both is fixed (number 12)"
    (P.standInFull (Just 12) == "Avatar P0012" && P.standInBytes 12 == BS.pack [0xB9, 0xB9, 0xB9, 0xB9, 0, 0, 0x40, 0, 0x80, 0, 0, 0, 0, 0, 0, 12])
  check "H5  who speaks: a thing's id stays; the id of any other speaker (the system 0, a person 1, unknown) is a stand-in"
    (has (out (hChat (i 10) (i 0) 2 1)) 10
     && and [ let o = out (hChat (i 8) (i 0) s 1) in not (has o 8) && standInsIn o == [1] | s <- [0, 1] ++ [3 .. 255] ])
  let sameLength w o = case w of { Udp p -> BS.length o == BS.length p; _ -> False }
      cleared words' w = let o = out w in sameLength w o && not (any (`BS.isInfixOf` o) words')
  check "H6  zeros: the date of an arrival, the circuit code, the flags of a teleport and whether it went home, what the recorder may do in a group"
    (cleared ["Date"] (hMsg (low 250 <> bs (i 0) <> bs (i 1) <> zb 32 <> bs "Date" <> v2 ""))
     && cleared ["Code"] (hMsg (low 249 <> bs (i 0) <> bs (i 1) <> bs "Code"))
     && cleared ["Home", "Flag"] (hMsg (low 64 <> bs (i 0) <> bs "Home" <> zb 24 <> bs "Flag"))
     && cleared ["Home", "Flag"] (hMsg (low 69 <> bs (i 0) <> bs "Home" <> zb 14 <> v2 "" <> zb 1 <> bs "Flag"))
     && cleared ["Powerful"] (hMsg (low 387 <> bs (i 0) <> v1 "" <> v1 "" <> v1 "" <> bs (i 5) <> bs "Powerful" <> v1 "")))
  check "H6b the flags of a teleport in an event: 0 as a number, empty as bytes"
    (let info f = Event "TeleportFinish" (hMap [("Info", hList [hMap [("TeleportFlags", f)]])])
     in and [ saysJust (info e) (Just (out (info f))) | (f, e) <- [(LLSDInteger 4112, LLSDInteger 0), (LLSDBinary "Flag", LLSDBinary "")] ])
  check "H6c the name of a group is left out, the recorder's and the one beside a person who was looked for (a place can have the same name)"
    (let a = out (hMsg (low 387 <> bs (i 0) <> v1 "" <> v1 "" <> v1 "" <> bs (i 5) <> zb 8 <> v1 "Builders\0"))
         b = out (hMsg (low 36 <> bs (i 0) <> bs (i 12) <> B.word8 1 <> bs (i 7) <> v1 "Home\0" <> v1 "Owner\0" <> v1 "Builders\0" <> zb 5))
     in not (BS.null a || BS.null b) && not (any (`BS.isInfixOf` (a <> b)) ["Builders", "txt#", "Home"]))
  check "H7  a sound fetched by ?asset_id=: its id stays in the address"
    (has (BS8.pack (snd (P.filterHttpUrlRelease st0 (BS8.unpack ("https://simhost.example.invalid/cap/" <> idText False (i 12) <> "/?asset_id=" <> idText False (i 11)))))) 11)
  let tokensIn b = case snd (BS.breakSubstring "txt#" b) of
        r | BS.null r -> []
          | otherwise -> BS8.takeWhile (`elem` ("0123456789" :: String)) (BS.drop 4 r) : tokensIn (BS.drop 4 r)
      item       = Answer (hMap [("items", hList [hMap [("item_id", uuidV (i 12)), ("desc", str "Red chair")]])])
      chair      = hMsg (med 10 <> zb 4 <> bs (i 10) <> zb 32 <> zb 33 <> zb 16 <> v1 "Red chair\0" <> v1 "")
  check "H8  an own item and a thing of the same name: two different tokens, each the same every time"
    (case map tokensIn [ o | Just o <- snd (mapAccumL through st0 [item, chair, item, chair]) ] of
       [[a], [b], [c], [d]] -> a == c && b == d && a /= b
       _                    -> False)
  check "H9  how somebody looks: the mark of a trial account and the version number of the outfit are 0, the rest stays"
    (let look trial cof = hMsg (low 158 <> bs (i 3) <> B.word8 trial <> v2 (nobodys <> "\0Pictures") <> B.word8 3 <> bs "Abc"
                                <> B.word8 1 <> B.word8 1 <> bs cof <> zb 4 <> B.word8 1 <> bs "HoverHeight." <> zb 1)
         LLUUID nobodys = imgDefaultAvatar
         a = out (look 1 "Worn")
     in a == out (look 0 (BS.replicate 4 0)) && all (`BS.isInfixOf` a) ["Pictures", "Abc", "HoverHeight."] && standInsIn a == [1])
  check "H11 a yes under a name that is on no list is a no; under a known name it stays"
    (let says k yes = out (Answer (hMap [(k, LLSDBool yes)]))
     in not (BS.null (says "success" True)) && says "success" True /= says "success" False
        && says "can_modify_navmesh" True == says "can_modify_navmesh" False)
  check "H9b the version number of an own folder is 0; a version elsewhere stays"
    (let versioned more = out (Answer (hMap (("version", LLSDInteger 71077) : more)))
         number         = BS.pack [0, 1, 0x15, 0xA5]       -- 71077 as the body has it
         folder         = versioned [("folder_id", uuidV (i 12))]
     in not (BS.null folder) && not (number `BS.isInfixOf` folder) && number `BS.isInfixOf` versioned [])

-- | The pictures of avatars' looks have stand-ins, wherever they stand.
lookRows :: (String -> Bool -> IO ()) -> IO ()
lookRows check = do
  ids <- generate (vectorOf 9 genId)
  let st0       = P.emptyPrivState
      i n       = ids !! n
      s         = P.standInBytes
      txt       = BS8.unpack . idText False
      LLUUID anyone = imgDefaultAvatar
      LLUUID worn   = imgUseBakedHead
      gives st w e  = saysJust e (snd (through st w))
      -- the pictures of a body: the one of every face, those of single faces behind the mask of their faces, a zero, the colours
      te base faces more = base <> BS.concat [ m <> p | (m, p) <- faces ] <> "\0" <> more
      one       = BS.pack [0x01]
      two       = BS.pack [0x82, 0x00]                                  -- seven faces in a byte: the last byte can be zero
      seven     = BS.pack [0x81, 0x80, 0x80, 0x80, 0x80, 0x80, 0x00]
      colours   = BS.pack [255, 254 .. 200]
      whole     = te (i 1) [(one, i 2), (seven, i 3)] ""
      wholeS    = te (s 2) [(one, s 3), (seven, s 4)] ""
      looks who t      = hMsg (low 158 <> bs who <> zb 1 <> v2 t <> zb 4)
      person full t    = hObjectWith t full 47 (zb 4) (zb 16) ""
      thing t          = hObjectWith t (i 8) 9 (zb 4) (zb 16) ""
      packed full kind t = hMsg (high 13 <> zb 10 <> B.word8 1 <> zb 4 <> v2 (bld
        ( bs full <> B.word32LE 77 <> B.word8 kind <> zb 5 <> zb 2 <> zb 36 <> zb 4 <> zb 16 <> zb 1 <> zb 23 <> bs (sized t) )))
      sized t          = bld (B.word32LE (fromIntegral (BS.length t)) <> bs t)
      moved kind t     = hMsg (high 15 <> zb 10 <> B.word8 1 <> v1 (bld (B.word32LE 1234 <> zb 1 <> B.word8 kind <> zb 54)) <> v2 t)
      (stM, _)         = through st0 (looks (i 0) (te (i 1) [] ""))      -- the look i 1 has been seen: it is number 2
  check "LK1 how somebody looks: every picture is a stand-in, behind a mask of one, two or seven bytes, all else as it came"
    (gives st0 (looks (i 0) (te (i 1) [(one, i 2), (two, i 3), (seven, i 4), (one, i 2)] colours))
               (looks (s 1) (te (s 2) [(one, s 3), (two, s 4), (seven, s 5), (one, s 3)] colours)))
  check "LK2 the pictures that everybody has stay as they are"
    (gives st0 (looks (i 0) (te anyone [(one, worn), (two, i 1)] colours)) (looks (s 1) (te anyone [(one, worn), (two, s 2)] colours)))
  check "LK3 pictures cut at any byte: inside one the field is empty and the message stays, behind one the whole ones are stand-ins"
    (and [ gives st0 (looks (i 0) (BS.take n whole)) (looks (s 1) (if n `elem` [0, 16, 33, 56, 57] then BS.take n wholeS else ""))
         | n <- [0 .. BS.length whole] ])
  check "LK4 somebody in the region: stand-ins; a thing: its pictures stay, but for one that somebody's look has shown before"
    (gives st0 (person (i 0) (te (i 1) [(two, i 2)] colours)) (person (s 1) (te (s 2) [(two, s 3)] colours))
     && gives st0 (thing (te (i 1) [(two, i 2)] colours)) (thing (te (i 1) [(two, i 2)] colours))
     && gives stM (thing (te (i 1) [(two, i 5)] colours)) (thing (te (s 2) [(two, i 5)] colours)))
  check "LK5 the same in a packed update; pictures that end inside one: the record is not written"
    (gives st0 (packed (i 0) 47 (te (i 1) [(seven, i 2)] colours)) (packed (s 1) 47 (te (s 2) [(seven, s 3)] colours))
     && gives st0 (packed (i 8) 9 (te (i 1) [(seven, i 2)] colours)) (packed (i 8) 9 (te (i 1) [(seven, i 2)] colours))
     && snd (through st0 (packed (i 0) 47 (BS.take 20 whole))) == Nothing)
  check "LK6 the short update of somebody who moves: stand-ins; of a thing, or without pictures: as it came; cut inside one: no pictures"
    (gives st0 (moved 1 (sized (te (i 1) [(one, i 2)] colours))) (moved 1 (sized (te (s 1) [(one, s 2)] colours)))
     && gives st0 (moved 0 (sized whole)) (moved 0 (sized whole))
     && gives st0 (moved 1 "") (moved 1 "")
     && gives st0 (moved 1 (BS.take 30 (sized whole))) (moved 1 ""))
  let bakeOf who p   = "https://bake-texture.agni.lindenlab.com/texture/" ++ txt who ++ "/head/" ++ txt p
      url            = P.filterHttpUrlRelease
      (stU, uFirst)  = url st0 (bakeOf (i 0) (i 1))
      askAfter st p  = snd (url st ("https://asset-cdn.glb.agni.lindenlab.com/?texture_id=" ++ txt p))
      ends n u       = ("texture_id=" ++ txt n) `isSuffixOf` u
  check "LK7 the address of a picture of somebody's look and the message say the same stand-in, whichever comes first"
    (uFirst == bakeOf (s 1) (s 2) && gives stU (looks (i 0) (te (i 1) [] "")) (looks (s 1) (te (s 2) [] ""))
     && snd (url stM (bakeOf (i 0) (i 1))) == bakeOf (s 1) (s 2) && snd (url st0 (bakeOf (i 0) anyone)) == bakeOf (s 1) anyone)
  check "LK8 the address of a picture in the world keeps its name; one of a look seen in a message, or only in an address, has its stand-in"
    (ends (i 5) (askAfter stM (i 5)) && ends (s 2) (askAfter stM (i 1)) && ends (s 2) (askAfter stU (i 1)))
  check "LK9 the names beside a recording: its own stand-ins, a new one for a look it has not seen, any other name stays"
    (let name = P.assetNameOut (P.learnLooks [txt (i 6), txt (i 1), txt anyone, txt worn, "no id"] stM)
     in map name [txt (i 0), txt (i 1), BS8.unpack (idText True (i 1)), txt (i 6)] == map (txt . s) [1, 2, 2, 3]
        && all (\n -> name n == n) [txt (i 5), txt anyone, txt worn, "no id", ""])
  check "LK10 whether a group owns a piece of land is not said"
    (let says yes = snd (through st0 (Event "ParcelProperties" (hMap [("ParcelData", hList [hMap [("IsGroupOwned", LLSDBool yes), ("LocalID", LLSDInteger 7)]])])))
     in says True == says False && says True /= Nothing)

main :: IO ()
main = do
  args <- getArgs
  let neg   = "--neg-internal" `elem` args
      nSess = case dropWhile (/= "--sessions") args of
                (_ : k : _) -> read k
                _           -> 25 :: Int
  tmp <- getTemporaryDirectory
  let root = tmp </> "capture_release_selftest"
      lad  = root </> "localappdata"
  createDirectoryIfMissing True lad
  -- the seal key store (Viewer.DevRoot.userBaseDir) reads LOCALAPPDATA: set it before anything opens a capture
  setEnv "LOCALAPPDATA" lad
  passed <- newIORef (0 :: Int)
  failed <- newIORef ([] :: [String])
  let check name ok = do
        putStrLn ((if ok then "ok   " else "FAIL ") ++ name) >> hFlush stdout
        if ok then modifyIORef' passed (+ 1) else modifyIORef' failed (name :)
  putStrLn ("capture-release-selftest: capture-only writer (-DBG_CAPTURE, no BG_DEV_TOOLS)"
            ++ (if neg then " -- NEG RUN (--neg-internal): the leak search reads the internal filters' output" else ""))
  hFlush stdout

  -- ============================================================
  -- P: plants
  -- ============================================================
  sufs <- generate (vectorOf 30 (vectorOf 10 (choose ('A', 'Z'))))
  ids  <- generate (vectorOf 6 genId)
  ids2 <- generate (vectorOf 7 genId)
  ids3 <- generate (vectorOf 4 genId)
  ids4 <- generate (vectorOf 7 genId)
  ids5 <- generate (vectorOf 2 genId)
  ids6 <- generate (vectorOf 7 genId)
  ids7 <- generate (vectorOf 2 genId)
  ids8 <- generate (vectorOf 6 genId)
  fill <- generate (genBytes 64)
  kIds <- generate (vectorOf 16 genId)
  kSuf <- generate (vectorOf 8 (vectorOf 6 (choose ('a', 'z'))))
  let kp = KP (kIds !!) (\i -> BS8.pack ("Plntk" ++ show i ++ (kSuf !! i)))
  let nm :: Int -> BS.ByteString
      nm i = BS8.pack ("Plnt" ++ show i ++ (sufs !! i))
      (iPrim, iOwner, iAv, iObj, iAgent, iTex) = case ids of
        [a, b, c, d, e, f] -> (a, b, c, d, e, f)
        _                  -> error "genId x6"
      (iEstate, iCache, iSess, iMemb1, iMemb2, iMat, iBlob) = case ids2 of
        [a, b, c, d, e, f, g] -> (a, b, c, d, e, f, g)
        _                     -> error "genId x7"
      (iChAv, iChAg, iSessC, iSessT) = case ids3 of
        [a, b, c, d] -> (a, b, c, d)
        _            -> error "genId x4"
      -- [GROUP-ID] one fresh group id per class (ObjectProperties, ObjectPropertiesFamily, AgentDataUpdate,
      -- ParcelProperties, inventory HTTP, the recorder's group list, a child-region group list)
      (iGrp9, iGrpF, iGrpAD, iGrpP, iGrpH, iGrpEq, iGrpC) = case ids4 of
        [a, b, c, d, e, f, g] -> (a, b, c, d, e, f, g)
        _                     -> error "genId x7"
      -- [GROUP-ID M1] a group seen only in its member list / only in its notices list
      (iGrpM, iGrpN) = case ids5 of
        [a, b] -> (a, b)
        _      -> error "genId x2"
      -- [EQ-ALLOW] / [PROFILE-IMAGES] / [FAIL-CLOSED] 12-20: an id under an unknown key in an unknown event, a
      -- group insignia id, a profile's AvatarID / ImageID / FLImageID, an id in a learn-only layout that does
      -- not parse, an id in an unknown child event
      (iUnk, iIns, iProf, iImg, iFlImg, iCut, iUnkC) = case ids6 of
        [a, b, c, d, e, f, g] -> (a, b, c, d, e, f, g)
        _                     -> error "genId x7"
      -- A piece of land seen only in the question for its traffic / only in the answer
      (iLandQ, iLandR) = (BS.reverse iGrpM, BS.reverse iGrpN)
      -- An agent id seen ONLY in a TeleportFinish / ONLY in a TeleportLocal
      (iTpF, iTpL) = case ids7 of
        [a, b] -> (a, b)
        _      -> error "genId x2"
      -- [ASSET-ID] 12-21: own-inventory asset ids (an inventory item's asset_id as an LLSD uuid / as a UUID
      -- string, a BulkUpdateInventory AssetID, an upload reply's new_asset, a landmark fetched by asset id)
      -- and a LINK's target item id (a stand-in)
      iShadow = BS.reverse iAssA   -- AS5
      iThumb  = BS.reverse iAssB   -- AS6
      (iAssA, iAssB, iAssC, iNewA, iLm, iLinkT) = case ids8 of
        [a, b, c, d, e, f] -> (a, b, c, d, e, f)
        _                  -> error "genId x6"
      -- an agent id in every form it can be written in (binary, text lower, text upper)
      idForms i = [i, idText False i, idText True i]
      idS i = BS8.unpack (idText False i)
      standInPfx = take 23 (idS (P.standInBytes 0))   -- the 10 fixed stand-in bytes in text form
      -- [B2] RegionHandshake: RegionFlags, SimAccess, SimName, SimOwner (the estate owner, a person: learned
      -- and swapped), IsEstateManager, WaterHeight, BillableFactor, CacheID (a region id, never learned: it
      -- stays clear, which shows the leak search sees an id in this record), then a raw tail
      pRegion   = datagram frm (low 148 <> B.word32LE 0 <> B.word8 13 <> v1 (z "Plant Region") <> bs iEstate
                                <> B.word8 0 <> B.word32LE 0 <> B.word32LE 0 <> bs iCache <> zeros 160
                                <> zeros 16 <> zeros 8 <> v1 (z "Plant Colo") <> v1 (z "Plant Sku") <> v1 (z "Plant Name") <> B.word8 0)
      -- [C1] ObjectUpdateCompressed (High 13): RegionHandle, TimeDilation, [UpdateFlags, Data V2 blob]. The
      -- blob: 84 fixed bytes (FullID, LocalID, PCode 9, State, CRC, Material, ClickAction, Scale, Position,
      -- Rotation, flags at 64 = bit 2 text | bit 8 NameValue | bit 9 MediaURL, OwnerID at 68), hover text +
      -- TextColor, MediaURL, ExtraParams count 1 (type 0x10, 16 bytes), NameValue, path 16 + profile 7, TE.
      tColor    = BS.pack [0xEE, 0xDD, 0xCC, 0xFF]
      blobHead  = bs iBlob <> B.word32LE 77 <> B.word8 9 <> B.word8 0 <> B.word32LE 0 <> B.word8 3 <> B.word8 0
                  <> zeros 36 <> B.word32LE 772 <> bs iOwner
      blobNV    = "FirstName STRING RW SV Ann\nLastName STRING RW SV Bee\nNickName STRING RW SV " <> nm 16
      blobFull  = bld (blobHead <> bs (z (nm 14)) <> bs tColor <> bs (z ("https://media.example.invalid/" <> nm 15))
                       <> B.word8 1 <> B.word16LE 0x10 <> B.word32LE 16 <> zeros 16 <> bs (z blobNV)
                       <> zeros 23 <> B.word32LE 4 <> zeros 4)
      -- the same shape cut short after the NameValue (no path / profile / TE): must be DROPPED
      blobTrunc = bld (blobHead <> bs (z (nm 17)) <> bs tColor <> bs (z "https://media.example.invalid/x")
                       <> B.word8 0 <> bs (z "FirstName STRING RW SV Ann"))
      compr b   = datagram frm (high 13 <> bs (BS.take 8 fill) <> B.word16LE 0 <> B.word8 1 <> B.word32LE 0 <> v2 b)
      pBlob     = compr blobFull
      pBlobT    = compr blobTrunc
      -- [B1] group-chat participants are map KEYS; [scope] a UUID key under another map is NOT learned
      eChat     = LLSDMap (Map.fromList
                    [ ("session_id", uuidV iSess)
                    , ("agent_updates", LLSDMap (Map.fromList
                        [(idS iMemb1, LLSDMap (Map.fromList [("transition", LLSDString "ENTER")]))]))
                    , ("updates", LLSDMap (Map.fromList [(idS iMemb2, LLSDString "ENTER")])) ])
      eMatKeys  = LLSDMap (Map.fromList [("materials", LLSDMap (Map.fromList
                    [(idS iMat, LLSDMap (Map.fromList [("x", LLSDInteger 1)]))]))])
      -- [L1] a non-string value under a name key (an array of strings) is tokened, not kept
      eNameArr  = LLSDMap (Map.fromList [("display_name", LLSDArray (V.fromList [str (nm 18)]))])
      frm = Frm 0 1 []
      zeros k = bs (BS.replicate k 0)
      objHdr = high 12 <> bs (BS.take 8 fill) <> B.word16LE 0 <> B.word8 1
      -- UDP
      pNoLayout = datagram frm (med 250 <> bs "name:" <> bs (z (nm 0)))
      pHover    = datagram frm (objHdr <> objectDataBlock iPrim 9 "" (z (nm 1)) iOwner fill)
      -- ObjectPropertiesFamily: RequestFlags, ObjectID, OwnerID, GroupID, 5 masks, OwnershipCost, SaleType,
      -- SalePrice, Category, LastOwnerID, Name, Description
      pObjName  = datagram frm (med 10 <> B.word32LE 0 <> bs iObj <> bs iOwner <> bs iGrpF <> zeros 20
                                <> B.word32LE 0 <> B.word8 0 <> B.word32LE 0 <> B.word32LE 0 <> bs iOwner
                                <> v1 (z (nm 2)) <> v1 "\0")
      -- [N1] the same message cut INSIDE Name (length 40, 16 bytes follow): its layout's only text roles are
      -- TText (Release-only sensitive), so the internal filter keeps the raw record and the writer must DROP it
      pObjNameT = datagram frm (med 10 <> B.word32LE 0 <> bs iObj <> bs iOwner <> zeros 16 <> zeros 20
                                <> B.word32LE 0 <> B.word8 0 <> B.word32LE 0 <> B.word32LE 0 <> bs iOwner
                                <> B.word8 40 <> bs (nm 19))
      -- AgentDataUpdate: AgentID, FirstName, LastName, GroupTitle, ActiveGroupID, GroupPowers, GroupName
      pGroup    = datagram frm (low 387 <> bs iAgent <> v1 (z "Ann") <> v1 (z "Bee") <> v1 "\0" <> bs iGrpAD
                                <> zeros 8 <> v1 (z (nm 3)))
      -- [GROUP-ID] ObjectProperties (Medium 9, one ObjectData): ObjectID, CreatorID, OwnerID, GroupID,
      -- CreationDate, 5 masks, OwnershipCost, SaleType, SalePrice, AggregatePerms x3, Category,
      -- InventorySerial, ItemID, FolderID, FromTaskID, LastOwnerID, Name, Description, TouchName, SitName,
      -- TextureID. GroupID sits at body byte 51 (msg number 2 + count 1 + 3 ids).
      pObjProps = datagram frm (med 9 <> B.word8 1 <> bs iObj <> bs iOwner <> bs iOwner <> bs iGrp9 <> zeros 8
                                <> zeros 20 <> B.word32LE 0 <> B.word8 0 <> B.word32LE 0 <> zeros 3
                                <> B.word32LE 0 <> B.word16LE 0 <> zeros 48 <> bs iOwner
                                <> v1 "\0" <> v1 "\0" <> v1 "\0" <> v1 "\0" <> v1 "")
      -- [GROUP-ID M1] GroupMembersReply (Low 367): AgentID, {GroupID, RequestID, MemberCount}, one member
      -- {AgentID, Contribution, OnlineStatus V1, AgentPowers, Title V1, IsOwner}
      pGrpMemb  = datagram frm (low 367 <> bs iAgent <> bs iGrpM <> zeros 16 <> B.word32LE 1 <> B.word8 1
                                <> bs iOwner <> B.word32LE 0 <> v1 (z "Online") <> zeros 8 <> v1 "\0" <> B.word8 0)
      -- GroupNoticesListReply (Low 59): {AgentID, GroupID}, one notice {NoticeID, Timestamp, FromName V2,
      -- Subject V2, HasAttachment, AssetType}
      pGrpNotes = datagram frm (low 59 <> bs iAgent <> bs iGrpN <> B.word8 1 <> zeros 16 <> B.word32LE 0
                                <> v2 (z "Ann Bee") <> v2 (z "Notice") <> B.word8 0 <> B.word8 0)
      -- ParcelDwellRequest (Low 218): {AgentID, SessionID}, {LocalID, ParcelID}; ParcelDwellReply (Low 219): {AgentID},
      -- {LocalID, ParcelID, Dwell}
      pLandQ    = datagram frm (low 218 <> bs iAgent <> bs iSess <> B.word32LE 7 <> bs iLandQ)
      pLandR    = datagram frm (low 219 <> bs iAgent <> B.word32LE 7 <> bs iLandR <> B.floatLE 1234)
      -- [PROFILE-IMAGES] R2 AvatarPropertiesReply (Low 171): {AgentID, AvatarID}, {ImageID, FLImageID,
      -- PartnerID, AboutText V2, FLAboutText V1, BornOn V1, ProfileURL V1, CharterMember V1, Flags}
      pProfile  = datagram frm (low 171 <> bs iAgent <> bs iProf <> bs iImg <> bs iFlImg <> zeros 16
                                <> v2 "\0" <> v1 "\0" <> v1 "\0" <> v1 "\0" <> v1 "\0" <> B.word32LE 0)
      -- [FAIL-CLOSED] R4 CoarseLocationUpdate (Medium 6, learn-only) claiming 255 locations with 1 present:
      -- the first block runs out, so the layout does not parse (deterministic); an unlearned id follows
      pCoarseCut = datagram frm (med 6 <> B.word8 255 <> B.word8 1 <> B.word8 2 <> B.word8 3 <> bs iCut)
      -- TeleportFinish (Low 69): Info{AgentID, LocationID, SimIP, SimPort (big-endian), RegionHandle,
      -- SeedCapability V2, SimAccess, TeleportFlags}; TeleportLocal (Low 64): Info{AgentID, LocationID, Position,
      -- LookAt, TeleportFlags}. Each id appears in no other record, so nothing earlier can have taught it.
      tpFinishInfo = bs iTpF <> B.word32LE 7 <> B.word32LE 0x0100000A <> B.word16BE 13001 <> B.word64LE 0
                     <> v2 (z tpSeed) <> B.word8 13 <> B.word32LE 0
      tpLocalInfo  = bs iTpL <> B.word32LE 7 <> zeros 12 <> zeros 12 <> B.word32LE 0
      iSeedL       = BS.reverse iTpF           -- the id in the seed link
      tpSeed       = "https://seed.example.invalid:12043/cap/" <> idText False iSeedL
      pTpFinish  = datagram frm (low 69 <> tpFinishInfo)
      pTpLocal   = datagram frm (low 64 <> tpLocalInfo)
      -- the same bytes under a number that the table doesn't have
      pTpFinishNL = datagram frm (low 999 <> tpFinishInfo)
      pTpLocalNL  = datagram frm (low 999 <> tpLocalInfo)
      -- avatar ObjectUpdate: the sim's DisplayName line and a key the allowlist does not know
      nvAv      = "DisplayName STRING RW DS " <> nm 4 <> "\nFirstName STRING RW SV Ann\nLastName STRING RW SV Bee"
                  <> "\nNickName STRING RW SV " <> nm 5 <> "\0"
      pAvatar   = datagram frm (objHdr <> objectDataBlock iAv 47 nvAv "" (BS.replicate 16 0) fill)
      -- event queue
      eParcel   = LLSDMap (Map.fromList [("ParcelData", LLSDArray (V.fromList
                    [LLSDMap (Map.fromList [ ("Name", str (nm 6)), ("LocalID", LLSDInteger 7)
                                           , ("GroupID", uuidV iGrpP) ])]))])
      eUnknown  = LLSDMap (Map.fromList [("planted_note", str (nm 7))])
      eGroupEq  = LLSDMap (Map.fromList
                    [ ("AgentData", LLSDArray (V.fromList [LLSDMap (Map.fromList [("AgentID", uuidV iAgent)])]))
                    , ("GroupData", LLSDArray (V.fromList [LLSDMap (Map.fromList
                        [("GroupID", uuidV iGrpEq), ("GroupName", str (nm 8))])])) ])
      eStableA  = LLSDMap (Map.fromList [("planted_a", str (nm 13))])
      eStableB  = LLSDMap (Map.fromList [("planted_b", str (nm 13))])
      -- [EQ-ALLOW] A1 an event the dispatcher has no arm for, carrying an id under a key no list knows;
      -- A2 a profile's group list (the insignia id is never learned); A3 an allowed event carrying the
      -- dropped profile's AvatarID under a key whose ids stay (ObjectAnimation's AnimID): a stand-in only because it was learned
      eNewEv    = LLSDMap (Map.fromList [("who_ref", uuidV iUnk), ("note", str (nm 27))])
      eAvGroups = LLSDMap (Map.fromList
                    [ ("AgentData", LLSDArray (V.fromList [LLSDMap (Map.fromList [("AgentID", uuidV iAgent)])]))
                    , ("GroupData", LLSDArray (V.fromList [LLSDMap (Map.fromList
                        [("GroupInsigniaID", uuidV iIns), ("GroupName", str (nm 28))])])) ])
      eProfRef  = LLSDMap (Map.fromList [("AnimID", uuidV iProf)])
      -- names the token-walk plants above are sent under (all on the allow-list); A3 plants every other
      -- allowed top-level name once, so the list itself is checked whatever it holds
      walkNames = [ "ParcelProperties", "ChatterBoxSessionAgentListUpdates", "GenericMessage"
                  , "ChatterBoxSessionStartReply", "LargeGenericMessage", "TeleportLocal", "TeleportFailed"
                  , "CrossedRegion", "ObjectAnimation", "BulkUpdateInventory" ] :: [String]
      allowTop  = [ n | n <- P.releaseEqgAllowNames, n `notElem` P.childRecordNames ]
      allowRest = [ n | n <- allowTop, n `notElem` walkNames ]
      eAllow    = LLSDMap (Map.fromList [("planted_allow", LLSDInteger 1)])
      -- [N3] an LLSD URI (not a string) under an unknown key: a URL can carry a name
      eUri      = LLSDMap (Map.fromList [("planted_link", LLSDURI ("https://media.example.invalid/" ++ BS8.unpack (nm 22)))])
      -- [N2] REQUEST bodies (our own requests carry names: new folder / item names, calling cards)
      bReqJ     = "{\"folder_name\":\"" <> nm 20 <> "\"}"
      bReqL     = LLSDS.serializeXML (LLSDMap (Map.fromList [("name", str (nm 21)), ("type", LLSDInteger 2)]))
      uReqJ     = "https://cap.example.invalid/cap/101"
      uReqL     = "https://cap.example.invalid/cap/102"
      -- [CHILD-REGION] a neighbour region's traffic, wrapped as the viewer wraps it
      -- (LLMessage.ChildRegionCapture.encodeChildRecord's keys)
      childName = head P.childRecordNames
      bin8 k    = LLSDBinary (BS.pack [0, 0, 0, 0, 0, 0, 0, k])
      childRec act pay = LLSDMap (Map.fromList
                    [ ("version", LLSDInteger 1), ("home", bin8 1), ("epoch", bin8 1), ("generation", bin8 1)
                    , ("region", bin8 2), ("ip", LLSDBinary (BS.pack [10, 0, 0, 1])), ("port", LLSDInteger 13001)
                    , ("action", LLSDString act), ("payload", LLSDBinary pay) ])
      nvCh      = "FirstName STRING RW SV " <> nm 23 <> "\nLastName STRING RW SV Bee\0"
      pChAv     = datagram frm (objHdr <> objectDataBlock iChAv 47 nvCh "" (BS.replicate 16 0) fill)
      pChCoarse = datagram frm (med 6 <> B.word8 1 <> B.word8 1 <> B.word8 2 <> B.word8 3 <> B.word16LE 0
                                <> B.word16LE 0 <> B.word8 1 <> bs iChAg)
      agentUpd s = datagram frm (high 4 <> bs iAgent <> bs s <> zeros 82)   -- AgentID, SessionID, the rest
      pChDrop   = datagram frm (med 250 <> bs "name:" <> bs (z (nm 24)))
      envCh     = LLSDMap (Map.fromList [ ("message", LLSDString "EstablishAgentCommunication")
                                        , ("body", LLSDMap (Map.fromList [("planted_child", str (nm 25))])) ])
      recC1     = childRec "recv" pChAv
      recC2     = childRec "recv" pChCoarse
      recC3     = childRec "sent" (agentUpd iSessC)
      recC4     = childRec "recv" pChDrop
      recC5     = childRec "eqg" (LLSDS.serializeBinary envCh)
      -- [GROUP-ID] G6: a neighbour's AgentGroupDataUpdate child event (the release EQ filter drops the event,
      -- so the record is dropped)
      envGrp    = LLSDMap (Map.fromList [ ("message", LLSDString "AgentGroupDataUpdate")
                                        , ("body", LLSDMap (Map.fromList [("GroupData", LLSDArray (V.fromList
                                            [LLSDMap (Map.fromList [("GroupID", uuidV iGrpC), ("GroupName", str (nm 26))])]))])) ])
      recC6     = childRec "eqg" (LLSDS.serializeBinary envGrp)
      -- [EQ-ALLOW] A4: a neighbour's event the dispatcher has no arm for -> the record is dropped
      envNew    = LLSDMap (Map.fromList [ ("message", LLSDString "NewChildEventPlanted")
                                        , ("body", LLSDMap (Map.fromList [("who_ref", uuidV iUnkC)])) ])
      recC7     = childRec "eqg" (LLSDS.serializeBinary envNew)
      -- the legacy child-record name (captures made before the rename) is on the list too: an "open" record
      legacyName = last P.childRecordNames
      recLegacy  = childRec "open" BS.empty
      -- HTTP: a calling card in an inventory fetch (its item name is a person's name), a JSON body, an asset
      -- content type on a non-asset URL, and a real asset fetch (sealed)
      bCard     = LLSDS.serializeXML (LLSDMap (Map.fromList [("folders", LLSDArray (V.fromList
                    [LLSDMap (Map.fromList [("folder_id", uuidV iObj), ("items", LLSDArray (V.fromList
                      [LLSDMap (Map.fromList [ ("item_id", uuidV iTex), ("name", str (nm 9)), ("desc", str "")
                                             , ("type", LLSDInteger 2), ("inv_type", LLSDInteger 2)
                                             , ("permissions", LLSDMap (Map.fromList [("group_id", uuidV iGrpH)])) ])]))])]))]))
      bJson     = "{\"note\":\"" <> nm 10 <> "\"}"
      -- [VOICE-URI] R5 a voice provisioning response (a person-to-person URI can carry an agent id in base64)
      bVoice    = LLSDS.serializeXML (LLSDMap (Map.fromList
                    [ ("voice_server_url", str ("https://voice.example.invalid/" <> nm 29))
                    , ("channel_uri", str ("sip:" <> nm 29 <> "@voice.example.invalid")) ]))
      uVoice    = "https://cap.example.invalid/cap/103"
      -- [ASSET-ID] AS1 an inventory fetch: a texture item (asset_id an LLSD uuid), a notecard item (asset_id a
      -- UUID STRING), a LINK (type 24: asset_id = its target ITEM id, a stand-in); AS2 an EQ BulkUpdateInventory
      -- item (AssetID); AS3 an upload reply (new_asset); AS4 a landmark fetched by its asset id
      invItem kvs = LLSDMap (Map.fromList kvs)
      bInv      = LLSDS.serializeXML (LLSDMap (Map.fromList [("folders", LLSDArray (V.fromList
                    [LLSDMap (Map.fromList [("folder_id", uuidV iObj), ("items", LLSDArray (V.fromList
                      [ invItem [("asset_id", uuidV iAssA), ("type", LLSDInteger 0), ("inv_type", LLSDInteger 0)]
                      , invItem [("asset_id", str (idText False iAssB)), ("type", LLSDInteger 7), ("inv_type", LLSDInteger 7)]
                      , invItem [("asset_id", uuidV iLinkT), ("type", LLSDInteger 24), ("inv_type", LLSDInteger 18)] ]))])]))]))
      -- AS5: a piece of clothing without full rights
      bShad     = LLSDS.serializeXML (LLSDMap (Map.fromList [("items", LLSDArray (V.fromList
                    [ invItem [("shadow_id", uuidV iShadow), ("type", LLSDInteger 5), ("inv_type", LLSDInteger 18)] ]))]))
      uShad     = "https://cap.example.invalid/cap/112"
      -- AS6: the preview picture's id under the flat key: a folder, a piece of clothing, a link
      bThumb    = LLSDS.serializeXML (LLSDMap (Map.fromList
                    [ ("categories", LLSDArray (V.fromList [ invItem [("thumbnail_id", uuidV iThumb), ("type_default", LLSDInteger 5)] ]))
                    , ("items", LLSDArray (V.fromList
                        [ invItem [("thumbnail_id", str (idText False iThumb)), ("type", LLSDInteger 5), ("inv_type", LLSDInteger 18)]
                        , invItem [("thumbnail_id", uuidV iThumb), ("type", LLSDInteger 24), ("inv_type", LLSDInteger 18)] ])) ]))
      uThumb    = "https://cap.example.invalid/cap/113"
      eBulkInv  = LLSDMap (Map.fromList
                    [ ("AgentData", LLSDArray (V.fromList [LLSDMap (Map.fromList [("AgentID", uuidV iAgent)])]))
                    , ("ItemData", LLSDArray (V.fromList [invItem [("AssetID", uuidV iAssC), ("Type", LLSDInteger 7)]])) ])
      bUpl      = LLSDS.serializeXML (invItem [("new_asset", uuidV iNewA)])
      uInv      = "https://cap.example.invalid/cap/111"
      uUpl      = "https://cap.example.invalid/cap/104"
      uLm       = "https://cap.example.invalid/ViewerAsset/?landmark_id=" ++ idS iLm
      j2c       = BS.pack [0xFF, 0x4F, 0xFF, 0x51]
      bAsset    = j2c <> nm 11
      bSealed   = j2c <> nm 12
      uCard     = "https://cap.example.invalid/cap/110"
      uJson     = "https://cap.example.invalid/cap/105"
      uBlob     = "https://cap.example.invalid/cap/106"
      uTex      = "https://cap.example.invalid/cap/107/?texture_id=" ++ BS8.unpack (P.uuidTextLower iTex)
      ctLlsd    = "application/llsd+xml"
      ctJ2c     = "image/x-j2c"
      path      = root </> "plants.nrpcap"
      httpResp u ct b = do rid <- NC.captureHttpReqAlloc "GET" u ""
                           NC.captureHttpResp rid 200 ct b
  removeOutputs path
  setEnv "OPENGIRL_NETCAPTURE_PATH" path
  NC.initCaptureFromEnv
  mapM_ NC.captureUdpRecv [pTpFinish, pTpLocal, pNoLayout, pHover, pObjName, pObjNameT, pGroup, pAvatar, pRegion, pBlob
                            , pBlobT, pObjProps, pGrpMemb, pGrpNotes, pProfile, pCoarseCut, pLandQ, pLandR]
  NC.captureEqgEvent "ChatterBoxSessionAgentListUpdates" eChat
  NC.captureEqgEvent "GenericMessage" eMatKeys
  NC.captureEqgEvent "ChatterBoxSessionStartReply" eNameArr
  NC.captureEqgEvent "ParcelProperties" eParcel
  NC.captureEqgEvent "AgentGroupDataUpdate" eGroupEq
  NC.captureEqgEvent "LargeGenericMessage" eUnknown
  httpResp uCard ctLlsd bCard
  httpResp uJson "application/json" bJson
  httpResp uBlob ctJ2c bAsset
  httpResp uTex ctJ2c bSealed
  httpResp uVoice ctLlsd bVoice
  httpResp uInv ctLlsd bInv
  httpResp uShad ctLlsd bShad
  httpResp uThumb ctLlsd bThumb
  NC.captureEqgEvent "BulkUpdateInventory" eBulkInv
  httpResp "https://cap.example.invalid/keep/1" ctLlsd (LLSDS.serializeXML (kBody kp))
  httpResp "https://cap.example.invalid/keep/2" ctLlsd (LLSDS.serializeXML (kSeed kp))
  httpResp "https://cap.example.invalid/keep/3" ctLlsd (LLSDS.serializeXML (kZipped kp))
  httpResp (kRequest kp) ("application/x-" <> kWord kp 6) ""
  mapM_ NC.captureUdpRecv [kPing kp, kObject kp (kParticles (kId kp 14)) (kExtra kp) (z (kWord kp 7 <> "0123456789"))]
  httpResp uUpl ctLlsd bUpl
  httpResp uLm "application/octet-stream" "Landmark version 2\n"
  NC.captureEqgEvent "TeleportLocal" eStableA
  NC.captureEqgEvent "TeleportFailed" eStableB
  NC.captureEqgEvent "CrossedRegion" eUri
  NC.captureEqgEvent "NewSimEventPlanted" eNewEv
  NC.captureEqgEvent "AvatarGroupsReply" eAvGroups
  NC.captureEqgEvent "ObjectAnimation" eProfRef
  mapM_ (\n -> NC.captureEqgEvent n eAllow) allowRest
  mapM_ (NC.captureEqgEvent childName) [recC1, recC2, recC3, recC4, recC5, recC6, recC7]
  NC.captureEqgEvent legacyName recLegacy
  NC.captureUdpSend (agentUpd iSessT)
  _ <- NC.captureHttpReqAlloc "POST" uReqJ bReqJ
  _ <- NC.captureHttpReqAlloc "POST" uReqL bReqL
  NC.closeCaptureSingleton
  files <- readOutputs path
  let capB = head files
      allBytes = BS.concat files
  check "P0 the capture-only writer opened a capture (seal key from the temp LOCALAPPDATA)" (BS.length capB > 32)
  let (hdr, recs) = case P.parseCapture capB of
        Right r -> r
        Left _  -> (BS.empty, [])
  check "P0 the capture parses, its start is a whole day, header byte 24 = 1 (filtered), seal flag bit0 set"
    (not (null recs) && kLe (BS.take 8 (BS.drop 12 hdr)) > 0 && kLe (BS.take 8 (BS.drop 12 hdr)) `mod` (86400 * 1000000000) == 0 && BS.length hdr >= 26 && BS.index hdr 24 == 1 && odd (BS.index hdr 25))
  let udps = [ p | P.CRUdp _ _ _ p <- recs ]
      udpOf mn = [ udpBodyOf p | p <- udps, msgNumOf p == Just mn ]
      eqgOf n = [ decodeEqg b | P.CREqg _ _ en b <- recs, en == n ]
      reqUrl = Map.fromList [ (rid, u) | P.CRHttpReq _ _ _ rid u _ <- recs ]
      respOf u = [ (ct, b) | P.CRHttpResp _ _ _ rid ct b <- recs, Map.lookup rid reqUrl == Just (BS8.pack u) ]
      reqOf u = [ b | P.CRHttpReq _ _ _ _ u' b <- recs, u' == BS8.pack u ]
      childOf act = [ p | Right (LLSDMap mp) <- eqgOf (BS8.pack childName), Map.lookup "action" mp == Just (LLSDString act)
                        , Just (LLSDBinary p) <- [Map.lookup "payload" mp] ]
      childMsg act mn = [ udpBodyOf p | p <- childOf act, msgNumOf p == Just mn ]
      pfx10 = BS.take 10 (P.standInBytes 0)
      sessIsStandIn b = BS.take 10 (BS.drop 17 b) == pfx10    -- High 4 body: msg number 1, AgentID 16, SessionID
      -- [GROUP-ID] helpers: a stand-in at a fixed body offset; how many stand-ins a body holds; every value
      -- under an LLSD key (at any depth) is a stand-in, and there is at least one
      slotIsStandIn off b = BS.take 10 (BS.drop off b) == pfx10
      slotIsNull off b = BS.take 16 (BS.drop off b) == BS.replicate 16 0
      countSub pat s = let (_, r) = BS.breakSubstring pat s
                       in if BS.null r then (0 :: Int) else 1 + countSub pat (BS.drop (BS.length pat) r)
      valsUnder k v = case v of
        LLSDMap mp  -> [ x | (k', x) <- Map.toList mp, k' == k ] ++ concatMap (valsUnder k) (Map.elems mp)
        LLSDArray a -> concatMap (valsUnder k) (V.toList a)
        _           -> []
      standInUnder k e = case e of
        Right v -> let xs = valsUnder k v
                   in not (null xs) && all (\x -> pfx10 `BS.isInfixOf` LLSDS.serializeBinary x) xs
        Left _  -> False
      -- [ASSET-ID] the two null-id forms; every value under a key is null (and there is one); the AS1 form:
      -- three asset_id values, both null forms present (each kept its LLSD form), the LINK's target a stand-in
      nullIds = [LLSDUUID (LLUUID (BS.replicate 16 0)), LLSDString "00000000-0000-0000-0000-000000000000"]
      nullUnder k e = case e of
        Right v -> let xs = valsUnder k v in not (null xs) && all (`elem` nullIds) xs
        Left _  -> False
      invOk e = case e of
        Right v -> let xs = valsUnder "asset_id" v
                   in length xs == 3 && all (`elem` xs) nullIds && uuidV iLinkT `notElem` xs
        Left _  -> False
      lmReqs = [ u | P.CRHttpReq _ _ _ _ u _ <- recs, "landmark_id=" `BS.isInfixOf` u ]
      lmOk u = "?landmark_id=txt%23" `BS.isInfixOf` u
      childEvOk p = case LLSDS.deserialize p of
        Right (LLSDMap e) -> Map.lookup "message" e == Just (LLSDString "EstablishAgentCommunication")
                             && maybe False (tokened (nm 25) . Right) (Map.lookup "body" e)
        _ -> False
      objUpd = udpOf (P.High 12)
      primRec = [ b | b <- objUpd, iPrim `BS.isInfixOf` b ]
      avRec   = [ b | b <- objUpd, "FirstName" `BS.isInfixOf` b ]
      one xs f = case xs of { [x] -> f x; _ -> False }
      st0 = P.emptyPrivState
      intUdp p = fromMaybe BS.empty (snd (P.filterUdp st0 p))
      intEqg n e = LLSDS.serializeBinary (snd (P.filterEqg st0 n e))
      intHttp ct b = snd (P.filterHttpBody st0 ct b)
      blobRec = udpOf (P.High 13)
      chatOk (Right (LLSDMap mp)) = case Map.lookup "agent_updates" mp of
        Just (LLSDMap au) -> case Map.toList au of
          [(k, LLSDMap inner)] -> take 23 k == standInPfx && Map.lookup "transition" inner == Just (LLSDString "ENTER")
          _                    -> False
        _ -> False
      chatOk _ = False
      -- (label, planted name(s), release-form check on the writer's file, the internal filter's output for the
      -- SAME input (Nothing = no NEG: the internal filter removes it too))
      classes :: [(String, [BS.ByteString], Bool, Maybe BS.ByteString)]
      classes =
        [ ("no-layout datagram (Medium 250): record DROPPED", [nm 0]
          , null (udpOf (P.Medium 250)), Just (intUdp pNoLayout))
        , ("ObjectUpdate hover text: EMPTY (record kept, no token)", [nm 1]
          , one primRec (not . ("txt#" `BS.isInfixOf`)), Just (intUdp pHover))
        , ("object name (ObjectPropertiesFamily Name): TOKENED", [nm 2]
          , one (udpOf (P.Medium 10)) ("txt#" `BS.isInfixOf`), Just (intUdp pObjName))
        , ("group name (AgentDataUpdate GroupName): EMPTY (a place can have the same name)", [nm 3]
          , one (udpOf (P.Low 387)) (not . ("txt#" `BS.isInfixOf`)), Just (intUdp pGroup))
        , ("avatar NameValue unknown key (NickName): line REMOVED (allowlist)", [nm 5]
          , one avRec (not . ("NickName" `BS.isInfixOf`)), Just (intUdp pAvatar))
        , ("parcel name (EQ ParcelProperties Name): TOKENED", [nm 6]
          , one (eqgOf "ParcelProperties") (tokened (nm 6)), Just (intEqg "ParcelProperties" eParcel))
        , ("unknown LLSD string (EQ key planted_note): TOKENED", [nm 7]
          , one (eqgOf "LargeGenericMessage") (tokened (nm 7)), Just (intEqg "LargeGenericMessage" eUnknown))
        , ("AgentGroupDataUpdate (EQ, the recorder's own group list): event DROPPED (GROUP-ID; was: GroupName tokened)"
          , [nm 8] ++ idForms iGrpEq
          , null (eqgOf "AgentGroupDataUpdate"), Just (intEqg "AgentGroupDataUpdate" eGroupEq))
        , ("calling-card name (inventory fetch item name, LLSD HTTP): TOKENED", [nm 9]
          , one (respOf uCard) (\(_, b) -> tokened (nm 9) (LLSDS.deserialize b)), Just (intHttp ctLlsd bCard))
        , ("JSON HTTP body: EMPTY", [nm 10]
          , one (respOf uJson) (BS.null . snd), Just (intHttp "application/json" bJson))
        , ("asset content type on a non-asset URL: body EMPTY", [nm 11]
          , one (respOf uBlob) (BS.null . snd), Just (intHttp ctJ2c bAsset))
        , ("asset fetch (GetTexture ?texture_id=): body SEALED, not empty", [nm 12]
          , one (respOf uTex) (\(ct, b) -> "x-bg-sealed=1" `BS.isInfixOf` ct && BS.length b > BS.length bSealed)
          , Just (intHttp ctJ2c bSealed))
        -- [C1] the compressed object update: one record KEPT (the full blob), hover empty then the url token
        , ("compressed object (High 13) hover text: EMPTY, record KEPT", [nm 14]
          , one blobRec (("\0" <> tColor <> "txt#") `BS.isInfixOf`), Just (intUdp pBlob))
        , ("compressed object (High 13) MediaURL: TOKENED", [nm 15]
          , one blobRec ("txt#" `BS.isInfixOf`), Just (intUdp pBlob))
        , ("compressed object (High 13) NameValue NickName: line REMOVED, FirstName stand-in", [nm 16]
          , one blobRec (\b -> not ("NickName" `BS.isInfixOf` b) && "FirstName STRING RW SV Avatar" `BS.isInfixOf` b)
          , Just (intUdp pBlob))
        , ("compressed object (High 13) truncated blob: record DROPPED", [nm 17]
          , length blobRec == 1, Just (intUdp pBlobT))
        -- [L1] a non-string value under a name key
        , ("array of strings under a name key (EQ display_name): TOKENED", [nm 18]
          , one (eqgOf "ChatterBoxSessionStartReply") (tokened (nm 18)), Just (intEqg "ChatterBoxSessionStartReply" eNameArr))
        -- [B1] / [B2]: both filters learn these now (no NEG: see the CacheID / materials scope checks below)
        , ("group-chat participant ids (EQ agent_updates / updates map KEYS): stand-in key, transition kept"
          , idForms iMemb1 ++ idForms iMemb2, one (eqgOf "ChatterBoxSessionAgentListUpdates") chatOk, Nothing)
        , ("estate owner id (RegionHandshake SimOwner): no stand-in either, record KEPT", idForms iEstate
          , one (udpOf (P.Low 148)) (\b -> iCache `BS.isInfixOf` b && not (pfx10 `BS.isInfixOf` b) && not ("Plant Colo" `BS.isInfixOf` b)), Nothing)
        , ("avatar DisplayName (G4): stand-in (both filters since 00a581cde)", [nm 4]
          , one avRec ("DisplayName STRING RW DS Avatar P" `BS.isInfixOf`), Nothing)
        -- [N1] / [N2] / [N3]
        , ("text-only layout cut inside Name (Medium 10): record DROPPED", [nm 19]
          , length (udpOf (P.Medium 10)) == 1, Just (intUdp pObjNameT))
        , ("JSON REQUEST body: EMPTY", [nm 20]
          , one (reqOf uReqJ) BS.null, Just (intHttp "" bReqJ))
        , ("LLSD REQUEST body name: TOKENED", [nm 21]
          , one (reqOf uReqL) (tokened (nm 21) . LLSDS.deserialize), Just (intHttp "" bReqL))
        , ("LLSD URI under an unknown key (EQ planted_link): TOKENED", [nm 22]
          , one (eqgOf "CrossedRegion") (tokened (nm 22)), Just (intEqg "CrossedRegion" eUri))
        -- [CHILD-REGION] C1-C5 (NEG: the EQ filter alone) + the top-level SessionID
        , ("child record (neighbour ObjectUpdate): avatar FirstName -> stand-in, record KEPT", [nm 23]
          , one (childMsg "recv" (P.High 12)) ("FirstName STRING RW SV Avatar" `BS.isInfixOf`)
          , Just (intEqg childName recC1))
        , ("child record (neighbour CoarseLocationUpdate): unlearned agent id -> stand-in", idForms iChAg
          , one (childMsg "recv" (P.Medium 6)) (pfx10 `BS.isInfixOf`), Just (intEqg childName recC2))
        , ("child record (AgentUpdate send): SessionID -> stand-in", idForms iSessC
          , one (childMsg "sent" (P.High 4)) sessIsStandIn, Just (intEqg childName recC3))
        , ("child record carrying a type the UDP filter drops (Medium 250): record DROPPED", [nm 24]
          , null (childMsg "recv" (P.Medium 250)), Just (intEqg childName recC4))
        , ("child record (child event, unknown key planted_child): TOKENED", [nm 25]
          , one (childOf "eqg") childEvOk, Just (intEqg childName recC5))
        , ("SessionID (top-level AgentUpdate send): stand-in (both filters learn it)", idForms iSessT
          , one (udpOf (P.High 4)) sessIsStandIn, Nothing)
        -- [GROUP-ID] G1-G6 (NEG: the internal filter keeps the group id)
        , ("G1 ObjectProperties (Medium 9) GroupID: null in the slot, record KEPT", idForms iGrp9
          , one (udpOf (P.Medium 9)) (slotIsNull 51), Just (intUdp pObjProps))
        , ("G2 ObjectPropertiesFamily (Medium 10) GroupID: null in the slot", idForms iGrpF
          , one (udpOf (P.Medium 10)) (slotIsNull 38), Just (intUdp pObjName))
        , ("G3 AgentDataUpdate ActiveGroupID: stand-in (AgentID + ActiveGroupID = 2 stand-ins)", idForms iGrpAD
          , one (udpOf (P.Low 387)) ((>= 2) . countSub pfx10), Just (intUdp pGroup))
        , ("G4 EQ ParcelProperties GroupID: null", idForms iGrpP
          , one (eqgOf "ParcelProperties") (nullUnder "GroupID"), Just (intEqg "ParcelProperties" eParcel))
        , ("G5 inventory item permissions group_id (LLSD HTTP): null", idForms iGrpH
          , one (respOf uCard) (\(_, b) -> nullUnder "group_id" (LLSDS.deserialize b)), Just (intHttp ctLlsd bCard))
        , ("G6 child record (neighbour AgentGroupDataUpdate event): record DROPPED", [nm 26] ++ idForms iGrpC
          , length (childOf "eqg") == 1, Just (intEqg childName recC6))
        -- [GROUP-ID M1] (NEG: the internal filter keeps both records, group id clear)
        , ("G7 GroupMembersReply (Low 367, a group's member list): record DROPPED", idForms iGrpM
          , null (udpOf (P.Low 367)), Just (intUdp pGrpMemb))
        , ("G8 GroupNoticesListReply (Low 59, a group's notices list): record DROPPED", idForms iGrpN
          , null (udpOf (P.Low 59)), Just (intUdp pGrpNotes))
        , ("G9 ParcelDwellRequest (Low 218, the land whose traffic the recorder asked for): record DROPPED", idForms iLandQ
          , null (udpOf (P.Low 218)), Just (intUdp pLandQ))
        , ("G10 ParcelDwellReply (Low 219, a land's traffic): record DROPPED", idForms iLandR
          , null (udpOf (P.Low 219)), Just (intUdp pLandR))
        -- [EQ-ALLOW] / [PROFILE-IMAGES] / [FAIL-CLOSED] / [VOICE-URI] 12-20 (NEG: the internal filter keeps it clear)
        , ("A1 EQ event off the allow-list (unknown name, a UUID under an unknown key): event DROPPED"
          , idForms iUnk ++ [nm 27], null (eqgOf "NewSimEventPlanted"), Just (intEqg "NewSimEventPlanted" eNewEv))
        , ("A2 EQ AvatarGroupsReply (a profile's group list, GroupInsigniaID never learned): event DROPPED"
          , idForms iIns ++ [nm 28], null (eqgOf "AvatarGroupsReply"), Just (intEqg "AvatarGroupsReply" eAvGroups))
        , ("A4 child record (child event off the allow-list): record DROPPED (C5 kept, G6 + A4 dropped)", idForms iUnkC
          , length (childOf "eqg") == 1, Just (intEqg childName recC7))
        , ("R2 AvatarPropertiesReply (Low 171, profile + real-life photo ids): record DROPPED", idForms iImg ++ idForms iFlImg
          , null (udpOf (P.Low 171)), Just (intUdp pProfile))
        , ("R4 learn-only layout that does not parse (CoarseLocationUpdate cut short): record DROPPED", idForms iCut
          , null (udpOf (P.Medium 6)), Just (intUdp pCoarseCut))
        , ("R5 voice URIs (LLSD HTTP voice_server_url / channel_uri): TOKENED", [nm 29]
          , one (respOf uVoice) (\(_, b) -> tokened (nm 29) (LLSDS.deserialize b)), Just (intHttp ctLlsd bVoice))
        -- No internal-filter NEG: both filters learn the AgentID. The witness is TP1 / TP2 below.
        , ("TP1 TeleportFinish (Low 69), AgentID and seed link seen first here: stand-ins, the address keeps its form, record KEPT"
          , idForms iTpF ++ idForms iSeedL
          , one (udpOf (P.Low 69)) (\b -> slotIsStandIn 4 b && ("https://seed.example.invalid:12043/cap/" <> BS8.pack standInPfx) `BS.isInfixOf` b)
          , Nothing)
        , ("TP2 TeleportLocal (Low 64), AgentID seen first here: stand-in, record KEPT"
          , idForms iTpL, one (udpOf (P.Low 64)) (slotIsStandIn 4), Nothing)
        -- [ASSET-ID] NEG each: the internal filter keeps the asset id. The strip-off NEG + gate mocks follow the class loop.
        , ("AS1 inventory fetch asset_id (LLSD uuid + UUID string): ZEROED in its form, LINK target a stand-in, record KEPT"
          , idForms iAssA ++ idForms iAssB, one (respOf uInv) (\(_, b) -> invOk (LLSDS.deserialize b))
          , Just (intHttp ctLlsd bInv))
        , ("AS2 EQ BulkUpdateInventory AssetID: ZEROED, event KEPT", idForms iAssC
          , one (eqgOf "BulkUpdateInventory") (nullUnder "AssetID"), Just (intEqg "BulkUpdateInventory" eBulkInv))
        , ("AS3 upload reply new_asset (LLSD HTTP): ZEROED", idForms iNewA
          , one (respOf uUpl) (\(_, b) -> nullUnder "new_asset" (LLSDS.deserialize b)), Just (intHttp ctLlsd bUpl))
        , ("AS4 landmark fetch URL (?landmark_id=): value TOKENED (txt%23N), request KEPT", idForms iLm
          , one lmReqs lmOk, Just (BS8.pack (snd (P.filterHttpUrl st0 uLm))))
        , ("AS5 inventory fetch shadow_id (an item without full rights): ZEROED, item KEPT", idForms iShadow
          , one (respOf uShad) (\(_, b) -> nullUnder "shadow_id" (LLSDS.deserialize b)), Just (intHttp ctLlsd bShad))
        , ("AS6 inventory fetch thumbnail_id (a folder, an item, a link): ZEROED, all three KEPT", idForms iThumb
          , one (respOf uThumb) (\(_, b) -> nullUnder "thumbnail_id" (LLSDS.deserialize b)), Just (intHttp ctLlsd bThumb)) ]
  forM_ (zip [1 :: Int ..] classes) $ \(k, (lbl, names, formOk, mInt)) -> do
    let searched = if neg then fromMaybe allBytes mInt else allBytes
        absent = not (any (`BS.isInfixOf` searched) names)
    check ("P" ++ show k ++ " " ++ lbl) formOk
    check ("P" ++ show k ++ "   name in no output file") absent
    case mInt of
      Nothing -> pure ()
      Just io -> check ("P" ++ show k ++ "   NEG: the same input through the INTERNAL filter keeps it clear (NEG FIRED)")
                       (any (`BS.isInfixOf` io) names)
  -- scope checks (they also show the leak search can see an id in these records)
  check "B2s RegionHandshake CacheID (a region id, not a person) is NOT learned: still clear in the writer's file"
    (any (`BS.isInfixOf` allBytes) (idForms iCache))
  check "B1s a UUID map key that no list names (materials): a stand-in in the writer's file; witness: the internal filter keeps it"
    (not (any (`BS.isInfixOf` allBytes) (idForms iMat)) && idText False iMat `BS.isInfixOf` intEqg "GenericMessage" eMatKeys)
  let stable = [ s | P.CREqg _ _ en b <- recs, en `elem` ["TeleportLocal", "TeleportFailed"]
                   , Right (LLSDMap mp) <- [decodeEqg b], LLSDString s <- Map.elems mp ]
  check "T1 one name planted twice -> the same txt#N token both times"
    (case stable of { [a, b] -> a == b && "txt#" `isPrefixOf` a; _ -> False })
  check "T2 the writer issued tokens (the release walk ran: no txt# anywhere = the internal filter)"
    ("txt#" `BS.isInfixOf` allBytes)
  -- [EQ-ALLOW] A3: every allowed name came through (the plants above + one plant per remaining name + both
  -- child-record names); guards against an allow-list that drops what replay needs
  let missing = [ n | n <- allowTop ++ [childName, legacyName], null (eqgOf (BS8.pack n)) ]
  check ("A3 every allowed EQ event name is KEPT (" ++ show (length allowTop + 2) ++ " names)"
         ++ (if null missing then "" else " -- missing " ++ show missing)) (null missing && not (null allowTop))
  -- R2s: a number that is given out for a record that is not written would be missing in the file, and the hole would tell where
  -- the record stood. NEG: the internal filter, which writes the record, learns from it.
  check "R2s the dropped AvatarPropertiesReply teaches nothing; NEG: the internal filter learns its ids (NEG FIRED)"
    (P.psLearned (fst (P.filterUdpRelease st0 pProfile)) == 0 && P.psLearned (fst (P.filterUdp st0 pProfile)) > 0)
  let shown    = map standInsOf recs
      firstGap = take 1 [ (n, x) | (n, x) <- zip [0 :: Int ..] shown, not (numbersInOrder (take (n + 1) shown)) ]
  check ("R2t in the written file the numbers of the stand-ins stand in order, none is missing (" ++ show (length (nub (concat shown))) ++ " in "
         ++ show (length recs) ++ " records)" ++ concat [ "; first gap at record " ++ show n ++ ": " ++ show (take 6 x) | (n, x) <- firstGap ])
    (neg || null firstGap && length (nub (concat shown)) > 8)
  -- [SIDECAR-PATH] SP1: the .meshfetch.jsonl header has a fixed word for the capture. The selftest's capture is named
  -- plants.nrpcap and sits in a folder named capture_release_selftest: neither name is in any file of the recording.
  let meshB = case drop 2 files of { (m : _) -> m; [] -> BS.empty }
      ownNames = ["plants.nrpcap", "capture_release_selftest"]
  check "SP1 .meshfetch.jsonl header: \"capture\" is a fixed word; no file of the recording has its own name or its folder's in it"
    ("\"capture\":\"recording\"" `BS.isInfixOf` meshB && not (or [ n `BS.isInfixOf` f | n <- ownNames, f <- files ]))
  check "SP1   NEG witness: the path has both names (NEG FIRED)"
    (all (`BS.isInfixOf` BS8.pack path) ownNames)
  -- TP1 / TP2 witness: the search sees the id in the message as the server sent it, and the same bytes under a number that
  -- the table doesn't have are not written at all
  let relUdp p = snd (P.filterUdpRelease st0 p)
  check "TP1   witness: the message as it came has both ids clear; under an unlisted number it is not written"
    (any (`BS.isInfixOf` pTpFinish) (idForms iTpF) && idText False iSeedL `BS.isInfixOf` pTpFinish && relUdp pTpFinishNL == Nothing)
  check "TP2   witness: the message as it came has the id clear; under an unlisted number it is not written"
    (any (`BS.isInfixOf` pTpLocal) (idForms iTpL) && relUdp pTpLocalNL == Nothing)
  -- The internal filter learns the recorder's ids from these two alone: nothing before them has taught it
  let ownOut p = fromMaybe BS.empty (snd (P.filterUdp st0 p))
      clearIn p = [ i | i <- [iAgent, iSess], i `BS.isInfixOf` p ]
  check "G9i   ParcelDwellRequest alone: agent and session id are stand-ins in the internal filter; NEG: as it came it has both (NEG FIRED)"
    (null (clearIn (ownOut pLandQ)) && BS.length (ownOut pLandQ) == BS.length pLandQ && clearIn pLandQ == [iAgent, iSess])
  check "G10i  ParcelDwellReply alone: the agent id is a stand-in in the internal filter; NEG: as it came it has it (NEG FIRED)"
    (null (clearIn (ownOut pLandR)) && BS.length (ownOut pLandR) == BS.length pLandR && clearIn pLandR == [iAgent])
  -- [ASSET-ID] scope: a LINK's asset_id is its target ITEM id, not zeroed but the item's stand-in
  check "AS1s a LINK's asset_id (type 24, its target item id) is a stand-in, not null; NEG: the internal filter keeps it (NEG FIRED)"
    (let ids f = either (const []) (valsUnder "asset_id") (LLSDS.deserialize (snd (f st0 ctLlsd bInv)))
         here  = [ b | LLSDUUID (LLUUID b) <- ids P.filterHttpBodyRelease ]
     in any (BS.isPrefixOf (BS.take 10 (P.standInBytes 0))) here && iLinkT `notElem` here && uuidV iLinkT `elem` ids P.filterHttpBody
        && (neg || not (any (`BS.isInfixOf` allBytes) (idForms iLinkT))))
  -- [ASSET-ID] strip-off NEG: the SAME release filter with an empty asset-key list (only the zeroing is off)
  -- keeps each id clear UNDER its asset key (the mechanism's witness), and each POS form check FAILS on that
  -- output (the gate mock: a broken zeroing would be caught). Holds in both runs, like the TP witnesses.
  let offInv = snd (P.filterHttpBodyReleaseWith (P.ReleaseRules [] False) st0 ctLlsd bInv)
      offUpl = snd (P.filterHttpBodyReleaseWith (P.ReleaseRules [] False) st0 ctLlsd bUpl)
      offEq  = snd (P.filterEqgReleaseWith (P.ReleaseRules [] False) st0 "BulkUpdateInventory" eBulkInv)
      under k e x = case e of { Right v -> x `elem` valsUnder k v; Left _ -> False }
  check "AS1   strip-off NEG: both asset ids clear under asset_id (NEG FIRED); gate mock: the AS1 check FAILS on it"
    (under "asset_id" (LLSDS.deserialize offInv) (uuidV iAssA)
     && under "asset_id" (LLSDS.deserialize offInv) (str (idText False iAssB))
     && not (invOk (LLSDS.deserialize offInv)))
  check "AS2   strip-off NEG: the AssetID clear under AssetID (NEG FIRED); gate mock: the AS2 check FAILS on it"
    (under "AssetID" (Right offEq) (uuidV iAssC) && not (nullUnder "AssetID" (Right offEq)))
  check "AS3   strip-off NEG: new_asset clear (NEG FIRED); gate mock: the AS3 check FAILS on it"
    (under "new_asset" (LLSDS.deserialize offUpl) (uuidV iNewA) && not (nullUnder "new_asset" (LLSDS.deserialize offUpl)))
  check "AS4   gate mock: the AS4 check FAILS on the internal URL filter's output (the id clear in it)"
    (let u = BS8.pack (snd (P.filterHttpUrl st0 uLm)) in not (lmOk u) && idText False iLm `BS.isInfixOf` u)
  check "AS5   strip-off NEG: shadow_id clear (NEG FIRED); gate mock: the AS5 check FAILS on it"
    (let off = LLSDS.deserialize (snd (P.filterHttpBodyReleaseWith (P.ReleaseRules [] False) st0 ctLlsd bShad))
     in under "shadow_id" off (uuidV iShadow) && not (nullUnder "shadow_id" off))
  check "AS6   strip-off NEG: thumbnail_id clear (NEG FIRED); gate mock: the AS6 check FAILS on it"
    (let off = LLSDS.deserialize (snd (P.filterHttpBodyReleaseWith (P.ReleaseRules [] False) st0 ctLlsd bThumb))
     in under "thumbnail_id" off (uuidV iThumb) && not (nullUnder "thumbnail_id" off))
  -- the recorder's own id in an event that can be the first record of a recording started mid-session
  check "AD1 EstablishAgentCommunication agent-id (a hyphen), seen first here: a stand-in, and LEARNED for all later records"
    (let iDash = BS.reverse iAssC
         (stD, out) = P.filterEqgRelease st0 "EstablishAgentCommunication" (LLSDMap (Map.fromList [("agent-id", uuidV iDash)]))
     in standInUnder "agent-id" (Right out) && maybe False (not . (iDash `BS.isInfixOf`)) 
          (snd (P.filterUdpRelease stD (datagram frm (objHdr <> objectDataBlock iDash 9 "" "" (BS.replicate 16 0) fill)))))
  check "K0  planted ids, words, a binary and a content type that no list names: in no output file, raw bytes"
    (not (any (`BS.isInfixOf` allBytes) (concatMap (idForms . kId kp) kOffList ++ map (kWord kp) [0 .. 7] ++ ["Planted"])))
  check "K0s the listed ids of the same records stand in the file as they are"
    (all (\i -> any (`BS.isInfixOf` allBytes) (idForms (kId kp i))) [4, 5, 8, 13, 15])
  keepListRows check kp
  hIds <- generate (vectorOf 24 genId)
  whoseRows check (hIds !!)
  numberRows check (hIds !!)
  lookRows check
  check "AS0 the release filter counts what it zeroes: 2 on the AS1 body (link kept), 0 with the strip off"
    (P.psAssetIdsZeroed (fst (P.filterHttpBodyRelease st0 ctLlsd bInv)) == 2
     && P.psAssetIdsZeroed (fst (P.filterHttpBodyReleaseWith (P.ReleaseRules [] False) st0 ctLlsd bInv)) == 0)
  removeOutputs path

  -- ============================================================
  -- S: synthetic sessions
  -- ============================================================
  sess <- generate (vectorOf nSess (resize 30 genSession))
  leakRef <- newIORef ([] :: [String])
  hdrBad <- newIORef (0 :: Int)
  bakeN <- newIORef (0 :: Int)
  bakeBad <- newIORef (0 :: Int)
  numBad <- newIORef (0 :: Int)
  gapBad <- newIORef (0 :: Int)
  let spath = root </> "sess.nrpcap"
  forM_ (zip [1 :: Int ..] sess) $ \(k, s) -> do
    removeOutputs spath
    setEnv "OPENGIRL_NETCAPTURE_PATH" spath
    NC.initCaptureFromEnv
    forM_ (concatMap (render realView) (sEvents s)) $ \c -> case c of
      CFrame n -> NC.captureFrameMarker n
      CRecv p  -> NC.captureUdpRecv p
      CSend p  -> NC.captureUdpSend p
      CEqg n b -> NC.captureEqgEvent n b
      CHttp url rb st ct body -> do
        rid <- NC.captureHttpReqAlloc "GET" url rb
        NC.captureHttpResp rid st ct body
    NC.closeCaptureSingleton
    fs <- readOutputs spath
    let lk = leaks s (BS.concat fs)
    unless (null lk) $ modifyIORef' leakRef (("session " ++ show k ++ ": " ++ show lk) :)
    case P.parseCapture (head fs) of
      Left _ -> modifyIORef' hdrBad (+ 1)
      Right (h, rs) -> do
        when (BS.length h < 26 || BS.index h 24 /= 1 || even (BS.index h 25)) $ modifyIORef' hdrBad (+ 1)
        let urls = Map.fromList [ (rid, u) | P.CRHttpReq _ _ _ rid u _ <- rs ]
            bakes = [ (ct, b) | P.CRHttpResp _ _ _ rid ct b <- rs
                              , maybe False ("bake.example.invalid" `BS.isInfixOf`) (Map.lookup rid urls) ]
        modifyIORef' bakeN (+ length bakes)
        let given t = nub (sort [ packetNumber p | P.CRUdp t' _ _ p <- rs, t' == t ])
        modifyIORef' numBad (+ length [ () | t <- [0, 1], given t /= [1 .. length (given t)] ])
        unless (numbersInOrder (map standInsOf rs)) $ modifyIORef' gapBad (+ 1)
        modifyIORef' bakeBad (+ length [ () | (ct, b) <- bakes
                                            , not ("x-bg-sealed=1" `BS.isInfixOf` ct) || BS.null b ])
  removeOutputs spath
  lks <- readIORef leakRef
  check ("S1 " ++ show nSess ++ " synthetic sessions: no name / chat / IM / agent-id byte in any output file"
         ++ (if null lks then "" else " -- " ++ take 400 (show (reverse lks)))) (null lks && nSess > 0)
  hb <- readIORef hdrBad
  check ("S2 every session capture parses, byte 24 = 1, seal bit0 set (" ++ show hb ++ " bad)") (hb == 0)
  bn <- readIORef bakeN
  bb <- readIORef bakeBad
  check ("S3 every bake body sealed and not empty (" ++ show bn ++ " bodies, " ++ show bb ++ " bad)") (bn > 0 && bb == 0)
  nb <- readIORef numBad
  check ("S4 the recorder numbers what it writes 1, 2, 3 ..., each way for itself (" ++ show nb ++ " bad)") (nb == 0)
  gb <- readIORef gapBad
  check ("S5 the numbers of the stand-ins stand in every session's file in order, none is missing (" ++ show gb ++ " bad)") (gb == 0)

  -- ============================================================
  np <- readIORef passed
  fl <- readIORef failed
  let total = np + length fl
  if null fl
    then putStrLn ("CAPTURE-RELEASE-SELFTEST PASS " ++ show np ++ "/" ++ show total) >> exitSuccess
    else do
      putStrLn ("CAPTURE-RELEASE-SELFTEST FAIL " ++ show (length fl) ++ " of " ++ show total
                ++ (if neg then " (NEG run: expected)" else ""))
      exitFailure

