{-# LANGUAGE OverloadedStrings #-}
-- | LLSD serialization — XML, binary, and notation formats.
-- Exact behavioral match of Firestorm's llsdserialize.h/cpp.
module LLCommon.LLSDSerialize
  ( -- * Format enum
    LLSDFormat(..)

    -- * Unified serialize/deserialize
  , serialize
  , deserialize

    -- * Format-specific
  , serializeXML, deserializeXML
  , serializeBinary, deserializeBinary, deserializeBinaryConsumed, deserializeBinaryConsumedStrict
  , serializeNotation, deserializeNotation

    -- * Headers
  , xmlHeader, binaryHeader, notationHeader
  ) where

import LLCommon.LLSD
import LLCommon.UUID (LLUUID(..), nullUUID, uuidToString, uuidFromString, isNull)
import qualified LLCommon.UUID as UUID

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import Data.ByteString (ByteString)
import Data.ByteString.Builder (Builder)
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Base64 as B64
-- R2-02: LLSD strings/URIs/keys are UTF-8 on the wire; use TE.* (not BS8.*,
-- which Latin-1-truncates non-ASCII both directions). Binary length-prefixes
-- already use BS.length of the encoded bytes, so the UTF-8 byte count is
-- automatically correct.
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Binary.Get (Get, runGetOrFail, getWord8, getWord32be, getInt32be, getDoublebe, getByteString)
import Data.Binary.Put (Put, runPut, putWord8, putWord32be, putInt32be, putDoublebe, putByteString)
import qualified Data.Map.Strict as Map
import qualified Data.Vector as V
import Data.Word ()
-- Data.Int not needed directly (Int32 comes through LLSD module)
import Data.Bits (shiftR, (.&.))
import Data.Char (chr, ord, intToDigit, digitToInt, isHexDigit, isSpace)
import Data.List (intercalate)
import Data.Maybe (fromMaybe)
-- Data.Binary.Get/Put already handle IEEE 754 doubles via getDoublebe/putDoublebe
-- BUG-A6-014: real ISO 8601 date formatting for LLSDDate XML/notation output.
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Time.Format (formatTime, defaultTimeLocale)

-- ============================================================
-- Format enum
-- ============================================================

data LLSDFormat = FormatXML | FormatBinary | FormatNotation
  deriving (Eq, Show)

-- ============================================================
-- Headers
-- ============================================================

xmlHeader :: ByteString
xmlHeader = "<? LLSD/XML ?>\n"

binaryHeader :: ByteString
binaryHeader = "<?llsd/binary?>\n"

notationHeader :: ByteString
notationHeader = "<?llsd/notation?>\n"

-- ============================================================
-- Unified API
-- ============================================================

serialize :: LLSDFormat -> LLSD -> ByteString
serialize FormatXML      = serializeXML
serialize FormatBinary   = serializeBinary
serialize FormatNotation = serializeNotation

deserialize :: ByteString -> Either String LLSD
deserialize bs
  | BS.null bs = Left "Empty input"
  -- New standard headers (match LL C++ format)
  | BS.isPrefixOf "<?llsd/binary?>" bs =
      deserializeBinary (dropHeader bs)
  | BS.isPrefixOf "<?llsd/notation?>" bs =
      deserializeNotation (dropHeader bs)
  -- Legacy headers (old format with spaces/caps)
  | BS.isPrefixOf "<? LLSD/Binary ?>" bs =
      deserializeBinary (dropHeader bs)
  | BS.isPrefixOf "<? LLSD/XML ?>" bs =
      deserializeXML (dropHeader bs)
  | BS.isPrefixOf "<? llsd/notation ?>" bs =
      deserializeNotation (dropHeader bs)
  | BS8.head bs == '<' = deserializeXML bs  -- XML without header
  -- R2-13: headerless non-XML data → notation (the documented default). The old
  -- raw-binary lead-byte heuristic ([ { ! i r u 1 0 b d) MISROUTED headerless
  -- notation to the binary deserializer — every one of those bytes is ALSO a
  -- valid notation lead token, so "[i1,i2]" was rejected and "i1234" silently
  -- decoded to a garbage integer. Raw headerless binary is not an SL pattern
  -- (binary LLSD always carries the <?llsd/binary?> header, handled above; the
  -- mesh path calls deserializeBinary directly), so ambiguous-lead-byte
  -- payloads are notation.
  | otherwise = deserializeNotation bs      -- default to notation
  where
    dropHeader b = BS.drop 1 $ BS8.dropWhile (/= '\n') b

-- ============================================================
-- XML Serialization
-- ============================================================

serializeXML :: LLSD -> ByteString
serializeXML val = TE.encodeUtf8 $ T.pack $
  "<llsd>\n" ++ xmlElement val ++ "</llsd>\n"

xmlElement :: LLSD -> String
xmlElement LLSDUndefined   = "<undef />\n"
xmlElement (LLSDBool b)    = "<boolean>" ++ (if b then "true" else "false") ++ "</boolean>\n"
xmlElement (LLSDInteger i) = "<integer>" ++ show i ++ "</integer>\n"
xmlElement (LLSDReal r)    = "<real>" ++ showRealXML r ++ "</real>\n"
xmlElement (LLSDString s)
  | null s    = "<string />\n"
  | otherwise = "<string>" ++ xmlEscape s ++ "</string>\n"
xmlElement (LLSDUUID u)
  | UUID.isNull u = "<uuid />\n"
  | otherwise = "<uuid>" ++ uuidToString u ++ "</uuid>\n"
xmlElement (LLSDDate (LLDate d))  = "<date>" ++ showDate' d ++ "</date>\n"
xmlElement (LLSDURI u)     = "<uri>" ++ xmlEscape u ++ "</uri>\n"
xmlElement (LLSDBinary b)
  | BS.null b = "<binary />\n"
  | otherwise = "<binary encoding=\"base64\">" ++
                BS8.unpack (B64.encode b) ++ "</binary>\n"
xmlElement (LLSDMap m)
  | Map.null m = "<map />\n"
  | otherwise  = "<map>\n" ++
                 concatMap (\(k,v) -> "<key>" ++ xmlEscape k ++ "</key>\n" ++ xmlElement v)
                           (Map.toAscList m) ++
                 "</map>\n"
xmlElement (LLSDArray a)
  | V.null a  = "<array />\n"
  | otherwise = "<array>\n" ++
                concatMap xmlElement (V.toList a) ++
                "</array>\n"

-- | XML character escaping.
xmlEscape :: String -> String
xmlEscape = concatMap esc
  where
    esc '<'  = "&lt;"
    esc '>'  = "&gt;"
    esc '&'  = "&amp;"
    esc '\'' = "&apos;"
    esc '"'  = "&quot;"
    esc c
      | ord c < 0x20 && c /= '\t' && c /= '\n' && c /= '\r' = "?"
      | otherwise = [c]

showRealXML :: Double -> String
showRealXML r
  | isNaN r = "nan"
  | isInfinite r = if r > 0 then "inf" else "-inf"
  | otherwise = show r

-- | BUG-A6-014: render a POSIX-seconds-since-epoch Double as an
-- ISO 8601 UTC timestamp matching Firestorm LLDate::asISO8601String.
-- @%Q@ produces fractional seconds with a leading decimal point when
-- non-zero, empty otherwise — both forms are LLSD-spec valid.
-- Prior implementation ignored the input and always emitted the epoch
-- string, so every <date> element on the wire was bogus.
showDate' :: Double -> String
showDate' 0.0 = ""
showDate' s   = formatTime defaultTimeLocale
                           "%Y-%m-%dT%H:%M:%S%QZ"
                           (posixSecondsToUTCTime (realToFrac s))

-- ============================================================
-- XML Deserialization (simple recursive descent)
-- ============================================================

deserializeXML :: ByteString -> Either String LLSD
deserializeXML bs = case parseXMLElement (T.unpack (TE.decodeUtf8With lenientDecode (BS8.strip bs))) of
  Just (val, _) -> Right val
  Nothing -> Left "XML parse error"

-- | Simple recursive XML parser. Skips whitespace, handles self-closing tags.
parseXMLElement :: String -> Maybe (LLSD, String)
parseXMLElement = parseXMLElementAt 0

-- | [LLSD-DEPTH]: @d@ is the map/array nesting depth so far; a map or
-- array that would go past 'maxLLSDDepth' fails the parse.
parseXMLElementAt :: Int -> String -> Maybe (LLSD, String)
parseXMLElementAt d s = case dropWhile isSpace s of
  '<':'l':'l':'s':'d':'>':rest ->
    case parseXMLElementAt d (dropWhile isSpace rest) of
      Just (val, rest2) -> case dropTag "llsd" (dropWhile isSpace rest2) of
        Just rest3 -> Just (val, rest3)
        Nothing -> Just (val, rest2)
      Nothing -> Nothing
  '<':'u':'n':'d':'e':'f':rest
    | selfClosing rest -> Just (LLSDUndefined, dropSelfClose rest)
  '<':'b':'o':'o':'l':'e':'a':'n':'>':rest ->
    let (content, rest2) = breakClose "boolean" rest
    in Just (LLSDBool (content `elem` ["true", "1"]), rest2)
  '<':'i':'n':'t':'e':'g':'e':'r':'>':rest ->
    let (content, rest2) = breakClose "integer" rest
    in case reads content of
      [(i, "")] -> Just (LLSDInteger i, rest2)
      _ -> Just (LLSDInteger 0, rest2)
  '<':'r':'e':'a':'l':'>':rest ->
    let (content, rest2) = breakClose "real" rest
    in Just (LLSDReal (parseRealStr content), rest2)
  '<':'s':'t':'r':'i':'n':'g':rest
    | selfClosing rest -> Just (LLSDString "", dropSelfClose rest)
    | take 1 rest == ">" ->
        let (content, rest2) = breakClose "string" (tail rest)
        in Just (LLSDString (xmlUnescape content), rest2)
  '<':'u':'u':'i':'d':rest
    | selfClosing rest -> Just (LLSDUUID nullUUID, dropSelfClose rest)
    | take 1 rest == ">" ->
        let (content, rest2) = breakClose "uuid" (tail rest)
            uuid = fromMaybe nullUUID (uuidFromString content)
        in Just (LLSDUUID uuid, rest2)
  '<':'d':'a':'t':'e':'>':rest ->
    let (_content, rest2) = breakClose "date" rest
    in Just (LLSDDate (LLDate 0.0), rest2)  -- TODO: parse ISO-8601
  '<':'u':'r':'i':'>':rest ->
    let (content, rest2) = breakClose "uri" rest
    in Just (LLSDURI (xmlUnescape content), rest2)
  '<':'b':'i':'n':'a':'r':'y':rest
    | selfClosing rest -> Just (LLSDBinary BS.empty, dropSelfClose rest)
    | otherwise ->
        let rest2 = drop 1 $ dropWhile (/= '>') rest  -- skip attributes
            (content, rest3) = breakClose "binary" rest2
            decoded = case B64.decode (BS8.pack (filter (not . isSpace) content)) of
              Right b -> b
              Left _  -> BS.empty
        in Just (LLSDBinary decoded, rest3)
  '<':'m':'a':'p':rest
    | selfClosing rest -> Just (LLSDMap Map.empty, dropSelfClose rest)
    | d >= maxLLSDDepth -> Nothing
    | take 1 rest == ">" -> parseMapEntries (d + 1) (tail rest) Map.empty
  '<':'a':'r':'r':'a':'y':rest
    | selfClosing rest -> Just (LLSDArray V.empty, dropSelfClose rest)
    | d >= maxLLSDDepth -> Nothing
    | take 1 rest == ">" -> parseArrayEntries (d + 1) (tail rest) []
  _ -> Nothing

parseMapEntries :: Int -> String -> Map.Map String LLSD -> Maybe (LLSD, String)
parseMapEntries d s m = case dropWhile isSpace s of
  '<':'/':'m':'a':'p':'>':rest -> Just (LLSDMap m, rest)
  '<':'k':'e':'y':'>':rest ->
    let (key, rest2) = breakClose "key" rest
    -- R2-31: unescape the key — the serializer xmlEscapes it (and the value/URI
    -- parse paths unescape), so a key like "a&b" round-tripped as "a&amp;b" and
    -- a later mapGet "a&b" missed.
    in case parseXMLElementAt d (dropWhile isSpace rest2) of
      Just (val, rest3) -> parseMapEntries d rest3 (Map.insert (xmlUnescape key) val m)
      Nothing -> Nothing
  _ -> Nothing

parseArrayEntries :: Int -> String -> [LLSD] -> Maybe (LLSD, String)
parseArrayEntries d s acc = case dropWhile isSpace s of
  '<':'/':'a':'r':'r':'a':'y':'>':rest -> Just (LLSDArray (V.fromList (reverse acc)), rest)
  _ -> case parseXMLElementAt d (dropWhile isSpace s) of
    Just (val, rest) -> parseArrayEntries d rest (val : acc)
    Nothing -> Nothing

-- XML helper: check if tag is self-closing (" />" or "/>")
selfClosing :: String -> Bool
selfClosing (' ':'/':'>':_) = True
selfClosing ('/':'>':_) = True
selfClosing _ = False

dropSelfClose :: String -> String
dropSelfClose (' ':'/':'>':r) = r
dropSelfClose ('/':'>':r) = r
dropSelfClose r = r

-- Break at </tag>
breakClose :: String -> String -> (String, String)
breakClose tag s = go "" s
  where
    closeTag = "</" ++ tag ++ ">"
    closeLen = length closeTag
    go acc [] = (reverse acc, [])
    go acc rest
      | take closeLen rest == closeTag = (reverse acc, drop closeLen rest)
      | otherwise = go (head rest : acc) (tail rest)

-- Drop </tag>
dropTag :: String -> String -> Maybe String
dropTag tag s = case s of
  '<':'/':rest
    | take (length tag) rest == tag ->
        let rest2 = drop (length tag) rest
        in case rest2 of
          '>':r -> Just r
          _ -> Nothing
  _ -> Nothing

-- | XML unescape
xmlUnescape :: String -> String
xmlUnescape [] = []
xmlUnescape ('&':'l':'t':';':rest) = '<' : xmlUnescape rest
xmlUnescape ('&':'g':'t':';':rest) = '>' : xmlUnescape rest
xmlUnescape ('&':'a':'m':'p':';':rest) = '&' : xmlUnescape rest
xmlUnescape ('&':'a':'p':'o':'s':';':rest) = '\'' : xmlUnescape rest
xmlUnescape ('&':'q':'u':'o':'t':';':rest) = '"' : xmlUnescape rest
xmlUnescape (c:rest) = c : xmlUnescape rest

parseRealStr :: String -> Double
parseRealStr "nan" = 0.0/0.0
parseRealStr "inf" = 1.0/0.0
parseRealStr "-inf" = -1.0/0.0
parseRealStr s = case reads s of
  [(v, "")] -> v
  _ -> 0.0

-- ============================================================
-- Binary Serialization
-- ============================================================

serializeBinary :: LLSD -> ByteString
serializeBinary val =
  BS.append binaryHeader (BL.toStrict (runPut (putBinaryLLSD val)))

putBinaryLLSD :: LLSD -> Put
putBinaryLLSD LLSDUndefined = putWord8 0x21  -- '!'
putBinaryLLSD (LLSDBool True)  = putWord8 0x31  -- '1'
putBinaryLLSD (LLSDBool False) = putWord8 0x30  -- '0'
putBinaryLLSD (LLSDInteger i) = do
  putWord8 0x69  -- 'i'
  putInt32be i   -- network byte order
putBinaryLLSD (LLSDReal r) = do
  putWord8 0x72  -- 'r'
  putDoublebe r  -- network byte order
putBinaryLLSD (LLSDString s) = do
  putWord8 0x73  -- 's'
  let bs = TE.encodeUtf8 (T.pack s)
  putWord32be (fromIntegral (BS.length bs))
  putByteString bs
putBinaryLLSD (LLSDUUID (LLUUID bs)) = do
  putWord8 0x75  -- 'u'
  putByteString bs  -- 16 raw bytes
putBinaryLLSD (LLSDDate (LLDate d)) = do
  putWord8 0x64  -- 'd'
  -- BUG REPLICATION: Date uses HOST byte order (little-endian on x86), NOT network order.
  -- This matches the C++ bug where dates are written without ll_htond.
  putDateHostOrder d
putBinaryLLSD (LLSDURI u) = do
  putWord8 0x6C  -- 'l'
  let bs = TE.encodeUtf8 (T.pack u)
  putWord32be (fromIntegral (BS.length bs))
  putByteString bs
putBinaryLLSD (LLSDBinary b) = do
  putWord8 0x62  -- 'b'
  putWord32be (fromIntegral (BS.length b))
  putByteString b
putBinaryLLSD (LLSDMap m) = do
  putWord8 0x7B  -- '{'
  putWord32be (fromIntegral (Map.size m))
  mapM_ (\(k, v) -> do
    putWord8 0x6B  -- 'k'
    let kbs = TE.encodeUtf8 (T.pack k)
    putWord32be (fromIntegral (BS.length kbs))
    putByteString kbs
    putBinaryLLSD v
    ) (Map.toAscList m)
  putWord8 0x7D  -- '}'
putBinaryLLSD (LLSDArray a) = do
  putWord8 0x5B  -- '['
  putWord32be (fromIntegral (V.length a))
  V.mapM_ putBinaryLLSD a
  putWord8 0x5D  -- ']'

-- | Write F64 in host byte order (little-endian on x86).
-- This replicates the C++ Date serialization bug.
putDateHostOrder :: Double -> Put
putDateHostOrder d = putByteString (BL.toStrict (runPut (putDoubleLE d)))
  where
    -- Little-endian double: reverse the big-endian bytes
    putDoubleLE x = do
      let beBytes = BL.toStrict (runPut (putDoublebe x))
      putByteString (BS.reverse beBytes)

-- ============================================================
-- Binary Deserialization
-- ============================================================

-- | BUG-A5-005: bound LLSD-binary-deserializer length fields against
-- hostile sim DoS. The deserializer reads 4-byte length-prefixes from the
-- wire for strings / URIs / binaries / map-entry-counts / array-counts and
-- passed each directly to @getByteString@ / @mapM ... [1..count]@ without
-- a max-bound check. A hostile (or buggy) sim could send `len = 0xFFFFFFFF`
-- in a tiny payload and cause Haskell to attempt allocating up to 4 GB or
-- iterate 4 G times — DoS-equivalent process kill.
--
-- Caps chosen to be 100× the largest legitimate observed field size, so
-- legitimate traffic always fits but hostile blow-up is bounded:
-- - 16 MiB per byte-field (string/URI/binary)
-- - 1 M entries per collection (map/array)
maxBinaryFieldBytes :: Int
maxBinaryFieldBytes = 16 * 1024 * 1024

maxBinaryCollectionEntries :: Int
maxBinaryCollectionEntries = 1 * 1024 * 1024

-- | [LLSD-DEPTH]: the deepest map/array nesting any of the three
-- parsers accepts. The length and count caps above bound one level, this one bounds
-- the number of levels. Real SL documents nest a handful deep; the engine's own mesh
-- header probe stops at 64 (engine/mesh_decode.cpp:932), so 128 keeps every
-- document either side accepts today.
maxLLSDDepth :: Int
maxLLSDDepth = 128

checkBoundedLen :: String -> Int -> Int -> Get ()
checkBoundedLen kind n bound
  | n < 0 || n > bound = fail $ "BUG-A5-005: bounded-len check failed for "
                              ++ kind ++ ": got " ++ show n
                              ++ ", max " ++ show bound
  | otherwise = pure ()

deserializeBinary :: ByteString -> Either String LLSD
deserializeBinary bs = case runGetOrFail getBinaryLLSD (BL.fromStrict bs) of
  Left (_, _, err) -> Left err
  Right (_, _, val) -> Right val

-- | Like 'deserializeBinary' but also returns the exact number of bytes the
-- value consumed (from runGetOrFail). R2-23: the mesh header parser used to
-- recompute its size by re-walking the parsed value, which under-counts when
-- the binary map had DUPLICATE keys (Map.fromList silently drops dupes) —
-- shifting every LOD/skin block offset. The Get position is the ground truth.
deserializeBinaryConsumed :: ByteString -> Either String (LLSD, Int)
deserializeBinaryConsumed bs = case runGetOrFail getBinaryLLSD (BL.fromStrict bs) of
  Left (_, _, err) -> Left err
  Right (_, consumed, val) -> Right (val, fromIntegral consumed)

-- | Opt-in structural checks for protocol contexts requiring strict binary
-- framing. Existing mesh/global readers retain their compatibility behavior.
{-# INLINE deserializeBinaryConsumedStrict #-}
deserializeBinaryConsumedStrict :: ByteString -> Either String (LLSD, Int)
deserializeBinaryConsumedStrict bs =
  case runGetOrFail (getBinaryLLSDWith True) (BL.fromStrict bs) of
    Left (_, _, err) -> Left err
    Right (_, consumed, val) -> Right (val, fromIntegral consumed)

getBinaryLLSD :: Get LLSD
getBinaryLLSD = getBinaryLLSDWith False

getBinaryLLSDWith :: Bool -> Get LLSD
getBinaryLLSDWith strict = getBinaryLLSDAt strict 0

-- | @depth@ = map/array nesting so far ([LLSD-DEPTH]).
getBinaryLLSDAt :: Bool -> Int -> Get LLSD
getBinaryLLSDAt strict depth = do
  tag <- getWord8
  case tag of
    0x21 -> pure LLSDUndefined            -- '!'
    0x31 -> pure (LLSDBool True)           -- '1'
    0x30 -> pure (LLSDBool False)          -- '0'
    0x69 -> LLSDInteger <$> getInt32be     -- 'i'
    0x72 -> LLSDReal <$> getDoublebe       -- 'r'
    0x73 -> do                             -- 's'
      len <- getWord32be
      let n = fromIntegral len
      checkBoundedLen "LLSDString" n maxBinaryFieldBytes
      bs <- getByteString n
      pure (LLSDString (T.unpack (TE.decodeUtf8With lenientDecode bs)))
    0x75 -> do                             -- 'u'
      bs <- getByteString 16
      pure (LLSDUUID (LLUUID bs))
    0x64 -> do                             -- 'd' -- Date: host byte order (LE)
      bs <- getByteString 8
      let beBytes = BS.reverse bs  -- LE -> BE
      case runGetOrFail getDoublebe (BL.fromStrict beBytes) of
        Right (_, _, d) -> pure (LLSDDate (LLDate d))
        Left _ -> pure (LLSDDate (LLDate 0.0))
    0x6C -> do                             -- 'l' (URI)
      len <- getWord32be
      let n = fromIntegral len
      checkBoundedLen "LLSDURI" n maxBinaryFieldBytes
      bs <- getByteString n
      pure (LLSDURI (T.unpack (TE.decodeUtf8With lenientDecode bs)))
    0x62 -> do                             -- 'b' (binary)
      len <- getWord32be
      let n = fromIntegral len
      checkBoundedLen "LLSDBinary" n maxBinaryFieldBytes
      bs <- getByteString n
      pure (LLSDBinary bs)
    0x7B -> do                             -- '{' (map)
      checkDepth depth
      count <- getWord32be
      let nc = fromIntegral count
      checkBoundedLen "LLSDMap" nc maxBinaryCollectionEntries
      entries <- mapM (\_ -> do
        ktag <- getWord8
        if strict && ktag /= 0x6B then fail "LLSD map key tag" else pure ()
        klen <- getWord32be
        let kn = fromIntegral klen
        checkBoundedLen "LLSDMap.key" kn maxBinaryFieldBytes
        kbs <- getByteString kn
        val <- getBinaryLLSDAt strict (depth + 1)
        pure (T.unpack (TE.decodeUtf8With lenientDecode kbs), val)
        ) [1..count]
      end <- getWord8
      if strict && end /= 0x7D then fail "LLSD map terminator" else pure ()
      pure (LLSDMap (Map.fromList entries))
    0x5B -> do                             -- '[' (array)
      checkDepth depth
      count <- getWord32be
      let nc = fromIntegral count
      checkBoundedLen "LLSDArray" nc maxBinaryCollectionEntries
      vals <- mapM (const (getBinaryLLSDAt strict (depth + 1))) [1..count]
      end <- getWord8
      if strict && end /= 0x5D then fail "LLSD array terminator" else pure ()
      pure (LLSDArray (V.fromList vals))
    other -> fail $ "Unknown binary LLSD tag: " ++ show other
  where
    checkDepth dep
      | dep >= maxLLSDDepth = fail $ "LLSD nesting deeper than " ++ show maxLLSDDepth
      | otherwise = pure ()

-- ============================================================
-- Notation Serialization
-- ============================================================

serializeNotation :: LLSD -> ByteString
serializeNotation val =
  TE.encodeUtf8 $ T.pack $ BS8.unpack notationHeader ++ notationElement val

notationElement :: LLSD -> String
notationElement LLSDUndefined   = "!"
notationElement (LLSDBool b)    = if b then "true" else "false"
notationElement (LLSDInteger i) = "i" ++ show i
notationElement (LLSDReal r)    = "r" ++ showRealXML r
notationElement (LLSDString s)  = "'" ++ notationEscape s ++ "'"
notationElement (LLSDUUID u)    = "u" ++ uuidToString u
notationElement (LLSDDate d)    = "d\"" ++ showDate' (secondsSinceEpoch d) ++ "\""
notationElement (LLSDURI u)     = "l\"" ++ u ++ "\""
notationElement (LLSDBinary b)
  | BS.null b = "b64\"\""   -- R2-32: was b(0)"" which the parser couldn't read back
  | otherwise = "b64\"" ++ BS8.unpack (B64.encode b) ++ "\""
notationElement (LLSDMap m) =
  "{" ++ intercalate "," (map (\(k,v) -> "'" ++ notationEscape k ++ "':" ++ notationElement v)
                               (Map.toAscList m)) ++ "}"
notationElement (LLSDArray a) =
  "[" ++ intercalate "," (map notationElement (V.toList a)) ++ "]"

-- | Notation string escaping.
-- Single quote and backslash are escaped. Control chars use \xNN.
-- Bytes >= 0x80 use \xNN (ASCII-safe).
notationEscape :: String -> String
notationEscape = concatMap esc
  where
    esc '\'' = "\\'"
    esc '\\' = "\\\\"
    esc '\a' = "\\a"
    esc '\b' = "\\b"
    esc '\t' = "\\t"
    esc '\n' = "\\n"
    esc '\v' = "\\v"
    esc '\f' = "\\f"
    esc '\r' = "\\r"
    esc c
      | ord c < 0x20 = "\\x" ++ hexByte (ord c)
      | ord c == 0x7F = "\\x7f"
      | ord c > 0x7F = "\\x" ++ hexByte (ord c)
      | otherwise = [c]
    hexByte n = [intToDigit (n `shiftR` 4), intToDigit (n .&. 0xF)]

-- ============================================================
-- Notation Deserialization
-- ============================================================

deserializeNotation :: ByteString -> Either String LLSD
deserializeNotation bs = case parseNotation (T.unpack (TE.decodeUtf8With lenientDecode bs)) of
  Just (val, _) -> Right val
  Nothing -> Left "Notation parse error"

parseNotation :: String -> Maybe (LLSD, String)
parseNotation = parseNotationAt 0

-- | @d@ = map/array nesting so far ([LLSD-DEPTH]).
parseNotationAt :: Int -> String -> Maybe (LLSD, String)
parseNotationAt d s = case dropWhile isSpace s of
  '!' : rest -> Just (LLSDUndefined, rest)
  't':'r':'u':'e' : rest  -> Just (LLSDBool True, rest)
  'f':'a':'l':'s':'e' : rest -> Just (LLSDBool False, rest)
  'T' : rest -> Just (LLSDBool True, rest)
  'F' : rest -> Just (LLSDBool False, rest)
  '1' : rest -> Just (LLSDBool True, rest)
  '0' : rest -> Just (LLSDBool False, rest)
  'i' : rest -> case reads rest of
    [(i, r)] -> Just (LLSDInteger i, r)
    _ -> Nothing
  'r' : rest -> case reads rest of
    [(r, remaining)] -> Just (LLSDReal r, remaining)
    _ -> Nothing
  -- [NOTATION-LINEAR]: splitAt + a length check on the 36-char prefix: O(36).
  'u' : rest ->
    let (ustr, remaining) = splitAt 36 rest
    in if length ustr == 36
         then case uuidFromString ustr of
                Just u -> Just (LLSDUUID u, remaining)
                Nothing -> Nothing
         else Nothing
  '\'' : rest -> case parseNotationString '\'' rest of
    Just (str, remaining) -> Just (LLSDString str, remaining)
    Nothing -> Nothing
  '"' : rest -> case parseNotationString '"' rest of
    Just (str, remaining) -> Just (LLSDString str, remaining)
    Nothing -> Nothing
  'd' : '"' : rest ->
    let (_dateStr, remaining) = break (== '"') rest
    in case remaining of
      '"' : r -> Just (LLSDDate (LLDate 0.0), r)  -- TODO: parse date
      _ -> Nothing
  'l' : '"' : rest ->
    let (uriStr, remaining) = break (== '"') rest
    in case remaining of
      '"' : r -> Just (LLSDURI uriStr, r)
      _ -> Nothing
  'b' : '6' : '4' : '"' : rest ->
    let (b64Str, remaining) = break (== '"') rest
    in case remaining of
      '"' : r -> case B64.decode (BS8.pack b64Str) of
        Right decoded -> Just (LLSDBinary decoded, r)
        Left _ -> Just (LLSDBinary BS.empty, r)
      _ -> Nothing
  'b' : '1' : '6' : '"' : rest ->
    let (hexStr, remaining) = break (== '"') rest
    in case remaining of
      '"' : r -> Just (LLSDBinary (parseHexString hexStr), r)
      _ -> Nothing
  -- R2-32: legacy b(len)"rawbytes" form (general LL notation binary). Read the
  -- decimal length, then exactly that many bytes between the quotes — so a
  -- document using this form parses instead of failing the whole deserialize.
  'b' : '(' : rest ->
    let (lenStr, afterLen) = break (== ')') rest
    in case reads lenStr :: [(Int, String)] of
      -- [NOTATION-LINEAR]: take n first and check what came back.
      -- n is capped like the binary parser's byte fields.
      [(n, "")] -> case afterLen of
        ')' : '"' : rest2
          | n >= 0 && n <= maxBinaryFieldBytes ->
              let (raw, remaining) = splitAt n rest2
              in if length raw /= n then Nothing else case remaining of
                '"' : r -> Just (LLSDBinary (BS8.pack raw), r)
                _       -> Nothing
        _ -> Nothing
      _ -> Nothing
  '{' : rest
    | d >= maxLLSDDepth -> Nothing
    | otherwise -> parseNotationMap (d + 1) rest Map.empty
  '[' : rest
    | d >= maxLLSDDepth -> Nothing
    | otherwise -> parseNotationArray (d + 1) rest []
  _ -> Nothing

parseNotationMap :: Int -> String -> Map.Map String LLSD -> Maybe (LLSD, String)
parseNotationMap d s m = case dropWhile isSpace s of
  '}' : rest -> Just (LLSDMap m, rest)
  ',' : rest -> parseNotationMap d rest m  -- skip commas
  '\'' : rest -> case parseNotationString '\'' rest of
    Just (key, rest2) -> case dropWhile isSpace rest2 of
      ':' : rest3 -> case parseNotationAt d rest3 of
        Just (val, rest4) -> parseNotationMap d rest4 (Map.insert key val m)
        Nothing -> Nothing
      _ -> Nothing
    Nothing -> Nothing
  _ -> Nothing

parseNotationArray :: Int -> String -> [LLSD] -> Maybe (LLSD, String)
parseNotationArray d s acc = case dropWhile isSpace s of
  ']' : rest -> Just (LLSDArray (V.fromList (reverse acc)), rest)
  ',' : rest -> parseNotationArray d rest acc
  _ -> case parseNotationAt d s of
    Just (val, rest) -> parseNotationArray d rest (val : acc)
    Nothing -> Nothing

-- | Parse a delimited string with escape handling.
parseNotationString :: Char -> String -> Maybe (String, String)
parseNotationString delim = go []
  where
    go _acc [] = Nothing  -- unterminated
    go acc (c:cs)
      | c == delim = Just (reverse acc, cs)
      | c == '\\' = case cs of
          'a':r  -> go ('\a' : acc) r
          'b':r  -> go ('\b' : acc) r
          'f':r  -> go ('\f' : acc) r
          'n':r  -> go ('\n' : acc) r
          'r':r  -> go ('\r' : acc) r
          't':r  -> go ('\t' : acc) r
          'v':r  -> go ('\v' : acc) r
          'x':h1:h2:r
            | isHexDigit h1 && isHexDigit h2 ->
                go (chr (digitToInt h1 * 16 + digitToInt h2) : acc) r
          c2:r -> go (c2 : acc) r  -- literal escape
          [] -> Nothing
      | otherwise = go (c : acc) cs

-- | Parse hex string to bytes (pairs of hex chars). Stops at the first pair that is
-- not two hex digits, or at an odd trailing char.
-- [NOTATION-LINEAR]: the bytes are built once.
parseHexString :: String -> ByteString
parseHexString = BS.pack . go
  where
    go (h1:h2:rest)
      | isHexDigit h1 && isHexDigit h2 =
          fromIntegral (digitToInt h1 * 16 + digitToInt h2) : go rest
    go _ = []
