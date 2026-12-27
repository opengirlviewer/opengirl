{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE BangPatterns #-}
-- | Audio.Icy — Shoutcast\/Icecast in-band metadata (\"ICY\").
--
-- Clubs publish what is playing right now as ICY metadata on the audio stream
-- itself, not on a side channel. The client asks for it with the request
-- header @Icy-MetaData: 1@; a server that has it answers with @icy-metaint: N@
-- (plus the station headers @icy-name@, @icy-genre@, @icy-url@, @icy-br@) and
-- then INTERLEAVES metadata into the body: every @N@ bytes of audio there is
-- one length byte @L@ followed by @L*16@ bytes of NUL-padded text of the form
--
-- > StreamTitle='Artist - Track';StreamUrl='http://...';
--
-- Those interleaved bytes are NOT audio. Feeding them to the decoder corrupts
-- frames (audible glitch every ~N bytes), so they must be cut out of the byte
-- stream before it reaches mpg123 — which is what 'icyFeed' does.
--
-- Everything here is pure and total: the network side hands bytes in, gets
-- audio bytes and finished metadata blocks out. That is deliberate — it makes
-- the interleave logic testable against a captured stream with no sockets.
module Audio.Icy
  ( -- * Response headers
    IcyHeaders(..)
  , noIcyHeaders
  , icyHeadersFrom
    -- * De-interleaving the body
  , IcyDemux
  , newIcyDemux
  , icyMetaIntOf
  , icyFeed
    -- * Metadata block parsing
  , parseStreamTitle
  , parseMetaField
    -- * Text handling
  , decodeIcyText
  , sanitizeIcy
    -- * Wire encoding (worker -> viewer line protocol)
  , icyWireEncode
  , icyWireDecode
  , hexEncode
  , hexDecode
    -- * Commands (viewer -> worker line protocol)
  , workerLine
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import Data.Char (isDigit, isHexDigit, digitToInt, intToDigit, isControl)
import Data.Word (Word8)
import Data.Bits (shiftR, (.&.))

-- ── Response headers ───────────────────────────────────────────────────

-- | The station-level facts carried by the response headers. Missing values
-- stay empty\/-1 rather than becoming a guess, so the panel can tell
-- "the server did not say" from "the server said nothing is playing".
data IcyHeaders = IcyHeaders
  { icyMetaInt :: !Int      -- ^ audio bytes between metadata blocks; 0 = server sent none
  , icyName    :: !Text     -- ^ @icy-name@ — the station name
  , icyGenre   :: !Text     -- ^ @icy-genre@
  , icyUrl     :: !Text     -- ^ @icy-url@ — the station's home page
  , icyBitrate :: !Int      -- ^ @icy-br@ in kbps; -1 = unknown
  } deriving (Eq, Show)

-- | No metadata at all: what a plain HTTP file server answers with.
{-# INLINE noIcyHeaders #-}
noIcyHeaders :: IcyHeaders
noIcyHeaders = IcyHeaders 0 T.empty T.empty T.empty (-1)

-- | Read the ICY fields out of an already-lowercased header association list.
--
-- Both the Shoutcast @icy-@ and the older Icecast @ice-@ spellings are
-- accepted, because both are still in the wild on club streams.
{-# INLINE icyHeadersFrom #-}
icyHeadersFrom :: [(String, String)] -> IcyHeaders
icyHeadersFrom hdrs = IcyHeaders
  { icyMetaInt = maybe 0 id (firstInt ["icy-metaint", "ice-metaint"])
  , icyName    = firstText ["icy-name", "ice-name", "x-audiocast-name"]
  , icyGenre   = firstText ["icy-genre", "ice-genre", "x-audiocast-genre"]
  , icyUrl     = firstText ["icy-url", "ice-url", "x-audiocast-url"]
  , icyBitrate = maybe (-1) id (firstInt ["icy-br", "ice-bitrate", "icy-bitrate"])
  }
  where
    look k = lookup k hdrs
    firstText ks = case [ v | k <- ks, Just v <- [look k], not (null (trim v)) ] of
      (v:_) -> sanitizeIcy (decodeIcyText (BS8.pack v))
      []    -> T.empty
    firstInt ks = case [ n | k <- ks, Just v <- [look k], Just n <- [readDigits v] ] of
      (n:_) -> Just n
      []    -> Nothing
    trim = dropWhile (== ' ')

-- | Read a leading run of digits (after any spaces). Total: no @read@ crash on
-- a server that answers @icy-br: unknown@.
readDigits :: String -> Maybe Int
readDigits s = case span isDigit (dropWhile (== ' ') s) of
  ("", _) -> Nothing
  (ds, _) -> Just (foldl (\ !a c -> a * 10 + digitToInt c) 0 ds)

-- ── De-interleaving ────────────────────────────────────────────────────

-- | Where we are in the interleave cycle. A metadata block can straddle any
-- number of socket reads, so the position is carried across calls.
data IcyPhase
  = PhAudio !Int              -- ^ this many audio bytes still owed before the length byte
  | PhLen                     -- ^ the next byte is the block-length byte
  | PhMeta !Int !BS.ByteString -- ^ collecting a block: bytes still needed, bytes so far

-- | De-interleave state. Construct with 'newIcyDemux'.
data IcyDemux = IcyDemux !Int !IcyPhase

-- | Start de-interleaving a body whose server announced @icy-metaint: n@.
-- @n <= 0@ (no @icy-metaint@ header) gives a pass-through demux that never
-- copies and never removes a byte.
{-# INLINE newIcyDemux #-}
newIcyDemux :: Int -> IcyDemux
newIcyDemux n
  | n <= 0    = IcyDemux 0 (PhAudio 0)
  | otherwise = IcyDemux n (PhAudio n)

-- | The interval this demux is running at (0 = pass-through).
{-# INLINE icyMetaIntOf #-}
icyMetaIntOf :: IcyDemux -> Int
icyMetaIntOf (IcyDemux n _) = n

-- | Feed one socket read in; get back the updated position, the audio bytes
-- with every metadata block cut out, and each metadata block that COMPLETED in
-- this chunk (empty blocks — @L == 0@, which is what a server sends when
-- nothing changed — are dropped, so a caller only ever sees real updates).
--
-- Pass-through (@metaint == 0@) returns the input unchanged, with no copy.
{-# INLINE icyFeed #-}
icyFeed :: IcyDemux -> BS.ByteString -> (IcyDemux, BS.ByteString, [BS.ByteString])
icyFeed st@(IcyDemux 0 _) bs = (st, bs, [])
icyFeed (IcyDemux mi ph0) bs0 = go ph0 bs0 [] []
  where
    -- BS.concat of a one-element list returns that element as-is, so a chunk
    -- with no metadata boundary in it is not copied.
    finish ph aAcc mAcc = (IcyDemux mi ph, BS.concat (reverse aAcc), reverse mAcc)

    go ph rest aAcc mAcc
      | BS.null rest = finish ph aAcc mAcc
    go (PhAudio n) rest aAcc mAcc =
      let want      = min n (BS.length rest)
          (a, rest') = BS.splitAt want rest
          n'        = n - want
          aAcc'     = if BS.null a then aAcc else a : aAcc
      in if n' == 0 then go PhLen rest' aAcc' mAcc
                    else go (PhAudio n') rest' aAcc' mAcc
    go PhLen rest aAcc mAcc =
      let l     = 16 * fromIntegral (BS.head rest) :: Int
          rest' = BS.tail rest
      in if l == 0 then go (PhAudio mi) rest' aAcc mAcc
                   else go (PhMeta l BS.empty) rest' aAcc mAcc
    go (PhMeta need buf) rest aAcc mAcc =
      let want       = min need (BS.length rest)
          (m, rest') = BS.splitAt want rest
          buf'       = buf `BS.append` m
          need'      = need - want
      in if need' == 0 then go (PhAudio mi) rest' aAcc (buf' : mAcc)
                       else go (PhMeta need' buf') rest' aAcc mAcc

-- ── Metadata block parsing ─────────────────────────────────────────────

-- | Pull @StreamTitle@ out of a metadata block. 'Nothing' when the block
-- carries no such field; @Just ""@ is a real answer (the DJ cleared the title).
{-# INLINE parseStreamTitle #-}
parseStreamTitle :: BS.ByteString -> Maybe Text
parseStreamTitle = parseMetaField "StreamTitle"

-- | Pull a named @Field='value';@ out of a metadata block.
--
-- The value is terminated by @';@ rather than by the first quote, because
-- track titles legitimately contain apostrophes (\"Don't Stop\") and a
-- first-quote rule truncates them. A block whose last field is unterminated
-- (some servers omit the trailing @;@) falls back to the last quote, and a
-- block with neither takes the rest after stripping the NUL padding.
{-# INLINE parseMetaField #-}
parseMetaField :: BS.ByteString -> BS.ByteString -> Maybe Text
parseMetaField field blk =
  let key           = field `BS.append` "='"
      (_, atKey)    = BS.breakSubstring key blk
  in if BS.null atKey
       then Nothing
       else
         let body          = BS.drop (BS.length key) atKey
             (val, after)  = BS.breakSubstring "';" body
         in Just . sanitizeIcy . decodeIcyText $
              if not (BS.null after)
                then val
                else -- unterminated: drop NUL padding, then a trailing quote
                  let stripped = BS.takeWhile (/= 0) body
                  in if not (BS.null stripped) && BS.last stripped == 39
                       then BS.init stripped
                       else stripped

-- ── Text handling ──────────────────────────────────────────────────────

-- | Decode metadata bytes to 'Text'. ICY has no declared charset: most
-- stations send UTF-8, a stubborn minority send Latin-1. Try UTF-8 first and
-- fall back to Latin-1, so a Latin-1 station reads as accented letters instead
-- of a row of replacement characters.
{-# INLINE decodeIcyText #-}
decodeIcyText :: BS.ByteString -> Text
decodeIcyText bs = case TE.decodeUtf8' bs of
  Right t -> t
  Left _  -> TE.decodeLatin1 bs

-- | Make a metadata string safe to display and to put on a one-line pipe
-- protocol: NUL padding gone, control characters (including the CR\/LF that
-- would split a protocol line) turned into spaces, ends trimmed.
{-# INLINE sanitizeIcy #-}
sanitizeIcy :: Text -> Text
sanitizeIcy = T.strip . T.map soften . T.filter (/= '\0')
  where soften c = if isControl c then ' ' else c

-- ── Wire encoding ──────────────────────────────────────────────────────

-- | Encode one metadata string as a single whitespace-free protocol field.
-- Empty becomes @\"-\"@ so a fixed-arity line never loses a column.
{-# INLINE icyWireEncode #-}
icyWireEncode :: Text -> String
icyWireEncode t =
  let h = hexEncode (TE.encodeUtf8 t)
  in if null h then "-" else h

-- | Inverse of 'icyWireEncode', re-sanitised on arrival (the viewer must not
-- trust that the far end sanitised, and the cost is one pass over a title).
{-# INLINE icyWireDecode #-}
icyWireDecode :: String -> Text
icyWireDecode "-" = T.empty
icyWireDecode s   = sanitizeIcy (decodeIcyText (hexDecode s))

-- | One command to the worker is one line: nothing after a line break is sent.
{-# INLINE workerLine #-}
workerLine :: String -> String
workerLine = takeWhile (\c -> c /= '\r' && c /= '\n')

-- | Hex-encode bytes for the worker\/viewer line protocol.
--
-- Track titles are arbitrary non-ASCII, the two ends of the pipe do not agree
-- on an encoding (the writer is UTF-8, the reader uses the Windows locale),
-- and an undecodable byte on that pipe kills the reader thread — which also
-- carries the spectrum. Hex keeps the wire pure ASCII and lets the viewer
-- decode the original bytes itself.
{-# INLINE hexEncode #-}
hexEncode :: BS.ByteString -> String
hexEncode = concatMap byteHex . BS.unpack
  where
    byteHex :: Word8 -> String
    byteHex w = [ intToDigit (fromIntegral (w `shiftR` 4))
                , intToDigit (fromIntegral (w .&. 0x0f)) ]

-- | Inverse of 'hexEncode'. Total: anything malformed decodes to empty.
{-# INLINE hexDecode #-}
hexDecode :: String -> BS.ByteString
hexDecode s
  | odd (length s)            = BS.empty
  | not (all isHexDigit s)    = BS.empty
  | otherwise                 = BS.pack (pairs s)
  where
    pairs (a:b:r) = fromIntegral (digitToInt a * 16 + digitToInt b) : pairs r
    pairs _       = []
