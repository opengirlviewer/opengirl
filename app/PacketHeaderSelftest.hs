{-# LANGUAGE PatternSynonyms #-}
-- | Selftest of the extra header on receive (LLMessage.PacketHeader) and of the recorder filter that
-- now uses it (Viewer.NetCapPrivacy). No network, no engine, no recordings: every datagram is built here.
--
-- Byte 5 of a datagram counts extra-header bytes that sit AFTER the message number, inside the
-- zero-coded part (only flags, sequence and byte 5 stay plain). The receive split must zero-decode
-- first, read the number, then skip that many DECODED bytes, and must reject an offset that runs
-- past the datagram cleanly (a Left, never an index error).
--
-- Arms (all in one run):
--   POS   crafted datagrams: High / Medium / Low numbers, plain and zero-coded, zero runs that span
--         number -> extra header -> body, an extra header of 255 zero bytes (2 coded bytes),
--         appended ACKs, an offset that ends exactly at the end; rejects: offset past the end,
--         past the end only after decoding, a cut-off message number; a totality sweep over
--         generated datagrams (no throw); offset 0 returns exactly the old fixed 6-byte drop.
--   FILTER the recorder filter (internal and release) on a ChatFromViewer with an extra header:
--         the layout is read after the extra header (ids swapped, text emptied) and the record is
--         written without it (byte 5 = 0) and reads back as the same message; a past-the-end
--         offset is dropped by release.
--   WITNESS non-zero offsets split and matched > 0, clean rejects > 0, filter strips > 0: FIRED.
--
-- Flags (each must make the run FAIL; tools/packet_header_selftest.sh runs them all):
--   --neg-old            NEG: the receive split before byte 5 was read (fixed 6-byte drop)
--   --mock-ignore-offset MOCK: the real split told the offset is always 0
--   --mock-raw-bounds    MOCK: bounds the extra header by the RAW (coded) length
--   --mock-check-input   MOCK: the filter checks read the filter's INPUT, not its output
-- Exit 0 = PASS.
module Main (main) where

import Control.Exception (SomeException, evaluate, try)
import Control.Monad (forM_, unless, when)
import Data.Bits (shiftL, shiftR, testBit, xor, (.&.), (.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.ByteString (ByteString)
import Data.IORef
import Data.List (foldl')
import Data.Word (Word8, Word32, Word64)
import System.Environment (getArgs)
import System.Exit (exitWith, ExitCode (..))
import System.IO (hFlush, stdout)

import LLMessage.PacketHeader
import LLMessage.ZeroCoding (zeroCodeDecode, zeroCodeEncode)
import qualified Viewer.NetCapPrivacy as P

data Mode = MReal | MNegOld | MIgnoreOffset | MRawBounds
  deriving (Eq, Show)

-- | The split under test: the real one, or a broken stand-in chosen by a flag.
splitUnder :: Mode -> ByteString -> Either RecvReject Received
splitUnder m raw = case m of
  MReal -> decodeReceived raw
  MNegOld
    | BS.length raw < 6 -> Left (RecvRunt (BS.length raw))
    | otherwise ->
        let flags = BS.index raw 0
            (stripped, acks) = stripAppendedAcks flags raw
            decoded = if testBit flags 7 then zeroCodeDecode stripped else stripped
        in Right (Received flags (be32 raw 1) (extraHeaderLen raw) acks BS.empty (BS.drop 6 decoded))
  MIgnoreOffset
    | BS.length raw < 6 -> Left (RecvRunt (BS.length raw))
    | otherwise ->
        let flags = BS.index raw 0
            (stripped, acks) = stripAppendedAcks flags raw
        in fmap (\(x, b) -> Received flags (be32 raw 1) (extraHeaderLen raw) acks x b) (decodeAfterAcks flags 0 stripped)
  MRawBounds
    | BS.length raw < 6 -> Left (RecvRunt (BS.length raw))
    | otherwise ->
        let flags = BS.index raw 0
            off = extraHeaderLen raw
            (stripped, acks) = stripAppendedAcks flags raw
            decoded = if testBit flags 7 then zeroCodeDecode stripped else stripped
            msg = BS.drop 6 decoded
            rawAfter = BS.length stripped - 6
            w = maybe 1 id (messageNumberWidth msg)
        in if off > 0 && rawAfter - w < off
             then Left (RecvExtraPastEnd off rawAfter)
             else Right (Received flags (be32 raw 1) off acks
                           (BS.pack [ BS.index msg (w + i) | i <- [0 .. off - 1] ])
                           (BS.take w msg <> BS.drop (w + off) msg))

be32 :: ByteString -> Int -> Word32
be32 bs o = foldl' (\a i -> (a `shiftL` 8) .|. fromIntegral (BS.index bs (o + i))) 0 [0 .. 3]

be32b :: Word32 -> [Word8]
be32b w = [ fromIntegral (w `shiftR` s) | s <- [24, 16, 8, 0] ]

-- | A datagram as a sender lays it out: header, then (number ++ extra ++ body) zero-coded when
-- asked (zeroCodeEncode codes everything after the 6 plain bytes), then the ACK tail.
datagram :: Bool -> Word32 -> [Word8] -> [Word8] -> [Word8] -> [Word32] -> ByteString
datagram zc sq num extra body acks =
  let flags = (if zc then 0x80 else 0) .|. (if null acks then 0 else 0x10)
      plain = BS.pack ([flags] ++ be32b sq ++ [fromIntegral (length extra)] ++ num ++ extra ++ body)
      coded = if zc then zeroCodeEncode plain else plain
      tl = if null acks then BS.empty else BS.pack (concatMap be32b acks ++ [fromIntegral (length acks)])
  in coded <> tl

-- | Force a result fully; a throw is reported, never escapes.
forced :: Either RecvReject Received -> IO (Either String (Either RecvReject Received))
forced r = do
  x <- try (evaluate (r `seq` case r of
                Left e -> length (show e) `seq` r
                Right v -> BS.length (rcvExtra v) `seq` BS.length (rcvBody v) `seq` length (rcvAcks v) `seq` r))
         :: IO (Either SomeException (Either RecvReject Received))
  pure (either (Left . takeWhile (/= '\n') . show) Right x)

data Ctx = Ctx { cMode :: Mode, cFails :: IORef Int, cPass :: IORef Int
               , wSplit :: IORef Int, wReject :: IORef Int, wStrip :: IORef Int }

check :: Ctx -> String -> Bool -> String -> IO ()
check c name ok detail = do
  if ok then modifyIORef' (cPass c) (+1) else modifyIORef' (cFails c) (+1)
  putStrLn ((if ok then "  ok   " else "  FAIL ") ++ name ++ (if ok || null detail then "" else ": " ++ detail))
  hFlush stdout

-- | One accept case: the split must give exactly this extra header, body and ACK list.
accept :: Ctx -> String -> ByteString -> [Word8] -> [Word8] -> [Word32] -> IO ()
accept c name raw extra msgBody acks = do
  r <- forced (splitUnder (cMode c) raw)
  case r of
    Left exc -> check c name False ("threw " ++ exc)
    Right (Left e) -> check c name False ("rejected: " ++ show e)
    Right (Right v) -> do
      let ok = rcvExtra v == BS.pack extra && rcvBody v == BS.pack msgBody && rcvAcks v == acks
      check c name ok ("extra=" ++ show (BS.unpack (rcvExtra v)) ++ " body=" ++ show (BS.unpack (rcvBody v))
                       ++ " acks=" ++ show (rcvAcks v))
      when (ok && not (null extra)) (modifyIORef' (wSplit c) (+1))

-- | One reject case: a clean Left, no throw.
reject :: Ctx -> String -> ByteString -> IO ()
reject c name raw = do
  r <- forced (splitUnder (cMode c) raw)
  case r of
    Left exc -> check c name False ("threw " ++ exc)
    Right (Right v) -> check c name False ("accepted: body=" ++ show (BS.unpack (rcvBody v)))
    Right (Left _) -> check c name True "" >> modifyIORef' (wReject c) (+1)

-- Deterministic generator (xorshift64).
next64 :: Word64 -> Word64
next64 x0 = let x1 = x0 `xor` (x0 `shiftL` 13); x2 = x1 `xor` (x1 `shiftR` 7) in x2 `xor` (x2 `shiftL` 17)

genBytes :: Word64 -> Int -> ([Word8], Word64)
genBytes s n = go s n []
  where go g 0 acc = (reverse acc, g)
        go g k acc = let g' = next64 g; v = g' .&. 0xFF
                         -- zero-heavy: half the bytes are 0, some FF (message-number edges)
                         b | v < 128 = 0 | v < 160 = 0xFF | otherwise = fromIntegral v
                     in go g' (k - 1) (b : acc)

posArm :: Ctx -> IO ()
posArm c = do
  putStrLn "[POS] receive split (LLMessage.PacketHeader.decodeReceived)"
  -- High, plain, offset 3
  accept c "high plain offset 3" (datagram False 7 [0x05] [0xAA, 0xBB, 0xCC] [1, 2, 3] [])
    [0xAA, 0xBB, 0xCC] [0x05, 1, 2, 3] []
  -- Medium, zero-coded; the extra header and the body are zeros, so ONE zero run spans
  -- extra header -> body after the number
  accept c "medium zero-coded, one zero run across extra header and body"
    (datagram True 8 [0xFF, 0x0A] [0, 0, 0, 0] [0, 0, 9] []) [0, 0, 0, 0] [0xFF, 0x0A, 0, 0, 9] []
  -- Low number with zeros in it (FF FF 00 05): the run starts INSIDE the number and runs on into
  -- the extra header
  accept c "low zero-coded, zero run from the number into the extra header"
    (datagram True 9 [0xFF, 0xFF, 0x00, 0x00] [0, 0, 0x42] [0x10, 0, 0x20] [])
    [0, 0, 0x42] [0xFF, 0xFF, 0x00, 0x00, 0x10, 0, 0x20] []
  -- 255 zero bytes of extra header: 2 coded bytes on the wire, 255 decoded. A bound checked on
  -- the RAW length rejects this valid datagram.
  accept c "offset 255 of zeros: past the end on the wire, inside after decoding"
    (datagram True 10 [0x07] (replicate 255 0) [0x33] []) (replicate 255 0) [0x07, 0x33] []
  -- ACK tail + zero-coding + extra header
  accept c "zero-coded + extra header + 3 appended ACKs"
    (datagram True 11 [0xFF, 0x05] [0, 0x01] [0, 0, 0x77] [1, 0x01020304, 0xFFFFFFFF])
    [0, 0x01] [0xFF, 0x05, 0, 0, 0x77] [1, 0x01020304, 0xFFFFFFFF]
  -- offset that ends exactly at the end: empty body
  accept c "offset ends exactly at the end (empty body)"
    (datagram False 12 [0xFF, 0xFF, 0x01, 0x02] [9, 8] [] []) [9, 8] [0xFF, 0xFF, 0x01, 0x02] []
  putStrLn "[POS] clean rejects"
  reject c "offset past the end (plain)" (datagram False 13 [0x05] [] [1, 2] [] `withOffset` 3)
  -- 3 wire bytes after the header (05 00 01) decode to 2 (05 00): offset 2 fits on the wire,
  -- not after decoding
  reject c "offset past the end only after decoding" (BS.pack [0x80, 0, 0, 0, 14, 2, 0x05, 0x00, 0x01])
  reject c "medium number cut off (FF only), offset 1" (BS.pack [0x00, 0, 0, 0, 15, 1, 0xFF])
  reject c "low number cut off (FF FF 00), offset 1" (BS.pack [0x00, 0, 0, 0, 16, 1, 0xFF, 0xFF, 0x00])
  reject c "6-byte datagram, offset 4" (BS.pack [0x00, 0, 0, 0, 17, 4])
  reject c "runt (5 bytes)" (BS.pack [0x00, 0, 0, 0, 18])
  -- totality sweep + offset-0 identity
  let sweep :: Int -> Word64 -> (Int, Int, Int, [String]) -> IO (Int, Int, Int, [String])
      sweep 0 _ acc = pure acc
      sweep k g (nAcc, nRej, nSame, bad) = do
        let (lenB, g1) = genBytes g 1
            n = fromIntegral (head lenB) `mod` 48
            (bytes, g2) = genBytes g1 n
            raw = BS.pack bytes
        r <- forced (splitUnder (cMode c) raw)
        let oldBody = if BS.length raw < 6 then Nothing else
              let flags = BS.index raw 0
                  (stripped, _) = stripAppendedAcks flags raw
              in Just (BS.drop 6 (if testBit flags 7 then zeroCodeDecode stripped else stripped))
        case r of
          Left exc -> sweep (k - 1) g2 (nAcc, nRej, nSame, take 3 (bad ++ ["threw on " ++ show bytes ++ ": " ++ exc]))
          Right (Left _) -> sweep (k - 1) g2 (nAcc, nRej + 1, nSame, bad)
          Right (Right v)
            | extraHeaderLen raw == 0 && Just (rcvBody v) /= oldBody ->
                sweep (k - 1) g2 (nAcc + 1, nRej, nSame, take 3 (bad ++ ["offset 0 differs from the 6-byte drop on " ++ show bytes]))
            | extraHeaderLen raw == 0 -> sweep (k - 1) g2 (nAcc + 1, nRej, nSame + 1, bad)
            | otherwise -> sweep (k - 1) g2 (nAcc + 1, nRej, nSame, bad)
  (nAcc, nRej, nSame, bad) <- sweep (20000 :: Int) 0x9E3779B97F4A7C15 (0, 0, 0, [])
  check c ("sweep: 20000 generated datagrams, no throw (accepted " ++ show nAcc ++ ", rejected " ++ show nRej ++ ")")
    (null bad && nRej > 0 && nAcc > 0) (unlines bad)
  check c ("sweep: offset 0 gives exactly the old 6-byte drop (" ++ show nSame ++ " datagrams)")
    (null bad && nSame > 1000) ""
  -- round trip: whatever a sender lays out (any number width, 0..255 extra-header bytes, zero-heavy
  -- bytes, plain or zero-coded, 0..5 ACKs), the split gives back exactly its extra header, its
  -- number ++ body and its ACKs
  let rt :: Int -> Word64 -> (Int, Int, [String]) -> IO (Int, Int, [String])
      rt 0 _ acc = pure acc
      rt k g (nOk, nX, badR) = do
        let (ctl, g1) = genBytes g 6
            at i = fromIntegral (ctl !! i) :: Int
            (w0, xlen0, blen0, zc0, nack0, hi0) = (at 0, at 1, at 2, at 3, at 4, at 5)
            num | w0 `mod` 3 == 0 = [fromIntegral (hi0 `mod` 255)]          -- High n, n < 255
                | w0 `mod` 3 == 1 = [0xFF, fromIntegral (hi0 `mod` 255)]    -- Medium FF n
                | otherwise       = [0xFF, 0xFF, fromIntegral hi0, fromIntegral xlen0]  -- Low FF FF + U16
            xlen = if xlen0 `mod` 4 == 0 then 0 else xlen0
            (extra, g2) = genBytes g1 xlen
            (body, g3) = genBytes g2 (blen0 `mod` 40)
            (ackB, g4) = genBytes g3 (4 * (nack0 `mod` 6))
            acks = [ be32 (BS.pack ackB) (4 * i) | i <- [0 .. nack0 `mod` 6 - 1] ]
            raw = datagram (odd zc0) (fromIntegral k) num extra body acks
        r <- forced (splitUnder (cMode c) raw)
        let good = case r of
              Right (Right v) -> rcvExtra v == BS.pack extra && rcvBody v == BS.pack (num ++ body) && rcvAcks v == acks
              _ -> False
            badR' = if good then badR else take 3 (badR ++ [show (BS.unpack raw) ++ " -> " ++ show r])
        rt (k - 1) g4 (nOk + fromEnum good, nX + fromEnum (good && xlen > 0), badR')
  (nRt, nRtX, badRt) <- rt (5000 :: Int) 0x2545F4914F6CDD1D (0, 0, [])
  check c ("round trip: 5000 generated datagrams split back exactly (" ++ show nRtX ++ " with an extra header)")
    (nRt == 5000 && nRtX > 0) (unlines badRt)
  when (nRt == 5000) (modifyIORef' (wSplit c) (+ nRtX))
  where
    withOffset raw k = BS.take 5 raw <> BS.singleton k <> BS.drop 6 raw

-- | The recorder filter. ChatFromViewer (Low 80): AgentData{AgentID, SessionID},
-- ChatData{Message V2, Type U8, Channel S32}; layout [One [idL, idL], One [FV2 TBlank, FU8, FFix 4]].
filterArm :: Ctx -> Bool -> IO ()
filterArm c checkInput = do
  putStrLn "[FILTER] recorder filter (Viewer.NetCapPrivacy), ChatFromViewer with an extra header"
  let agent = BS.pack [0x51 .. 0x60]
      sess  = BS.pack [0x71 .. 0x80]
      secret = BS8.pack "planted secret chat text"
      num = [0xFF, 0xFF, 0x00, 0x50]
      body = BS.unpack agent ++ BS.unpack sess
             ++ [fromIntegral (BS.length secret), 0] ++ BS.unpack secret ++ [1] ++ [0, 0, 0, 0]
      extra = [0x13, 0x00, 0x00, 0x37]
      want out = do   -- what the written record must read back as
        v <- either (const Nothing) Just (decodeReceived out)
        let b = rcvBody v
            ids = [ BS.take 16 (BS.drop (4 + 16 * i) b) | i <- [0, 1] ]
        pure ( extraHeaderLen out == 0 && BS.null (rcvExtra v)
             , BS.take 4 b == BS.pack num && all P.isStandIn ids
             , not (BS.isInfixOf secret out) && not (BS.isInfixOf agent out) && not (BS.isInfixOf sess out)
             , BS.drop 36 b == BS.pack ([0, 0, 1] ++ [0, 0, 0, 0]) )
  forM_ [False, True] $ \zc -> forM_ [("internal", P.filterUdp), ("release", P.filterUdpRelease)] $ \(fname, f) -> do
    let raw = datagram zc 21 num extra body [5, 6]
        (_, mOut) = f P.emptyPrivState raw
        label = fname ++ (if zc then ", zero-coded" else ", plain")
    case mOut of
      Nothing -> check c ("filter " ++ label ++ ": written") False "dropped (the layout was read at the wrong place)"
      Just out0 -> do
        let out = if checkInput then raw else out0
        case want out of
          Nothing -> check c ("filter " ++ label ++ ": reads back") False "the written record does not split"
          Just (noExtra, swapped, noLeak, rest) -> do
            check c ("filter " ++ label ++ ": written without the extra header (byte 5 = 0)") noExtra ""
            check c ("filter " ++ label ++ ": AgentID + SessionID swapped for stand-ins") swapped ""
            check c ("filter " ++ label ++ ": no id or chat text in the record") noLeak ""
            check c ("filter " ++ label ++ ": text emptied, type + channel kept, nothing else") rest ""
            when (noExtra && swapped && not checkInput) (modifyIORef' (wStrip c) (+1))
  -- a byte 5 past the end: release drops it
  let bad = BS.take 5 (datagram False 22 num [] body []) <> BS.singleton 200 <> BS.drop 6 (datagram False 22 num [] body [])
      (st', relOut) = P.filterUdpRelease P.emptyPrivState bad
  check c "filter release: byte 5 past the end -> dropped" (relOut == Nothing && P.psDropped st' == 1) ""

main :: IO ()
main = do
  args <- getArgs
  let mode | "--neg-old" `elem` args            = MNegOld
           | "--mock-ignore-offset" `elem` args = MIgnoreOffset
           | "--mock-raw-bounds" `elem` args    = MRawBounds
           | otherwise                          = MReal
      checkInput = "--mock-check-input" `elem` args
  fails <- newIORef 0; passes <- newIORef 0
  ws <- newIORef 0; wr <- newIORef 0; wf <- newIORef 0
  let c = Ctx mode fails passes ws wr wf
  putStrLn ("[packet-header-selftest] split=" ++ show mode ++ (if checkInput then " filter-check=INPUT (mock)" else ""))
  posArm c
  filterArm c checkInput
  nSplit <- readIORef ws; nRej <- readIORef wr; nStrip <- readIORef wf
  let witness = nSplit > 0 && nRej > 0 && nStrip > 0
  putStrLn ("[packet-header-selftest] WITNESS extra headers split+matched=" ++ show nSplit ++ " clean rejects=" ++ show nRej
            ++ " filter strips=" ++ show nStrip ++ ": " ++ (if witness then "FIRED" else "NOT FIRED"))
  nf <- readIORef fails; np <- readIORef passes
  let pass = nf == 0 && witness
  putStrLn ("[packet-header-selftest] " ++ (if pass then "PASS " else "FAIL ") ++ show np ++ " ok, " ++ show nf ++ " failed")
  unless pass (exitWith (ExitFailure 1))
