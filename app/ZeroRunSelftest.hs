-- | zerorun-selftest: the zero-coded long-run rule of LLMessage.ZeroCoding.
--
-- The reference decoder (LLZeroCode::decode, indra/llmessage/llzerocode.h of
-- the Second Life viewer, LGPL-2.1, Copyright Linden Research, Inc.; its rule
-- is restated here, no code is copied) reads a run as: a 0x00, then any number
-- of further 0x00 bytes worth 256 zeros each, then a non-zero count N worth
-- N - 1 more. So @00 N@ is N zeros and @00 00 N@ is 256 + N zeros; input that
-- ends inside a run keeps the zeros read so far. Before this fix our decoder
-- read @00 00@ as an empty run and then N as a literal byte.
--
-- Everything is built in this file; no recorded traffic is read.
--
--   POS     planted vectors (expected bytes built by hand, never by a decoder)
--           decode right with zeroCodeDecode AND zeroCodeDecodeSpec; a seeded
--           random sweep agrees three ways (fast, list spec, a restatement of
--           the reference loop); the strict framing walk (zeroCodeCheckRuns,
--           used by the child-region reader) reports the decoder's size.
--   SEND    what we send does not change: zeroCodeEncode == zeroCodeEncodeSpec,
--           a few golden encodings, every encoded 0x00 is followed by a count
--           of 1-255 (never 00 00), and the OLD decoder and the new one give
--           the same bytes on everything our encoder makes.
--   NEG     the old decoder (the previous rule, kept below) must FAIL the
--           planted long-run vectors in every run.
--   MOCK    a decoder that adds 255 per extra 0x00 (the rule the reference
--           header's comment states, which its code does not do) must FAIL
--           them too: the comparison can fail.
--   WITNESS long-run tokens decoded > 0 in the POS arm, and > 0 fed to the
--           NEG and MOCK arms.
--
-- Arguments: (none) = the full run; --neg-old-decode or --mock-255 put that
-- decoder under test in place of zeroCodeDecode, and the run must then print
-- the FAIL line and exit 1.
module Main (main) where

import Control.Monad (forM_, unless, when)
import Data.Bits (shiftR, xor)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.IORef
import Data.Word (Word8, Word64)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)

import LLMessage.ZeroCoding

type Decoder = ByteString -> ByteString

bodyCap :: Int
bodyCap = 65536

hdr :: ByteString
hdr = BS.pack [0x80, 0x00, 0x00, 0x00, 0x2A, 0x00]

-- ---------------------------------------------------------------------------
-- Reference decoders used as oracles / controls

-- | The OLD rule, as LLMessage.ZeroCoding.zeroCodeDecodeSpec read it before
-- this fix: @00 c@ = c zeros (so @00 00@ is an empty run), a lone trailing
-- 0x00 = one zero, body cut at 65536.
oldDecode :: Decoder
oldDecode pkt
  | BS.length pkt <= 6 = pkt
  | otherwise = h <> BS.pack (take bodyCap (go (BS.unpack b)))
  where
    (h, b) = BS.splitAt 6 pkt
    go [] = []
    go (0 : c : rest) = replicate (fromIntegral c) 0 ++ go rest
    go [0] = [0]
    go (x : rest) = x : go rest

-- | The reference decoder's loop as a two-state machine (the same shape as the
-- wire-format model's zcDecAux): Nothing = outside a run, Just owed = inside.
-- Written independently of LLMessage.ZeroCoding; body cut at 65536 like ours.
loopDecode :: Int -> Decoder
loopDecode extra pkt
  | BS.length pkt <= 6 = pkt
  | otherwise = h <> BS.pack (take bodyCap (go Nothing (BS.unpack b)))
  where
    (h, b) = BS.splitAt 6 pkt
    go :: Maybe Int -> [Word8] -> [Word8]
    go Nothing [] = []
    go (Just owed) [] = replicate owed 0
    go Nothing (x : rest)
      | x == 0 = go (Just 1) rest
      | otherwise = x : go Nothing rest
    go (Just owed) (c : rest)
      | c == 0 = go (Just (owed + extra)) rest
      | otherwise = replicate (owed + fromIntegral c - 1) 0 ++ go Nothing rest

-- | The rule, restated: 256 per extra 0x00.
refDecode :: Decoder
refDecode = loopDecode 256

-- | MOCK: 255 per extra 0x00 (what the reference header's comment says).
mock255 :: Decoder
mock255 = loopDecode 255

-- ---------------------------------------------------------------------------
-- Planted vectors: (name, coded packet, expected decoded packet, long-run tokens)

zeros :: Int -> ByteString
zeros n = BS.replicate n 0

pk :: [Word8] -> ByteString
pk = BS.pack

planted :: [(String, ByteString, ByteString, Int)]
planted =
  [ ("00 00 05 -> 261 zeros", hdr <> pk [0, 0, 5], hdr <> zeros 261, 1)
  , ("00 00 01 -> 257 zeros", hdr <> pk [0, 0, 1], hdr <> zeros 257, 1)
  , ("00 00 FF -> 511 zeros", hdr <> pk [0, 0, 255], hdr <> zeros 511, 1)
  , ("00 00 00 01 -> 513 zeros", hdr <> pk [0, 0, 0, 1], hdr <> zeros 513, 1)
  , ("41 00 00 05 42", hdr <> pk [0x41, 0, 0, 5, 0x42], hdr <> pk [0x41] <> zeros 261 <> pk [0x42], 1)
  , ("00 FF 00 00 FF -> 255 + 511", hdr <> pk [0, 255, 0, 0, 255], hdr <> zeros 766, 1)
  , ("trailing 00 00 -> 257 zeros", hdr <> pk [7, 0, 0], hdr <> pk [7] <> zeros 257, 1)
  , ("trailing 00 00 00 -> 513 zeros", hdr <> pk [7, 0, 0, 0], hdr <> pk [7] <> zeros 513, 1)
    -- A Low message (TestMessage, FF FF 00 01) whose 300-zero field a sender
    -- other than ours coded as 00 00 2C (256 + 44) instead of 00 FF 00 2D.
  , ( "packet: Low 1 + 300 zeros as 00 00 2C + 2A"
    , hdr <> pk [0xFF, 0xFF, 0x00, 0x01, 0x01, 0x00, 0x00, 0x2C, 0x2A]
    , hdr <> pk [0xFF, 0xFF, 0x00, 0x01] <> zeros 300 <> pk [0x2A], 1 )
    -- cap edges: 1 + 255*256 + 254 = 65535 zeros then one literal = exactly 65536
  , ("cap: 65535 zeros + literal = 65536", hdr <> zeros 256 <> pk [255, 7], hdr <> zeros 65535 <> pk [7], 1)
    -- 1 + 256*256 zeros owed, cut at the cap; the literal after it is past the cap
  , ("cap: long run straddles the cap", hdr <> zeros 257 <> pk [1, 9], hdr <> zeros 65536, 1)
    -- no long run: the old and new rules agree (guards against over-reach)
  , ("00 05 -> 5 zeros (unchanged)", hdr <> pk [0, 5, 0x33], hdr <> zeros 5 <> pk [0x33], 0)
  , ("lone trailing 00 -> 1 zero (unchanged)", hdr <> pk [0x33, 0], hdr <> pk [0x33, 0], 0)
  , ("short packet unchanged", pk [1, 2, 3], pk [1, 2, 3], 0)
  ]

-- ---------------------------------------------------------------------------
-- Seeded generator (splitmix64), so every box sees the same inputs

newtype Rng = Rng Word64

next64 :: Rng -> (Word64, Rng)
next64 (Rng s) =
  let s' = s + 0x9E3779B97F4A7C15
      z1 = (s' `xor` (s' `shiftR` 30)) * 0xBF58476D1CE4E5B9
      z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94D049BB133111EB
  in (z2 `xor` (z2 `shiftR` 31), Rng s')

range :: Int -> Int -> Rng -> (Int, Rng)
range lo hi g = let (w, g') = next64 g in (lo + fromIntegral (w `mod` fromIntegral (hi - lo + 1)), g')

-- | A coded body: literals, plain runs, long runs (1-4 extra 0x00), and
-- sometimes a run cut off at the end. Also returns the long-run token count.
genCoded :: Rng -> (ByteString, Int, Rng)
genCoded g0 =
  let (n, g1) = range 0 40 g0
      step (acc, lr, g) _ =
        let (kind, g2) = range 0 9 g
        in case kind of
             k | k <= 3 -> let (b, g3) = range 1 255 g2 in (pk [fromIntegral b] : acc, lr, g3)
               | k <= 6 -> let (c, g3) = range 1 255 g2 in (pk [0, fromIntegral c] : acc, lr, g3)
               | otherwise ->
                   let (e, g3) = range 1 4 g2
                       (c, g4) = range 1 255 g3
                   in (zeros (1 + e) <> pk [fromIntegral c] : acc, lr + 1, g4)
      (parts, longRuns, g5) = foldl step ([], 0 :: Int, g1) [1 .. n]
      (cut, g6) = range 0 7 g5
      tailPart = if cut == 0 then zeros 2 else BS.empty
  in (hdr <> BS.concat (reverse parts) <> tailPart, longRuns + (if cut == 0 then 1 else 0), g6)

-- | A raw (decoded) body for the encoder: zero-heavy, with runs past 255.
genRaw :: Rng -> (ByteString, Int, Rng)
genRaw g0 =
  let (n, g1) = range 0 24 g0
      step (acc, big, g) _ =
        let (kind, g2) = range 0 5 g
        in if kind <= 2
             then let (b, g3) = range 1 255 g2 in (pk [fromIntegral b] : acc, big, g3)
             else let (len, g3) = range 1 (if kind == 5 then 1200 else 40) g2
                  in (zeros len : acc, big + (if len > 255 then 1 else 0), g3)
      (parts, bigRuns, g4) = foldl step ([], 0 :: Int, g1) [1 .. n]
  in (hdr <> BS.concat (reverse parts), bigRuns, g4)

-- | Every 0x00 in an encoded body is followed by a non-zero count.
wellCoded :: ByteString -> Bool
wellCoded pkt = go (BS.unpack (BS.drop 6 pkt))
  where
    go [] = True
    go (0 : c : rest) = c /= 0 && go rest
    go [0] = False
    go (_ : rest) = go rest

-- ---------------------------------------------------------------------------

data Arm = Arm { armFails :: Int, armLongRuns :: Int }

-- | Run the planted vectors through a decoder; count mismatches and the
-- long-run tokens it was fed.
plantedArm :: Decoder -> Arm
plantedArm dec =
  Arm (length [ () | (_, i, e, _) <- planted, dec i /= e ])
      (sum [ lr | (_, _, _, lr) <- planted ])

main :: IO ()
main = do
  args <- getArgs
  let (underTest, label) = case args of
        ["--neg-old-decode"] -> (oldDecode, "old decode (NEG run)")
        ["--mock-255"] -> (mock255, "255-per-extra-00 decode (MOCK run)")
        [] -> (zeroCodeDecode, "zeroCodeDecode")
        _ -> error "usage: zerorun-selftest [--neg-old-decode | --mock-255]"
  failsRef <- newIORef (0 :: Int)
  checksRef <- newIORef (0 :: Int)
  let check name ok = do
        modifyIORef' checksRef (+ 1)
        unless ok $ do
          modifyIORef' failsRef (+ 1)
          putStrLn ("  FAIL " ++ name)

  putStrLn ("[ZERORUN] decoder under test: " ++ label)

  -- POS 1: planted vectors
  longRunsDecoded <- newIORef (0 :: Int)
  forM_ planted $ \(name, input, expected, lr) -> do
    let got = underTest input
    check ("P1 " ++ name ++ " (got " ++ show (BS.length got) ++ " bytes, want "
           ++ show (BS.length expected) ++ ")") (got == expected)
    check ("P1 spec " ++ name) (zeroCodeDecodeSpec input == expected)
    when (got == expected) $ modifyIORef' longRunsDecoded (+ lr)
  plantedOk <- (== 0) <$> readIORef failsRef
  putStrLn ("[ZERORUN] P1 planted " ++ show (length planted) ++ " vectors: "
            ++ (if plantedOk then "ok" else "FAIL"))

  -- POS 2: seeded random sweep, three-way agreement + the framing walk
  let sweep :: Int -> Rng -> Int -> Int -> IO (Int, Int)
      sweep 0 _ cnt lr = pure (cnt, lr)
      sweep k g cnt lr = do
        let (input, nLong, g') = genCoded g
            got = underTest input
            ref = refDecode input
        check ("P2 random #" ++ show cnt ++ " fast == reference loop") (got == ref)
        check ("P2 random #" ++ show cnt ++ " spec == reference loop") (zeroCodeDecodeSpec input == ref)
        let cutOff = BS.length input > 6 && BS.last input == 0
        case zeroCodeCheckRuns (6 + bodyCap) input of
          Right n -> check ("P2 framing size #" ++ show cnt) (not cutOff && n == BS.length ref)
          Left ZeroRunCutOff -> check ("P2 framing cut-off #" ++ show cnt) cutOff
          Left ZeroRunPastLimit -> check ("P2 framing limit #" ++ show cnt) (BS.length ref == 6 + bodyCap)
        sweep (k - 1) g' (cnt + 1) (if got == ref then lr + nLong else lr)
  (swept, sweptLong) <- sweep 4000 (Rng 0x5EED0158) 0 0
  modifyIORef' longRunsDecoded (+ sweptLong)
  putStrLn ("[ZERORUN] P2 random " ++ show swept ++ " packets, long-run tokens decoded "
            ++ show sweptLong)

  -- POS 3: the strict framing walk on hand-made cases
  check "P3 00 00 05 accepted, size 6+261" (zeroCodeCheckRuns 65536 (hdr <> pk [0, 0, 5]) == Right 267)
  check "P3 trailing 00 00 refused (cut off)" (zeroCodeCheckRuns 65536 (hdr <> pk [7, 0, 0]) == Left ZeroRunCutOff)
  check "P3 trailing lone 00 refused (cut off)" (zeroCodeCheckRuns 65536 (hdr <> pk [7, 0]) == Left ZeroRunCutOff)
  check "P3 1200-byte all-zero bomb refused (limit)"
    (zeroCodeCheckRuns 65536 (hdr <> zeros 1200 <> pk [1]) == Left ZeroRunPastLimit)
  check "P3 exactly at the limit accepted"
    (zeroCodeCheckRuns (6 + bodyCap) (hdr <> zeros 256 <> pk [255, 7]) == Right (6 + bodyCap))
  check "P3 one past the limit refused"
    (zeroCodeCheckRuns (6 + bodyCap) (hdr <> zeros 256 <> pk [255, 7, 8]) == Left ZeroRunPastLimit)
  check "P3 short packet: its own length" (zeroCodeCheckRuns 65536 (pk [1, 2, 3]) == Right 3)

  -- SEND: the encoder (what we send) is unchanged and never needs the new rule
  check "S1 golden: 300 zeros -> 00 FF 00 2D"
    (zeroCodeEncode (hdr <> zeros 300) == hdr <> pk [0, 255, 0, 45])
  check "S1 golden: 255 zeros -> 00 FF" (zeroCodeEncode (hdr <> zeros 255) == hdr <> pk [0, 255])
  check "S1 golden: 510 zeros -> 00 FF 00 FF"
    (zeroCodeEncode (hdr <> zeros 510) == hdr <> pk [0, 255, 0, 255])
  check "S1 golden: 41 00 00 42 -> 41 00 02 42"
    (zeroCodeEncode (hdr <> pk [0x41, 0, 0, 0x42]) == hdr <> pk [0x41, 0, 2, 0x42])
  let encSweep :: Int -> Rng -> Int -> Int -> IO (Int, Int)
      encSweep 0 _ cnt big = pure (cnt, big)
      encSweep k g cnt big = do
        let (raw, nBig, g') = genRaw g
            enc = zeroCodeEncode raw
        check ("S2 encode == encode spec #" ++ show cnt) (enc == zeroCodeEncodeSpec raw)
        check ("S2 encoded body never has 00 00 or a trailing 00 #" ++ show cnt) (wellCoded enc)
        check ("S2 old decode == new decode == raw on our encoding #" ++ show cnt)
          (oldDecode enc == raw && underTest enc == raw && zeroCodeDecode enc == raw)
        encSweep (k - 1) g' (cnt + 1) (big + nBig)
  (encoded, bigRuns) <- encSweep 2000 (Rng 0xE1C0DE58) 0 0
  putStrLn ("[ZERORUN] S2 encoder " ++ show encoded ++ " packets, runs > 255 split " ++ show bigRuns)
  check "S2 witness: runs > 255 were encoded" (bigRuns > 0)

  -- NEG + MOCK, inside every run: the old rule and the 255 rule must FAIL
  let neg = plantedArm oldDecode
      mock = plantedArm mock255
      negFired = armFails neg > 0 && armLongRuns neg > 0
      mockFired = armFails mock > 0 && armLongRuns mock > 0
  putStrLn ("[ZERORUN] NEG old decode: " ++ show (armFails neg) ++ " of " ++ show (length planted)
            ++ " planted vectors wrong (fed " ++ show (armLongRuns neg) ++ " long runs)")
  putStrLn ("[ZERORUN] MOCK 255 rule: " ++ show (armFails mock) ++ " of " ++ show (length planted)
            ++ " planted vectors wrong (fed " ++ show (armLongRuns mock) ++ " long runs)")
  check "NEG fired (old decode fails the planted long runs)" negFired
  check "MOCK fired (255-per-00 decode fails the planted long runs)" mockFired

  lrd <- readIORef longRunsDecoded
  check "WITNESS long-run tokens decoded > 0" (lrd > 0)

  fails <- readIORef failsRef
  checks <- readIORef checksRef
  if fails == 0
    then do
      putStrLn ("ZERORUN-SELFTEST PASS " ++ show checks ++ "/" ++ show checks
                ++ " longRuns=" ++ show lrd ++ " encSplit=" ++ show bigRuns
                ++ " NEG=FIRED MOCK=FIRED")
      exitSuccess
    else do
      putStrLn ("ZERORUN-SELFTEST FAIL " ++ show fails ++ " of " ++ show checks
                ++ (if null args then "" else " (" ++ label ++ ": expected)"))
      exitFailure
