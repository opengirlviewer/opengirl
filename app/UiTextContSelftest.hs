{-# LANGUAGE OverloadedStrings #-}
-- | uiTextFull 127-B fix (2026-12-04): the lossless marshaller 'cmdsToRaws'.
--
-- POS: free text of any length crosses as head + UI_TEXT_CONT slices whose bytes join
--      back to the original exactly (ASCII and 2/3/4-byte UTF-8, 126/127/128/129-byte
--      edges, a character straddling byte 127), each slice <= 127 B and valid UTF-8.
-- NEG: master's routes are not lossless: 'chunkForUI' rows drop the break spaces and
--      'cmdToRaw' keeps 127 B; master's 'BS.take 127' cut ends in a broken sequence.
-- Also: short text and non-text commands marshal exactly as 'cmdToRaw' did; the 64 KiB
--      cap ends in "..."; 'uiTextFull' emits one whole item per author line.
module Main where

import qualified OpenGirl.Env
import Control.Monad (unless)
import Data.IORef
import qualified Data.ByteString as BS
import Data.Either (isRight)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Exit (exitFailure)
import Viewer.UITypes

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  passes <- newIORef (0 :: Int)
  fails <- newIORef (0 :: Int)
  let check :: String -> Bool -> IO ()
      check label ok = do
        putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
        modifyIORef' (if ok then passes else fails) (+ 1)

      e2 = "\x00E9" :: Text          -- é, 2 B
      e3 = "\x65E5" :: Text          -- 日, 3 B
      e4 = "\x1F600" :: Text         -- 😀, 4 B
      cases :: [(String, Text)]
      cases =
        [ ("ascii_126", T.replicate 126 "a")
        , ("ascii_127", T.replicate 127 "b")
        , ("ascii_128", T.replicate 128 "c")
        , ("ascii_129", T.replicate 129 "d")
        , ("ascii_words_300", T.replicate 60 "word ")
        , ("e2_straddles_127", T.replicate 126 "x" <> T.replicate 40 e2)
        , ("e3_straddles_127", T.replicate 125 "x" <> T.replicate 40 e3)
        , ("e4_straddles_127", T.replicate 124 "x" <> T.replicate 40 e4)
        , ("mixed_1000", T.replicate 40 ("Grand charter " <> e2 <> e3 <> e4 <> " "))
        , ("disk_notice_like_137", T.replicate 130 "n" <> "99967 ")
        ]
      validUtf8 b = isRight (TE.decodeUtf8' b)
      lossless op mk (name, t) = do
        let raws = cmdsToRaws [mk t]
            bs = TE.encodeUtf8 t
            types = map crType raws
            n = length raws
        check ("POS join==original " ++ name ++ " op=" ++ show op ++ " bytes=" ++ show (BS.length bs)
               ++ " slices=" ++ show n)
          (BS.concat (map crText raws) == bs)
        check ("POS slices<=127+utf8 " ++ name)
          (all (\r -> BS.length (crText r) <= uiTextByteBudget && validUtf8 (crText r)) raws)
        check ("POS opcodes head+CONT " ++ name)
          (take 1 types == [op] && all (== uiTextCont) (drop 1 types)
           && (n == 1) == (BS.length bs <= uiTextByteBudget))

  -- POS: every case through all four free-text constructors.
  mapM_ (lossless uiText UIText) cases
  mapM_ (lossless uiText UITextHang) cases
  mapM_ (lossless uiColorText (\t -> ColorText t 0.1 0.2 0.3)) cases
  mapM_ (lossless uiColorText (\t -> ColorTextAtomic t 0.1 0.2 0.3)) cases

  -- Head keeps its floats (hang flag, colour, atomic flag); CONTs carry none.
  let long = T.replicate 300 "y"
      hangRaws = cmdsToRaws [UITextHang long]
      colRaws = cmdsToRaws [ColorTextAtomic long 0.1 0.2 0.3]
  check "HEAD hang flag kept" (map crF (take 1 hangRaws) == [(1,0,0,0)])
  check "HEAD colour+atomic kept" (map crF (take 1 colRaws) == [(0.1,0.2,0.3,1)])
  check "CONT floats zero, id zero"
    (all (\r -> crF r == (0,0,0,0) && crId r == 0) (drop 1 hangRaws ++ drop 1 colRaws))

  -- Short text and non-text commands: the exact wire 'cmdToRaw' made.
  let same c = cmdsToRaws [c] == [cmdToRaw c]
  check "SHORT UIText wire unchanged" (same (UIText "hello"))
  check "SHORT 127 B wire unchanged" (same (UIText (T.replicate 127 "z")))
  check "SHORT UITextHang wire unchanged" (same (UITextHang "hi"))
  check "SHORT ColorText wire unchanged" (same (ColorText "hi" 1 0 0))
  check "OTHER Button wire unchanged" (same (Button 7 "x"))
  check "OTHER long Button still one cut command" (same (Button 7 (T.replicate 300 "q")))

  -- Order across a mixed frame.
  let frame = [UIText long, Button 9 "b", ColorText long 1 1 1, Separator]
      ftypes = map crType (cmdsToRaws frame)
      nSl = length (cmdsToRaws [UIText long])
  check "ORDER mixed frame"
    (ftypes == [uiText] ++ replicate (nSl - 1) uiTextCont ++ [uiButton]
               ++ [uiColorText] ++ replicate (nSl - 1) uiTextCont ++ [uiSeparator])

  -- NEG: master's routes lose bytes.
  let prose = T.replicate 30 ("Grand charter " <> e3 <> " ")
      proseBs = TE.encodeUtf8 prose
  check "NEG chunkForUI rows are not lossless"
    (BS.concat (map TE.encodeUtf8 (chunkForUI prose)) /= proseBs && length (chunkForUI prose) > 1)
  check "NEG cmdToRaw keeps <= 127 B"
    (crText (cmdToRaw (UIText prose)) /= proseBs && BS.length (crText (cmdToRaw (UIText prose))) <= 127)

  -- truncText (labels): whole characters only. NEG = master's BS.take 127.
  let straddle = T.replicate 126 "x" <> e2
  check "TRUNC whole char (126 B, valid)"
    (truncText straddle == TE.encodeUtf8 (T.replicate 126 "x") && validUtf8 (truncText straddle))
  check "TRUNC NEG master take 127 is broken UTF-8"
    (not (validUtf8 (BS.take 127 (TE.encodeUtf8 straddle))))
  check "TRUNC short unchanged" (truncText "abc" == "abc")
  check "TRUNC 4-byte straddle"
    (truncText (T.replicate 124 "x" <> e4) == TE.encodeUtf8 (T.replicate 124 "x"))

  -- utf8Slices: lossless on its own.
  check "SLICES concat == input"
    (all (\(_, t) -> BS.concat (utf8Slices (TE.encodeUtf8 t)) == TE.encodeUtf8 t) cases)
  check "SLICES empty" (null (utf8Slices BS.empty))

  -- (b) cap: 100 KB of multi-byte text -> <= 64 KiB, whole characters, "..." at the end.
  let huge = T.replicate 25000 e4
      hugeJoined = BS.concat (map crText (cmdsToRaws [UIText huge]))
  check "CAP joined <= uiTextGatherCap" (BS.length hugeJoined <= uiTextGatherCap)
  check "CAP ends with ..." ("..." `BS.isSuffixOf` hugeJoined)
  check "CAP valid UTF-8" (validUtf8 hugeJoined)
  check "CAP near the cap" (BS.length hugeJoined > uiTextGatherCap - 3 - 4)

  -- uiTextFull: one whole item per author line.
  check "FULL long single line = one UIText" (uiTextFull long == [UIText long])
  check "FULL lines kept, \\r stripped, blank kept"
    (uiTextFull ("one\r\n\r\ntwo " <> long) == [UIText "one", UIText "", UIText ("two " <> long)])
  check "FULL with colour"
    (uiTextFullWith (\c -> ColorText c 1 0 0) long == [ColorText long 1 0 0])

  p <- readIORef passes
  f <- readIORef fails
  putStrLn ("UI_TEXT_CONT_HS_SELFTEST " ++ (if f == 0 then "PASS" else "FAIL")
            ++ " pass=" ++ show p ++ " fail=" ++ show f)
  unless (f == 0) exitFailure
