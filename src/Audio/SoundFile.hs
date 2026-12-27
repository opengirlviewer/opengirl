{-# LANGUAGE OverloadedStrings #-}
-- | What a world sound file must look like before we keep it or give it to the decoder.
--
-- A Second Life sound is a short Ogg Vorbis file (30 s at most). The body of a download is somebody else's data, so it
-- is checked before it becomes a cache file, and the audio helper checks a cache file again before it opens it: a
-- cache can hold files from before this check.
module Audio.SoundFile
  ( maxSoundBytes
  , maxSoundSeconds
  , soundProblem
  , soundFileProblem
  , lengthProblem
  ) where

import Control.Exception (IOException, try)
import Data.Bits (shiftL, (.|.))
import qualified Data.ByteString as BS
import Data.Word (Word64)
import System.IO (IOMode(ReadMode), hFileSize, withBinaryFile)

-- | Largest sound file we keep. 30 s at the highest Vorbis quality is about 2 MB; real ones are far smaller.
maxSoundBytes :: Int
maxSoundBytes = 4 * 1024 * 1024

-- | Longest sound we play, in seconds (4 times Second Life's own limit).
maxSoundSeconds :: Word64
maxSoundSeconds = 120

-- | Why this body is not a sound we play, or Nothing when it is one. Reads the first page of the file (the Vorbis
-- identification header) and the last page (its position = the number of samples in the file).
soundProblem :: BS.ByteString -> Maybe String
soundProblem b
  | BS.length b > maxSoundBytes             = Just "too large"
  | BS.length b < 58 || at 0 6 /= "OggS\0\2" || at 28 11 /= "\1vorbis\0\0\0\0"
                                            = Just "not an Ogg Vorbis file"
  | channels < 1 || channels > 2            = Just (show channels ++ " channels")
  | rate < 8000 || rate > 192000            = Just (show rate ++ " samples per second")
  | samples > rate * maxSoundSeconds        = Just "too long"
  | otherwise                               = Nothing
  where
    at off n = BS.take n (BS.drop off b)
    le off n = BS.foldr (\w acc -> acc `shiftL` 8 .|. fromIntegral w) 0 (at off n) :: Word64
    channels = le 39 1
    rate     = le 40 4
    samples  = le (lastPage (BS.length b - 14) + 6) 8
    -- The first page is at 0, so this always ends there at the latest.
    lastPage i | i <= 0 || at i 5 == "OggS\0" = max 0 i
               | otherwise                    = lastPage (i - 1)

-- | Why an opened sound is not played, or Nothing when it is: looped or once, and its length in seconds as the
-- decoder counts it (0 = it can't tell). Each round of a loop costs the audio thread a restart and two packets, so a
-- loop of a few samples could leave it no time for the other sounds.
lengthProblem :: Bool -> Float -> Maybe String
lengthProblem looped seconds
  | not (seconds > 0)                       = Just "unknown length"
  | seconds > fromIntegral maxSoundSeconds  = Just "too long"
  | looped && seconds < 0.01                = Just "too short for a loop"
  | otherwise                               = Nothing

-- | 'soundProblem' of a file on disk.
soundFileProblem :: FilePath -> IO (Maybe String)
soundFileProblem path = do
  r <- try (withBinaryFile path ReadMode readUpToLimit)
  pure (either (\e -> const (Just "can't be read") (e :: IOException)) soundProblem r)
  where
    readUpToLimit h = do
      size <- hFileSize h
      BS.hGet h (fromIntegral (min size (fromIntegral maxSoundBytes + 1)))
