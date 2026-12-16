-- Production delivery policy shared by the actual viewer and the headless witness.
module NrReadyFanPolicy (overflowed, resolve) where
import qualified Data.IntSet as IS
import Data.Word
overflowed :: [Word32] -> Word32 -> Bool
overflowed owners total = toInteger total > toInteger (length owners)
resolve :: Bool -> [Word32] -> Word32 -> IS.IntSet -> IS.IntSet
resolve placebo owners total visible
  | placebo = IS.empty
  | overflowed owners total = visible
  | otherwise = IS.fromList (map fromIntegral owners)
