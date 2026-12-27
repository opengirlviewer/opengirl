{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | World Map tiles. They come from a server, so nothing about them is taken on trust: a tile is a whole JPEG of at most
-- 1 MB and 512 x 512 (Second Life's are 256 x 256) that is here within half a minute. Anything else is a failed tile, and
-- the map leaves dark ground there.
module Viewer.MapTile
  ( MapTile
  , fetchMapTile
  , decodeMapTile
  , mapTileMaxBytes
  , bodyUpTo
  , atMost
  ) where

import Control.Concurrent (forkIO, killThread)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, bracket, try)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BU
import qualified Data.Vector.Storable as VS
import Data.Word (Word32, Word8)
import Foreign.C.Types (CChar, CInt (..))
import Foreign.ForeignPtr (mallocForeignPtrBytes, withForeignPtr)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek)
import qualified Network.HTTP.Types.Status as HT
import System.IO (hFlush, stdout)
import System.Timeout (timeout)
import qualified Viewer.ReplayHttpClient as HC

-- | Width, height, RGBA.
type MapTile = (Word32, Word32, VS.Vector Word8)

-- cbits/map_tile_jpeg.c. "safe": it takes milliseconds, and a garbage collection (so a frame) must not wait for it.
foreign import ccall safe "og_map_tile_decode"
  c_decode :: Ptr CChar -> CInt -> Ptr CInt -> Ptr CInt -> IO (Ptr Word8)
foreign import ccall unsafe "og_map_tile_free"
  c_free :: Ptr Word8 -> IO ()

mapTileMaxBytes :: Int
mapTileMaxBytes = 1024 * 1024

-- | Fetch and decode one tile, on the caller's thread (never the render thread). Never throws.
fetchMapTile :: HC.Manager -> String -> IO (Maybe MapTile)
fetchMapTile manager url = atMost 30000000 $ do
  request <- HC.parseRequest url
  HC.withResponse request manager $ \response -> do
    -- Read before the status is looked at: a body read to its end leaves the connection open for the next tile.
    body <- bodyUpTo mapTileMaxBytes (HC.brRead (HC.responseBody response))
    let status = HT.statusCode (HC.responseStatus response)
    if status < 200 || status >= 300 then pure Nothing else do   -- no region there
      tile <- maybe (pure (Left "over 1 MB")) decodeMapTile body
      case tile of
        Right t  -> pure (Just t)
        Left why -> Nothing <$ (putStrLn ("[MAP] a tile was refused: " ++ why ++ ", " ++ url) >> hFlush stdout)
{-# INLINE fetchMapTile #-}

-- | The picture, or why it is none. Everything is computed here: the render thread gets plain values.
decodeMapTile :: BS.ByteString -> IO (Either String MapTile)
decodeMapTile jpg
  | BS.length jpg > mapTileMaxBytes = pure (Left "over 1 MB")
  | not whole  = pure (Left "not a whole JPEG")
  | scans > 64 = pure (Left "more than 64 scans")
  | otherwise  = BU.unsafeUseAsCStringLen jpg $ \(p, n) -> alloca $ \pw -> alloca $ \ph ->
      bracket (c_decode p (fromIntegral n) pw ph) c_free $ \rgba ->
        if rgba == nullPtr then pure (Left "damaged, over 512 x 512 or not a JPEG") else do
          cw <- peek pw
          ch <- peek ph
          let !w = fromIntegral cw :: Word32
              !h = fromIntegral ch :: Word32
              !size = fromIntegral cw * fromIntegral ch * 4 :: Int
          fp <- mallocForeignPtrBytes size
          withForeignPtr fp $ \to -> copyBytes to rgba size
          let !pixels = VS.unsafeFromForeignPtr0 fp size
          pure (Right (w, h, pixels))
  where
    -- In a JPEG's data an FF is followed by 00 or by a restart mark, so FF DA only ever starts a scan and FF D9 only ever
    -- ends the picture. The decoder looks at neither: it shows a cut-off file with grey for the rest, and it goes over the
    -- whole picture once per scan (files have 1 to 10), so 1 MB of empty scans would keep it busy for minutes.
    marks = [BU.unsafeIndex jpg (i + 1) | i <- BS.elemIndices 0xFF jpg, i + 1 < BS.length jpg]
    scans = length (filter (== 0xDA) marks)
    whole = 0xD9 `elem` takeWhile (/= 0xDA) (reverse marks)
{-# INLINE decodeMapTile #-}

-- | The whole body, or Nothing as soon as it is longer than the limit (it is not read any further then).
bodyUpTo :: Int -> IO BS.ByteString -> IO (Maybe BS.ByteString)
bodyUpTo limit next = go 0 []
  where
    go !n got = do
      piece <- next
      let !n' = n + BS.length piece
      if BS.null piece then pure (Just (BS.concat (reverse got)))
        else if n' > limit then pure Nothing
        else go n' (piece : got)
{-# INLINE bodyUpTo #-}

-- | The answer, or Nothing when the work throws or takes longer than so many microseconds. 'timeout' around the work would
-- not do: on Windows a read from a socket blocks outside Haskell, where no exception reaches it. So the work has a thread
-- of its own, and we stop waiting for that thread.
atMost :: Int -> IO (Maybe a) -> IO (Maybe a)
atMost micros work = do
  box <- newEmptyMVar
  worker <- forkIO (try work >>= putMVar box)
  answer <- timeout micros (takeMVar box)
  case answer of
    Just (Right found)               -> pure found
    Just (Left (_ :: SomeException)) -> pure Nothing
    Nothing                          -> Nothing <$ forkIO (killThread worker)
{-# INLINE atMost #-}
