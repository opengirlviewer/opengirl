{-# LANGUAGE CPP, ForeignFunctionInterface #-}
module Main (main) where

import System.Exit (exitFailure)
#ifdef mingw32_HOST_OS
import Foreign (Ptr, allocaBytes)
import Foreign.C.Types (CChar, CUInt(..), CInt(..))
import Foreign.C.String (peekCString)
foreign import ccall safe "bg_dj_probe_mp3"
  probeMp3 :: Ptr CChar -> CUInt -> IO CInt

main :: IO ()
main = allocaBytes 1024 $ \buffer -> do
  rc <- probeMp3 buffer 1024
  text <- peekCString buffer
  putStrLn text
  if rc == 0 then pure () else exitFailure
#else
main :: IO ()
main = putStrLn "UNAVAILABLE Windows Media Foundation capability probe" >> exitFailure
#endif
