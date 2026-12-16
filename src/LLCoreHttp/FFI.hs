{-# LANGUAGE ForeignFunctionInterface #-}
-- | C FFI exports for llcorehttp — HTTP request lifecycle.
module LLCoreHttp.FFI where

import Foreign.C.Types
import Foreign.C.String
import Foreign.Ptr
import Foreign.Marshal.Alloc
import Data.IORef
import Data.Word (Word32, Word64)
import qualified Data.Map.Strict as Map
import System.IO.Unsafe (unsafePerformIO)

import LLCoreHttp.Types
import LLCoreHttp.Constants
import LLCoreHttp.Headers
import LLCoreHttp.Options

-- ============================================================
-- HTTP system lifecycle
-- ============================================================

{-# NOINLINE httpInitialized #-}
httpInitialized :: IORef Bool
httpInitialized = unsafePerformIO (newIORef False)

-- | Initialize the HTTP subsystem.
foreign export ccall llhttp_init :: IO CInt
llhttp_init :: IO CInt
llhttp_init = do
  writeIORef httpInitialized True
  pure 0  -- HttpStatus OK

-- | Shutdown the HTTP subsystem.
foreign export ccall llhttp_shutdown :: IO ()
llhttp_shutdown :: IO ()
llhttp_shutdown = writeIORef httpInitialized False

-- ============================================================
-- Policy class management
-- ============================================================

-- | Create a new policy class. Returns policy ID.
foreign export ccall llhttp_create_policy_class :: IO Word32
llhttp_create_policy_class :: IO Word32
llhttp_create_policy_class = pure 1  -- stub: always return policy 1

-- ============================================================
-- Headers
-- ============================================================

{-# NOINLINE headerNextHandle #-}
headerNextHandle :: IORef Word64
headerNextHandle = unsafePerformIO (newIORef 1)

{-# NOINLINE headerStore #-}
headerStore :: IORef (Map.Map Word64 HttpHeaders)
headerStore = unsafePerformIO (newIORef Map.empty)

-- | Create empty headers. Returns handle.
foreign export ccall llhttp_headers_create :: IO Word64
llhttp_headers_create :: IO Word64
llhttp_headers_create = do
  h <- readIORef headerNextHandle
  modifyIORef' headerNextHandle (+1)
  modifyIORef' headerStore (Map.insert h emptyHeaders)
  pure h

-- | Add a header.
foreign export ccall llhttp_headers_add :: Word64 -> CString -> CString -> IO ()
llhttp_headers_add :: Word64 -> CString -> CString -> IO ()
llhttp_headers_add h keyStr valStr = do
  key <- peekCString keyStr
  val <- peekCString valStr
  store <- readIORef headerStore
  case Map.lookup h store of
    Just hdrs -> modifyIORef' headerStore (Map.insert h (appendHeader hdrs key val))
    Nothing   -> pure ()

-- | Destroy headers handle.
foreign export ccall llhttp_headers_destroy :: Word64 -> IO ()
llhttp_headers_destroy :: Word64 -> IO ()
llhttp_headers_destroy h = modifyIORef' headerStore (Map.delete h)

-- ============================================================
-- Options
-- ============================================================

{-# NOINLINE optNextHandle #-}
optNextHandle :: IORef Word64
optNextHandle = unsafePerformIO (newIORef 1)

{-# NOINLINE optStore #-}
optStore :: IORef (Map.Map Word64 HttpOptions)
optStore = unsafePerformIO (newIORef Map.empty)

-- | Create default options. Returns handle.
foreign export ccall llhttp_options_create :: IO Word64
llhttp_options_create :: IO Word64
llhttp_options_create = do
  h <- readIORef optNextHandle
  modifyIORef' optNextHandle (+1)
  modifyIORef' optStore (Map.insert h defaultHttpOptions)
  pure h

-- | Set timeout on options.
foreign export ccall llhttp_options_set_timeout :: Word64 -> CInt -> IO ()
llhttp_options_set_timeout :: Word64 -> CInt -> IO ()
llhttp_options_set_timeout h timeout = do
  store <- readIORef optStore
  case Map.lookup h store of
    Just opts -> modifyIORef' optStore (Map.insert h (opts { optTimeout = fromIntegral timeout }))
    Nothing   -> pure ()

-- | Set retries on options.
foreign export ccall llhttp_options_set_retries :: Word64 -> CInt -> IO ()
llhttp_options_set_retries :: Word64 -> CInt -> IO ()
llhttp_options_set_retries h retries = do
  store <- readIORef optStore
  case Map.lookup h store of
    Just opts -> modifyIORef' optStore (Map.insert h (opts { optRetries = fromIntegral retries }))
    Nothing   -> pure ()

-- | Destroy options handle.
foreign export ccall llhttp_options_destroy :: Word64 -> IO ()
llhttp_options_destroy :: Word64 -> IO ()
llhttp_options_destroy h = modifyIORef' optStore (Map.delete h)

-- ============================================================
-- Constants
-- ============================================================

-- | Get HTTP_OK status code.
foreign export ccall llhttp_status_ok :: IO CInt
llhttp_status_ok :: IO CInt
llhttp_status_ok = pure 200

-- | Get default policy ID.
foreign export ccall llhttp_default_policy_id :: IO Word32
llhttp_default_policy_id :: IO Word32
llhttp_default_policy_id = pure 0
