{-# LANGUAGE ForeignFunctionInterface #-}
-- | C FFI exports for llxml — XML DOM parsing and attribute access.
module LLXml.FFI where

import Foreign.C.Types
import Foreign.C.String
import Foreign.Ptr
import Foreign.Marshal.Alloc
import Data.IORef
import Data.Word (Word64)
import qualified Data.Map.Strict as Map
import System.IO.Unsafe (unsafePerformIO)

import LLXml.XmlTree

-- ============================================================
-- Global handle store for XML nodes
-- ============================================================

{-# NOINLINE xmlNextHandle #-}
xmlNextHandle :: IORef Word64
xmlNextHandle = unsafePerformIO (newIORef 1)

{-# NOINLINE xmlNodeStore #-}
xmlNodeStore :: IORef (Map.Map Word64 XmlNode)
xmlNodeStore = unsafePerformIO (newIORef Map.empty)

xmlAllocHandle :: IO Word64
xmlAllocHandle = do
  h <- readIORef xmlNextHandle
  modifyIORef' xmlNextHandle (+1)
  pure h

-- ============================================================
-- XML Parsing
-- ============================================================

-- | Parse XML from a string buffer. Returns handle to root node.
-- Returns 0 on parse failure.
foreign export ccall llxml_parse_string :: CString -> IO Word64
llxml_parse_string :: CString -> IO Word64
llxml_parse_string cstr = do
  str <- peekCString cstr
  case parseXmlString str of
    Right node -> do
      h <- xmlAllocHandle
      modifyIORef' xmlNodeStore (Map.insert h node)
      pure h
    Left _ -> pure 0

-- | Destroy an XML node handle.
foreign export ccall llxml_destroy :: Word64 -> IO ()
llxml_destroy :: Word64 -> IO ()
llxml_destroy h = modifyIORef' xmlNodeStore (Map.delete h)

-- ============================================================
-- XML Node Access
-- ============================================================

-- | Get node name. Caller must free.
foreign export ccall llxml_get_name :: Word64 -> IO CString
llxml_get_name :: Word64 -> IO CString
llxml_get_name h = do
  store <- readIORef xmlNodeStore
  case Map.lookup h store of
    Just node -> newCString (xnName node)
    Nothing   -> newCString ""

-- | Get node text value. Caller must free.
foreign export ccall llxml_get_value :: Word64 -> IO CString
llxml_get_value :: Word64 -> IO CString
llxml_get_value h = do
  store <- readIORef xmlNodeStore
  case Map.lookup h store of
    Just node -> newCString (xnText node)
    Nothing   -> newCString ""

-- | Check if node has attribute. Returns 1/0.
foreign export ccall llxml_has_attribute :: Word64 -> CString -> IO CInt
llxml_has_attribute :: Word64 -> CString -> IO CInt
llxml_has_attribute h attrStr = do
  store <- readIORef xmlNodeStore
  attr <- peekCString attrStr
  case Map.lookup h store of
    Just node -> pure (if Map.member attr (xnAttrs node) then 1 else 0)
    Nothing   -> pure 0

-- | Get attribute value as string. Caller must free.
foreign export ccall llxml_get_attribute :: Word64 -> CString -> IO CString
llxml_get_attribute :: Word64 -> CString -> IO CString
llxml_get_attribute h attrStr = do
  store <- readIORef xmlNodeStore
  attr <- peekCString attrStr
  case Map.lookup h store of
    Just node -> newCString (Map.findWithDefault "" attr (xnAttrs node))
    Nothing   -> newCString ""

-- | Get number of child nodes.
foreign export ccall llxml_child_count :: Word64 -> IO CInt
llxml_child_count :: Word64 -> IO CInt
llxml_child_count h = do
  store <- readIORef xmlNodeStore
  case Map.lookup h store of
    Just node -> pure (fromIntegral (length (xnChildren node)))
    Nothing   -> pure 0

-- | Get child node by index. Returns new handle (0 on failure).
foreign export ccall llxml_get_child :: Word64 -> CInt -> IO Word64
llxml_get_child :: Word64 -> CInt -> IO Word64
llxml_get_child h idx = do
  store <- readIORef xmlNodeStore
  case Map.lookup h store of
    Just node ->
      let children = xnChildren node
          i = fromIntegral idx
      in if i >= 0 && i < length children
         then do
           ch <- xmlAllocHandle
           modifyIORef' xmlNodeStore (Map.insert ch (children !! i))
           pure ch
         else pure 0
    Nothing -> pure 0

-- | Get first child node with given name. Returns new handle (0 on failure).
foreign export ccall llxml_get_child_by_name :: Word64 -> CString -> IO Word64
llxml_get_child_by_name :: Word64 -> CString -> IO Word64
llxml_get_child_by_name h nameStr = do
  store <- readIORef xmlNodeStore
  name <- peekCString nameStr
  case Map.lookup h store of
    Just node ->
      case filter (\c -> xnName c == name) (xnChildren node) of
        (child:_) -> do
          ch <- xmlAllocHandle
          modifyIORef' xmlNodeStore (Map.insert ch child)
          pure ch
        [] -> pure 0
    Nothing -> pure 0

-- | Free a C string allocated by llxml_* functions.
foreign export ccall llxml_free_string :: CString -> IO ()
llxml_free_string :: CString -> IO ()
llxml_free_string ptr = if ptr == nullPtr then pure () else free ptr
