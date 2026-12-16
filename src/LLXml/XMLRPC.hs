-- | XMLRPC encoder/decoder for SL login protocol.
-- Encodes methodCall, decodes methodResponse, using XmlTree as the XML layer.
-- XMLRPC values map to a simple Haskell ADT (not LLSD — XMLRPC has its own type system).
module LLXml.XMLRPC
  ( -- * XMLRPC Value type
    XmlRpcValue(..)
    -- * Encoding
  , encodeMethodCall
    -- * Decoding
  , decodeMethodResponse
  , decodeMethodCall
    -- * Value helpers
  , lookupStruct
  , rpcString
  , rpcInt
  , rpcBool
  , rpcDouble
  ) where

import Data.Char (isSpace)
import qualified Data.Map.Strict as Map

import LLXml.XmlTree

-- | XMLRPC value types (subset needed for SL login).
data XmlRpcValue
  = RpcString  !String
  | RpcInt     !Int
  | RpcBool    !Bool
  | RpcDouble  !Double
  | RpcArray   ![XmlRpcValue]
  | RpcStruct  !(Map.Map String XmlRpcValue)
  deriving (Show, Eq)

-- ============================================================
-- Encoding
-- ============================================================

-- | Encode an XMLRPC methodCall to XML string.
encodeMethodCall :: String -> [XmlRpcValue] -> String
encodeMethodCall method params =
  "<?xml version=\"1.0\"?>\n"
  ++ "<methodCall>\n"
  ++ "  <methodName>" ++ escapeXml method ++ "</methodName>\n"
  ++ "  <params>\n"
  ++ concatMap (\p -> "    <param>\n" ++ encodeValue 6 p ++ "    </param>\n") params
  ++ "  </params>\n"
  ++ "</methodCall>\n"

encodeValue :: Int -> XmlRpcValue -> String
encodeValue n val =
  let ind = replicate n ' '
  in case val of
    RpcString s  -> ind ++ "<value><string>" ++ escapeXml s ++ "</string></value>\n"
    RpcInt i     -> ind ++ "<value><i4>" ++ show i ++ "</i4></value>\n"
    RpcBool b    -> ind ++ "<value><boolean>" ++ (if b then "1" else "0") ++ "</boolean></value>\n"
    RpcDouble d  -> ind ++ "<value><double>" ++ show d ++ "</double></value>\n"
    RpcArray xs  ->
      ind ++ "<value><array><data>\n"
      ++ concatMap (encodeValue (n+2)) xs
      ++ ind ++ "</data></array></value>\n"
    RpcStruct m  ->
      ind ++ "<value><struct>\n"
      ++ concatMap (encodeMember (n+2)) (Map.toList m)
      ++ ind ++ "</struct></value>\n"

encodeMember :: Int -> (String, XmlRpcValue) -> String
encodeMember n (k, v) =
  let ind = replicate n ' '
  in ind ++ "<member>\n"
     ++ ind ++ "  <name>" ++ escapeXml k ++ "</name>\n"
     ++ encodeValue (n+2) v
     ++ ind ++ "</member>\n"

-- ============================================================
-- Decoding
-- ============================================================

-- | Decode an XMLRPC methodResponse from XML string.
-- Returns Right value on success, Left (faultCode, faultString) on fault,
-- or Left (-1, errorMsg) on parse error.
decodeMethodResponse :: String -> Either (Int, String) XmlRpcValue
decodeMethodResponse xml =
  case parseXmlString xml of
    Left err -> Left (-1, "XML parse error: " ++ err)
    Right root
      | xnName root /= "methodResponse" ->
          Left (-1, "Expected <methodResponse>, got <" ++ xnName root ++ ">")
      | otherwise ->
          case xmlChildByName root "fault" of
            Just faultNode -> decodeFault faultNode
            Nothing ->
              case xmlChildByName root "params" of
                Nothing -> Left (-1, "No <params> or <fault> in response")
                Just paramsNode ->
                  case xmlChildByName paramsNode "param" of
                    Nothing -> Left (-1, "No <param> in <params>")
                    Just paramNode ->
                      case xmlChildByName paramNode "value" of
                        Nothing -> Left (-1, "No <value> in <param>")
                        Just valueNode ->
                          case decodeValueNode valueNode of
                            Nothing -> Left (-1, "Failed to decode value")
                            Just v  -> Right v

-- | Decode an XMLRPC methodCall: the method name and its params.  The
-- server's side of 'encodeMethodCall' (used by the mock login server test).
decodeMethodCall :: String -> Either String (String, [XmlRpcValue])
decodeMethodCall xml =
  case parseXmlString xml of
    Left err -> Left ("XML parse error: " ++ err)
    Right root
      | xnName root /= "methodCall" ->
          Left ("Expected <methodCall>, got <" ++ xnName root ++ ">")
      | otherwise -> do
          method <- maybe (Left "No <methodName>") (Right . trim . xnText)
                      (xmlChildByName root "methodName")
          let paramNodes = maybe [] (`xmlChildrenByName` "param")
                             (xmlChildByName root "params")
              decodeParam node =
                maybe (Left "Bad <param>") Right
                  (xmlChildByName node "value" >>= decodeValueNode)
          params <- mapM decodeParam paramNodes
          Right (method, params)

decodeFault :: XmlNode -> Either (Int, String) XmlRpcValue
decodeFault faultNode =
  case xmlChildByName faultNode "value" of
    Nothing -> Left (-1, "No <value> in <fault>")
    Just valueNode ->
      case decodeValueNode valueNode of
        Just (RpcStruct m) ->
          let code = case Map.lookup "faultCode" m of
                       Just (RpcInt i) -> i
                       _               -> -1
              msg  = case Map.lookup "faultString" m of
                       Just (RpcString s) -> s
                       _                  -> "Unknown fault"
          in Left (code, msg)
        _ -> Left (-1, "Fault value is not a struct")

-- | Decode a <value> node into XmlRpcValue.
decodeValueNode :: XmlNode -> Maybe XmlRpcValue
decodeValueNode node =
  case xnChildren node of
    [] ->
      -- bare <value>text</value> is treated as string
      Just (RpcString (xnText node))
    (child:_) -> decodeTypedValue child

decodeTypedValue :: XmlNode -> Maybe XmlRpcValue
decodeTypedValue node = case xnName node of
  "string"  -> Just (RpcString (xnText node))
  "int"     -> RpcInt <$> readIntChecked (trim (xnText node))
  "i4"      -> RpcInt <$> readIntChecked (trim (xnText node))
  "boolean" -> case trim (xnText node) of
                 "1"     -> Just (RpcBool True)
                 "0"     -> Just (RpcBool False)
                 "true"  -> Just (RpcBool True)
                 "false" -> Just (RpcBool False)
                 _       -> Nothing
  "double"  -> RpcDouble <$> readDoubleChecked (trim (xnText node))
  "array"   -> decodeArray node
  "struct"  -> decodeStruct node
  _         -> Nothing  -- unknown type

decodeArray :: XmlNode -> Maybe XmlRpcValue
decodeArray node = do
  dataNode <- xmlChildByName node "data"
  let valueNodes = xmlChildrenByName dataNode "value"
  vals <- mapM decodeValueNode valueNodes
  Just (RpcArray vals)

decodeStruct :: XmlNode -> Maybe XmlRpcValue
decodeStruct node = do
  let members = xmlChildrenByName node "member"
  pairs <- mapM decodeMember members
  Just (RpcStruct (Map.fromList pairs))

decodeMember :: XmlNode -> Maybe (String, XmlRpcValue)
decodeMember node = do
  nameNode  <- xmlChildByName node "name"
  valueNode <- xmlChildByName node "value"
  val       <- decodeValueNode valueNode
  Just (xnText nameNode, val)

-- ============================================================
-- Value helpers
-- ============================================================

-- | Look up a key in an RpcStruct.
lookupStruct :: String -> XmlRpcValue -> Maybe XmlRpcValue
lookupStruct key (RpcStruct m) = Map.lookup key m
lookupStruct _ _               = Nothing

-- | Extract string value.
rpcString :: XmlRpcValue -> Maybe String
rpcString (RpcString s) = Just s
rpcString _             = Nothing

-- | Extract int value.
rpcInt :: XmlRpcValue -> Maybe Int
rpcInt (RpcInt i) = Just i
rpcInt _          = Nothing

-- | Extract bool value.
rpcBool :: XmlRpcValue -> Maybe Bool
rpcBool (RpcBool b) = Just b
rpcBool _           = Nothing

-- | Extract double value.
rpcDouble :: XmlRpcValue -> Maybe Double
rpcDouble (RpcDouble d) = Just d
rpcDouble _             = Nothing

-- ============================================================
-- Internal helpers
-- ============================================================

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

readMaybe :: Read a => String -> Maybe a
readMaybe s = case reads s of
  [(v, "")] -> Just v
  _         -> Nothing

-- R2-37: `readMaybe @Int` silently WRAPS an over-range literal (Read Int reads
-- an Integer then fromInteger-wraps) — a login server sending an over-range
-- circuit_code/sim_port became a wrong Word32/port + a graceful login failure.
-- Parse via Integer + an explicit Int-range check; reject NaN/Infinity doubles.
readIntChecked :: String -> Maybe Int
readIntChecked s = case reads s :: [(Integer, String)] of
  [(v, "")] | v >= toInteger (minBound :: Int) && v <= toInteger (maxBound :: Int)
              -> Just (fromInteger v)
  _         -> Nothing

readDoubleChecked :: String -> Maybe Double
readDoubleChecked s = case reads s :: [(Double, String)] of
  [(v, "")] | not (isNaN v) && not (isInfinite v) -> Just v
  _         -> Nothing
