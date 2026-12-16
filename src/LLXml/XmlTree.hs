-- | XML tree parser and node access.
-- Replaces LLXmlTree, LLXmlTreeNode, and LLXMLNode from Firestorm's llxml.
-- Pure Haskell recursive descent parser — no expat dependency.
module LLXml.XmlTree
  ( -- * XML Node
    XmlNode(..)
    -- * Parsing
  , parseXmlString
  , parseXmlFile
    -- * Node access
  , xmlName
  , xmlContents
  , xmlHasName
  , xmlHasContents
  , xmlChildren
  , xmlFirstChild
  , xmlChildByName
  , xmlChildrenByName
  , xmlAttr
    -- * Typed attribute getters
  , xmlAttrString
  , xmlAttrBool
  , xmlAttrS32
  , xmlAttrU32
  , xmlAttrF32
  , xmlAttrF64
  , xmlAttrUUID
    -- * XML generation
  , xmlToString
  , escapeXml
  ) where

import Data.Char (isSpace, isAlphaNum, toLower)
import Data.List (isPrefixOf)
import qualified Data.Map.Strict as Map

import LLCommon.Types (S32, U32, F32, F64)
import LLCommon.UUID (LLUUID, uuidFromString)

-- | An XML node with name, attributes, text content, and children.
data XmlNode = XmlNode
  { xnName     :: !String
  , xnAttrs    :: !(Map.Map String String)
  , xnText     :: !String         -- concatenated text content (not from children)
  , xnChildren :: ![XmlNode]
  } deriving (Show, Eq)

-- ============================================================
-- Node access functions
-- ============================================================

xmlName :: XmlNode -> String
xmlName = xnName

xmlContents :: XmlNode -> String
xmlContents = xnText

xmlHasName :: XmlNode -> String -> Bool
xmlHasName node name = xnName node == name

xmlHasContents :: XmlNode -> Bool
xmlHasContents node = not (null (xnText node))

xmlChildren :: XmlNode -> [XmlNode]
xmlChildren = xnChildren

xmlFirstChild :: XmlNode -> Maybe XmlNode
xmlFirstChild node = case xnChildren node of
  (c:_) -> Just c
  []    -> Nothing

xmlChildByName :: XmlNode -> String -> Maybe XmlNode
xmlChildByName node name =
  case filter (\c -> xnName c == name) (xnChildren node) of
    (c:_) -> Just c
    []    -> Nothing

xmlChildrenByName :: XmlNode -> String -> [XmlNode]
xmlChildrenByName node name = filter (\c -> xnName c == name) (xnChildren node)

xmlAttr :: XmlNode -> String -> Maybe String
xmlAttr node key = Map.lookup key (xnAttrs node)

-- ============================================================
-- Typed attribute getters
-- ============================================================

xmlAttrString :: XmlNode -> String -> Maybe String
xmlAttrString = xmlAttr

xmlAttrBool :: XmlNode -> String -> Maybe Bool
xmlAttrBool node key = case xmlAttr node key of
  Just s -> case map toLower s of
    "true"  -> Just True
    "1"     -> Just True
    "false" -> Just False
    "0"     -> Just False
    _       -> Nothing
  Nothing -> Nothing

-- R2-39: parse the integer attrs through Integer + an explicit min/maxBound
-- range check. `reads s :: [(Word32,_)]` / `[(Int32,_)]` silently WRAPS an
-- over-range or (for unsigned) negative literal (e.g. an untrusted .dae
-- `<accessor stride="-1">` -> 4294967295, or "2147483648" -> negative) instead
-- of returning Nothing — which downstream became a negative stride -> base<0 ->
-- worker death / silently-wrong geometry.
xmlAttrS32 :: XmlNode -> String -> Maybe S32
xmlAttrS32 node key = case xmlAttr node key of
  Just s -> case reads s :: [(Integer, String)] of
    [(v, "")] | v >= toInteger (minBound :: S32) && v <= toInteger (maxBound :: S32)
                -> Just (fromInteger v)
    _         -> Nothing
  Nothing -> Nothing

xmlAttrU32 :: XmlNode -> String -> Maybe U32
xmlAttrU32 node key = case xmlAttr node key of
  Just s -> case reads s :: [(Integer, String)] of
    [(v, "")] | v >= toInteger (minBound :: U32) && v <= toInteger (maxBound :: U32)
                -> Just (fromInteger v)
    _         -> Nothing
  Nothing -> Nothing

xmlAttrF32 :: XmlNode -> String -> Maybe F32
xmlAttrF32 node key = case xmlAttr node key of
  Just s -> case reads s of
    [(v, "")] | not (isNaN v) && not (isInfinite v) -> Just v
    _         -> Nothing
  Nothing -> Nothing

xmlAttrF64 :: XmlNode -> String -> Maybe F64
xmlAttrF64 node key = case xmlAttr node key of
  Just s -> case reads s of
    [(v, "")] | not (isNaN v) && not (isInfinite v) -> Just v
    _         -> Nothing
  Nothing -> Nothing

xmlAttrUUID :: XmlNode -> String -> Maybe LLUUID
xmlAttrUUID node key = xmlAttr node key >>= uuidFromString

-- ============================================================
-- XML generation
-- ============================================================

xmlToString :: XmlNode -> String
xmlToString node = renderNode 0 node
  where
    renderNode indent n =
      let ind = replicate (indent * 2) ' '
          attrs = concatMap renderAttr (Map.toList (xnAttrs n))
          hasKids = not (null (xnChildren n))
          hasTxt = not (null (xnText n))
      in if not hasKids && not hasTxt
         then ind ++ "<" ++ xnName n ++ attrs ++ " />\n"
         else ind ++ "<" ++ xnName n ++ attrs ++ ">"
              ++ (if hasTxt then escapeXml (xnText n) else "")
              ++ (if hasKids
                  then "\n" ++ concatMap (renderNode (indent + 1)) (xnChildren n) ++ ind
                  else "")
              ++ "</" ++ xnName n ++ ">\n"

    renderAttr (k, v) = " " ++ k ++ "=\"" ++ escapeXml v ++ "\""

escapeXml :: String -> String
escapeXml = concatMap esc
  where
    esc '&'  = "&amp;"
    esc '<'  = "&lt;"
    esc '>'  = "&gt;"
    esc '"'  = "&quot;"
    esc '\'' = "&apos;"
    esc c    = [c]

-- ============================================================
-- XML Parser (recursive descent)
-- ============================================================

parseXmlString :: String -> Either String XmlNode
parseXmlString input = case parseDocument (skipMisc input) of
  Right (node, _) -> Right node
  Left err        -> Left err

parseXmlFile :: FilePath -> IO (Either String XmlNode)
parseXmlFile path = parseXmlString <$> readFile path

-- | Skip whitespace, comments, processing instructions, DOCTYPE.
skipMisc :: String -> String
skipMisc s = case dropWhile isSpace s of
  ('<':'?':rest)                             -> skipMisc (skipUntil "?>" rest)
  ('<':'!':'-':'-':rest)                     -> skipMisc (skipUntil "-->" rest)
  ('<':'!':'D':'O':'C':'T':'Y':'P':'E':rest) -> skipMisc (skipDOCTYPE rest)
  other                                      -> other

skipUntil :: String -> String -> String
skipUntil _ [] = []
skipUntil needle s@(_:rest)
  | needle `isPrefixOf` s = drop (length needle) s
  | otherwise             = skipUntil needle rest

-- | DOCTYPE can contain nested [...] sections.
skipDOCTYPE :: String -> String
skipDOCTYPE = go (0 :: Int)
  where
    go _ []          = []
    go 0 ('>':rest)  = rest
    go n ('[':rest)  = go (n+1) rest
    go n (']':rest)  = go (max 0 (n-1)) rest
    go n (_:rest)    = go n rest

parseDocument :: String -> Either String (XmlNode, String)
parseDocument s = parseElement 0 (skipMisc s)

-- R2-15: depth-bounded recursive descent. parseElement/parseContent are
-- mutually recursive with no limit, so a malicious login/caps server returning
-- deeply-nested XML overflowed the (unguarded) login-thread stack and killed the
-- process. Cap nesting; a too-deep document returns Left (a clean parse error /
-- LoginXmlError) instead of crashing.
maxXmlDepth :: Int
maxXmlDepth = 256

parseElement :: Int -> String -> Either String (XmlNode, String)
parseElement depth _ | depth > maxXmlDepth =
  Left ("XML nesting too deep (>" ++ show maxXmlDepth ++ ")")
parseElement depth ('<':s) = do
  let (name, s1) = spanName s
  if null name
    then Left "Expected element name"
    else do
      (attrs, s2) <- parseAttributes s1
      case dropWhile isSpace s2 of
        ('/':'>':s3) -> Right (XmlNode name attrs "" [], s3)
        ('>':s3) -> do
          (children, txt, s4) <- parseContent depth name s3
          Right (XmlNode name attrs txt children, s4)
        rest -> Left ("Expected '>' or '/>' in <" ++ name ++ ">, got: " ++ take 20 rest)
parseElement _ s = Left ("Expected '<', got: " ++ take 20 s)

spanName :: String -> (String, String)
spanName = span isNameChar
  where isNameChar c = isAlphaNum c || c == '_' || c == '-' || c == '.' || c == ':'

parseAttributes :: String -> Either String (Map.Map String String, String)
parseAttributes = go Map.empty
  where
    go acc s = case dropWhile isSpace s of
      rest@('/':_) -> Right (acc, rest)
      rest@('>':_) -> Right (acc, rest)
      []           -> Left "Unexpected end of input in attributes"
      rest -> do
        let (aname, s1) = spanName rest
        if null aname
          then Left ("Unexpected char in attributes: " ++ take 20 rest)
          else case dropWhile isSpace s1 of
            ('=':s2) -> do
              (aval, s3) <- parseAttrValue (dropWhile isSpace s2)
              go (Map.insert aname aval acc) s3
            other -> -- boolean attribute (no value)
              go (Map.insert aname aname acc) other

parseAttrValue :: String -> Either String (String, String)
parseAttrValue ('"':s)  = let (val, rest) = break (== '"') s
                          in Right (decodeEntities val, drop 1 rest)
parseAttrValue ('\'':s) = let (val, rest) = break (== '\'') s
                          in Right (decodeEntities val, drop 1 rest)
parseAttrValue _        = Left "Expected quoted attribute value"

parseContent :: Int -> String -> String -> Either String ([XmlNode], String, String)
parseContent depth parentName = go [] []
  where
    go children textAcc s = case s of
      [] -> Left ("Unexpected end of input, expected </" ++ parentName ++ ">")
      ('<':'/':rest) ->
        let (closeName, rest2) = spanName rest
        in case dropWhile isSpace rest2 of
          ('>':rest3) | closeName == parentName ->
            Right (reverse children, concat (reverse textAcc), rest3)
          ('>':_) ->
            Left ("Mismatched close tag: expected </" ++ parentName
                  ++ ">, got </" ++ closeName ++ ">")
          _ -> Left ("Expected '>' after </" ++ closeName)
      ('<':'!':'-':'-':rest) ->
        go children textAcc (skipUntil "-->" rest)
      ('<':'!':'[':'C':'D':'A':'T':'A':'[':rest) ->
        let (cdata, rest2) = spanCDATA rest
        in go children (cdata : textAcc) rest2
      ('<':_) -> do
        (child, rest2) <- parseElement (depth + 1) s
        go (child : children) textAcc rest2
      _ ->
        let (txt, rest2) = break (== '<') s
        in go children (decodeEntities txt : textAcc) rest2

spanCDATA :: String -> (String, String)
spanCDATA [] = ("", "")
spanCDATA (']':']':'>':rest) = ("", rest)
spanCDATA (c:rest) = let (more, remaining) = spanCDATA rest
                     in (c:more, remaining)

-- | Char from a numeric XML entity, bounded to the valid codepoint range.
-- @toEnum@/@chr@ throws "chr: bad argument" for @n<0@ or @n>0x10FFFF@ (e.g. the
-- untrusted @&#9999999999;@), which would crash the lazily-forced parse on
-- attacker-controlled login/caps XML. Out-of-range -> U+FFFD replacement char.
safeChr :: Int -> Char
safeChr n
  | n >= 0 && n <= 0x10FFFF = toEnum n
  | otherwise               = '\xFFFD'

decodeEntities :: String -> String
decodeEntities [] = []
decodeEntities ('&':'a':'m':'p':';':rest)       = '&'  : decodeEntities rest
decodeEntities ('&':'l':'t':';':rest)            = '<'  : decodeEntities rest
decodeEntities ('&':'g':'t':';':rest)            = '>'  : decodeEntities rest
decodeEntities ('&':'q':'u':'o':'t':';':rest)    = '"'  : decodeEntities rest
decodeEntities ('&':'a':'p':'o':'s':';':rest)    = '\'' : decodeEntities rest
decodeEntities ('&':'#':'x':rest) =
  let (hexStr, afterSemi) = break (== ';') rest
  in case reads ("0x" ++ hexStr) :: [(Int, String)] of
    [(n, "")] -> safeChr n : decodeEntities (drop 1 afterSemi)
    _         -> decodeEntities (drop 1 afterSemi)
decodeEntities ('&':'#':rest) =
  let (numStr, afterSemi) = break (== ';') rest
  in case reads numStr :: [(Int, String)] of
    [(n, "")] -> safeChr n : decodeEntities (drop 1 afterSemi)
    _         -> decodeEntities (drop 1 afterSemi)
decodeEntities ('&':rest) =
  -- R2-38: unknown/unterminated entity reference. Emit a literal '&' and keep
  -- parsing `rest` — the old break-to-';' silently DISCARDED everything up to
  -- the next ';' ("Tom & Jerry Fans" -> "Tom " on a loose login-string field).
  '&' : decodeEntities rest
decodeEntities (c:rest) = c : decodeEntities rest
