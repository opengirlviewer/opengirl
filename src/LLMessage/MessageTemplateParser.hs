-- | Message template parser.
-- Replaces llmessagetemplateparser.h. Parses the SL message_template.msg
-- file format into MessageTemplate structures.
module LLMessage.MessageTemplateParser
  ( -- * Tokenizer
    TemplateTokenizer(..)
  , newTemplateTokenizer
  , tokAtEOF
  , tokNext
  , tokWant
    -- * Parser
  , parseTemplateFile
  , parseTemplateString
  ) where

import Data.IORef
import qualified Data.Map.Strict as Map

import LLMessage.MessageTemplate

-- | Simple tokenizer for the message template file format.
data TemplateTokenizer = TemplateTokenizer
  { ttTokens  :: !(IORef [String])
  , ttLine    :: !(IORef Int)
  }

-- | Create a tokenizer from file contents.
newTemplateTokenizer :: String -> IO TemplateTokenizer
newTemplateTokenizer contents = do
  let toks = tokenize contents
  TemplateTokenizer <$> newIORef toks <*> newIORef 1

-- | Tokenize template file — splits on whitespace, strips comments.
tokenize :: String -> [String]
tokenize = concatMap tokenizeLine . lines
  where
    tokenizeLine line =
      let stripped = takeWhile (/= '/') line  -- strip // comments
      in words stripped

-- | Check if at end of tokens.
tokAtEOF :: TemplateTokenizer -> IO Bool
tokAtEOF tt = null <$> readIORef (ttTokens tt)

-- | Get next token.
tokNext :: TemplateTokenizer -> IO (Maybe String)
tokNext tt = do
  toks <- readIORef (ttTokens tt)
  case toks of
    [] -> pure Nothing
    (t:rest) -> do
      writeIORef (ttTokens tt) rest
      pure (Just t)

-- | Check if next token matches expected, consume if so.
tokWant :: TemplateTokenizer -> String -> IO Bool
tokWant tt expected = do
  toks <- readIORef (ttTokens tt)
  case toks of
    (t:rest) | t == expected -> do
      writeIORef (ttTokens tt) rest
      pure True
    _ -> pure False

-- | Parse a template file string into a list of message templates.
-- Returns (version, templates).
parseTemplateString :: String -> IO (Float, [MessageTemplate])
parseTemplateString contents = do
  tt <- newTemplateTokenizer contents
  -- Try to read version
  ver <- parseVersion tt
  templates <- parseMessages tt []
  pure (ver, templates)

-- | Parse a template file from disk.
parseTemplateFile :: FilePath -> IO (Float, [MessageTemplate])
parseTemplateFile path = do
  contents <- readFile path
  parseTemplateString contents

-- | Parse version header.
parseVersion :: TemplateTokenizer -> IO Float
parseVersion tt = do
  _ <- tokWant tt "version"
  tok <- tokNext tt
  case tok of
    Just v  -> pure (read v :: Float)
    Nothing -> pure 2.0

-- | Parse all message definitions.
parseMessages :: TemplateTokenizer -> [MessageTemplate] -> IO [MessageTemplate]
parseMessages tt acc = do
  eof <- tokAtEOF tt
  if eof
    then pure (reverse acc)
    else do
      tok <- tokNext tt
      case tok of
        Just "{" -> do
          tpl <- parseOneMessage tt
          parseMessages tt (tpl : acc)
        _ -> parseMessages tt acc  -- skip unrecognized tokens

-- | Parse a single message definition.
parseOneMessage :: TemplateTokenizer -> IO MessageTemplate
parseOneMessage tt = do
  -- Name
  mName <- tokNext tt
  let name = maybe "Unknown" id mName
  -- Frequency
  mFreq <- tokNext tt
  let freq = case mFreq of
        Just "High"   -> MFT_HIGH
        Just "Medium" -> MFT_MEDIUM
        Just "Low"    -> MFT_LOW
        Just "Fixed"  -> MFT_LOW
        _             -> MFT_LOW
  -- Message number
  mNum <- tokNext tt
  let num = case mNum of
        Just n -> case reads n of
          [(v, _)] -> v
          _ -> case reads n of  -- try hex
            [(v, _)] -> v
            _ -> 0
        Nothing -> 0
  let tpl0 = newMessageTemplate name num freq
  -- Parse blocks until closing }
  parseBlocks tt tpl0

-- | Parse blocks within a message until }.
parseBlocks :: TemplateTokenizer -> MessageTemplate -> IO MessageTemplate
parseBlocks tt tpl = do
  tok <- tokNext tt
  case tok of
    Just "}" -> pure tpl
    Just "{" -> do
      blk <- parseOneBlock tt
      parseBlocks tt (addBlockToTemplate tpl blk)
    Just "Trusted"        -> parseBlocks tt tpl { mtTrust = MT_TRUST }
    Just "NotTrusted"     -> parseBlocks tt tpl { mtTrust = MT_NOTRUST }
    Just "Zerocoded"      -> parseBlocks tt tpl { mtEncoding = ME_ZEROCODED }
    Just "Unencoded"      -> parseBlocks tt tpl
    Just "UDPDeprecated"  -> parseBlocks tt tpl
    Just "Deprecated"     -> parseBlocks tt tpl
    Just "UDPBlackListed" -> parseBlocks tt tpl
    Just "NotDeprecated"  -> parseBlocks tt tpl
    _ -> parseBlocks tt tpl  -- skip unknown tokens

-- | Parse a single block definition.
parseOneBlock :: TemplateTokenizer -> IO MessageBlock
parseOneBlock tt = do
  mName <- tokNext tt
  let name = maybe "Unknown" id mName
  mType <- tokNext tt
  let (btype, count) = case mType of
        Just "Single"   -> (MBT_SINGLE, 1)
        Just "Multiple" -> (MBT_MULTIPLE, 0)
        Just "Variable" -> (MBT_VARIABLE, 0)
        _               -> (MBT_SINGLE, 1)
  -- If Multiple, read count
  count' <- case btype of
    MBT_MULTIPLE -> do
      mC <- tokNext tt
      pure $ case mC of
        Just c -> case reads c of
          [(v, _)] -> v
          _ -> 1
        Nothing -> 1
    _ -> pure count
  let blk0 = newMessageBlock name btype count'
  -- Parse variables until closing }
  parseVariables tt blk0

-- | Parse variables within a block until }.
parseVariables :: TemplateTokenizer -> MessageBlock -> IO MessageBlock
parseVariables tt blk = do
  tok <- tokNext tt
  case tok of
    Just "}" -> pure blk
    Just "{" -> do
      var <- parseOneVariable tt
      parseVariables tt (addVariableToBlock blk var)
    _ -> parseVariables tt blk

-- | Parse a single variable definition.
parseOneVariable :: TemplateTokenizer -> IO MessageVariable
parseOneVariable tt = do
  mName <- tokNext tt
  let name = maybe "Unknown" id mName
  mType <- tokNext tt
  let vtype = parseVarType (maybe "" id mType)
  mSize <- tokNext tt
  let size = case mSize of
        Just "}" -> 0  -- no explicit size
        Just s -> case reads s of
          [(v, _)] -> v
          _ -> defaultVarSize vtype
        Nothing -> defaultVarSize vtype
  -- consume closing } if we didn't already
  case mSize of
    Just "}" -> pure ()
    _ -> do _ <- tokWant tt "}"; pure ()
  pure $ newMessageVariable name vtype (fromIntegral size)

-- | Parse variable type string.
parseVarType :: String -> MsgVariableType
parseVarType "Null"    = MVT_NULL
parseVarType "Fixed"   = MVT_FIXED
parseVarType "Variable" = MVT_VARIABLE
parseVarType "U8"      = MVT_U8
parseVarType "U16"     = MVT_U16
parseVarType "U32"     = MVT_U32
parseVarType "U64"     = MVT_U64
parseVarType "S8"      = MVT_S8
parseVarType "S16"     = MVT_S16
parseVarType "S32"     = MVT_S32
parseVarType "F32"     = MVT_F32
parseVarType "F64"     = MVT_F64
parseVarType "LLVector3"  = MVT_LLVector3
parseVarType "LLVector3d" = MVT_LLVector3d
parseVarType "LLVector4"  = MVT_LLVector4
parseVarType "LLQuaternion" = MVT_LLQuaternion
parseVarType "LLUUID"     = MVT_LLUUID
parseVarType "BOOL"       = MVT_BOOL
parseVarType "IPADDR"     = MVT_IP_ADDR
parseVarType "IPPORT"     = MVT_IP_PORT
parseVarType _            = MVT_VARIABLE

-- | Default size for a variable type.
defaultVarSize :: MsgVariableType -> Int
defaultVarSize MVT_U8          = 1
defaultVarSize MVT_U16         = 2
defaultVarSize MVT_U32         = 4
defaultVarSize MVT_U64         = 8
defaultVarSize MVT_S8          = 1
defaultVarSize MVT_S16         = 2
defaultVarSize MVT_S32         = 4
defaultVarSize MVT_F32         = 4
defaultVarSize MVT_F64         = 8
defaultVarSize MVT_LLVector3   = 12
defaultVarSize MVT_LLVector3d  = 24
defaultVarSize MVT_LLVector4   = 16
defaultVarSize MVT_LLQuaternion = 12
defaultVarSize MVT_LLUUID      = 16
defaultVarSize MVT_BOOL        = 1
defaultVarSize MVT_IP_ADDR     = 4
defaultVarSize MVT_IP_PORT     = 2
defaultVarSize _               = 0
