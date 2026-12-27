{-# LANGUAGE OverloadedStrings #-}
-- | Which files a model file may name. Models come from anybody, so a file name inside one only ever means a file that
-- lies beside the model: one plain name, nothing that points anywhere else. The mesh uploader also follows a name into
-- a folder beside the model, because many models from the web keep their pictures in one.
module Viewer.Mesh.SiblingFile
  ( siblingUri
  , siblingPath
  , siblingName
  ) where

import Data.Bits (shiftL, (.|.))
import qualified Data.ByteString as BS
import Data.Char (isControl)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word8)

-- | A glTF file reference. glTF names are URIs ("my%20model.bin"), so the name on disk is the decoded one.
-- Left = why the file will not be opened, in words for the user.
siblingUri :: Text -> Either String FilePath
siblingUri = reference (: [])
{-# INLINE siblingUri #-}

-- | The same, but the file may lie in a folder beside the model: "textures/wood.png". Each part of the path is judged
-- as a name of its own, so there is no way out of the model's folder.
siblingPath :: Text -> Either String FilePath
siblingPath = reference (\t -> T.splitOn "/" (fromMaybe t (T.stripPrefix "./" t)))
{-# INLINE siblingPath #-}

-- | How a reference is taken apart into names, and the reference.
reference :: (Text -> [Text]) -> Text -> Either String FilePath
reference names uri = do
  stages <- decodings uri
  mapM_ (mapM_ plainName . names) stages
  fits (case stages of
    (_ : decoded : _) -> decoded
    _                 -> uri)

-- | A reference that is a plain name and not a URI (the material file of an .obj). It is read exactly as written; its
-- decoded forms have to be plain too.
siblingName :: Text -> Either String FilePath
siblingName name = do
  stages <- decodings name
  mapM_ plainName stages
  fits name
{-# INLINE siblingName #-}

fits :: Text -> Either String FilePath
fits n
  | T.length n > 200 = refuse n "is too long"
  | otherwise        = Right (T.unpack n)

plainName :: Text -> Either String ()
plainName n
  | T.null n                    = refuse n "is empty"
  | T.any isControl n           = refuse n "has control characters in it"
  | hasAny "/\\:"               = refuse n "is a path, not a file name"
  | ".." `T.isInfixOf` n        = refuse n "points outside the model's folder"
  | hasAny "<>\"|?*"            = refuse n "is not a name a file can have"
  | T.head n == ' ' || T.last n `elem` (" ." :: String)
                                = refuse n "starts with a space, or ends with a space or a dot"
  | isDeviceName n              = refuse n "is a Windows device, not a file"
  | otherwise                   = Right ()
  where
    hasAny :: String -> Bool
    hasAny cs = T.any (`elem` cs) n

-- | Windows opens these as devices, with or without an ending ("NUL", "com1.bin").
isDeviceName :: Text -> Bool
isDeviceName n = base `elem` ["CON", "PRN", "AUX", "NUL", "CONIN$", "CONOUT$", "CLOCK$"] || isPort
  where
    base   = T.toUpper (T.dropWhileEnd (== ' ') (T.takeWhile (/= '.') n))
    isPort = T.length base == 4 && T.take 3 base `elem` ["COM", "LPT"]
             && T.last base `elem` ("0123456789\185\178\179" :: String)   -- superscript 1 2 3 count as digits there

-- | The name itself, then each further percent-decoding of it until nothing changes, so a name that is encoded twice
-- is judged by what it hides. Decoding makes a list of all bytes, about forty times the size of the name, so a name that
-- is far too long is refused first (200 letters are at most 4000 characters, even encoded twice).
decodings :: Text -> Either String [Text]
decodings name
  | T.compareLength name 4000 == GT = refuse name "is too long"
  | otherwise                       = go (4 :: Int) name
  where
    go left t
      | left < 0  = refuse t "is percent-encoded too many times"
      | otherwise = case percentDecode t of
          Nothing            -> refuse t "has a percent code that is not text"
          Just d | d == t    -> Right [t]
                 | otherwise -> (t :) <$> go (left - 1) d

-- | One round of percent-decoding. A '%' without two hex digits stays as it is. Nothing = the bytes are not text.
percentDecode :: Text -> Maybe Text
percentDecode = either (const Nothing) Just . TE.decodeUtf8' . BS.pack . go . BS.unpack . TE.encodeUtf8
  where
    go :: [Word8] -> [Word8]
    go (37 : a : b : rest)
      | Just hi <- hex a, Just lo <- hex b = ((hi `shiftL` 4) .|. lo) : go rest
    go (c : rest) = c : go rest
    go []         = []
    hex :: Word8 -> Maybe Word8
    hex w
      | w >= 48 && w <= 57  = Just (w - 48)
      | w >= 65 && w <= 70  = Just (w - 55)
      | w >= 97 && w <= 102 = Just (w - 87)
      | otherwise           = Nothing

refuse :: Text -> String -> Either String a
refuse n why = Left ("This model names a file we will not open: \"" ++ shown ++ "\" " ++ why
                     ++ ". Keep all of the model's files in one folder, or export it as a single .glb file.")
  where shown = map (\c -> if isControl c then '?' else c) (T.unpack (T.take 80 n))
