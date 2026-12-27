{-# LANGUAGE OverloadedStrings #-}

-- | [BETAGATE] Read the beta manifest's JSON into a 'RawManifest' (item 42, 2026-12-06). Every field is optional
-- and a field of the wrong JSON type reads as absent, so one bad field never sinks the rest; the checks that
-- matter are in 'Viewer.BetaGate.validateManifest'. Not JSON, not an object, or over 64 KB = no manifest.
--
-- Schema 1 (docs/beta-gate/DESIGN.md sec 2, sample in docs/beta-gate/site/beta-manifest.json):
--
-- > { "schema": 1,
-- >   "newest": { "version": "2026.12.20.18.05", "installer_url": "https://...", "sha256": "<64 hex>",
-- >               "size": 123456789, "notes": "one line", "notes_url": "https://...", "required": false },
-- >   "oldest_allowed": "2026.12.01.00.00",
-- >   "extend": [ { "version": "2026.12.06.21.30", "until": "2027-04-01" } ],
-- >   "download_page": "https://opengirlviewer.com/" }
module Viewer.BetaManifest
  ( decodeManifest
  ) where

import Data.Aeson (FromJSON (..), Object, Value (..), eitherDecodeStrict', withObject, (.:?))
import Data.Aeson.Key (Key)
import Data.Aeson.Types (Parser, parseEither, parseMaybe)
import qualified Data.ByteString as BS
import Data.Foldable (toList)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T

import Viewer.BetaGate (RawExtension (..), RawManifest (..), RawNewest (..), maxManifestBytes)

-- | A leading UTF-8 byte-order mark (what some Windows editors save) is skipped; anything else that is not JSON
-- ignores the whole file.
decodeManifest :: BS.ByteString -> Either Text RawManifest
decodeManifest bs0
  | BS.length bs0 > maxManifestBytes = Left "manifest is over 64 KB"
  | otherwise = case eitherDecodeStrict' bs of
      Left e -> Left ("not JSON: " <> T.pack (take 120 e))
      Right v -> case parseEither rawManifest v of
        Left e -> Left ("not a manifest object: " <> T.pack (take 120 e))
        Right m -> Right m
  where
    bs = if BS.pack [0xEF, 0xBB, 0xBF] `BS.isPrefixOf` bs0 then BS.drop 3 bs0 else bs0
{-# INLINE decodeManifest #-}

rawManifest :: Value -> Parser RawManifest
rawManifest = withObject "manifest" $ \o -> do
  schema <- lenient o "schema"
  newestV <- field o "newest"
  oldest <- textField o "oldest_allowed"
  extV <- field o "extend"
  page <- textField o "download_page"
  let newest = newestV >>= parseMaybe rawNewest
      exts = case extV of
        Just (Array a) -> map rawExt (toList a)
        _ -> []
  pure (RawManifest schema newest oldest exts page)

rawNewest :: Value -> Parser RawNewest
rawNewest = withObject "newest" $ \o ->
  RawNewest <$> textField o "version" <*> textField o "installer_url" <*> textField o "sha256"
            <*> lenient o "size" <*> textField o "notes" <*> textField o "notes_url" <*> lenient o "required"

rawExt :: Value -> RawExtension
rawExt v = fromMaybe (RawExtension Nothing Nothing) (parseMaybe ext v)
  where ext = withObject "extend" $ \o -> RawExtension <$> textField o "version" <*> textField o "until"

field :: Object -> Key -> Parser (Maybe Value)
field o k = o .:? k

textField :: Object -> Key -> Parser (Maybe Text)
textField o k = do
  mv <- field o k
  pure $ case mv of
    Just (String t) -> Just t
    _ -> Nothing

-- | A number field; a wrong type (or a fraction, for an integer) reads as absent.
lenient :: FromJSON a => Object -> Key -> Parser (Maybe a)
lenient o k = do
  mv <- field o k
  pure (mv >>= parseMaybe parseJSON)
