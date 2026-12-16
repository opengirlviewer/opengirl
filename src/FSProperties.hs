{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

-- | QuickCheck properties for the llfilesystem replacement.
--
-- Every exported pure function has at least one property.
-- IO operations are tested via integration tests in the test runner.

module FSProperties
  ( allFSProperties
  ) where

import Test.QuickCheck
import FSTypes
import FSDir
import FSDiskCache (metaDataToFilepath, uuidToSubdir)
import FSDirIterator (matchGlob)

import System.FilePath ((</>))
import Data.Char (isHexDigit, toLower)
import qualified Data.ByteString as BS
import Data.Word (Word8)

------------------------------------------------------------------------
-- Arbitrary instances
------------------------------------------------------------------------

instance Arbitrary UUID where
  arbitrary = UUID . BS.pack <$> vectorOf 16 (arbitrary :: Gen Word8)

instance Arbitrary AssetType where
  arbitrary = arbitraryBoundedEnum

instance Arbitrary ELLPath where
  arbitrary = arbitraryBoundedEnum

-- | Non-empty filename without path separators or forbidden chars.
newtype SafeFileName = SafeFileName { unSafeFileName :: String }
  deriving (Show)

instance Arbitrary SafeFileName where
  arbitrary = do
    len <- choose (1, 30)
    chars <- vectorOf len $ elements safeChars
    return $ SafeFileName chars
    where
      safeChars = ['a'..'z'] ++ ['A'..'Z'] ++ ['0'..'9'] ++ "_-."

-- | A simple extension without the dot.
newtype Extension = Extension { unExtension :: String }
  deriving (Show)

instance Arbitrary Extension where
  arbitrary = do
    len <- choose (1, 5)
    chars <- vectorOf len $ elements ['a'..'z']
    return $ Extension chars

------------------------------------------------------------------------
-- UUID properties
------------------------------------------------------------------------

-- | Round-trip: uuidFromString (uuidToString uuid) == uuid
prop_uuid_roundTrip :: UUID -> Bool
prop_uuid_roundTrip uuid =
  let s = uuidToString uuid
      uuid' = uuidFromString s
  in uuid == uuid'

-- | Null UUID has expected string form.
prop_uuid_null :: Bool
prop_uuid_null =
  uuidToString nullUUID == "00000000-0000-0000-0000-000000000000"

-- | UUID string has correct format (8-4-4-4-12).
prop_uuid_format :: UUID -> Bool
prop_uuid_format uuid =
  let s = uuidToString uuid
  in length s == 36
     && s !! 8  == '-'
     && s !! 13 == '-'
     && s !! 18 == '-'
     && s !! 23 == '-'
     && all (\c -> isHexDigit c || c == '-') s

-- | uuidFromString rejects invalid strings → returns nullUUID.
prop_uuid_invalid :: Bool
prop_uuid_invalid =
  uuidFromString "not-a-uuid" == nullUUID
  && uuidFromString "" == nullUUID
  && uuidFromString "xyz" == nullUUID

------------------------------------------------------------------------
-- Path manipulation properties
------------------------------------------------------------------------

-- | getBaseFileName with strip returns name without extension.
prop_getBaseFileName_strip :: SafeFileName -> Extension -> Bool
prop_getBaseFileName_strip (SafeFileName name) (Extension ext) =
  let path = "/some/dir/" ++ name ++ "." ++ ext
      result = getBaseFileName path True
  in result == name

-- | getBaseFileName without strip returns full filename.
prop_getBaseFileName_nostrip :: SafeFileName -> Extension -> Bool
prop_getBaseFileName_nostrip (SafeFileName name) (Extension ext) =
  let filename = name ++ "." ++ ext
      path = "/some/dir/" ++ filename
      result = getBaseFileName path False
  in result == filename

-- | getDirName extracts the directory portion.
prop_getDirName :: SafeFileName -> Bool
prop_getDirName (SafeFileName name) =
  getDirName ("/foo/bar" </> name) == "/foo/bar"

-- | getExtension extracts extension without dot.
prop_getExtension :: SafeFileName -> Extension -> Bool
prop_getExtension (SafeFileName name) (Extension ext) =
  getExtension (name ++ "." ++ ext) == ext

-- | getExtension returns empty for files without extension.
prop_getExtension_none :: SafeFileName -> Property
prop_getExtension_none (SafeFileName name) =
  not ('.' `elem` name) ==> getExtension name == ""

-- | appendPath joins paths correctly.
prop_appendPath :: Bool
prop_appendPath =
  appendPath "/foo" "bar" == "/foo/bar"
  && appendPath "/foo/" "bar" == "/foo/bar"
  && appendPath "" "bar" == "bar"
  && appendPath "/foo" "" == "/foo"

------------------------------------------------------------------------
-- Path resolution properties
------------------------------------------------------------------------

-- | A fixed config for testing.
testConfig :: DirConfig
testConfig = defaultDirConfig
  { dcAppName = "test"
  , dcExecutableDir = "/opt/test"
  , dcAppRODataDir = "/opt/test"
  , dcOSUserDir = "/home/user"
  , dcOSUserAppDir = "/home/user/.test"
  , dcLindenUserDir = "/home/user/.test"
  , dcChatLogsDir = "/home/user/.test/logs"
  , dcPerAccountChatLogsDir = "/home/user/.test/logs"
  , dcTempDir = "/tmp"
  , dcCacheDir = "/home/user/.test/cache"
  , dcWorkingDir = "/home/user"
  , dcSkinBaseDir = "/opt/test/skins"
  , dcSkinDir = "/opt/test/skins/default"
  , dcDefaultSkinDir = "/opt/test/skins/default"
  , dcUserSkinDir = "/home/user/.test/user_settings/skins"
  , dcDumpDir = "/tmp/test_dump"
  }

-- | LL_PATH_NONE returns the filename as-is.
prop_expandNone :: SafeFileName -> Bool
prop_expandNone (SafeFileName name) =
  getExpandedFilename testConfig LL_PATH_NONE name == name

-- | LL_PATH_CACHE resolves to cache dir + filename.
prop_expandCache :: SafeFileName -> Bool
prop_expandCache (SafeFileName name) =
  getExpandedFilename testConfig LL_PATH_CACHE name
    == "/home/user/.test/cache" </> name

-- | LL_PATH_LOGS resolves to logs dir + filename.
prop_expandLogs :: SafeFileName -> Bool
prop_expandLogs (SafeFileName name) =
  getExpandedFilename testConfig LL_PATH_LOGS name
    == "/home/user/.test/logs" </> name

-- | Empty filename returns the base directory.
prop_expandEmpty :: ELLPath -> Bool
prop_expandEmpty pathType =
  let result = getExpandedFilename testConfig pathType ""
  in case pathType of
       LL_PATH_NONE -> result == ""
       _            -> not (null result)

-- | resolvePath returns non-empty for all paths except NONE.
prop_resolvePath_nonEmpty :: ELLPath -> Bool
prop_resolvePath_nonEmpty pathType =
  case pathType of
    LL_PATH_NONE -> resolvePath testConfig pathType == ""
    _            -> not (null (resolvePath testConfig pathType))

------------------------------------------------------------------------
-- Disk cache properties
------------------------------------------------------------------------

-- | metaDataToFilepath produces a path under the cache dir.
prop_cachePathUnderDir :: UUID -> AssetType -> Bool
prop_cachePathUnderDir uuid at =
  let cacheDir = "/cache"
      path = metaDataToFilepath uuid at cacheDir
  in take 6 path == "/cache"

-- | metaDataToFilepath includes the correct extension.
prop_cachePathExtension :: UUID -> AssetType -> Bool
prop_cachePathExtension uuid at =
  let path = metaDataToFilepath uuid at "/cache"
      ext = assetTypeToExt at
  in ext `isSuffixOf'` path

-- | metaDataToFilepath includes the UUID string.
prop_cachePathContainsUUID :: UUID -> AssetType -> Bool
prop_cachePathContainsUUID uuid at =
  let path = metaDataToFilepath uuid at "/cache"
      uuidStr = uuidToString uuid
  in uuidStr `isInfixOf'` path

-- | uuidToSubdir returns a single hex character.
prop_subdir_singleHex :: UUID -> Bool
prop_subdir_singleHex uuid =
  let s = uuidToSubdir uuid
  in length s == 1 && isHexDigit (head s)

-- | Same UUID always maps to same subdir (deterministic).
prop_subdir_deterministic :: UUID -> Bool
prop_subdir_deterministic uuid =
  uuidToSubdir uuid == uuidToSubdir uuid

------------------------------------------------------------------------
-- Glob matching properties
------------------------------------------------------------------------

-- | "*" matches everything.
prop_glob_star :: String -> Bool
prop_glob_star s = matchGlob "*" s

-- | Empty pattern matches only empty string.
prop_glob_empty :: String -> Property
prop_glob_empty s =
  not (null s) ==> not (matchGlob "" s)

-- | "?" matches exactly one character.
prop_glob_question :: Char -> Bool
prop_glob_question c = matchGlob "?" [c]

-- | Literal pattern matches itself.
prop_glob_literal :: SafeFileName -> Bool
prop_glob_literal (SafeFileName name) =
  matchGlob name name

-- | "*.ext" matches files with that extension.
prop_glob_ext :: SafeFileName -> Extension -> Bool
prop_glob_ext (SafeFileName name) (Extension ext) =
  matchGlob ("*." ++ ext) (name ++ "." ++ ext)

-- | Glob is case-insensitive.
prop_glob_caseInsensitive :: SafeFileName -> Bool
prop_glob_caseInsensitive (SafeFileName name) =
  matchGlob (map toLower name) (map toLower name)
  && matchGlob (map toLower name) name

------------------------------------------------------------------------
-- Scrub filename properties
------------------------------------------------------------------------

-- | scrubFileName removes all forbidden characters.
prop_scrub_noForbidden :: String -> Bool
prop_scrub_noForbidden s =
  let scrubbed = scrubFileName s
  in all (`notElem` forbiddenFileChars) scrubbed

-- | scrubFileName preserves non-forbidden characters.
prop_scrub_preserves :: SafeFileName -> Bool
prop_scrub_preserves (SafeFileName name) =
  scrubFileName name == name  -- SafeFileName has no forbidden chars

-- | forbiddenFileChars contains the expected characters.
prop_forbidden_chars :: Bool
prop_forbidden_chars =
  all (`elem` forbiddenFileChars) "\\/:*?\"<>|"

------------------------------------------------------------------------
-- Helpers
------------------------------------------------------------------------

isSuffixOf' :: String -> String -> Bool
isSuffixOf' suffix str =
  let lenS = length suffix
      lenStr = length str
  in lenStr >= lenS && drop (lenStr - lenS) str == suffix

isInfixOf' :: String -> String -> Bool
isInfixOf' needle haystack = any (isPrefixOf' needle) (tails' haystack)

isPrefixOf' :: String -> String -> Bool
isPrefixOf' [] _ = True
isPrefixOf' _ [] = False
isPrefixOf' (x:xs) (y:ys) = x == y && isPrefixOf' xs ys

tails' :: [a] -> [[a]]
tails' [] = [[]]
tails' xs@(_:rest) = xs : tails' rest

------------------------------------------------------------------------
-- Collected properties
------------------------------------------------------------------------

allFSProperties :: [(String, Property)]
allFSProperties =
  [ -- UUID
    ("fs_uuid_roundTrip"         , property prop_uuid_roundTrip          )
  , ("fs_uuid_null"              , property prop_uuid_null               )
  , ("fs_uuid_format"            , property prop_uuid_format             )
  , ("fs_uuid_invalid"           , property prop_uuid_invalid            )
    -- Path manipulation
  , ("fs_getBaseFileName_strip"  , property prop_getBaseFileName_strip   )
  , ("fs_getBaseFileName_nostrip", property prop_getBaseFileName_nostrip )
  , ("fs_getDirName"             , property prop_getDirName              )
  , ("fs_getExtension"           , property prop_getExtension            )
  , ("fs_getExtension_none"      , property prop_getExtension_none       )
  , ("fs_appendPath"             , property prop_appendPath              )
    -- Path resolution
  , ("fs_expandNone"             , property prop_expandNone              )
  , ("fs_expandCache"            , property prop_expandCache             )
  , ("fs_expandLogs"             , property prop_expandLogs              )
  , ("fs_expandEmpty"            , property prop_expandEmpty             )
  , ("fs_resolvePath_nonEmpty"   , property prop_resolvePath_nonEmpty    )
    -- Disk cache
  , ("fs_cachePathUnderDir"      , property prop_cachePathUnderDir       )
  , ("fs_cachePathExtension"     , property prop_cachePathExtension      )
  , ("fs_cachePathContainsUUID"  , property prop_cachePathContainsUUID   )
  , ("fs_subdir_singleHex"       , property prop_subdir_singleHex        )
  , ("fs_subdir_deterministic"   , property prop_subdir_deterministic    )
    -- Glob matching
  , ("fs_glob_star"              , property prop_glob_star               )
  , ("fs_glob_empty"             , property prop_glob_empty              )
  , ("fs_glob_question"          , property prop_glob_question           )
  , ("fs_glob_literal"           , property prop_glob_literal            )
  , ("fs_glob_ext"               , property prop_glob_ext                )
  , ("fs_glob_caseInsensitive"   , property prop_glob_caseInsensitive    )
    -- Scrub
  , ("fs_scrub_noForbidden"      , property prop_scrub_noForbidden       )
  , ("fs_scrub_preserves"        , property prop_scrub_preserves         )
  , ("fs_forbidden_chars"        , property prop_forbidden_chars         )
  ]
