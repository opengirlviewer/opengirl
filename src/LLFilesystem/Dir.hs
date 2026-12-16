-- | Directory utilities.
-- Replaces lldir.h. Path management and skin directory search.
module LLFilesystem.Dir
  ( ELLPath(..)
  , ESkinConstraint(..)
  , LLDir(..)
  , defaultDir
  , getExpandedFilename
  , getBaseFileName
  , getDirName
  , getExtension
  , appendPath
  , addPath
  , getScrubbedFileName
  , getForbiddenFileChars
  , pattern LL_PATH_NONE
  , pattern LL_PATH_USER_SETTINGS
  , pattern LL_PATH_APP_SETTINGS
  , pattern LL_PATH_PER_SL_ACCOUNT
  , pattern LL_PATH_CACHE
  , pattern LL_PATH_CHARACTER
  , pattern LL_PATH_HELP
  , pattern LL_PATH_LOGS
  , pattern LL_PATH_TEMP
  , pattern LL_PATH_SKINS
  , pattern LL_PATH_TOP_SKIN
  , pattern LL_PATH_CHAT_LOGS
  , pattern LL_PATH_PER_ACCOUNT_CHAT_LOGS
  , pattern LL_PATH_USER_SKIN
  , pattern LL_PATH_LOCAL_ASSETS
  , pattern LL_PATH_EXECUTABLE
  , pattern LL_PATH_DEFAULT_SKIN
  , pattern LL_PATH_FONTS
  , pattern LL_PATH_DUMP
  , pattern LL_PATH_TOP_SKINTHEME
  , pattern LL_PATH_FS_RESOURCES
  , pattern LL_PATH_FS_SOUND_CACHE
  , pattern LL_PATH_LAST
  , pattern DIR_XUI
  , pattern DIR_TEXTURES
  , pattern DIR_SKINBASE
  ) where

import Data.Word (Word32)
import Data.Char (toLower)
import Data.List (intercalate)

-- | Path location identifiers. Sparse enum (13 is skipped).
newtype ELLPath = ELLPath Word32
  deriving (Show, Eq, Ord)

pattern LL_PATH_NONE :: ELLPath
pattern LL_PATH_NONE = ELLPath 0

pattern LL_PATH_USER_SETTINGS :: ELLPath
pattern LL_PATH_USER_SETTINGS = ELLPath 1

pattern LL_PATH_APP_SETTINGS :: ELLPath
pattern LL_PATH_APP_SETTINGS = ELLPath 2

pattern LL_PATH_PER_SL_ACCOUNT :: ELLPath
pattern LL_PATH_PER_SL_ACCOUNT = ELLPath 3

pattern LL_PATH_CACHE :: ELLPath
pattern LL_PATH_CACHE = ELLPath 4

pattern LL_PATH_CHARACTER :: ELLPath
pattern LL_PATH_CHARACTER = ELLPath 5

pattern LL_PATH_HELP :: ELLPath
pattern LL_PATH_HELP = ELLPath 6

pattern LL_PATH_LOGS :: ELLPath
pattern LL_PATH_LOGS = ELLPath 7

pattern LL_PATH_TEMP :: ELLPath
pattern LL_PATH_TEMP = ELLPath 8

pattern LL_PATH_SKINS :: ELLPath
pattern LL_PATH_SKINS = ELLPath 9

pattern LL_PATH_TOP_SKIN :: ELLPath
pattern LL_PATH_TOP_SKIN = ELLPath 10

pattern LL_PATH_CHAT_LOGS :: ELLPath
pattern LL_PATH_CHAT_LOGS = ELLPath 11

pattern LL_PATH_PER_ACCOUNT_CHAT_LOGS :: ELLPath
pattern LL_PATH_PER_ACCOUNT_CHAT_LOGS = ELLPath 12

-- Note: 13 is skipped in the C++ enum
pattern LL_PATH_USER_SKIN :: ELLPath
pattern LL_PATH_USER_SKIN = ELLPath 14

pattern LL_PATH_LOCAL_ASSETS :: ELLPath
pattern LL_PATH_LOCAL_ASSETS = ELLPath 15

pattern LL_PATH_EXECUTABLE :: ELLPath
pattern LL_PATH_EXECUTABLE = ELLPath 16

pattern LL_PATH_DEFAULT_SKIN :: ELLPath
pattern LL_PATH_DEFAULT_SKIN = ELLPath 17

pattern LL_PATH_FONTS :: ELLPath
pattern LL_PATH_FONTS = ELLPath 18

pattern LL_PATH_DUMP :: ELLPath
pattern LL_PATH_DUMP = ELLPath 19

pattern LL_PATH_TOP_SKINTHEME :: ELLPath
pattern LL_PATH_TOP_SKINTHEME = ELLPath 20

pattern LL_PATH_FS_RESOURCES :: ELLPath
pattern LL_PATH_FS_RESOURCES = ELLPath 21

pattern LL_PATH_FS_SOUND_CACHE :: ELLPath
pattern LL_PATH_FS_SOUND_CACHE = ELLPath 22

pattern LL_PATH_LAST :: ELLPath
pattern LL_PATH_LAST = ELLPath 23

-- | Skin constraint for directory searches.
data ESkinConstraint
  = CURRENT_SKIN
  | ALL_SKINS
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | String constants for well-known subdirectories.
pattern DIR_XUI :: String
pattern DIR_XUI = "xui"

pattern DIR_TEXTURES :: String
pattern DIR_TEXTURES = "textures"

pattern DIR_SKINBASE :: String
pattern DIR_SKINBASE = "default"

-- | Directory state holding all path strings.
data LLDir = LLDir
  { ldAppName              :: !String
  , ldExecutablePathAndName :: !String
  , ldExecutableFilename   :: !String
  , ldExecutableDir        :: !String
  , ldWorkingDir           :: !String
  , ldAppRODataDir         :: !String
  , ldOSUserDir            :: !String
  , ldOSUserAppDir         :: !String
  , ldLindenUserDir        :: !String
  , ldPerAccountChatLogsDir :: !String
  , ldChatLogsDir          :: !String
  , ldCAFile               :: !String
  , ldTempDir              :: !String
  , ldCacheDir             :: !String
  , ldDefaultCacheDir      :: !String
  , ldOSCacheDir           :: !String
  , ldDirDelimiter         :: !String
  , ldSkinName             :: !String
  , ldSkinThemeName        :: !String
  , ldSkinBaseDir          :: !String
  , ldDefaultSkinDir       :: !String
  , ldSkinDir              :: !String
  , ldSkinThemeDir         :: !String
  , ldUserDefaultSkinDir   :: !String
  , ldUserSkinDir          :: !String
  , ldSearchSkinDirs       :: ![String]
  , ldLanguage             :: !String
  , ldLLPluginDir          :: !String
  , ldUserName             :: !String
  , ldSoundCacheDir        :: !String
  , ldDumpDir              :: !String
  } deriving (Show, Eq)

-- | Default directory state with empty paths and OS-appropriate delimiter.
defaultDir :: LLDir
defaultDir = LLDir
  { ldAppName               = ""
  , ldExecutablePathAndName = ""
  , ldExecutableFilename    = ""
  , ldExecutableDir         = ""
  , ldWorkingDir            = ""
  , ldAppRODataDir          = ""
  , ldOSUserDir             = ""
  , ldOSUserAppDir          = ""
  , ldLindenUserDir         = ""
  , ldPerAccountChatLogsDir = ""
  , ldChatLogsDir           = ""
  , ldCAFile                = ""
  , ldTempDir               = ""
  , ldCacheDir              = ""
  , ldDefaultCacheDir       = ""
  , ldOSCacheDir            = ""
  , ldDirDelimiter          = "\\"
  , ldSkinName              = ""
  , ldSkinThemeName         = ""
  , ldSkinBaseDir           = ""
  , ldDefaultSkinDir        = ""
  , ldSkinDir               = ""
  , ldSkinThemeDir          = ""
  , ldUserDefaultSkinDir    = ""
  , ldUserSkinDir           = ""
  , ldSearchSkinDirs        = []
  , ldLanguage              = "en"
  , ldLLPluginDir           = ""
  , ldUserName              = ""
  , ldSoundCacheDir         = ""
  , ldDumpDir               = ""
  }

-- | Expand a filename using a path location.
getExpandedFilename :: LLDir -> ELLPath -> [String] -> String
getExpandedFilename dir location parts =
  let base = getBasePath dir location
      delim = ldDirDelimiter dir
  in case parts of
       [] -> base
       _  -> base ++ delim ++ intercalate delim (filter (not . null) parts)

-- | Get the base path for a given location.
getBasePath :: LLDir -> ELLPath -> String
getBasePath dir loc
  | loc == LL_PATH_NONE             = ""
  | loc == LL_PATH_USER_SETTINGS    = ldLindenUserDir dir
  | loc == LL_PATH_APP_SETTINGS     = addPath (ldAppRODataDir dir) "app_settings"
  | loc == LL_PATH_PER_SL_ACCOUNT   = ldLindenUserDir dir
  | loc == LL_PATH_CACHE            = ldCacheDir dir
  | loc == LL_PATH_CHARACTER        = addPath (ldAppRODataDir dir) "character"
  | loc == LL_PATH_HELP             = addPath (ldAppRODataDir dir) "help"
  | loc == LL_PATH_LOGS             = ldOSUserAppDir dir
  | loc == LL_PATH_TEMP             = ldTempDir dir
  | loc == LL_PATH_SKINS            = ldSkinBaseDir dir
  | loc == LL_PATH_TOP_SKIN         = ldSkinDir dir
  | loc == LL_PATH_CHAT_LOGS        = ldChatLogsDir dir
  | loc == LL_PATH_PER_ACCOUNT_CHAT_LOGS = ldPerAccountChatLogsDir dir
  | loc == LL_PATH_USER_SKIN        = ldUserSkinDir dir
  | loc == LL_PATH_LOCAL_ASSETS     = addPath (ldAppRODataDir dir) "local_assets"
  | loc == LL_PATH_EXECUTABLE       = ldExecutableDir dir
  | loc == LL_PATH_DEFAULT_SKIN     = ldDefaultSkinDir dir
  | loc == LL_PATH_FONTS            = addPath (ldAppRODataDir dir) "fonts"
  | loc == LL_PATH_DUMP             = ldDumpDir dir
  | loc == LL_PATH_TOP_SKINTHEME    = ldSkinThemeDir dir
  | loc == LL_PATH_FS_RESOURCES     = addPath (ldAppRODataDir dir) "fs_resources"
  | loc == LL_PATH_FS_SOUND_CACHE   = ldSoundCacheDir dir
  | otherwise                       = ""

-- | Get the base filename from a filepath, optionally stripping extension.
getBaseFileName :: String -> Bool -> String
getBaseFileName filepath stripExten =
  let name = reverse $ takeWhile (\c -> c /= '/' && c /= '\\') (reverse filepath)
  in if stripExten
     then case break (== '.') (reverse name) of
            (_, [])    -> name
            (_, rest)  -> reverse (drop 1 rest)
     else name

-- | Get the directory name from a filepath.
getDirName :: String -> String
getDirName filepath =
  case break (\c -> c == '/' || c == '\\') (reverse filepath) of
    (_, [])   -> ""
    (_, rest) -> reverse (drop 1 rest)

-- | Get the extension from a filepath (without the dot).
getExtension :: String -> String
getExtension filepath =
  case break (== '.') (reverse filepath) of
    (ext, _:_) -> map toLower (reverse ext)
    _          -> ""

-- | Append a name to a path with proper delimiter handling.
appendPath :: String -> String -> String
appendPath path name
  | null path = name
  | null name = path
  | last path == '/' || last path == '\\' = path ++ name
  | otherwise = path ++ "\\" ++ name

-- | Build a path from a base and a name.
addPath :: String -> String -> String
addPath = appendPath

-- | Get the forbidden file characters.
getForbiddenFileChars :: String
getForbiddenFileChars = "\\/:*?\"<>|"

-- | Scrub a filename by replacing forbidden characters with underscores.
getScrubbedFileName :: String -> String
getScrubbedFileName = map (\c -> if c `elem` getForbiddenFileChars then '_' else c)
