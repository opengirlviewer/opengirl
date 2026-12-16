{-# LANGUAGE ScopedTypeVariables #-}

-- | LLDir replacement — path resolution and manipulation.
--
-- LLDir is the most heavily used class in llfilesystem (50 includers).
-- Its primary role is resolving abstract paths (ELLPath + filename)
-- to concrete filesystem paths.
--
-- Design: DirConfig holds all configured base directories.
-- Path resolution is pure given a config. IO operations are separate.

module FSDir
  ( -- * Directory configuration
    DirConfig(..)
  , defaultDirConfig
  , initDirConfig

    -- * Path resolution (pure given config)
  , getExpandedFilename
  , getExpandedFilename2
  , getExpandedFilename3
  , resolvePath

    -- * Path manipulation (pure)
  , getBaseFileName
  , getDirName
  , getExtension
  , appendPath

    -- * Path queries (pure given config)
  , getExecutableDir
  , getAppRODataDir
  , getOSUserDir
  , getOSUserAppDir
  , getLindenUserDir
  , getChatLogsDir
  , getPerAccountChatLogsDir
  , getTempDir
  , getCacheDir
  , getWorkingDir
  , getSkinDir
  , getDefaultSkinDir
  , getSkinBaseDir
  , getUserSkinDir
  , getDumpDir

    -- * File operations (IO)
  , fileExists
  , getFilesInDir
  , countFilesInDir
  , deleteFilesInDir
  , deleteDirAndContents
  , getTempFilename

    -- * Directory delimiter
  , dirDelimiter
  ) where

import FSTypes (ELLPath(..))

import System.FilePath
  ( (</>), takeFileName, takeDirectory, takeExtension
  , takeBaseName, isPathSeparator )
import System.Directory
  ( doesFileExist, doesDirectoryExist, listDirectory
  , removeDirectoryRecursive, removeFile
  , getTemporaryDirectory, getCurrentDirectory
  , createDirectoryIfMissing, getHomeDirectory
  )
import System.IO (hClose, openTempFile)
import Data.List (isPrefixOf)
import Control.Monad (forM_, when)
import Control.Exception (catch, SomeException)

------------------------------------------------------------------------
-- Directory configuration
------------------------------------------------------------------------

-- | All configured base directories. Populated at init time.
-- Path resolution is pure given this config.
data DirConfig = DirConfig
  { dcAppName         :: String
  , dcExecutableDir   :: FilePath
  , dcAppRODataDir    :: FilePath
  , dcOSUserDir       :: FilePath
  , dcOSUserAppDir    :: FilePath
  , dcLindenUserDir   :: FilePath
  , dcChatLogsDir     :: FilePath
  , dcPerAccountChatLogsDir :: FilePath
  , dcTempDir         :: FilePath
  , dcCacheDir        :: FilePath
  , dcWorkingDir      :: FilePath
  , dcSkinBaseDir     :: FilePath
  , dcSkinDir         :: FilePath
  , dcDefaultSkinDir  :: FilePath
  , dcUserSkinDir     :: FilePath
  , dcDumpDir         :: FilePath
  , dcUserName        :: String
  } deriving (Show, Eq)

-- | Empty default config (all paths empty).
defaultDirConfig :: DirConfig
defaultDirConfig = DirConfig
  { dcAppName         = ""
  , dcExecutableDir   = ""
  , dcAppRODataDir    = ""
  , dcOSUserDir       = ""
  , dcOSUserAppDir    = ""
  , dcLindenUserDir   = ""
  , dcChatLogsDir     = ""
  , dcPerAccountChatLogsDir = ""
  , dcTempDir         = ""
  , dcCacheDir        = ""
  , dcWorkingDir      = ""
  , dcSkinBaseDir     = ""
  , dcSkinDir         = ""
  , dcDefaultSkinDir  = ""
  , dcUserSkinDir     = ""
  , dcDumpDir         = ""
  , dcUserName        = ""
  }

-- | Initialize directory config for the application.
-- Sets up standard directory structure under the user's home.
initDirConfig :: String -> FilePath -> IO DirConfig
initDirConfig appName execDir = do
  home <- getHomeDirectory
  tmpDir <- getTemporaryDirectory
  cwd <- getCurrentDirectory
  let userAppDir = home </> "." <> appName
      skinBase = execDir </> "skins"
  -- Ensure key directories exist
  createDirectoryIfMissing True userAppDir
  createDirectoryIfMissing True (userAppDir </> "user_settings")
  createDirectoryIfMissing True (userAppDir </> "logs")
  return DirConfig
    { dcAppName         = appName
    , dcExecutableDir   = execDir
    , dcAppRODataDir    = execDir
    , dcOSUserDir       = home
    , dcOSUserAppDir    = userAppDir
    , dcLindenUserDir   = userAppDir
    , dcChatLogsDir     = userAppDir </> "logs"
    , dcPerAccountChatLogsDir = userAppDir </> "logs"
    , dcTempDir         = tmpDir
    , dcCacheDir        = userAppDir </> "cache"
    , dcWorkingDir      = cwd
    , dcSkinBaseDir     = skinBase
    , dcSkinDir         = skinBase </> "default"
    , dcDefaultSkinDir  = skinBase </> "default"
    , dcUserSkinDir     = userAppDir </> "user_settings" </> "skins"
    , dcDumpDir         = tmpDir </> appName <> "_dump"
    , dcUserName        = ""
    }

------------------------------------------------------------------------
-- Path resolution
------------------------------------------------------------------------

-- | Resolve an ELLPath to its base directory.
resolvePath :: DirConfig -> ELLPath -> FilePath
resolvePath _  LL_PATH_NONE                 = ""
resolvePath dc LL_PATH_USER_SETTINGS        = dcOSUserAppDir dc </> "user_settings"
resolvePath dc LL_PATH_APP_SETTINGS         = dcAppRODataDir dc </> "app_settings"
resolvePath dc LL_PATH_PER_SL_ACCOUNT       = dcLindenUserDir dc
resolvePath dc LL_PATH_CACHE                = dcCacheDir dc
resolvePath dc LL_PATH_CHARACTER            = dcAppRODataDir dc </> "character"
resolvePath dc LL_PATH_HELP                 = dcAppRODataDir dc </> "help"
resolvePath dc LL_PATH_LOGS                 = dcOSUserAppDir dc </> "logs"
resolvePath dc LL_PATH_TEMP                 = dcTempDir dc
resolvePath dc LL_PATH_SKINS                = dcSkinBaseDir dc
resolvePath dc LL_PATH_TOP_SKIN             = dcSkinDir dc
resolvePath dc LL_PATH_CHAT_LOGS            = dcChatLogsDir dc
resolvePath dc LL_PATH_PER_ACCOUNT_CHAT_LOGS = dcPerAccountChatLogsDir dc
resolvePath dc LL_PATH_USER_SKIN            = dcUserSkinDir dc
resolvePath dc LL_PATH_LOCAL_ASSETS         = dcAppRODataDir dc </> "local_assets"
resolvePath dc LL_PATH_EXECUTABLE           = dcExecutableDir dc
resolvePath dc LL_PATH_DEFAULT_SKIN         = dcDefaultSkinDir dc
resolvePath dc LL_PATH_FONTS                = dcAppRODataDir dc </> "fonts"
resolvePath dc LL_PATH_DUMP                 = dcDumpDir dc
resolvePath dc LL_PATH_TOP_SKINTHEME        = dcSkinDir dc </> "themes"
resolvePath dc LL_PATH_FS_RESOURCES         = dcAppRODataDir dc </> "fs_resources"
resolvePath dc LL_PATH_FS_SOUND_CACHE       = dcCacheDir dc </> "sounds"

-- | The workhorse: resolve ELLPath + filename to an absolute path.
--
-- @getExpandedFilename config LL_PATH_CACHE "texture.j2c"@
-- → @"/home/user/.firestorm/cache/texture.j2c"@
getExpandedFilename :: DirConfig -> ELLPath -> String -> FilePath
getExpandedFilename dc pathType filename =
  case pathType of
    LL_PATH_NONE -> filename
    _            -> let base = resolvePath dc pathType
                    in if null filename then base
                       else base </> filename

-- | Two-level subdir variant.
getExpandedFilename2 :: DirConfig -> ELLPath -> String -> String -> FilePath
getExpandedFilename2 dc pathType subdir filename =
  let base = resolvePath dc pathType
  in if null filename
     then base </> subdir
     else base </> subdir </> filename

-- | Three-level subdir variant.
getExpandedFilename3 :: DirConfig -> ELLPath -> String -> String -> String -> FilePath
getExpandedFilename3 dc pathType sub1 sub2 filename =
  let base = resolvePath dc pathType
  in base </> sub1 </> sub2 </> filename

------------------------------------------------------------------------
-- Path manipulation (pure)
------------------------------------------------------------------------

-- | Extract the base filename from a path.
-- If strip_exten is True, also removes the extension.
--
-- Matches LLDir::getBaseFileName behavior:
-- @getBaseFileName "/foo/bar/baz.txt" True  == "baz"@
-- @getBaseFileName "/foo/bar/baz.txt" False == "baz.txt"@
getBaseFileName :: FilePath -> Bool -> String
getBaseFileName path stripExten
  | stripExten = takeBaseName path
  | otherwise  = takeFileName path

-- | Extract the directory portion of a path.
-- @getDirName "/foo/bar/baz.txt" == "/foo/bar"@
getDirName :: FilePath -> FilePath
getDirName = takeDirectory

-- | Extract the extension (without dot) from a path.
-- @getExtension "foo.txt" == "txt"@
-- @getExtension "foo"     == ""@
getExtension :: FilePath -> String
getExtension path =
  case takeExtension path of
    ('.':ext) -> ext
    _         -> ""

-- | Join a directory and name with the platform path separator.
-- @appendPath "/foo" "bar" == "/foo/bar"@
appendPath :: FilePath -> String -> FilePath
appendPath dir name
  | null dir  = name
  | null name = dir
  | isPathSeparator (last dir) = dir ++ name
  | otherwise = dir </> name

------------------------------------------------------------------------
-- Path queries (pure given config)
------------------------------------------------------------------------

getExecutableDir :: DirConfig -> FilePath
getExecutableDir = dcExecutableDir

getAppRODataDir :: DirConfig -> FilePath
getAppRODataDir = dcAppRODataDir

getOSUserDir :: DirConfig -> FilePath
getOSUserDir = dcOSUserDir

getOSUserAppDir :: DirConfig -> FilePath
getOSUserAppDir = dcOSUserAppDir

getLindenUserDir :: DirConfig -> FilePath
getLindenUserDir = dcLindenUserDir

getChatLogsDir :: DirConfig -> FilePath
getChatLogsDir = dcChatLogsDir

getPerAccountChatLogsDir :: DirConfig -> FilePath
getPerAccountChatLogsDir = dcPerAccountChatLogsDir

getTempDir :: DirConfig -> FilePath
getTempDir = dcTempDir

getCacheDir :: DirConfig -> FilePath
getCacheDir = dcCacheDir

getWorkingDir :: DirConfig -> FilePath
getWorkingDir = dcWorkingDir

getSkinDir :: DirConfig -> FilePath
getSkinDir = dcSkinDir

getDefaultSkinDir :: DirConfig -> FilePath
getDefaultSkinDir = dcDefaultSkinDir

getSkinBaseDir :: DirConfig -> FilePath
getSkinBaseDir = dcSkinBaseDir

getUserSkinDir :: DirConfig -> FilePath
getUserSkinDir = dcUserSkinDir

getDumpDir :: DirConfig -> FilePath
getDumpDir = dcDumpDir

------------------------------------------------------------------------
-- File operations (IO)
------------------------------------------------------------------------

-- | Check if a file exists.
fileExists :: FilePath -> IO Bool
fileExists path = do
  isFile <- doesFileExist path
  if isFile then return True
  else doesDirectoryExist path

-- | List files in a directory (non-recursive).
getFilesInDir :: FilePath -> IO [FilePath]
getFilesInDir dir = do
  exists <- doesDirectoryExist dir
  if exists
    then listDirectory dir
    else return []

-- | Count files matching a simple glob pattern in a directory.
-- Pattern supports '*' as a wildcard.
countFilesInDir :: FilePath -> String -> IO Int
countFilesInDir dir mask = do
  files <- getFilesInDir dir
  return $ length $ filter (matchGlob mask) files

-- | Delete files matching a glob pattern in a directory.
deleteFilesInDir :: FilePath -> String -> IO ()
deleteFilesInDir dir mask = do
  files <- getFilesInDir dir
  forM_ files $ \f ->
    when (matchGlob mask f) $
      safeRemoveFile (dir </> f)

-- | Recursively delete a directory and all its contents.
deleteDirAndContents :: FilePath -> IO ()
deleteDirAndContents dir = do
  exists <- doesDirectoryExist dir
  when exists $
    removeDirectoryRecursive dir

-- | Create a temporary file and return its path.
getTempFilename :: IO FilePath
getTempFilename = do
  tmpDir <- getTemporaryDirectory
  (path, h) <- openTempFile tmpDir "ll_tmp_"
  hClose h
  return path

------------------------------------------------------------------------
-- Directory delimiter
------------------------------------------------------------------------

-- | Platform path separator.
dirDelimiter :: String
dirDelimiter = "/"

------------------------------------------------------------------------
-- Internal helpers
------------------------------------------------------------------------

-- | Simple glob matching: '*' matches any sequence.
matchGlob :: String -> String -> Bool
matchGlob []     []     = True
matchGlob ('*':ps) s    = any (matchGlob ps) (tails' s)
matchGlob (p:ps) (c:cs) = p == c && matchGlob ps cs
matchGlob _      _      = False

-- | All suffixes of a string including the empty string.
tails' :: String -> [String]
tails' []     = [""]
tails' s@(_:rest) = s : tails' rest

-- | Remove a file, ignoring errors.
safeRemoveFile :: FilePath -> IO ()
safeRemoveFile path =
  removeFile path `catch` \(_ :: SomeException) -> return ()

-- | Check if a string starts with a prefix (used internally).
_startsWith :: String -> String -> Bool
_startsWith = isPrefixOf
