{-# LANGUAGE ScopedTypeVariables #-}
-- | Where the viewer's own files go when they are not beside the exe.
--
-- No path in this module is ever the process cwd: the cwd may be the install folder
-- under Program Files.
--
-- * 'userBaseDir' = @<base>\\OpenGirl@, @<base>@ = %LOCALAPPDATA% (else the home folder,
--   else the temp folder): the same base BetaUpdate.updatesDir and the login tiles use.
--   Created on first use. USER features keep their files here.
-- * 'getDevRoot' = the root for DEV artefacts (perf CSVs, diagnostic logs, oracle dumps,
--   test results, tour output): OPENGIRL_DEV_ROOT when set, else the git top that the boot
--   provenance block resolves ('setDevRootFromGitTop'), else 'userBaseDir'. It only says
--   WHERE: every writer keeps its own dev switch.
--
-- Replaces a hardcoded absolute dev-checkout path that shipped in every exe (lane-DEVTOOLS
-- 2026-12-14, Envy GO; the NO-CREDS gate found it).
module Viewer.DevRoot
  ( userBaseDir
  , userBaseFile
  , getDevRoot
  , setDevRootFromGitTop
  , userFolderIn
  , roamingFolderIn
  , userFolderLine
  ) where

import Control.Exception (SomeException, try)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, getHomeDirectory,
                         getTemporaryDirectory)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO.Unsafe (unsafePerformIO)

-- | @<base>\\OpenGirl@ (or the pre-rename folder, see 'userFolderIn'), resolved and created once per process.
{-# NOINLINE userBaseDir #-}
userBaseDir :: FilePath
userBaseDir = unsafePerformIO $ do
  base <- userBaseParent
  dir <- userFolderIn base
  _ <- try (createDirectoryIfMissing True dir) :: IO (Either SomeException ())
  pure dir

-- | @<base>@ of 'userBaseDir': %LOCALAPPDATA%, else the home folder, else the temp folder.
userBaseParent :: IO FilePath
userBaseParent = do
  la <- lookupEnv "LOCALAPPDATA"
  case la of
    Just p | not (null p) -> pure p
    _ -> do
      eh <- try getHomeDirectory :: IO (Either SomeException FilePath)
      case eh of
        Right h | not (null h) -> pure h
        _ -> getTemporaryDirectory

-- | A file directly under 'userBaseDir'.
{-# INLINE userBaseFile #-}
userBaseFile :: FilePath -> FilePath
userBaseFile name = userBaseDir </> name

-- | OPENGIRL_DEV_ROOT when set and non-empty.
envDevRoot :: IO (Maybe FilePath)
envDevRoot = do
  mv <- lookupEnv "OPENGIRL_DEV_ROOT"
  pure $ case mv of
    Just r | not (null r) -> Just r
    _ -> Nothing

{-# NOINLINE devRootRef #-}
devRootRef :: IORef FilePath
devRootRef = unsafePerformIO $ do
  er <- envDevRoot
  newIORef (maybe userBaseDir id er)

-- | The current dev-artefact root (see the module header).
{-# INLINE getDevRoot #-}
getDevRoot :: IO FilePath
getDevRoot = readIORef devRootRef

-- | Called once at boot with the provenance block's @git rev-parse --show-toplevel@
-- result ("unavailable" when there is none). OPENGIRL_DEV_ROOT keeps priority.
{-# INLINE setDevRootFromGitTop #-}
setDevRootFromGitTop :: String -> IO ()
setDevRootFromGitTop gitTop = do
  er <- envDevRoot
  case er of
    Just _ -> pure ()
    Nothing
      | not (null gitTop) && gitTop /= "unavailable" -> writeIORef devRootRef gitTop
      | otherwise -> pure ()

-- [NAME-SCRUB 2026-12-16] The project was renamed, and so were its per-user folders:
--
--   %LOCALAPPDATA%\OpenGirl   (saved logins, updates, Ellie sign-ins, user files)
--   %APPDATA%\opengirl        (sound cache)
--
-- An install set up before the rename has its files under the old names. Envy's rule
-- (addendum, 2026-12-15): when the new folder is missing and the old one exists, read (and
-- keep using) the old one. Nothing is moved, so an older viewer on the same machine still
-- finds its files. 'legacyFolderNames' is the one place this module spells the old names.
-- The engine's ImGui layout folder follows the same rule (engine/overlay_system.cpp).

-- | (new, old) leaf names: the local per-user folder, then the roaming one.
legacyFolderNames :: ((String, String), (String, String))
legacyFolderNames = (("OpenGirl", "Babygirl"), ("opengirl", "babygirlH"))

-- | @parent </> new@, unless only @parent </> old@ exists: then that one.
legacyAwareFolder :: FilePath -> (String, String) -> IO FilePath
legacyAwareFolder parent (new, old) = do
  let n = parent </> new
      o = parent </> old
  r <- try (do nThere <- doesDirectoryExist n
               if nThere then pure n else do
                 oThere <- doesDirectoryExist o
                 pure (if oThere then o else n)) :: IO (Either SomeException FilePath)
  pure (either (const n) id r)

-- | The local per-user folder under @parent@ (normally %LOCALAPPDATA%): @OpenGirl@, or the
-- pre-rename folder when only that exists.
userFolderIn :: FilePath -> IO FilePath
userFolderIn parent = legacyAwareFolder parent (fst legacyFolderNames)

-- | The roaming per-user folder under @parent@ (normally %APPDATA%), same rule.
roamingFolderIn :: FilePath -> IO FilePath
roamingFolderIn parent = legacyAwareFolder parent (snd legacyFolderNames)

-- | A startup log line when 'userBaseDir' is the pre-rename folder (Nothing otherwise).
userFolderLine :: IO (Maybe String)
userFolderLine = do
  base <- userBaseParent
  let new = base </> fst (fst legacyFolderNames)
  pure $ if userBaseDir /= new
    then Just ("[NAME-SCRUB] using the pre-rename user folder " ++ userBaseDir ++ " (" ++ new ++ " does not exist)")
    else Nothing
