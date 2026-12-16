-- | Standalone script: copies DLLs + shaders into the opengirl build directory.
-- Run after `cabal clean && cabal build exe:opengirl` to restore runtime deps.
--
-- Usage: runhaskell tools/copy_deps.hs
--   (or: cabal build exe:opengirl && runhaskell tools/copy_deps.hs)
--
-- Runtime deps (repo root -> exe build dir):
--   sl-engine-dll.dll, openjp2.dll, libc++.dll, libunwind.dll, libmpg123-0.dll
--   shaders/*.spv
--
-- All five DLLs are tracked in git (gitignore whitelist) so a fresh clone has
-- them at repo root immediately. Missing DLL is reported per-file but non-fatal
-- — missing sl-engine-dll.dll is the only truly blocking case (run
-- tools/ensure_engine_current.sh to produce it).
module Main (main) where

import System.Directory
    ( copyFile
    , createDirectoryIfMissing
    , doesDirectoryExist
    , doesFileExist
    , getCurrentDirectory
    , listDirectory
    )
import System.FilePath ((</>))

main :: IO ()
main = do
    projectRoot <- getCurrentDirectory
    -- Cabal's per-component build dir for opengirl
    let distDir = projectRoot </> "dist-newstyle"
    exeDir <- findExeDir distDir
    case exeDir of
        Just dir -> do
            putStrLn $ "copy_deps: copying runtime deps -> " ++ dir
            copyDlls projectRoot dir
            copyShaders projectRoot dir
            copyFonts projectRoot dir
            copyAssets projectRoot dir
            putStrLn "copy_deps: done."
        Nothing ->
            putStrLn "copy_deps: opengirl build dir not found. Build first with: cabal build exe:opengirl"

-- | Recursively find the directory containing opengirl.exe under dist-newstyle.
findExeDir :: FilePath -> IO (Maybe FilePath)
findExeDir root = do
    exists <- doesDirectoryExist root
    if not exists
        then return Nothing
        else findExe root
  where
    findExe dir = do
        hasExe <- doesFileExist (dir </> "opengirl.exe")
        if hasExe
            then return (Just dir)
            else do
                entries <- listDirectory dir
                trySubdirs dir entries
    trySubdirs _ [] = return Nothing
    trySubdirs parent (e:es) = do
        let path = parent </> e
        isDir <- doesDirectoryExist path
        if isDir
            then do
                result <- findExe path
                case result of
                    Just d  -> return (Just d)
                    Nothing -> trySubdirs parent es
            else trySubdirs parent es

-- | Copy DLLs from project root to exe directory.
copyDlls :: FilePath -> FilePath -> IO ()
copyDlls projectRoot exeDir = do
    let dlls = ["sl-engine-dll.dll", "openjp2.dll", "libc++.dll", "libunwind.dll", "libmpg123-0.dll"]
    copied <- mapM (copyIfExists projectRoot exeDir) dlls
    putStrLn $ "  DLLs: " ++ show (length (filter id copied)) ++ "/" ++ show (length dlls) ++ " copied"

-- | Copy shaders/ directory from project root to exe directory.
copyShaders :: FilePath -> FilePath -> IO ()
copyShaders projectRoot exeDir = do
    let srcShaders = projectRoot </> "shaders"
        dstShaders = exeDir </> "shaders"
    exists <- doesDirectoryExist srcShaders
    if exists
        then do
            createDirectoryIfMissing True dstShaders
            copyDirContents srcShaders dstShaders
            entries <- listDirectory srcShaders
            putStrLn $ "  shaders/: " ++ show (length entries) ++ " files copied"
        else putStrLn $ "  WARNING: shaders/ not found at " ++ srcShaders

-- | Copy fonts/ directory from project root to exe directory.
copyFonts :: FilePath -> FilePath -> IO ()
copyFonts projectRoot exeDir = do
    let srcFonts = projectRoot </> "fonts"
        dstFonts = exeDir </> "fonts"
    exists <- doesDirectoryExist srcFonts
    if exists
        then do
            createDirectoryIfMissing True dstFonts
            copyDirContents srcFonts dstFonts
            entries <- listDirectory srcFonts
            putStrLn $ "  fonts/: " ++ show (length entries) ++ " files copied"
        else putStrLn $ "  WARNING: fonts/ not found at " ++ srcFonts

-- | Copy loose runtime assets (resolved relative to the exe dir at runtime).
-- cloud-particle.j2c is the avatar cloud-placeholder sprite (default-ON feature).
copyAssets :: FilePath -> FilePath -> IO ()
copyAssets projectRoot exeDir = do
    let assets = ["cloud-particle.j2c"]
    copied <- mapM (copyIfExists projectRoot exeDir) assets
    putStrLn $ "  assets: " ++ show (length (filter id copied)) ++ "/" ++ show (length assets) ++ " copied"

copyIfExists :: FilePath -> FilePath -> FilePath -> IO Bool
copyIfExists srcDir dstDir fileName = do
    let src = srcDir </> fileName
        dst = dstDir </> fileName
    exists <- doesFileExist src
    if exists
        then copyFile src dst >> return True
        else do putStrLn $ "  WARNING: " ++ fileName ++ " not found at " ++ src
                return False

-- | Recursively copy directory contents.
copyDirContents :: FilePath -> FilePath -> IO ()
copyDirContents src dst = do
    entries <- listDirectory src
    mapM_ (\entry -> do
        let srcPath = src </> entry
            dstPath = dst </> entry
        isDir <- doesDirectoryExist srcPath
        if isDir
            then do
                createDirectoryIfMissing True dstPath
                copyDirContents srcPath dstPath
            else copyFile srcPath dstPath
        ) entries
