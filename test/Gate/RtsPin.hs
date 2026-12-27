-- | [RTS-PIN] The GHC runtime file the viewer build links and the one tools/rts_runtime.txt pins must be the SAME file.
--
-- opengirlH.cabal links opengirl.exe (the installer's too) with -Lintegration/rts/lib. A source build takes that file from
-- the release that tools/rts_runtime.txt pins (tools/fetch_rts.ps1). Two commits can change one of the two without
-- touching a common file, so git says nothing and the public would build with another runtime than our installer has
-- (2026-12-23: archive 1510fd19 beside pin 4855b007). This suite is what says it.
--
-- The archive is a binary that our repository tracks and the public one does not:
--   * tracked here (git ls-files names the archive or one of our .obj): missing or different = FAIL.
--   * a public clone: missing = said in words, fetch_rts.ps1 was not run; different = said in words, because a runtime
--     built with integration/rts/build_rts_*.sh never has our sha256 (README.md).
-- A pin file that is missing or unreadable is a FAIL in both.
module RtsPin
  ( Tree (..)
  , judge
  , pinnedSha
  , plantedCases
  , rtsPinCheck
  ) where

import Data.Char (isHexDigit, isSpace, toLower)
import Data.List (isPrefixOf)
import qualified Data.Text as T
import System.Directory (doesFileExist, doesPathExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)

import Viewer.BetaVerify (sha256File)

archiveName, archivePath, pinPath :: FilePath
archiveName = "libHSrts-1.0.2_thr.a"
archivePath = "integration/rts/lib/" ++ archiveName
pinPath     = "tools/rts_runtime.txt"

-- | Whose tree is this? 'Ours' = git tracks the runtime binaries here.
data Tree = Ours | Public deriving (Eq, Show)

-- | The archive's sha256 in tools/rts_runtime.txt: the ONE line "<64 hex>  libHSrts-1.0.2_thr.a".
pinnedSha :: String -> Either String String
pinnedSha txt =
  case [h | l <- lines txt, not ("#" `isPrefixOf` dropWhile isSpace l), [h, n] <- [words l], n == archiveName] of
    [h] | length h == 64, all isHexDigit h -> Right (map toLower h)
        | otherwise                        -> Left (pinPath ++ ": the hash of " ++ archiveName ++ " is not 64 hex digits")
    hs -> Left (pinPath ++ " names " ++ archiveName ++ " " ++ show (length hs) ++ " times (need 1)")

-- | Left = the gate fails, Right = the line it prints.
judge :: Tree -> String -> Maybe String -> Either String String
judge tree pin found = case (tree, found) of
  (_, Just h) | h == pin -> Right ("PASS the linked runtime is the pinned one, sha256=" ++ take 16 pin)
  (Ours, Just h) -> Left (archivePath ++ " has sha256 " ++ h ++ ", " ++ pinPath ++ " pins " ++ pin
    ++ ": our installer and a source build would link different runtimes. Change both together.")
  (Ours, Nothing) -> Left (archivePath ++ " is missing, but this repository carries the runtime")
  (Public, Just h) -> Right ("NOT COMPARED: " ++ archivePath ++ " is not the pinned file (sha256 " ++ take 16 h
    ++ ", pinned " ++ take 16 pin ++ "): fine if you built it yourself, else run tools\\fetch_rts.ps1")
  (Public, Nothing) -> Right ("NOT COMPARED: " ++ archivePath
    ++ " is not here, tools\\fetch_rts.ps1 was not run: a build links GHC's stock runtime")

-- | Runs with every gate run, before the real files: names of the planted cases that 'judge' got wrong (want: none).
plantedCases :: [String]
plantedCases = [name | (name, ok) <- cases, not ok]
  where
    new = replicate 64 '1'
    old = replicate 64 '4'
    failed   = either (const True) (const False)
    compared = either (const False) (not . isPrefixOf "NOT COMPARED")
    inWords  = either (const False) (isPrefixOf "NOT COMPARED")
    line h   = h ++ "  " ++ archiveName ++ "\n"
    cases =
      [ ("ours-same",       compared (judge Ours old (Just old)))
      , ("ours-mixed",      failed   (judge Ours old (Just new)))
      , ("ours-missing",    failed   (judge Ours old Nothing))
      , ("public-same",     compared (judge Public old (Just old)))
      , ("public-own",      inWords  (judge Public old (Just new)))
      , ("public-missing",  inWords  (judge Public old Nothing))
      , ("pin-read",        pinnedSha ("# x\nzip_sha256 " ++ new ++ "\n" ++ line old) == Right old)
      , ("pin-none",        failed   (pinnedSha ("zip_sha256 " ++ new ++ "\n")))
      , ("pin-twice",       failed   (pinnedSha (line old ++ line new)))
      , ("pin-short",       failed   (pinnedSha (line (take 63 old))))
      , ("pin-in-comment",  failed   (pinnedSha ("# " ++ line old)))
      ]

-- | Ask git, not the disk: a file somebody deleted from our tree must stay a FAIL. No .git at all (an unpacked source
-- zip) = Public. A .git that git can't answer for = Left: nothing was proven.
whichTree :: FilePath -> IO (Either String Tree)
whichTree root = do
  hasGit <- doesPathExist (root </> ".git")
  if not hasGit then pure (Right Public) else do
    (code, out, err) <- readProcessWithExitCode "git"
      ["-C", root, "ls-files", "--", archivePath, "integration/rts/*.obj"] ""
    pure $ case code of
      ExitSuccess -> Right (if all isSpace out then Public else Ours)
      _           -> Left ("git ls-files failed in " ++ root ++ ": " ++ take 200 err)

rtsPinCheck :: FilePath -> IO (Either String String)
rtsPinCheck root
  | not (null plantedCases) = pure (Left ("planted cases judged wrong: " ++ unwords plantedCases))
  | otherwise = do
      havePin <- doesFileExist (root </> pinPath)
      if not havePin then pure (Left (pinPath ++ " is missing")) else do
        pin  <- pinnedSha <$> readFile (root </> pinPath)
        have <- doesFileExist (root </> archivePath)
        got  <- if have then either (Left . T.unpack) (Right . Just . T.unpack . snd) <$> sha256File (root </> archivePath)
                        else pure (Right Nothing)
        case (,) <$> pin <*> got of
          Left why -> pure (Left why)
          Right (p, g) | g == Just p -> pure (judge Ours p g)   -- the same file: git needs no asking
                       | otherwise   -> either Left (\tr -> judge tr p g) <$> whichTree root
