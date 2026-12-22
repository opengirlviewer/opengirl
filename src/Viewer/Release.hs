{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

-- | [RELEASE] (TPV-FIX item 7, Envy rulings 2026-12-07) The one place this source tree names its release.
--
-- The version is @<major>.<minor>.<patch>.<n>@ ('releaseParts', then @n@): @n@ is the commit count of the HEAD the exe was compiled at
-- (BuildStamp.commitCount in the opengirl exe), so every box that builds one commit shows the same number and a
-- later commit on the same line always shows a larger one. The login screen, Help > About and the login
-- request's version field all take it from here, so they cannot disagree.
--
-- The exe hands its stamp over once at start-up ('setBuildStamp', beside BetaUpdate.setBuildEpoch): the stamp
-- lives in the executable on purpose (BuildStamp's comment: a new commit must never rebuild this library).
module Viewer.Release
  ( releaseParts
  , releaseStage
  , alphaNumber
  , releaseName
  , releaseVersionPrefix
  , releaseTag
  , releaseVersion
  , releaseLabel
  , flavorSuffix
  , windowTitle
  , setBuildStamp
  , currentReleaseLabel
  ) where

import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text (Text)
import qualified Data.Text as T
import System.IO.Unsafe (unsafePerformIO)

-- | THE release constant: (major, minor, patch) of the release tag v<major>.<minor>.<patch>-alpha. Cutting the next
-- release = change this one triple; the alpha number, the version prefix and the tag all follow from it, so they
-- cannot drift apart (0.7.1 shipped calling itself 0.7.0: its patch part was a literal "0"). Keep it ONE plain
-- triple of literals on one line: tools/release_version_gate.ps1 reads it from the source at a sha and refuses an
-- official build whose triple is not the tag it is cut for (remote_build.ps1 -OfficialSha8 needs -ReleaseTag).
releaseParts :: (Int, Int, Int)
releaseParts = (0, 7, 3)
{-# INLINE releaseParts #-}

-- | THE stage word, lower case: "alpha" now. The first beta build flips this ONE value (Envy 2026-12-20): the
-- release name ("Alpha 7"), the tag suffix ("-alpha") and every person-facing stage word in the update window
-- (Viewer.BetaGate) follow from it. beta-gate-selftest asserts the window's text uses it and never the other word.
releaseStage :: Text
releaseStage = "alpha"
{-# INLINE releaseStage #-}

-- | The alpha number = the minor part of 'releaseParts' (7 = "Alpha 7").
alphaNumber :: Int
alphaNumber = let (_, minorPart, _) = releaseParts in minorPart
{-# INLINE alphaNumber #-}

-- | "Alpha 7": 'releaseStage' capitalised + the minor part.
releaseName :: Text
releaseName = T.toTitle releaseStage <> " " <> T.pack (show alphaNumber)
{-# INLINE releaseName #-}

-- | "0.7.3": major.minor.patch of this release, from 'releaseParts'. The fourth part is the build's commit count.
releaseVersionPrefix :: Text
releaseVersionPrefix =
  let (majorPart, minorPart, patchPart) = releaseParts
  in T.intercalate "." (map (T.pack . show) [majorPart, minorPart, patchPart])
{-# INLINE releaseVersionPrefix #-}

-- | "v0.7.3-alpha": the git tag and the public asset suffix of this release.
releaseTag :: Text
releaseTag = "v" <> releaseVersionPrefix <> "-" <> releaseStage
{-# INLINE releaseTag #-}

-- | "0.7.3.<n>". A negative count cannot come from git; it is clamped to 0 (= count unknown), never printed.
releaseVersion :: Int -> Text
releaseVersion n = releaseVersionPrefix <> "." <> T.pack (show (max 0 n))
{-# INLINE releaseVersion #-}

-- | "OpenGirl Alpha 7 0.7.3.<n> (<sha>)": the release line without the flavour. The login request's version
-- field takes the version from 'releaseVersion', never from this line.
releaseLabel :: Int -> String -> Text
releaseLabel n sha = "OpenGirl " <> releaseName <> " " <> releaseVersion n <> " (" <> T.pack sha <> ")"
{-# INLINE releaseLabel #-}

-- | [DEVBUILD] (Envy, owner ruling 2026-12-13) What a dev-flavour exe (cabal -f +dev-tools -> BG_DEV_TOOLS) says
-- about itself wherever a person reads its name: the release line under the login card, Help > About, and both
-- window titles. The user (player) flavour is built -f -dev-tools, carries no capture code, and shows nothing here.
-- [CAPTURE] 2026-12-13 (lane-DEVTOOLS, Envy GO): a capture-only (OpenSuite record) exe (cabal -f -dev-tools +capture
-- -> BG_CAPTURE without BG_DEV_TOOLS) carries the capture writer, so it says so too; its own updater is compiled out
-- ('Viewer.BetaUpdate'), so it also says where updates come from.
flavorSuffix :: Text
#if defined(BG_DEV_TOOLS)
flavorSuffix = " - development build, dev use only"
#elif defined(BG_CAPTURE)
flavorSuffix = "  OpenGirl Record Build (updates come through OpenSuite)"
#else
flavorSuffix = ""
#endif
{-# INLINE flavorSuffix #-}

-- | A window title: the given title plus 'flavorSuffix'. "OpenGirl" in the user flavour,
-- "OpenGirl - development build, dev use only" in the dev flavour.
windowTitle :: String -> String
windowTitle base = base ++ T.unpack flavorSuffix
{-# INLINE windowTitle #-}

-- | This process's label, fully built at hand-over (Text is strict, so no thunk crosses to the render thread).
{-# NOINLINE buildLabelRef #-}
buildLabelRef :: IORef (Maybe Text)
buildLabelRef = unsafePerformIO (newIORef Nothing)

-- | OpenGirl.hs hands over BuildStamp.commitCount + BuildStamp.gitSha once, at start-up, before any other thread
-- exists and before the login menu opens. The label carries 'flavorSuffix', so the login screen and Help > About
-- both say "development build, dev use only" in the dev flavour.
setBuildStamp :: Int -> String -> IO ()
setBuildStamp n sha = let label = releaseLabel n sha <> flavorSuffix in label `seq` writeIORef buildLabelRef (Just label)
{-# INLINE setBuildStamp #-}

-- | The label for this process. An exe that never handed a stamp over (a selftest or tool linking this library)
-- gets count 0 and sha "unknown", which says plainly that it does not know.
currentReleaseLabel :: IO Text
currentReleaseLabel = maybe (releaseLabel 0 "unknown" <> flavorSuffix) id <$> readIORef buildLabelRef
{-# INLINE currentReleaseLabel #-}
