{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

-- | [RELEASE] (TPV-FIX item 7, Envy rulings 2026-12-07) The one place this source tree names its release.
--
-- The version is @0.<alpha>.0.<n>@: @n@ is the commit count of the HEAD the exe was compiled at
-- (BuildStamp.commitCount in the opengirl exe), so every box that builds one commit shows the same number and a
-- later commit on the same line always shows a larger one. The login screen, Help > About and the login
-- request's version field all take it from here, so they cannot disagree.
--
-- The exe hands its stamp over once at start-up ('setBuildStamp', beside BetaUpdate.setBuildEpoch): the stamp
-- lives in the executable on purpose (BuildStamp's comment: a new commit must never rebuild this library).
module Viewer.Release
  ( alphaNumber
  , releaseName
  , releaseVersionPrefix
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

-- | THE release constant. Cutting the next alpha = change this one number; the name and the version prefix
-- both follow from it.
alphaNumber :: Int
alphaNumber = 7
{-# INLINE alphaNumber #-}

-- | "Alpha 7".
releaseName :: Text
releaseName = "Alpha " <> T.pack (show alphaNumber)
{-# INLINE releaseName #-}

-- | "0.7.0": major.minor.patch of this release. The fourth part is the build's commit count.
releaseVersionPrefix :: Text
releaseVersionPrefix = "0." <> T.pack (show alphaNumber) <> ".0"
{-# INLINE releaseVersionPrefix #-}

-- | "0.7.0.<n>". A negative count cannot come from git; it is clamped to 0 (= count unknown), never printed.
releaseVersion :: Int -> Text
releaseVersion n = releaseVersionPrefix <> "." <> T.pack (show (max 0 n))
{-# INLINE releaseVersion #-}

-- | "OpenGirl Alpha 7 0.7.0.<n> (<sha>)": the release line without the flavour. The login request's version
-- field takes the version from 'releaseVersion', never from this line.
releaseLabel :: Int -> String -> Text
releaseLabel n sha = "OpenGirl " <> releaseName <> " " <> releaseVersion n <> " (" <> T.pack sha <> ")"
{-# INLINE releaseLabel #-}

-- | [DEVBUILD] (Envy, owner ruling 2026-12-13) What a dev-flavour exe (cabal -f +dev-tools -> BG_DEV_TOOLS) says
-- about itself wherever a person reads its name: the release line under the login card, Help > About, and both
-- window titles. The user (player) flavour is built -f -dev-tools, carries no capture code, and shows nothing here.
flavorSuffix :: Text
#ifdef BG_DEV_TOOLS
flavorSuffix = " - development build, dev use only"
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
