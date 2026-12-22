{-# LANGUAGE TemplateHaskell #-}

-- | [LINEAGE] Build-provenance stamp for the viewer executable — 2026-08-01.
--
-- 'gitSha' is the short git sha the EXE WAS COMPILED AT, with a @-dirty@ suffix
-- when tracked files differed from HEAD, baked in at compile time by the
-- Template Haskell splice below. It is @"unknown"@ when the build had no git
-- context (source tarball, exported tree, git not on PATH).
--
-- Read it as "the commit whose sources this binary was compiled from". A commit
-- that changes no Haskell source does not restamp it, because cabal's own
-- up-to-date cache short-circuits before GHC is ever invoked (measured: a
-- post-commit @cabal build opengirl@ is a 1.8s no-op, and cabal hashes rather
-- than stats, so @touch@ does not force it either). That is correct, not a bug:
-- the binary really is the older build. Whenever cabal DOES invoke GHC, the
-- dependent-file check below restamps this module first.
--
-- Why this is not the same thing as the git fields we already print:
--
--   * @[LAUNCH-MANIFEST] git:@ and the @[PROV]@ CSV header's @gitSha@ are
--     probed at RUNTIME by shelling out to git in the launcher's cwd. They
--     report what the WORKING TREE is sitting on when you press launch — not
--     what the binary in front of you was built from. Run a two-day-old exe in
--     a repo that has since moved and both of them cheerfully report today's
--     sha. That is the exact class of mistake the lineage witness exists to
--     end, so this stamp is deliberately independent of them.
--   * When @[LINEAGE] viewer=@ and the manifest's @git:@ DISAGREE, that is not
--     a bug in either — it is the signal: the binary is older than the tree.
--
-- Compile-time cost control (both of these are load-bearing, do not "tidy"):
--
--   * 'addDependentFile' on the git HEAD/ref files makes GHC recompile this
--     module when the commit moves. Without it the stamp silently freezes at
--     whatever commit this file was last touched at — a provenance witness
--     that lies is worse than none.
--   * 'gitSha' is NOINLINE *because of* the point above. With an exported
--     unfolding, every new commit would change this module's ABI hash and drag
--     the ~12k-line OpenGirl.hs through a full -O2 recompile on every single
--     build. NOINLINE keeps the literal out of the .hi, so a commit costs one
--     tiny module plus the link. (This is the documented reason it does not
--     carry the INLINE pragma that CLAUDE.md's module-extraction rule asks for;
--     that rule is about hot-path extractions, and this is a startup string.)
module BuildStamp (gitSha, buildEpoch, commitCount, buildFlavor, ignoredDevEnvLine) where

import Language.Haskell.TH (integerL, litE, stringL)
import Language.Haskell.TH.Syntax (addDependentFile, runIO)
import Control.Exception (SomeException, try)
import Data.Char (isSpace)
import Data.List (isPrefixOf)
import System.Directory (doesFileExist)
import System.Exit (ExitCode (ExitSuccess))
import System.Process (readProcessWithExitCode)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Text.Read (readMaybe)
#ifndef BG_DEV_TOOLS
import System.Environment (lookupEnv)
#endif

-- | Short git sha this executable was compiled at, or @"unknown"@.
gitSha :: String
gitSha = $(do
  -- All helpers are let-bound inside the splice: TH's stage restriction forbids
  -- a splice from referring to top-level bindings of its own module.
  let trim = dropWhile isSpace . reverse . dropWhile isSpace . reverse
      -- Run git, swallowing EVERYTHING. A missing git, a non-repo directory, a
      -- corrupt object store — none of them may fail the build. "" means "no
      -- answer", which becomes "unknown" below.
      git args = runIO $ do
        r <- try (readProcessWithExitCode "git" args "")
               :: IO (Either SomeException (ExitCode, String, String))
        pure $ case r of
          Right (ExitSuccess, out, _) | (l : _) <- lines out -> trim l
          _ -> ""
      -- addDependentFile refuses to be useful on a path that is not there, and
      -- GHC treats a missing dependent file as a hard error, so gate on it.
      dependOn p = if null p then pure () else do
        ex <- runIO (doesFileExist p)
        if ex then addDependentFile p else pure ()

  -- --short=8 (not bare --short) so this matches the 8-char width the existing
  -- [PROV] header and the engine's [LINEAGE] stamp use. Bare --short auto-sizes
  -- with repo growth and would silently start disagreeing with the other half.
  sha <- git ["rev-parse", "--short=8", "HEAD"]

  -- "-dirty" when TRACKED files differ from HEAD. This project builds from
  -- uncommitted trees as a matter of policy (CLAUDE.md rule 1: do not commit until
  -- the user has tested), so a bare sha would misdescribe the majority of builds --
  -- precisely the failure this stamp exists to prevent. -uno because untracked files
  -- are noise here (every worktree carries dozens of scratch reports) and none of
  -- them are compiled in. Non-empty output = dirty; git absent gives "" = clean,
  -- which is harmless since the sha is "unknown" in that case anyway.
  dirty <- git ["status", "--porcelain", "-uno"]

  -- Recompilation triggers. --absolute-git-dir is worktree-correct (it points at
  -- .git/worktrees/<name>, where THIS worktree's HEAD actually lives), while
  -- branch refs live in the COMMON dir shared by all worktrees — so both are
  -- needed. packed-refs covers the post-gc case where the loose ref is gone.
  gitDir    <- git ["rev-parse", "--absolute-git-dir"]
  commonDir <- git ["rev-parse", "--path-format=absolute", "--git-common-dir"]
  -- Ask git for the branch rather than parsing .git/HEAD ourselves: no lazy
  -- readFile holding a Windows handle open on HEAD for the rest of the compile,
  -- and no read-error path that could escape the splice as a build failure.
  -- Empty on a detached HEAD, where the sha sits in HEAD itself (covered below).
  symRef    <- git ["symbolic-ref", "-q", "HEAD"]
  dependOn (if null gitDir then "" else gitDir ++ "/HEAD")
  dependOn (if null commonDir then "" else commonDir ++ "/packed-refs")
  if not (null symRef) && not (null commonDir) && "refs/" `isPrefixOf` symRef
    then dependOn (commonDir ++ "/" ++ symRef)
    else pure ()

  litE (stringL (if null sha
                   then "unknown"
                   else sha ++ (if null dirty then "" else "-dirty"))))
{-# NOINLINE gitSha #-}

-- | [BETAGATE] (item 42, 2026-12-06) The build date the 90-day beta clock counts from, as POSIX seconds: the
-- COMMITTER time of the HEAD this exe was compiled at, so every box that builds one commit bakes the same date and
-- the same version (Viewer.BetaGate.versionFromEpoch). A build from a dirty tree counts from its HEAD commit (it
-- expires no later than that commit's builds). No git context: the compile clock. Same recompile triggers as
-- 'gitSha' (this module's dependent files), same NOINLINE reason.
buildEpoch :: Integer
buildEpoch = $(do
  r <- runIO (try (readProcessWithExitCode "git" ["show", "-s", "--format=%ct", "HEAD"] "")
                :: IO (Either SomeException (ExitCode, String, String)))
  let fromGit = case r of
        Right (ExitSuccess, out, _) | (l : _) <- lines out -> readMaybe l :: Maybe Integer
        _ -> Nothing
  now <- runIO getPOSIXTime
  litE (integerL (maybe (floor now) id fromGit)))
{-# NOINLINE buildEpoch #-}

-- | [RELEASE] (TPV-FIX item 7, 2026-12-07) The number of commits reachable from the HEAD this exe was compiled at
-- (@git rev-list --count HEAD@): the fourth part of the release version (Viewer.Release, "0.5.0.<n>"). Every box
-- that builds one commit bakes the same number, and it only grows along a branch - provided the clone holds the
-- WHOLE history. A shallow clone counts only the commits it holds and would bake a wrong, smaller number, so a
-- shallow repo (@git rev-parse --is-shallow-repository@ not "false") bakes 0 instead; so does a build with no git
-- context. 0 = "count unknown": a build showing 0.5.0.0 says so rather than pretending to a place in the line.
-- A dirty tree counts its HEAD (the label's sha carries the "-dirty"). Same recompile triggers as 'gitSha' (this
-- module's dependent files), same NOINLINE reason.
--
-- A RELEASE KIT MAY NOT SHIP 0 (Envy ruling 2026-12-07: one version for every build is no version). The count is
-- read back from 'releaseStamp', so the number the login screen shows and the bytes the kit gate reads are one
-- literal: tools/devtools_absence_scan.ps1 finds "BG_RELEASE_STAMP n=<count> git=<why>" in every opengirl.exe of a
-- user kit and REFUSES the kit unless n >= 1 and git=full (make_friend_kit and make_friend_setup stop on that).
commitCount :: Int
commitCount = case words releaseStamp of
  (_ : ('n' : '=' : ds) : _) | Just c <- readMaybe ds, c >= 0 -> c
  _ -> 0
{-# NOINLINE commitCount #-}

-- | [RELEASE] The one literal behind 'commitCount': @BG_RELEASE_STAMP n=<count> git=<why>@, where why is
-- @full@ (the whole history counted), @shallow@ (a shallow clone: n=0) or @none@ (no git answer, or no HEAD to
-- count: n=0). Kept long and NOINLINE so it sits in the exe as one plain ASCII string the kit scan can byte-read
-- (a short literal can compile to immediate stores and vanish from the bytes).
releaseStamp :: String
releaseStamp = $(do
  let gitLine args = runIO $ do
        r <- try (readProcessWithExitCode "git" args "")
               :: IO (Either SomeException (ExitCode, String, String))
        pure $ case r of
          Right (ExitSuccess, out, _) | (l : _) <- lines out -> Just (filter (not . isSpace) l)
          _ -> Nothing
  shallow <- gitLine ["rev-parse", "--is-shallow-repository"]
  counted <- gitLine ["rev-list", "--count", "HEAD"]
  let (n, why) = case (shallow, counted >>= readMaybe) of
        (Just "false", Just c) | c >= 1 -> (c, "full")
        (Just "false", _) -> (0, "none")
        (Just _, _) -> (0, "shallow")
        (Nothing, _) -> (0 :: Integer, "none")
  litE (stringL ("BG_RELEASE_STAMP n=" ++ show n ++ " git=" ++ why)))
{-# NOINLINE releaseStamp #-}

-- | [DEVTOOLS] Which flavor this exe was compiled as (cabal flag dev-tools, owner
-- ruling 2026-11-10). Printed at startup as @[BUILD] flavor=...@ so a capture or
-- oracle leg can assert @flavor=dev@ before it starts, instead of finding an empty
-- capture afterwards. The dev string carries the canary literal BG_DEVTOOLS_BUILD:
-- tools/devtools_absence_scan.ps1 requires it in a dev kit and forbids it in a
-- user kit, so the scan proves which flavor a binary is from its bytes alone.
buildFlavor :: String
#ifdef BG_DEV_TOOLS
buildFlavor = "dev canary=BG_DEVTOOLS_BUILD"
#elif defined(BG_CAPTURE)
-- [CAPTURE] the OpenSuite record build (-f -dev-tools +capture): no canary literal; the absence
-- scan's -Capture mode tells it apart by markers (writer present, every dev marker absent).
buildFlavor = "capture"
#else
buildFlavor = "user"
#endif
{-# NOINLINE buildFlavor #-}

-- | [DEVTOOLS] C3 LOUD IGNORE (Envy READ 2026-11-13). In the user flavor, the one startup line
-- @[BUILD] flavor=user ignored dev env: <names>@ when any env var that only the dev-flavor code reads
-- is set (non-empty and not "0"; an off-value such as the kits' ORACLE_CHORD=0 arms nothing), so a
-- capture or pixel-gate run on a user pin says why it produced no capture. Nothing else changes; the
-- dev flavor prints nothing here. The list is every OPENGIRL_* name read only inside BG_DEV_TOOLS
-- blocks on this branch (VACUUM_DIR is excluded: the replay READER reads it in both flavors). The
-- names are stored WITHOUT the OPENGIRL_ prefix on purpose: tools/devtools_absence_scan.ps1 uses the
-- full names as markers for the capture code, and this list must not trip them in a user binary.
ignoredDevEnvLine :: IO (Maybe String)
#ifdef BG_DEV_TOOLS
ignoredDevEnvLine = pure Nothing
#else
ignoredDevEnvLine = do
  set <- concat <$> mapM armed devOnlyEnvSuffixes
  pure (if null set then Nothing
        else Just ("[BUILD] flavor=" ++ buildFlavor ++ " ignored dev env: " ++ drop 1 (concatMap (',' :) set)))
  where
    armed s = do
      let n = "OPENGIRL_" ++ s
      v <- lookupEnv n
      pure [n | Just x <- [v], not (null x), x /= "0"]

devOnlyEnvSuffixes :: [String]
devOnlyEnvSuffixes =
  [ "ANIMDUMP_OUT", "ANIMDUMP_PALS", "ANNOTATIONS_PATH", "AUTOVACUUM"
  , "BLINK", "BLINK_DIR", "BLINK_EVERY", "BLINK_OVERLAY", "BLINK_RING", "BLINK_TEST_DUMP_AT"
  , "CAPTURE_AT_FRAME", "CAPTURE_DIR", "FORCE_ANNOT_ON"
  , "GEOMETRY_ORACLE_DIR", "GEOMETRY_ORACLE_SCHEDULED_MARKERS", "HDR_CAPTURE"
  , "LIVE_SCRIPT", "MARKER_ANCHOR_UUIDS", "MARKER_CONTROL_UUIDS", "MARKER_EXTRACTION_ONLY"
  , "MARKER_MIN_OSCILLATING_THRESHOLD", "MARKER_OUTPUT_DIR", "MARKER_SUBSAMPLE_K"
#ifndef BG_CAPTURE
    -- [CAPTURE] the capture build honours NETCAPTURE_PATH; the user build ignores it
  , "NETCAPTURE_PATH"
#endif
    -- [CAPTURE] the privacy opt-out is a dev knob: capture builds force privacy ON, user builds have no writer
  , "NETCAP_PRIVACY", "OBJECT_ID_CAPTURE_DIR", "ORACLE_CHORD", "PALDUMP_IDS", "PALDUMP_OUT"
    -- [DEVTOOLS] the descriptor-radius probe (Viewer.RadiusProbe, dev flavor only; TPV-FIX item 2)
  , "RADIUS_PROBE", "RADIUS_PROBE_CENSUS_SEC", "RADIUS_PROBE_PHASES", "RADIUS_PROBE_POP_MIN"
  , "RADIUS_PROBE_SEC", "RADIUS_PROBE_THROTTLE_SEC", "RADIUS_PROBE_WARMUP_SEC"
  , "RDCAPTURE_FRAME", "RDCAPTURE_GBUF_FRAME", "RDCAPTURE_NFRAMES", "RDCAPTURE_PATH", "RDCAPTURE_SEC"
    -- [DEVTOOLS] the venue scout (Viewer.Scout, dev flavor only; TPV-FIX item 1)
  , "SCOUT", "SCOUT_FORCE", "SCOUT_ITEM_MS", "SCOUT_MAXQ", "SCOUT_NAMES", "SCOUT_NAME_MS", "SCOUT_NOEXIT"
  , "SCOUT_OUT", "SCOUT_RADIUS", "SCOUT_SETTLE", "SCOUT_SWEEP_MS", "SCOUT_TILEH", "SCOUT_TILEW"
  , "SCOUT_WARMUP", "SCOUT_X", "SCOUT_Y"
  , "STATIC_CERTV_OUT", "TEXDUMP_ALLUV", "TEXDUMP_LIDS", "TEXDUMP_OUT", "VACUUM", "VACUUM_LANES"
    -- [BETAGATE] the beta updater's test knobs (Viewer.BetaUpdate, dev flavor only)
  , "UPDATE_TEST", "UPDATE_NOW", "UPDATE_BUILD_DATE", "UPDATE_VERSION", "UPDATE_MANIFEST_URL"
  , "UPDATE_TEST_SIGNER", "UPDATE_DIR" ]
#endif
