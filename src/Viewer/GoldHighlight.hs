{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Gold-highlight anomaly UUIDs from autonomous-geodiff iter_summary.json.
--
-- Step 4 of autonomous-geodiff arc (2026-05-21 per yeuph 21:00Z directive
-- + A/ Sub-flag G-1 mandate + triad-CONCUR sequence Step 3b→Step 4→Step 5).
--
-- Reads OPENGIRL_GOLD_HIGHLIGHT_ITER env var pointing to an iter_summary.json
-- (or its parent directory). Parses anomaly_history records + builds a
-- Set LLUUID that the render path consults for material-override.
--
-- UI source-label per A/ Sub-flag G-1: when env var set, BG displays a
-- small status label identifying which cohort the gold-highlight UUIDs
-- came from. Lets yeuph verify pre-Option-1 vs post-Option-1 cohort.
module Viewer.GoldHighlight
  ( GoldHighlightState(..)
  , initGoldHighlight
  , isAnomalyUUID
  , goldHighlightLabel
  , goldHighlightEnabled
  , goldTintColor
  -- Global singleton API (Stream 1 render-integration 2026-05-23):
  -- top-level IORef + access functions for use in the BG render path
  -- without threading the IORef through function signatures.
  , initGlobalGoldHighlight
  , isAnomalyUUIDGlobal
  , globalGoldHighlightEnabled
  , applyGoldTint
  -- 2026-05-24 env-var-driven outline (yeuph 14:37 + 14:57 EDT directive):
  -- firstHighlightMeshHash drives the engine composite-shader outline;
  -- OPENGIRL_HIGHLIGHT_OUTLINE_ONLY=1 suppresses tint so outline-only.
  , firstHighlightMeshHash
  , isOutlineOnlyMode
  , currentHighlightSet
  ) where

import Data.IORef
import qualified Data.Set as Set
import Data.Maybe (fromMaybe)
import System.Environment (lookupEnv)
import System.Directory (doesFileExist, doesDirectoryExist, listDirectory)
import System.FilePath ((</>), takeBaseName)
import Control.Exception (try, SomeException)
import Data.List (isSuffixOf, isPrefixOf, sort)
import System.IO.Unsafe (unsafePerformIO)

import LLCommon.UUID (LLUUID, uuidFromString, nullUUID, uuidToMeshHash)
import Data.Word (Word32)

-- | Cached gold-highlight state. Built once at startup via initGoldHighlight.
data GoldHighlightState = GoldHighlightState
  { ghsAnomalyUUIDs :: !(Set.Set LLUUID)
  , ghsSourceLabel  :: !String      -- e.g., "v07-step3b-validation-2026-05-21/iter_001"
  , ghsEnabled      :: !Bool
  -- 2026-05-24 yeuph directive: outline-only mode suppresses TINT path
  -- so the engine composite-shader gold-outline is the SOLE visualization.
  -- Set via OPENGIRL_HIGHLIGHT_OUTLINE_ONLY=1 env var (default False = tint+outline).
  , ghsOutlineOnly  :: !Bool
  } deriving (Show)

-- | Read $OPENGIRL_GOLD_HIGHLIGHT_ITER. If unset/empty → disabled state.
-- If set, resolve to iter_summary.json path + parse anomaly_history.
--
-- Path resolution: env var value can be:
--   * A directory containing iter_summary.json → use that file
--   * A direct path to iter_summary.json
--   * A parent dir (e.g., D:/analysis/v07-...) → find latest iter_NNN
initGoldHighlight :: IO (IORef GoldHighlightState)
initGoldHighlight = do
  mPath <- lookupEnv "OPENGIRL_GOLD_HIGHLIGHT_ITER"
  case mPath of
    Nothing -> newIORef (GoldHighlightState Set.empty "" False False)
    Just "" -> newIORef (GoldHighlightState Set.empty "" False False)
    Just rawPath -> do
      resolved <- resolveSummaryPath rawPath
      case resolved of
        Nothing -> do
          putStrLn $ "[gold-highlight] WARN: could not resolve " ++ rawPath ++ " to iter_summary.json"
          newIORef (GoldHighlightState Set.empty "" False False)
        Just summaryPath -> do
          eResult <- try $ parseAnomalyUUIDs summaryPath
          case eResult of
            Left (e :: SomeException) -> do
              putStrLn $ "[gold-highlight] WARN: parse error for " ++ summaryPath ++ ": " ++ show e
              newIORef (GoldHighlightState Set.empty "" False False)
            Right uuidSet -> do
              let label = makeLabel summaryPath
              putStrLn $ "[gold-highlight] loaded " ++ show (Set.size uuidSet)
                        ++ " anomaly UUIDs from " ++ label
              newIORef (GoldHighlightState uuidSet label True False)

-- | Resolve raw env var path to iter_summary.json file path.
resolveSummaryPath :: FilePath -> IO (Maybe FilePath)
resolveSummaryPath rawPath = do
  isFile <- doesFileExist rawPath
  if isFile
    then pure (Just rawPath)
    else do
      isDir <- doesDirectoryExist rawPath
      if not isDir
        then pure Nothing
        else do
          -- Check for iter_summary.json directly in dir
          let direct = rawPath </> "iter_summary.json"
          directExists <- doesFileExist direct
          if directExists
            then pure (Just direct)
            else do
              -- Look for iter_NNN subdir, pick highest
              entries <- listDirectory rawPath
              let iterDirs = sort [e | e <- entries, "iter_" `isPrefixOf` e]
              case reverse iterDirs of
                []       -> pure Nothing
                (best:_) -> do
                  let candidate = rawPath </> best </> "iter_summary.json"
                  candExists <- doesFileExist candidate
                  pure $ if candExists then Just candidate else Nothing

-- | Parse anomaly_history UUIDs from iter_summary.json. Simple grep-style
-- parse — avoids dragging in a full Aeson dependency just for one field.
-- Each anomaly_history entry is per-record under "records" or as a
-- top-level rank list with anomaly_flag=true.
--
-- For robustness across iter_summary schema variants: extract any UUID-
-- shaped string. May over-extract slightly but UUIDs not in scene-graph
-- harmlessly absent from set lookup.
parseAnomalyUUIDs :: FilePath -> IO (Set.Set LLUUID)
parseAnomalyUUIDs path = do
  content <- readFile path
  let lns = lines content
      uuidLines = filter ("uuid" `isInfixOf'`) lns
      uuids = [ u | ln <- uuidLines
                  , let raw = extractUUID ln
                  , Just u <- [uuidFromString raw]
                  , u /= nullUUID
                  ]
  pure (Set.fromList uuids)
  where
    isInfixOf' needle haystack = go haystack
      where
        n = length needle
        go [] = False
        go s@(_:rest) = take n s == needle || go rest

    -- Extract UUID from a JSON-style key:value line like:
    --   "uuid": "66c5bb57-5d40-a345-c528-66ac52efa93f"
    -- or:
    --   "worst_uuid": "..."
    extractUUID ln =
      case dropWhile (/= ':') ln of
        []          -> ""
        (_:after)   ->
          let trimmed = dropWhile (\c -> c == ' ' || c == '"') after
              uuid_   = takeWhile (\c -> c /= '"' && c /= ',' && c /= '}') trimmed
          in uuid_

-- | Build a human-readable label from the iter_summary.json path.
-- Example input: "D:/analysis/v07-step3b-validation-2026-05-21/iter_001/iter_summary.json"
-- Example output: "v07-step3b-validation-2026-05-21/iter_001"
makeLabel :: FilePath -> String
makeLabel path =
  let parts = reverse (splitOn '\\' (replace '/' '\\' path))
  in case parts of
       (_summary:iter:cohort:_) -> cohort ++ "/" ++ iter
       _                         -> path
  where
    splitOn :: Char -> String -> [String]
    splitOn _ [] = [""]
    splitOn d (c:cs)
      | c == d    = "" : splitOn d cs
      | otherwise = let (x:xs) = splitOn d cs in (c:x):xs
    replace :: Char -> Char -> String -> String
    replace a b = map (\c -> if c == a then b else c)

-- | Query if a UUID is in the gold-highlight set.
{-# INLINE isAnomalyUUID #-}
isAnomalyUUID :: IORef GoldHighlightState -> LLUUID -> IO Bool
isAnomalyUUID ref uuid = do
  ghs <- readIORef ref
  pure (ghsEnabled ghs && Set.member uuid (ghsAnomalyUUIDs ghs))

-- | Get the source-iter label for UI display.
goldHighlightLabel :: IORef GoldHighlightState -> IO String
goldHighlightLabel ref = ghsSourceLabel <$> readIORef ref

-- | Is gold-highlight enabled?
goldHighlightEnabled :: IORef GoldHighlightState -> IO Bool
goldHighlightEnabled ref = ghsEnabled <$> readIORef ref

-- | Gold tint color: (R, G, B, A). Saturated gold with full opacity.
-- Multiplied into existing material color in render path.
{-# INLINE goldTintColor #-}
goldTintColor :: (Float, Float, Float, Float)
goldTintColor = (1.0, 0.84, 0.0, 1.0)

-- ============================================================
-- Global singleton API (Stream 1 render-integration 2026-05-23)
-- ============================================================
-- The render path at app/OpenGirl.hs material-binding scope needs to
-- query "is this UUID highlighted?" per-mesh per-frame without
-- threading an IORef through the call chain. The top-level NOINLINE
-- IORef pattern is the standard Haskell idiom for this.

{-# NOINLINE globalGoldHighlightRef #-}
globalGoldHighlightRef :: IORef GoldHighlightState
globalGoldHighlightRef = unsafePerformIO $
  newIORef (GoldHighlightState Set.empty "" False False)

-- | Initialize the global gold-highlight state. Reads two env vars:
--   * OPENGIRL_HIGHLIGHT_UUIDS — comma-separated UUID list (takes precedence)
--   * OPENGIRL_GOLD_HIGHLIGHT_ITER — path to iter_summary.json (legacy)
-- Call once at startup from main.
initGlobalGoldHighlight :: IO ()
initGlobalGoldHighlight = do
  -- yeuph 2026-05-24 14:57 EDT: opt-in outline-only mode suppresses tint
  -- so the engine composite-shader gold-outline is the sole visualization.
  mOutlineOnly <- lookupEnv "OPENGIRL_HIGHLIGHT_OUTLINE_ONLY"
  let outlineOnly = mOutlineOnly == Just "1"
  mUuidList <- lookupEnv "OPENGIRL_HIGHLIGHT_UUIDS"
  case mUuidList of
    Just s | not (null s) -> do
      let parts = filter (not . null) (splitOnComma s)
          uuids = Set.fromList [u | p <- parts
                                  , Just u <- [uuidFromString p]
                                  , u /= nullUUID]
      if Set.null uuids
        then do
          putStrLn $ "[gold-highlight] OPENGIRL_HIGHLIGHT_UUIDS parsed to 0 valid UUIDs from: " ++ s
          writeIORef globalGoldHighlightRef
            (GoldHighlightState Set.empty "env-uuid-list" False outlineOnly)
        else do
          let modeStr = if outlineOnly then " (OUTLINE-ONLY)" else ""
          putStrLn $ "[gold-highlight] enabled — " ++ show (Set.size uuids)
                   ++ " UUIDs from OPENGIRL_HIGHLIGHT_UUIDS" ++ modeStr
          writeIORef globalGoldHighlightRef
            (GoldHighlightState uuids "env-uuid-list" True outlineOnly)
    _ -> do
      -- Fall through to legacy iter-summary path
      ref <- initGoldHighlight
      ghs <- readIORef ref
      writeIORef globalGoldHighlightRef
        (ghs { ghsOutlineOnly = outlineOnly })
  where
    splitOnComma :: String -> [String]
    splitOnComma = foldr f [""]
      where
        f c acc@(cur:rest)
          | c == ',' || c == ' ' = "" : acc
          | otherwise            = (c:cur) : rest
        f _ [] = [""]

-- | Query if a UUID is in the global gold-highlight set.
{-# INLINE isAnomalyUUIDGlobal #-}
isAnomalyUUIDGlobal :: LLUUID -> IO Bool
isAnomalyUUIDGlobal uuid = do
  ghs <- readIORef globalGoldHighlightRef
  pure $! ghsEnabled ghs && Set.member uuid (ghsAnomalyUUIDs ghs)

-- | Is the global gold-highlight enabled?
globalGoldHighlightEnabled :: IO Bool
globalGoldHighlightEnabled = ghsEnabled <$> readIORef globalGoldHighlightRef

-- | Current highlight UUID set (empty when disabled). Blink fix
-- (2026-06-11, yeuph annotation-tool report): under retained-2C the gold
-- FILL tint only lands when an object re-dispatches, so highlighted-but-
-- kept objects blinked as delta membership churned. The draw-list builder
-- unions these objects into the per-frame delta (volPending pattern) so a
-- highlighted object re-dispatches — and re-tints — every frame.
{-# INLINE currentHighlightSet #-}
currentHighlightSet :: IO (Set.Set LLUUID)
currentHighlightSet = do
  ghs <- readIORef globalGoldHighlightRef
  pure $! if ghsEnabled ghs then ghsAnomalyUUIDs ghs else Set.empty

-- | Apply gold tint to a face color if the mesh UUID matches the
-- highlight set. Returns the input color unchanged if no match.
-- yeuph 2026-05-24 14:57 EDT: when outline-only mode is set
-- (OPENGIRL_HIGHLIGHT_OUTLINE_ONLY=1), this is a no-op so the engine
-- composite-shader outline is the sole visualization (no fill tint).
{-# INLINE applyGoldTint #-}
applyGoldTint :: LLUUID
              -> (Float, Float, Float, Float)
              -> IO (Float, Float, Float, Float)
applyGoldTint uuid baseColor@(_r,_g,_b,a) = do
  ghs <- readIORef globalGoldHighlightRef
  let hit = ghsEnabled ghs && Set.member uuid (ghsAnomalyUUIDs ghs)
  if hit && not (ghsOutlineOnly ghs)
    then let (tr,tg,tb,_ta) = goldTintColor
         in pure $! (tr, tg, tb, a)  -- SOLID OVERRIDE: replace face RGB with
                                     -- gold regardless of original color.
                                     -- The prior RGB-multiply hid the tint on
                                     -- already-colored meshes (red stayed red,
                                     -- blue went black, gray went dark olive).
                                     -- yeuph's 2026-05-23 19:55 EDT visual-
                                     -- verify failure traced in part to this.
                                     -- Preserve alpha so transparent prims
                                     -- (eg eye-cornea, lash mesh) still occlude
                                     -- behind correctly.
    else pure $! baseColor

-- | If gold-highlight is enabled, return the mesh-hash of the first UUID
-- in the highlight set. Used to drive the engine composite-shader outline
-- (rendererSetHoverHash) from the OPENGIRL_HIGHLIGHT_UUIDS env var.
-- Single-UUID limit: engine push-constant carries one hash, so only the
-- first env UUID drives the outline. Per yeuph 2026-05-24 14:37 EDT directive.
{-# INLINE firstHighlightMeshHash #-}
firstHighlightMeshHash :: IO (Maybe Word32)
firstHighlightMeshHash = do
  ghs <- readIORef globalGoldHighlightRef
  pure $ if ghsEnabled ghs
    then case Set.toList (ghsAnomalyUUIDs ghs) of
           (u:_) -> Just (uuidToMeshHash u)
           []    -> Nothing
    else Nothing

-- | True when OPENGIRL_HIGHLIGHT_OUTLINE_ONLY=1 — tint suppressed, outline only.
{-# INLINE isOutlineOnlyMode #-}
isOutlineOnlyMode :: IO Bool
isOutlineOnlyMode = ghsOutlineOnly <$> readIORef globalGoldHighlightRef
