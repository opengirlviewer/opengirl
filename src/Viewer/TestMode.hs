{-# LANGUAGE BangPatterns #-}

-- | Automated visual regression test mode for the viewer.
-- Cycles through predefined camera positions, records draw count statistics,
-- detects flickering, captures G-buffer images, and writes a JSON report.
module Viewer.TestMode
  ( -- * Types
    TestState(..)
  , TestPhase(..)
  , TestResult(..)
  , CameraPosition(..)
    -- * Init
  , initTestState
  , loadTestConfig
    -- * Per-frame tick
  , testModeTick
  ) where

import Data.IORef
import qualified Viewer.DevRoot as DevRoot
import Data.Char (isSpace)
import Data.List (isPrefixOf)
import Data.Time.Clock (getCurrentTime)
import Viewer.Camera (CameraState(..))

-- ================================================================
-- Types
-- ================================================================

data TestPhase = WaitingForScene  -- ^ Wait for initial scene load
               | Settling         -- ^ Camera moved, wait for scene to stabilize
               | Capturing        -- ^ Recording draw counts
               | Advancing        -- ^ Move to next camera position
               | TestDone         -- ^ All positions tested, write results
               deriving (Show, Eq)

data CameraPosition = CameraPosition
  { cpName  :: !String
  , cpYaw   :: !Float
  , cpPitch :: !Float
  , cpDist  :: !Float
  } deriving (Show)

data TestResult = TestResult
  { trName         :: !String
  , trDrawMean     :: !Float
  , trDrawVariance :: !Float
  , trSkinnedMean  :: !Float
  , trFlicker      :: !Bool
  , trGbufferPath  :: !String
  } deriving (Show)

data TestState = TestState
  { tsPhase         :: !(IORef TestPhase)
  , tsPositions     :: ![CameraPosition]
  , tsPosIndex      :: !(IORef Int)
  , tsFrameCount    :: !(IORef Int)
  , tsSettleFrames  :: !Int
  , tsCaptureFrames :: !Int
  , tsDrawCounts    :: !(IORef [Int])
  , tsSkinnedCounts :: !(IORef [Int])
  , tsResults       :: !(IORef [TestResult])
  }

-- ================================================================
-- Init
-- ================================================================

{-# INLINE initTestState #-}
initTestState :: [CameraPosition] -> Int -> Int -> IO TestState
initTestState positions settle capture = do
  phaseRef   <- newIORef WaitingForScene
  posIdxRef  <- newIORef 0
  frameRef   <- newIORef 0
  drawsRef   <- newIORef []
  skinnedRef <- newIORef []
  resultsRef <- newIORef []
  pure TestState
    { tsPhase         = phaseRef
    , tsPositions     = positions
    , tsPosIndex      = posIdxRef
    , tsFrameCount    = frameRef
    , tsSettleFrames  = settle
    , tsCaptureFrames = capture
    , tsDrawCounts    = drawsRef
    , tsSkinnedCounts = skinnedRef
    , tsResults       = resultsRef
    }

{-# INLINE loadTestConfig #-}
loadTestConfig :: FilePath -> IO ([CameraPosition], Int, Int)
loadTestConfig path = do
  raw <- readFile path
  let content = raw
      settle  = parseIntField "settle_frames" content 120
      capture = parseIntField "capture_frames" content 60
      positions = parsePositions content
  pure (positions, settle, capture)

-- ================================================================
-- Per-frame tick
-- ================================================================

{-# INLINE testModeTick #-}
testModeTick :: TestState
             -> IORef CameraState  -- ^ Camera to manipulate
             -> Int                -- ^ Current frame's opaque draw count
             -> Int                -- ^ Current frame's skinned draw count
             -> IORef Bool         -- ^ runningRef (set False to exit)
             -> (String -> IO ())  -- ^ G-buffer capture function
             -> IO ()
testModeTick ts cameraRef !drawCount !skinnedDrawCount runningRef captureGBuffer = do
  phase <- readIORef (tsPhase ts)
  fc    <- readIORef (tsFrameCount ts)
  case phase of
    WaitingForScene -> do
      -- Wait 300 frames (~5s) for login + initial scene load
      if fc >= 300
        then do
          putStrLn "[TEST] Scene loaded, advancing to first position"
          writeIORef (tsFrameCount ts) 0
          writeIORef (tsPhase ts) Advancing
        else writeIORef (tsFrameCount ts) (fc + 1)

    Settling -> do
      -- Wait settleFrames for textures/LOD to stabilize
      if fc >= tsSettleFrames ts
        then do
          putStrLn "[TEST] Settled, beginning capture"
          writeIORef (tsFrameCount ts) 0
          writeIORef (tsDrawCounts ts) []
          writeIORef (tsSkinnedCounts ts) []
          writeIORef (tsPhase ts) Capturing
        else writeIORef (tsFrameCount ts) (fc + 1)

    Capturing -> do
      -- Record draw counts each frame
      modifyIORef' (tsDrawCounts ts) (drawCount :)
      modifyIORef' (tsSkinnedCounts ts) (skinnedDrawCount :)
      if fc + 1 >= tsCaptureFrames ts
        then do
          -- Compute statistics
          draws    <- readIORef (tsDrawCounts ts)
          skinneds <- readIORef (tsSkinnedCounts ts)
          let !drawMean = mean draws
              !drawVar  = variance draws drawMean
              !skinMean = mean skinneds
              !flicker  = drawVar > 2.0
          posIdx <- readIORef (tsPosIndex ts)
          testRoot <- DevRoot.getDevRoot
          let pos = tsPositions ts !! posIdx
              !name = cpName pos
              gbufDir = testRoot ++ "/oracle/test_" ++ name
          -- Capture G-buffer
          captureGBuffer gbufDir
          -- Store result
          let result = TestResult
                { trName         = name
                , trDrawMean     = drawMean
                , trDrawVariance = drawVar
                , trSkinnedMean  = skinMean
                , trFlicker      = flicker
                , trGbufferPath  = "oracle/test_" ++ name ++ "/"
                }
          modifyIORef' (tsResults ts) (result :)
          putStrLn $ "[TEST] Captured '" ++ name ++ "': mean=" ++ show drawMean
            ++ " var=" ++ show drawVar
            ++ (if flicker then " FLICKER" else " ok")
          -- Check if more positions
          let nextIdx = posIdx + 1
          if nextIdx >= length (tsPositions ts)
            then do
              writeIORef (tsPhase ts) TestDone
            else do
              writeIORef (tsPosIndex ts) nextIdx
              writeIORef (tsFrameCount ts) 0
              writeIORef (tsPhase ts) Advancing
        else writeIORef (tsFrameCount ts) (fc + 1)

    Advancing -> do
      -- Write next camera position
      posIdx <- readIORef (tsPosIndex ts)
      let pos = tsPositions ts !! posIdx
      modifyIORef' cameraRef $ \c -> c
        { camYaw   = cpYaw pos
        , camPitch = cpPitch pos
        , camDist  = cpDist pos
        }
      putStrLn $ "[TEST] Camera -> '" ++ cpName pos ++ "'"
      writeIORef (tsFrameCount ts) 0
      writeIORef (tsPhase ts) Settling

    TestDone -> do
      -- Write results JSON and exit
      results <- reverse <$> readIORef (tsResults ts)
      now <- getCurrentTime
      let anyFlicker = any trFlicker results
          overall = if anyFlicker then "fail" else "pass"
          json = unlines
            [ "{"
            , "  \"timestamp\": \"" ++ show now ++ "\","
            , "  \"overall\": \"" ++ overall ++ "\","
            , "  \"results\": ["
            , concatResults results
            , "  ]"
            , "}"
            ]
      testResRoot <- DevRoot.getDevRoot
      writeFile (testResRoot ++ "/test_results.json") json
      putStrLn $ "[TEST] Results written to test_results.json — " ++ overall
      -- Clean shutdown
      writeIORef runningRef False

-- ================================================================
-- Internal helpers
-- ================================================================

mean :: [Int] -> Float
mean [] = 0
mean xs = fromIntegral (sum xs) / fromIntegral (length xs)

variance :: [Int] -> Float -> Float
variance [] _ = 0
variance xs m =
  let diffs = [ (fromIntegral x - m) ** 2 | x <- xs ]
  in sum diffs / fromIntegral (length xs)

concatResults :: [TestResult] -> String
concatResults [] = ""
concatResults rs = unlines (zipWith fmt [0..] rs)
  where
    lastIdx = length rs - 1
    fmt :: Int -> TestResult -> String
    fmt i r =
      "    {"
      ++ " \"name\": \"" ++ trName r ++ "\""
      ++ ", \"draw_mean\": " ++ show (trDrawMean r)
      ++ ", \"draw_variance\": " ++ show (trDrawVariance r)
      ++ ", \"skinned_mean\": " ++ show (trSkinnedMean r)
      ++ ", \"flicker\": " ++ (if trFlicker r then "true" else "false")
      ++ ", \"gbuffer_path\": \"" ++ trGbufferPath r ++ "\""
      ++ " }" ++ if i < lastIdx then "," else ""

-- ================================================================
-- Minimal JSON config parser (no aeson dependency)
-- ================================================================

-- | Parse an integer field like "settle_frames": 120 from JSON text
parseIntField :: String -> String -> Int -> Int
parseIntField field content defVal =
  case findField field content of
    Just val -> case reads (trim val) of
                  ((n, _):_) -> n
                  _          -> defVal
    Nothing  -> defVal

-- | Parse camera positions from the "positions" array in JSON
parsePositions :: String -> [CameraPosition]
parsePositions content =
  let -- Find the positions array content
      posStart = findAfter "\"positions\"" content
  in case posStart of
       Nothing  -> []
       Just rest ->
         let afterBracket = dropWhile (/= '[') rest
         in case afterBracket of
              ('[':inner) -> parseObjects inner
              _           -> []

parseObjects :: String -> [CameraPosition]
parseObjects [] = []
parseObjects s =
  let s' = dropWhile (\c -> isSpace c || c == ',') s
  in case s' of
       (']':_) -> []
       ('{':rest) ->
         let (obj, remaining) = spanObject rest 1
         in case parseOnePosition obj of
              Just cp -> cp : parseObjects remaining
              Nothing -> parseObjects remaining
       _ -> []

spanObject :: String -> Int -> (String, String)
spanObject [] _ = ([], [])
spanObject ('{':cs) depth = let (r, rest) = spanObject cs (depth + 1) in ('{':r, rest)
spanObject ('}':cs) depth
  | depth <= 1 = ([], cs)
  | otherwise  = let (r, rest) = spanObject cs (depth - 1) in ('}':r, rest)
spanObject (c:cs) depth = let (r, rest) = spanObject cs depth in (c:r, rest)

parseOnePosition :: String -> Maybe CameraPosition
parseOnePosition obj =
  let name  = findStringField "name" obj
      yaw   = findFloatField "yaw" obj
      pitch = findFloatField "pitch" obj
      dist  = findFloatField "dist" obj
  in case (name, yaw, pitch, dist) of
       (Just n, Just y, Just p, Just d) -> Just (CameraPosition n y p d)
       _ -> Nothing

findField :: String -> String -> Maybe String
findField field content =
  let key = "\"" ++ field ++ "\""
  in case findAfter key content of
       Nothing  -> Nothing
       Just rest ->
         let afterColon = dropWhile (\c -> isSpace c || c == ':') rest
         in Just (takeWhile (\c -> c /= ',' && c /= '}' && c /= ']') afterColon)

findStringField :: String -> String -> Maybe String
findStringField field content =
  case findField field content of
    Just val ->
      let trimmed = trim val
      in case trimmed of
           ('"':rest) -> Just (takeWhile (/= '"') rest)
           _          -> Nothing
    Nothing -> Nothing

findFloatField :: String -> String -> Maybe Float
findFloatField field content =
  case findField field content of
    Just val -> case reads (trim val) of
                  ((f, _):_) -> Just f
                  _          -> Nothing
    Nothing  -> Nothing

findAfter :: String -> String -> Maybe String
findAfter _ [] = Nothing
findAfter needle haystack
  | needle `isPrefixOf` haystack = Just (drop (length needle) haystack)
  | otherwise = findAfter needle (tail haystack)

trim :: String -> String
trim = dropWhile isSpace
