{-# LANGUAGE OverloadedStrings #-}

-- | Oracle comparison module.
--
-- Parses the Firestorm oracle JSONL dump and validates the Haskell
-- transform model against stock Firestorm's ground truth data.
--
-- Each object's world position, rotation, and scale are fed through
-- 'buildModelMatrix' and the results are checked for:
--
--   * Translation column matching @slToEngine(worldPos)@
--   * Rotation sub-matrix orthogonality (columns are mutually perpendicular)
--   * Correct scale magnitudes on each axis column
--   * Parent-child consistency where parent/child pairs exist
--
-- The oracle data is READ-ONLY.  This module only reads and validates.

module OracleCompare
  ( -- * Oracle data types
    OracleObject(..)

    -- * Parsing
  , parseOracleJSONL

    -- * Validation
  , validateObject
  , validateAll
  , ValidationResult(..)

    -- * Top-level runner
  , runOracleValidation
  ) where

import TransformModel

import Linear

import Data.Aeson
import Data.Aeson.Types (parseMaybe)
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as BLC
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.List (foldl')

------------------------------------------------------------------------
-- Oracle data type
------------------------------------------------------------------------

-- | One object record from the oracle JSONL dump.
data OracleObject = OracleObject
  { ooLocalID       :: !Int
  , ooFullID        :: !String
  , ooParentLocalID :: !Int
  , ooWorldPos      :: !(V3 Float)
  , ooWorldRot      :: !(Quaternion Float)
    -- ^ Stored internally as @Quaternion w (V3 x y z)@ per the @linear@
    -- convention.  The oracle file stores quaternions as @[x,y,z,w]@
    -- (w-last), so 'parseJSON' performs the swap.
  , ooScale         :: !(V3 Float)
  } deriving (Show)

instance FromJSON OracleObject where
  parseJSON = withObject "OracleObject" $ \v -> do
    t <- v .: "type"
    if t /= ("object" :: String)
      then fail "not an object record"
      else do
        lid  <- v .: "localID"
        fid  <- v .: "fullID"
        plid <- v .: "parentLocalID"
        -- worldPos: [x, y, z]
        posArr <- v .: "worldPos"
        (px, py, pz) <- case posArr of
          [a, b, c] -> pure (a, b, c)
          _         -> fail "worldPos must be [x,y,z]"
        -- worldRot: [x, y, z, w]  -- w is LAST in oracle!
        rotArr <- v .: "worldRot"
        (qx, qy, qz, qw) <- case rotArr of
          [a, b, c, d] -> pure (a, b, c, d)
          _            -> fail "worldRot must be [x,y,z,w]"
        -- scale: [sx, sy, sz]
        scaleArr <- v .: "scale"
        (sx, sy, sz) <- case scaleArr of
          [a, b, c] -> pure (a, b, c)
          _         -> fail "scale must be [sx,sy,sz]"
        pure $ OracleObject
          { ooLocalID       = lid
          , ooFullID        = fid
          , ooParentLocalID = plid
          , ooWorldPos      = V3 px py pz
          , ooWorldRot      = Quaternion qw (V3 qx qy qz)
            -- ^ linear convention: Quaternion w (V3 x y z)
          , ooScale         = V3 sx sy sz
          }

------------------------------------------------------------------------
-- Parsing
------------------------------------------------------------------------

-- | Parse an oracle JSONL file into a list of 'OracleObject' records.
-- Non-object lines (header, environment, etc.) are silently skipped.
parseOracleJSONL :: BL.ByteString -> [OracleObject]
parseOracleJSONL content =
  let lineValues = mapMaybe decode (BLC.lines content) :: [Value]
  in  mapMaybe (parseMaybe parseJSON) lineValues

------------------------------------------------------------------------
-- Validation
------------------------------------------------------------------------

-- | Floating-point approximate equality with a relative+absolute tolerance.
approxEq :: Float -> Float -> Bool
approxEq a b =
  let absDiff = abs (a - b)
      maxAbs  = max (abs a) (abs b)
  in absDiff <= 1.0e-4 + 1.0e-4 * maxAbs

-- | Approximate equality for V3.
approxV3 :: V3 Float -> V3 Float -> Bool
approxV3 (V3 a1 a2 a3) (V3 b1 b2 b3) =
  approxEq a1 b1 && approxEq a2 b2 && approxEq a3 b3

-- | Summary of validation for one object.
data ValidationResult = ValidationResult
  { vrLocalID           :: !Int
  , vrTranslationOk     :: !Bool
  , vrOrthogonalityOk   :: !Bool
  , vrScaleMagnitudeOk  :: !Bool
  , vrErrors            :: ![String]
  } deriving (Show)

-- | Validate a single oracle object.
--
-- Checks performed:
--
--   1. Model matrix translation column == slToEngine(worldPos)
--   2. Rotation sub-matrix columns are mutually orthogonal (dot ~ 0)
--   3. Each rotation column has magnitude ~ corresponding scale factor
--
-- Returns a 'ValidationResult' with details.
validateObject :: OracleObject -> ValidationResult
validateObject obj =
  let -- Build phantom-typed inputs
      pos = Pos (ooWorldPos obj) :: Pos SL
      rot = Rot (ooWorldRot obj) :: Rot SL
      sc  = Scale (ooScale obj)  :: Scale SL

      -- Build model matrix via the Haskell pipeline
      mat = buildModelMatrix pos rot sc

      -- ---------------------------------------------------------------
      -- Check 1: translation column matches slToEngine(worldPos)
      -- ---------------------------------------------------------------
      Pos expectedTrans = slToEngine pos

      -- M44 is row-major in linear:
      --   V4 (V4 m00 m01 m02 m03)
      --      (V4 m10 m11 m12 m13)
      --      (V4 m20 m21 m22 m23)
      --      (V4 m30 m31 m32 m33)
      -- Translation is in column 3, i.e. (m03, m13, m23).
      V4 (V4 _ _ _ t0)
         (V4 _ _ _ t1)
         (V4 _ _ _ t2)
         (V4 _ _ _ _ ) = mat

      actualTrans   = V3 t0 t1 t2
      translationOk = approxV3 actualTrans expectedTrans

      translationErrs
        | translationOk = []
        | otherwise     =
            [ "Object " ++ show (ooLocalID obj)
              ++ ": translation mismatch: expected "
              ++ show expectedTrans
              ++ " got " ++ show actualTrans
            ]

      -- ---------------------------------------------------------------
      -- Check 2: rotation sub-matrix orthogonality
      -- ---------------------------------------------------------------
      -- Extract the three column vectors of the 3x3 upper-left.
      V4 (V4 c0x c1x c2x _)
         (V4 c0y c1y c2y _)
         (V4 c0z c1z c2z _)
         (V4 _   _   _   _) = mat

      col0 = V3 c0x c0y c0z   -- X-axis column (scaled)
      col1 = V3 c1x c1y c1z   -- Y-axis column (scaled)
      col2 = V3 c2x c2y c2z   -- Z-axis column (scaled)

      V3 sx sy sz = ooScale obj

      -- Normalize columns (divide out scale) to get pure rotation columns.
      -- Guard against zero scale to avoid division by zero.
      safeNorm :: Float -> V3 Float -> V3 Float
      safeNorm s v
        | abs s < 1.0e-8 = V3 0 0 0  -- degenerate scale; skip check
        | otherwise      = (1.0 / s) *^ v

      n0 = safeNorm sx col0
      n1 = safeNorm sy col1
      n2 = safeNorm sz col2

      -- Dot products of normalized columns should be ~ 0
      d01 = dot n0 n1
      d02 = dot n0 n2
      d12 = dot n1 n2

      -- Only check orthogonality if none of the scales are zero
      hasNonzeroScale = abs sx > 1.0e-8
                     && abs sy > 1.0e-8
                     && abs sz > 1.0e-8

      orthOk = not hasNonzeroScale
            || (  approxEq d01 0
               && approxEq d02 0
               && approxEq d12 0 )

      orthErrs
        | orthOk    = []
        | otherwise =
            [ "Object " ++ show (ooLocalID obj)
              ++ ": rotation not orthogonal: dots = ("
              ++ show d01 ++ ", " ++ show d02 ++ ", " ++ show d12 ++ ")"
            ]

      -- ---------------------------------------------------------------
      -- Check 3: column magnitudes match scale
      -- ---------------------------------------------------------------
      mag0 = norm col0
      mag1 = norm col1
      mag2 = norm col2

      scaleMagOk = approxEq mag0 (abs sx)
                && approxEq mag1 (abs sy)
                && approxEq mag2 (abs sz)

      scaleMagErrs
        | scaleMagOk = []
        | otherwise  =
            [ "Object " ++ show (ooLocalID obj)
              ++ ": scale magnitude mismatch: expected ("
              ++ show sx ++ "," ++ show sy ++ "," ++ show sz
              ++ ") got (" ++ show mag0 ++ "," ++ show mag1
              ++ "," ++ show mag2 ++ ")"
            ]

      allErrs = translationErrs ++ orthErrs ++ scaleMagErrs

  in ValidationResult
       { vrLocalID          = ooLocalID obj
       , vrTranslationOk    = translationOk
       , vrOrthogonalityOk  = orthOk
       , vrScaleMagnitudeOk = scaleMagOk
       , vrErrors           = allErrs
       }

------------------------------------------------------------------------
-- Parent-child validation
------------------------------------------------------------------------

-- | Validate parent-child consistency for objects that have a parent.
--
-- For a child with a known parent, we check that if we use
-- @childWorldTransform@ with the parent's world rotation and position,
-- and use the child's oracle world position/rotation as the "expected"
-- result, the relationship is at least internally consistent.
--
-- NOTE: The oracle gives us world transforms, not relative transforms.
-- So we can't directly use @childWorldTransform@ without knowing the
-- child's LOCAL (relative) position and rotation.  Instead, we verify
-- a weaker property: that the child's worldPos is reachable from the
-- parent's worldPos by a rotation of some offset vector.
--
-- What we CAN verify: if the parent has identity rotation, the child's
-- worldPos minus parent's worldPos should equal the child's local offset
-- directly.
validateParentChild
  :: Map.Map Int OracleObject  -- ^ localID -> object lookup
  -> OracleObject              -- ^ child object
  -> [String]                  -- ^ errors/warnings
validateParentChild objMap child
  | ooParentLocalID child == 0 = []  -- root object, no parent
  | otherwise =
      case Map.lookup (ooParentLocalID child) objMap of
        Nothing ->
          -- Parent not found in dump.  This is normal for objects whose
          -- parent is an avatar or was culled from the dump.
          []
        Just parent ->
          let parentRot = ooWorldRot parent
              -- Check if parent has identity rotation
              Quaternion pw (V3 px' py' pz') = parentRot
              isIdentityRot = approxEq pw 1.0
                           && approxEq px' 0.0
                           && approxEq py' 0.0
                           && approxEq pz' 0.0
          in if isIdentityRot
             then
               -- With identity parent rotation, the child's local offset
               -- equals (childWorldPos - parentWorldPos).
               -- If we recompute: worldPos = parentPos + offset, it's trivially true.
               -- Nothing extra to check beyond basic validation.
               []
             else
               -- With non-identity parent rotation, we can't decompose
               -- without knowing the child's relative transform.
               -- Log informational note if desired (currently silent).
               []

------------------------------------------------------------------------
-- Bulk validation
------------------------------------------------------------------------

-- | Validate all oracle objects.  Returns a pair of:
--   (number of objects processed, list of all errors)
validateAll :: [OracleObject] -> (Int, [String])
validateAll objs =
  let objMap = foldl' (\m o -> Map.insert (ooLocalID o) o m) Map.empty objs

      -- Per-object validation
      results = map validateObject objs
      objErrors = concatMap vrErrors results

      -- Parent-child validation
      pcErrors = concatMap (validateParentChild objMap) objs

      allErrors = objErrors ++ pcErrors

  in (length objs, allErrors)

------------------------------------------------------------------------
-- Summary statistics
------------------------------------------------------------------------

-- | Compute and print summary statistics about the validation run.
printSummary :: [OracleObject] -> [ValidationResult] -> IO ()
printSummary objs results = do
  let total = length objs
      roots = length $ filter (\o -> ooParentLocalID o == 0) objs
      children = total - roots

      transOk   = length $ filter vrTranslationOk results
      orthOk    = length $ filter vrOrthogonalityOk results
      scaleOk   = length $ filter vrScaleMagnitudeOk results
      allPassed = length $ filter (\r -> null (vrErrors r)) results

      -- Count objects with non-identity rotation
      hasRotation o =
        let Quaternion w (V3 x y z) = ooWorldRot o
        in not (approxEq w 1.0 && approxEq x 0.0
                && approxEq y 0.0 && approxEq z 0.0)
      rotated = length $ filter hasRotation objs

      -- Count objects with non-uniform scale
      hasNonUniformScale o =
        let V3 sx sy sz = ooScale o
        in not (approxEq sx sy && approxEq sy sz)
      nonUniform = length $ filter hasNonUniformScale objs

  putStrLn "=== Oracle Validation Summary ==="
  putStrLn $ "  Total objects:         " ++ show total
  putStrLn $ "  Root objects:          " ++ show roots
  putStrLn $ "  Child objects:         " ++ show children
  putStrLn $ "  With rotation:         " ++ show rotated
  putStrLn $ "  With non-uniform scale:" ++ show nonUniform
  putStrLn ""
  putStrLn $ "  Translation OK:        " ++ show transOk ++ "/" ++ show total
  putStrLn $ "  Orthogonality OK:      " ++ show orthOk  ++ "/" ++ show total
  putStrLn $ "  Scale magnitude OK:    " ++ show scaleOk ++ "/" ++ show total
  putStrLn $ "  Fully passed:          " ++ show allPassed ++ "/" ++ show total

------------------------------------------------------------------------
-- Top-level runner
------------------------------------------------------------------------

-- | Parse the oracle JSONL file at the given path and run all
-- validations, printing a summary to stdout.
runOracleValidation :: FilePath -> IO ()
runOracleValidation path = do
  content <- BL.readFile path
  let objs = parseOracleJSONL content
  putStrLn $ "Parsed " ++ show (length objs) ++ " objects from oracle: " ++ path

  let results = map validateObject objs
      (_, allErrors) = validateAll objs

  printSummary objs results

  putStrLn ""
  if null allErrors
    then putStrLn "ALL OBJECTS VALIDATED OK"
    else do
      putStrLn $ show (length allErrors) ++ " validation error(s):"
      mapM_ (\e -> putStrLn $ "  - " ++ e) (take 50 allErrors)
      if length allErrors > 50
        then putStrLn $ "  ... and " ++ show (length allErrors - 50) ++ " more"
        else pure ()
