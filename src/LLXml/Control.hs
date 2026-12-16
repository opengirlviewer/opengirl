-- | LLControlGroup/LLControlVariable replacement.
-- The viewer's settings/preferences system — the most pervasive llxml API.
-- Settings are stored as LLSD values with a value stack:
--   [0] = default, [1] = saved user value, [2+] = transient overrides.
module LLXml.Control
  ( -- * Types
    ControlType(..)
  , Persist(..)
  , ControlVariable
  , ControlGroup
    -- * ControlGroup lifecycle
  , newControlGroup
  , getControlGroupByName
    -- * Declaration
  , declareControl
  , declareBool, declareS32, declareU32, declareF32
  , declareString, declareLLSD
    -- * Typed getters
  , controlGetBool, controlGetS32, controlGetU32, controlGetF32
  , controlGetString, controlGetLLSD
    -- * Typed setters
  , controlSetBool, controlSetS32, controlSetU32, controlSetF32
  , controlSetString, controlSetLLSD
    -- * ControlVariable access
  , controlExists, getControl
  , cvGetValue, cvGetDefault, cvGetSaveValue
  , cvIsDefault, cvIsPersisted
  , cvSetValue, cvResetToDefault
  , cvAddCommitCallback, cvAddValidateCallback
  , cvName, cvType
    -- * Group operations
  , resetToDefaults
  , loadFromFile, saveToFile
    -- * ControlType utilities
  , controlTypeToString, controlTypeFromString
  ) where

import Data.IORef
import qualified Data.Map.Strict as Map
import qualified Data.ByteString as BS
import Data.Int (Int32)
import Data.Word (Word32)
import System.IO.Unsafe (unsafePerformIO)

import LLCommon.LLSD (LLSD(..), asBoolean, asInteger, asReal, asString)
import LLCommon.LLSDSerialize (serializeXML, deserializeXML)

-- ============================================================
-- Types
-- ============================================================

data ControlType
  = TypeU32
  | TypeS32
  | TypeF32
  | TypeBool
  | TypeString
  | TypeVec3
  | TypeVec3d
  | TypeQuat
  | TypeRect
  | TypeCol4
  | TypeCol3
  | TypeLLSD
  deriving (Eq, Show, Enum, Bounded)

data Persist = PersistNo | PersistNonDefault | PersistAlways
  deriving (Eq, Show, Enum)

-- | Individual setting entry with value stack semantics.
data ControlVariable = ControlVariable
  { cvName        :: !String
  , cvComment     :: !(IORef String)
  , cvType        :: !ControlType
  , cvValues      :: !(IORef [LLSD])           -- value stack: never empty
  , cvPersist     :: !(IORef Persist)
  , cvCommitCBs   :: !(IORef [LLSD -> LLSD -> IO ()])
  , cvValidateCBs :: !(IORef [LLSD -> IO Bool])
  }

-- | Named group of control variables.
data ControlGroup = ControlGroup
  { cgName     :: !String
  , cgControls :: !(IORef (Map.Map String ControlVariable))
  }

-- ============================================================
-- Global control group registry (like C++ LLInstanceTracker)
-- ============================================================

{-# NOINLINE controlGroupRegistry #-}
controlGroupRegistry :: IORef (Map.Map String ControlGroup)
controlGroupRegistry = unsafePerformIO (newIORef Map.empty)

-- | Create a new named control group and register it globally.
newControlGroup :: String -> IO ControlGroup
newControlGroup name = do
  controls <- newIORef Map.empty
  let cg = ControlGroup name controls
  modifyIORef' controlGroupRegistry (Map.insert name cg)
  pure cg

-- | Look up a control group by name.
getControlGroupByName :: String -> IO (Maybe ControlGroup)
getControlGroupByName name = Map.lookup name <$> readIORef controlGroupRegistry

-- ============================================================
-- ControlType <-> String mapping (matches C++ settings XML)
-- ============================================================

controlTypeToString :: ControlType -> String
controlTypeToString TypeU32    = "U32"
controlTypeToString TypeS32    = "S32"
controlTypeToString TypeF32    = "F32"
controlTypeToString TypeBool   = "Boolean"
controlTypeToString TypeString = "String"
controlTypeToString TypeVec3   = "Vector3"
controlTypeToString TypeVec3d  = "Vector3D"
controlTypeToString TypeQuat   = "Quaternion"
controlTypeToString TypeRect   = "Rect"
controlTypeToString TypeCol4   = "Color4"
controlTypeToString TypeCol3   = "Color3"
controlTypeToString TypeLLSD   = "LLSD"

controlTypeFromString :: String -> Maybe ControlType
controlTypeFromString "U32"        = Just TypeU32
controlTypeFromString "S32"        = Just TypeS32
controlTypeFromString "F32"        = Just TypeF32
controlTypeFromString "Boolean"    = Just TypeBool
controlTypeFromString "String"     = Just TypeString
controlTypeFromString "Vector3"    = Just TypeVec3
controlTypeFromString "Vector3D"   = Just TypeVec3d
controlTypeFromString "Quaternion" = Just TypeQuat
controlTypeFromString "Rect"       = Just TypeRect
controlTypeFromString "Color4"     = Just TypeCol4
controlTypeFromString "Color3"     = Just TypeCol3
controlTypeFromString "LLSD"       = Just TypeLLSD
controlTypeFromString _            = Nothing

-- ============================================================
-- Declaration
-- ============================================================

-- | Declare a control variable. If it already exists with same type and is
-- persistent, updates the default value but preserves the current value.
declareControl :: ControlGroup -> String -> ControlType -> LLSD -> String
               -> Persist -> IO ControlVariable
declareControl cg name ctype initial comment persist = do
  controls <- readIORef (cgControls cg)
  case Map.lookup name controls of
    Just existing -> do
      existPersist <- readIORef (cvPersist existing)
      if cvType existing == ctype && existPersist /= PersistNo
        then do
          -- Update default (index 0) but preserve current
          vals <- readIORef (cvValues existing)
          case vals of
            (_:rest) -> writeIORef (cvValues existing) (initial : rest)
            []       -> writeIORef (cvValues existing) [initial]
          writeIORef (cvComment existing) comment
          writeIORef (cvPersist existing) persist
          pure existing
        else pure existing  -- type mismatch, return unchanged
    Nothing -> do
      commentRef  <- newIORef comment
      valuesRef   <- newIORef [initial]
      persistRef  <- newIORef persist
      commitRef   <- newIORef []
      validateRef <- newIORef []
      let cv = ControlVariable name commentRef ctype valuesRef
                                persistRef commitRef validateRef
      modifyIORef' (cgControls cg) (Map.insert name cv)
      pure cv

declareBool :: ControlGroup -> String -> Bool -> String -> IO ControlVariable
declareBool cg name val comment =
  declareControl cg name TypeBool (LLSDBool val) comment PersistNonDefault

declareS32 :: ControlGroup -> String -> Int32 -> String -> IO ControlVariable
declareS32 cg name val comment =
  declareControl cg name TypeS32 (LLSDInteger val) comment PersistNonDefault

declareU32 :: ControlGroup -> String -> Word32 -> String -> IO ControlVariable
declareU32 cg name val comment =
  declareControl cg name TypeU32 (LLSDInteger (fromIntegral val)) comment PersistNonDefault

declareF32 :: ControlGroup -> String -> Float -> String -> IO ControlVariable
declareF32 cg name val comment =
  declareControl cg name TypeF32 (LLSDReal (realToFrac val)) comment PersistNonDefault

declareString :: ControlGroup -> String -> String -> String -> IO ControlVariable
declareString cg name val comment =
  declareControl cg name TypeString (LLSDString val) comment PersistNonDefault

declareLLSD :: ControlGroup -> String -> LLSD -> String -> IO ControlVariable
declareLLSD cg name val comment =
  declareControl cg name TypeLLSD val comment PersistNonDefault

-- ============================================================
-- ControlVariable operations
-- ============================================================

-- | Get current value (top of value stack).
cvGetValue :: ControlVariable -> IO LLSD
cvGetValue cv = do
  vals <- readIORef (cvValues cv)
  pure (last vals)

-- | Get default value (bottom of value stack).
cvGetDefault :: ControlVariable -> IO LLSD
cvGetDefault cv = do
  vals <- readIORef (cvValues cv)
  pure (head vals)

-- | Get save value: index 1 if exists, else index 0.
cvGetSaveValue :: ControlVariable -> IO LLSD
cvGetSaveValue cv = do
  vals <- readIORef (cvValues cv)
  pure $ case vals of
    (_:saved:_) -> saved
    (def':_)    -> def'
    []          -> LLSDUndefined

-- | Check if value is still at default (stack has only 1 element).
cvIsDefault :: ControlVariable -> IO Bool
cvIsDefault cv = do
  vals <- readIORef (cvValues cv)
  pure (length vals == 1)

cvIsPersisted :: ControlVariable -> IO Bool
cvIsPersisted cv = do
  p <- readIORef (cvPersist cv)
  pure (p /= PersistNo)

-- | Set value with saved=True semantics.
-- Runs validators, resets stack to [default], pushes new if different,
-- fires commit callbacks.
cvSetValue :: ControlVariable -> LLSD -> IO ()
cvSetValue cv newVal = do
  validators <- readIORef (cvValidateCBs cv)
  valid <- and <$> mapM (\f -> f newVal) validators
  if not valid then pure () else do
    oldVal <- cvGetValue cv
    vals <- readIORef (cvValues cv)
    let defVal = head vals
    if newVal == defVal
      then writeIORef (cvValues cv) [defVal]
      else writeIORef (cvValues cv) [defVal, newVal]
    if newVal /= oldVal
      then do
        callbacks <- readIORef (cvCommitCBs cv)
        mapM_ (\f -> f newVal oldVal) callbacks
      else pure ()

-- | Reset to default value.
cvResetToDefault :: ControlVariable -> Bool -> IO ()
cvResetToDefault cv fireSignal = do
  vals <- readIORef (cvValues cv)
  let defVal = head vals
  oldVal <- cvGetValue cv
  writeIORef (cvValues cv) [defVal]
  if fireSignal && defVal /= oldVal
    then do
      callbacks <- readIORef (cvCommitCBs cv)
      mapM_ (\f -> f defVal oldVal) callbacks
    else pure ()

cvAddCommitCallback :: ControlVariable -> (LLSD -> LLSD -> IO ()) -> IO ()
cvAddCommitCallback cv cb = modifyIORef' (cvCommitCBs cv) (cb :)

cvAddValidateCallback :: ControlVariable -> (LLSD -> IO Bool) -> IO ()
cvAddValidateCallback cv cb = modifyIORef' (cvValidateCBs cv) (cb :)

-- ============================================================
-- ControlGroup typed getters
-- ============================================================

getControl :: ControlGroup -> String -> IO (Maybe ControlVariable)
getControl cg name = Map.lookup name <$> readIORef (cgControls cg)

controlExists :: ControlGroup -> String -> IO Bool
controlExists cg name = Map.member name <$> readIORef (cgControls cg)

controlGetLLSD :: ControlGroup -> String -> IO LLSD
controlGetLLSD cg name = do
  mcv <- getControl cg name
  case mcv of
    Just cv -> cvGetValue cv
    Nothing -> pure LLSDUndefined

controlGetBool :: ControlGroup -> String -> IO Bool
controlGetBool cg name = asBoolean <$> controlGetLLSD cg name

controlGetS32 :: ControlGroup -> String -> IO Int32
controlGetS32 cg name = asInteger <$> controlGetLLSD cg name

controlGetU32 :: ControlGroup -> String -> IO Word32
controlGetU32 cg name = fromIntegral . asInteger <$> controlGetLLSD cg name

controlGetF32 :: ControlGroup -> String -> IO Float
controlGetF32 cg name = realToFrac . asReal <$> controlGetLLSD cg name

controlGetString :: ControlGroup -> String -> IO String
controlGetString cg name = asString <$> controlGetLLSD cg name

-- ============================================================
-- ControlGroup typed setters
-- ============================================================

controlSetLLSD :: ControlGroup -> String -> LLSD -> IO ()
controlSetLLSD cg name val = do
  mcv <- getControl cg name
  case mcv of
    Just cv -> cvSetValue cv val
    Nothing -> pure ()

controlSetBool :: ControlGroup -> String -> Bool -> IO ()
controlSetBool cg name val = controlSetLLSD cg name (LLSDBool val)

controlSetS32 :: ControlGroup -> String -> Int32 -> IO ()
controlSetS32 cg name val = controlSetLLSD cg name (LLSDInteger val)

controlSetU32 :: ControlGroup -> String -> Word32 -> IO ()
controlSetU32 cg name val = controlSetLLSD cg name (LLSDInteger (fromIntegral val))

controlSetF32 :: ControlGroup -> String -> Float -> IO ()
controlSetF32 cg name val = controlSetLLSD cg name (LLSDReal (realToFrac val))

controlSetString :: ControlGroup -> String -> String -> IO ()
controlSetString cg name val = controlSetLLSD cg name (LLSDString val)

-- ============================================================
-- Group operations
-- ============================================================

-- | Reset all controls in the group to their default values.
resetToDefaults :: ControlGroup -> IO ()
resetToDefaults cg = do
  controls <- readIORef (cgControls cg)
  mapM_ (\cv -> cvResetToDefault cv False) controls

-- ============================================================
-- Load/Save (LLSD XML format)
-- ============================================================

-- | Load settings from LLSD XML file. Returns count of settings loaded.
-- When setDefaults=True, updates default values (used for app_settings).
-- When setDefaults=False, sets current values (used for user overrides).
loadFromFile :: ControlGroup -> FilePath -> Bool -> IO Word32
loadFromFile cg path setDefaults = do
  contents <- BS.readFile path
  case deserializeXML contents of
    Left _ -> pure 0
    Right (LLSDMap m) -> do
      countRef <- newIORef (0 :: Word32)
      mapM_ (loadEntry cg setDefaults countRef) (Map.toList m)
      readIORef countRef
    Right _ -> pure 0

loadEntry :: ControlGroup -> Bool -> IORef Word32 -> (String, LLSD) -> IO ()
loadEntry cg setDefaults countRef (name, LLSDMap entryMap) = do
  let mType   = Map.lookup "Type" entryMap >>= controlTypeFromString . asString
      mValue  = Map.lookup "Value" entryMap
      comment = maybe "" asString (Map.lookup "Comment" entryMap)
      persist = case Map.lookup "Persist" entryMap of
                  Just v  -> if asInteger v /= 0 then PersistNonDefault else PersistNo
                  Nothing -> PersistNonDefault
  case (mType, mValue) of
    (Just ctype, Just val) -> do
      if setDefaults
        then do
          _ <- declareControl cg name ctype val comment persist
          modifyIORef' countRef (+1)
        else do
          mcv <- getControl cg name
          case mcv of
            Just cv | cvType cv == ctype -> do
              cvSetValue cv val
              modifyIORef' countRef (+1)
            _ -> do
              _ <- declareControl cg name ctype val comment PersistAlways
              modifyIORef' countRef (+1)
    _ -> pure ()
loadEntry _ _ _ _ = pure ()

-- | Save settings to LLSD XML file. Returns count of settings saved.
saveToFile :: ControlGroup -> FilePath -> Bool -> IO Word32
saveToFile cg path nondefaultOnly = do
  controls <- readIORef (cgControls cg)
  countRef <- newIORef (0 :: Word32)
  entries <- mapM (saveEntry nondefaultOnly countRef) (Map.toList controls)
  let settingsMap = Map.fromList (concat entries)
  BS.writeFile path (serializeXML (LLSDMap settingsMap))
  readIORef countRef

saveEntry :: Bool -> IORef Word32 -> (String, ControlVariable)
          -> IO [(String, LLSD)]
saveEntry nondefaultOnly countRef (name, cv) = do
  shouldSave' <- cvShouldSave cv nondefaultOnly
  if shouldSave'
    then do
      saveVal <- cvGetSaveValue cv
      commentStr <- readIORef (cvComment cv)
      modifyIORef' countRef (+1)
      let entry = LLSDMap $ Map.fromList
            [ ("Type", LLSDString (controlTypeToString (cvType cv)))
            , ("Comment", LLSDString commentStr)
            , ("Value", saveVal)
            ]
      pure [(name, entry)]
    else pure []

cvShouldSave :: ControlVariable -> Bool -> IO Bool
cvShouldSave cv nondefaultOnly = do
  p <- readIORef (cvPersist cv)
  case p of
    PersistNo         -> pure False
    PersistAlways     -> pure True
    PersistNonDefault -> if nondefaultOnly
      then not <$> cvIsDefault cv
      else pure True
