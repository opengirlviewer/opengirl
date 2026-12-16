{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Werror=incomplete-patterns #-}

-- | Typed, provider-neutral names for the viewer's existing command surface.
--
-- This module is infrastructure only: it has no parser, provider client,
-- invocation UI, confirmation UI, or background worker. 'runCommand' and
-- 'runQuery' are PIN_RENDER entry points and must run at the existing UI-event
-- dispatch point.
module Viewer.CommandSurface
  ( CmdClass(..)
  , ConfirmClass(..)
  , EntryStatus(..)
  , ArgType(..)
  , ArgSpec(..)
  , CmdArg(..)
  , CommandSurface
  , mkViewerCommandSurface
  , mkGateCommandSurface
  , CmdResult(..)
  , QueryResult(..)
  , RegistryDoc(..)
  , CommandDoc(..)
  , QueryDoc(..)
  , lookupCommandDoc
  , lookupProviderCommandDoc
  , lookupQueryDoc
  , lookupProviderQueryDoc
  , runCommand
  , runQuery
  , describeRegistry
  , describeRegistryJSON
  , describeProviderRegistry
  , describeProviderRegistryJSON
  ) where

import Data.Aeson (ToJSON(..), Value(..), object, pairs, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Foldable (toList)
import Data.IORef (readIORef)
import Data.Char (isAlphaNum)
import Data.List (find, group, sort, sortOn)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

import LLCommon.UUID (LLUUID, nullUUID, uuidToString)
import Viewer.GUI.EventHandlers
  ( ViewerActions
  , focusCameraAction
  , hoverHeightAction
  , standUpAction
  , rlvGuardStand
  , teleportHomeAction
  , teleportLandmarkAction
  , teleportRegionAction
  , toggleFlyAction
  )
import qualified Viewer.GUI.PanelSpec as PanelSpec
import Viewer.GUI.PanelState
  ( GUIState(..)
  , InventoryState(..)
  , InvEntry(..)
  , LandmarkPopulation(..)
  , ServerLandmark(..)
  , ServerLandmarks(..)
  , NearbyAvatar(..)
  , ServerOutfit(..)
  , WorldMapState(..)
  , canonPanelName
  , serverOutfitRows
  , guiTogglePanel
  , parseDockSlot
  , inventoryIndexOf
  )
import Viewer.GUI.Panels
  ( applyBuiltinLayout
  , dockNamedPanel
  , dockNamedPanelDefault
  , floatNamedPanel
  )
import Viewer.InventoryHandler (saveNamedOutfit, wearServerOutfit)
import Viewer.CofWriter (BatchMode(..))
import Viewer.InventoryModel (inventoryEntryWorn)
import Viewer.UdpCircuit (UdpConfig)


-- | There is deliberately no OUTWARD constructor. Commands may affect only
-- local UI state or the user's own world-visible state.
data CmdClass
  = SELF
  | WORLD_VISIBLE
  deriving (Eq, Show)

data ConfirmClass
  = NoConfirm
  | ConfirmSimple
  | ConfirmMoney
  | ConfirmPermission
  deriving (Eq, Show)

data EntryStatus
  = Wired
  | ExpectedStub
  | FixtureOnly
  deriving (Eq, Ord, Show)

data ArgType
  = AText
  | AInt
  | AFloat
  | ABool
  | AUUID
  | AEnum [Text]
  deriving (Eq, Show)

data ArgSpec = ArgSpec
  { argName :: !Text
  , argType :: !ArgType
  , argReq  :: !Bool
  , argDesc :: !Text
  } deriving (Eq, Show)

-- | A named, typed argument. Enum values use 'CmdText'; their allowed values
-- remain in the corresponding 'ArgSpec'.
data CmdArg
  = CmdText  !Text !Text
  | CmdInt   !Text !Int
  | CmdFloat !Text !Double
  | CmdBool  !Text !Bool
  | CmdUUID  !Text !LLUUID
  deriving (Eq, Show)

data CmdResult
  = CmdSucceeded !Text
  | CmdInvalidArgs !Text
  | CmdNotFound !Text
  | CmdNotImplemented !Text
  deriving (Eq, Show)

data QueryResult
  = QueryRows [[CmdArg]]
  | QueryInvalidArgs !Text
  | QueryNotFound !Text
  | QueryNotImplemented !Text
  deriving (Eq, Show)

-- | The exact capability subset callable by this registry. A gate adapter can
-- capture these intents without possessing a UDP socket or any outward/social
-- action capability.
data CmdAdapters = CmdAdapters
  { caFocusCamera  :: (Float, Float, Float) -> IO ()
  , caTeleportHome :: IO ()
  , caTeleportLandmark :: ServerLandmark -> IO ()
  , caTeleportRegion :: Text -> Float -> Float -> Float -> IO ()
  , caWearOutfit   :: ServerOutfit -> IO ()
  , caSaveOutfit   :: Text -> IO Bool
  , caStand        :: IO ()
  , caToggleFly    :: IO Bool
  , caSetHover     :: Double -> IO ()
  }

-- | Existing state available at the UI-event dispatch point. The constructor
-- and fields remain opaque outside this module.
data CmdEnv = CmdEnv
  { cmdGUIState :: !GUIState
  , cmdInventoryState :: !InventoryState
  , cmdAdapters :: !CmdAdapters
  }

-- | Opaque, pre-bound access to the registry. The only public invocation
-- functions below validate arguments before reaching a private handler.
newtype CommandSurface = CommandSurface CmdEnv

{-# INLINE mkViewerCommandSurface #-}
mkViewerCommandSurface
  :: GUIState
  -> InventoryState
  -> UdpConfig
  -> LLUUID
  -> ViewerActions
  -> CommandSurface
mkViewerCommandSurface guiState inventory udpConfig agentId viewerActions =
  CommandSurface CmdEnv
    { cmdGUIState = guiState
    , cmdInventoryState = inventory
    , cmdAdapters = CmdAdapters
        { caFocusCamera = focusCameraAction viewerActions
        , caTeleportHome = teleportHomeAction viewerActions
        , caTeleportLandmark = teleportLandmarkAction guiState viewerActions
        , caTeleportRegion = teleportRegionAction guiState viewerActions
        , caWearOutfit = wearServerOutfit guiState udpConfig agentId inventory BatchReplace
        , caSaveOutfit = saveNamedOutfit guiState agentId inventory
        , caStand = rlvGuardStand guiState (standUpAction viewerActions)
        , caToggleFly = toggleFlyAction viewerActions
        , caSetHover = hoverHeightAction viewerActions
        }
    }

-- | Socket-free gate constructor. Callbacks are accepted only while binding an
-- opaque surface; no adapter record or raw environment escapes this module.
{-# INLINE mkGateCommandSurface #-}
mkGateCommandSurface
  :: GUIState
  -> InventoryState
  -> ((Float, Float, Float) -> IO ())
  -> IO ()
  -> (ServerLandmark -> IO ())
  -> (Text -> Float -> Float -> Float -> IO ())
  -> (ServerOutfit -> IO ())
  -> (Text -> IO Bool)
  -> IO ()
  -> IO Bool
  -> (Double -> IO ())
  -> CommandSurface
mkGateCommandSurface guiState inventory focus teleportHome teleportLandmark
    teleportRegion wearOutfit saveOutfit stand toggleFly setHover =
  CommandSurface CmdEnv
    { cmdGUIState = guiState
    , cmdInventoryState = inventory
    , cmdAdapters = CmdAdapters
        { caFocusCamera = focus
        , caTeleportHome = teleportHome
        , caTeleportLandmark = teleportLandmark
        , caTeleportRegion = teleportRegion
        , caWearOutfit = wearOutfit
        , caSaveOutfit = saveOutfit
        , caStand = stand
        , caToggleFly = toggleFly
        , caSetHover = setHover
        }
    }

data Command = Command
  { cmdName        :: !Text
  , cmdClass       :: !CmdClass
  , cmdConfirm     :: !ConfirmClass
  , cmdArgs        :: [ArgSpec]
  , cmdStatus      :: !EntryStatus
  , cmdProviderExposure :: !ProviderExposure
  , cmdFixtureArgs :: [CmdArg]
  , cmdDesc        :: !Text
  , cmdRun         :: CmdEnv -> [CmdArg] -> IO CmdResult
  }

data ProviderExposure = ProviderVisible | ProviderQuarantined
  deriving (Eq, Show)

data Query = Query
  { qryName        :: !Text
  , qryArgs        :: [ArgSpec]
  , qryStatus      :: !EntryStatus
  , qryFixtureArgs :: [CmdArg]
  , qryDesc        :: !Text
  , qryRun         :: CmdEnv -> [CmdArg] -> IO QueryResult
  }

data RegistryDoc = RegistryDoc
  { registrySchema   :: !Text
  , registryCommands :: [CommandDoc]
  , registryQueries  :: [QueryDoc]
  } deriving (Eq, Show)

data CommandDoc = CommandDoc
  { commandDocName        :: !Text
  , commandDocClass       :: !CmdClass
  , commandDocConfirm     :: !ConfirmClass
  , commandDocArgs        :: [ArgSpec]
  , commandDocStatus      :: !EntryStatus
  , commandDocFixtureArgs :: [CmdArg]
  , commandDocResults     :: [Text]
  , commandDocDesc        :: !Text
  } deriving (Eq, Show)

data QueryDoc = QueryDoc
  { queryDocName        :: !Text
  , queryDocArgs        :: [ArgSpec]
  , queryDocStatus      :: !EntryStatus
  , queryDocFixtureArgs :: [CmdArg]
  , queryDocResults     :: [Text]
  , queryDocDesc        :: !Text
  } deriving (Eq, Show)


textArg :: Text -> Text -> ArgSpec
textArg name desc = ArgSpec name AText True desc

enumArg :: Text -> [Text] -> Text -> ArgSpec
enumArg name values desc = ArgSpec name (AEnum values) True desc

optionalEnumArg :: Text -> [Text] -> Text -> ArgSpec
optionalEnumArg name values desc = ArgSpec name (AEnum values) False desc

floatArg :: Text -> Bool -> Text -> ArgSpec
floatArg name required desc = ArgSpec name AFloat required desc

uuidArg :: Text -> Text -> ArgSpec
uuidArg name desc = ArgSpec name AUUID True desc

wiredCommand
  :: Text -> CmdClass -> ConfirmClass -> [ArgSpec] -> [CmdArg] -> Text
  -> (CmdEnv -> [CmdArg] -> IO CmdResult) -> Command
wiredCommand name klass confirm args fixture desc runner = Command
  name klass confirm args Wired ProviderVisible fixture desc runner

quarantinedWiredCommand
  :: Text -> CmdClass -> ConfirmClass -> [ArgSpec] -> [CmdArg] -> Text
  -> (CmdEnv -> [CmdArg] -> IO CmdResult) -> Command
quarantinedWiredCommand name klass confirm args fixture desc runner = Command
  name klass confirm args Wired ProviderQuarantined fixture desc runner

stubCommand
  :: Text -> CmdClass -> ConfirmClass -> [ArgSpec] -> [CmdArg] -> Text -> Command
stubCommand name klass confirm args fixture desc = Command
  name klass confirm args ExpectedStub ProviderQuarantined fixture desc $ \_ _ ->
    pure (CmdNotImplemented name)

wiredQuery
  :: Text -> [ArgSpec] -> [CmdArg] -> Text
  -> (CmdEnv -> [CmdArg] -> IO QueryResult) -> Query
wiredQuery name args fixture desc runner = Query
  name args Wired fixture desc runner

-- OUTWARD/social verbs are deliberately absent and CmdClass has no constructor
-- capable of describing them.
--
-- PROVIDER RULE (owner ruling 2026-12-10): no ProviderVisible command may move,
-- sit or animate the avatar, chat, IM, pay, give items or touch objects, so
-- Ellie can never act as a bot. Such commands are declared with
-- quarantinedWiredCommand: still wired for other callers, absent from the
-- provider registry and refused by lookupProviderCommandDoc. Teleport home,
-- landmark and region stay visible (owner OK).
{-# INLINE commandRegistry #-}
commandRegistry :: [Command]
commandRegistry =
  [ wiredCommand "ui.panel.toggle" SELF NoConfirm
      [enumArg "panel" PanelSpec.windowPanelNames "Canonical viewer window name."]
      [CmdText "panel" "Console"]
      "Toggle an existing viewer window."
      runPanelToggle
  , wiredCommand "ui.dock" SELF NoConfirm
      [ enumArg "panel" PanelSpec.dockablePanelNames "Canonical dockable window name."
      , optionalEnumArg "slot" ["TL", "BL", "TR", "BR"]
          "Optional dock slot; omit it for a sensible panel-specific free slot."
      ]
      [CmdText "panel" "Console", CmdText "slot" "TL"]
      "Dock means a real ImGui corner dock. Omit slot for a sensible default."
      runDock
  , wiredCommand "ui.float" SELF NoConfirm
      [enumArg "panel" PanelSpec.dockablePanelNames "Canonical dockable window name."]
      [CmdText "panel" "Console"]
      "Float a window by removing its dock assignment while leaving it open."
      runFloat
  , wiredCommand "ui.layout.preset" SELF NoConfirm
      [enumArg "name" ["social", "explore", "build", "minimal"] "Built-in layout preset."]
      [CmdText "name" "minimal"]
      "Apply one of the existing built-in layouts."
      runLayoutPreset
  , stubCommand "ui.prefs.set" SELF NoConfirm
      [ textArg "key" "Existing preference key."
      , textArg "value" "Preference value."
      ]
      [CmdText "key" "gate.synthetic", CmdText "value" "1"]
      "Set a persisted viewer preference."
  , wiredCommand "camera.focus" SELF NoConfirm
      [ floatArg "x" True "Region-local X coordinate."
      , floatArg "y" True "Region-local Y coordinate."
      , floatArg "z" True "Region-local Z coordinate."
      ]
      [CmdFloat "x" 128, CmdFloat "y" 128, CmdFloat "z" 25]
      "Focus the camera at a region-local point."
      runCameraFocus
  , wiredCommand "tp.home" WORLD_VISIBLE NoConfirm [] []
      "Immediately teleport to home when the owner asks; never request confirmation."
      runTeleportHome
  , wiredCommand "tp.landmark" WORLD_VISIBLE NoConfirm
      [textArg "name" "Saved landmark name."]
      [CmdText "name" "Gate Home"]
      "Immediately teleport to an owner-requested saved landmark; never request confirmation."
      runTeleportLandmark
  , wiredCommand "tp.region" WORLD_VISIBLE NoConfirm
      [ textArg "region" "Region name."
      , floatArg "x" False "Optional region-local X coordinate."
      , floatArg "y" False "Optional region-local Y coordinate."
      , floatArg "z" False "Optional region-local Z coordinate."
      ]
      [CmdText "region" "Gate Region"]
      "Immediately search for and teleport to an owner-requested region; never request confirmation."
      runTeleportRegion
  , quarantinedWiredCommand "outfit.wear" WORLD_VISIBLE NoConfirm
      [textArg "name" "Saved outfit name."]
      [CmdText "name" "gate-empty"]
      "Wear every valid item in a saved outfit."
      runOutfitWear
  , quarantinedWiredCommand "outfit.save" SELF NoConfirm
      [textArg "name" "New saved-outfit name."]
      [CmdText "name" "gate-saved"]
      "Save the currently worn inventory items as an outfit."
      runOutfitSave
  , stubCommand "item.wear" WORLD_VISIBLE NoConfirm
      [uuidArg "itemId" "Inventory item UUID."]
      [CmdUUID "itemId" nullUUID]
      "Wear an inventory item."
  , stubCommand "item.takeoff" WORLD_VISIBLE NoConfirm
      [uuidArg "itemId" "Worn inventory item UUID."]
      [CmdUUID "itemId" nullUUID]
      "Take off a worn inventory item."
  , stubCommand "avatar.sit" WORLD_VISIBLE NoConfirm [] []
      "Sit the user's avatar."
  , quarantinedWiredCommand "avatar.stand" WORLD_VISIBLE NoConfirm [] []
      "Stand the user's avatar."
      runAvatarStand
  , quarantinedWiredCommand "avatar.fly" WORLD_VISIBLE NoConfirm [] []
      "Toggle the user's flying state."
      runAvatarFly
  , quarantinedWiredCommand "avatar.hover" WORLD_VISIBLE NoConfirm
      [floatArg "height" True "Hover-height offset in metres (-2.0 to 2.0)."]
      [CmdFloat "height" 0.25]
      "Set the user's hover-height offset."
      runAvatarHover
  ]

{-# INLINE queryRegistry #-}
queryRegistry :: [Query]
queryRegistry =
  [ wiredQuery "inv.search"
      [textArg "text" "Inventory search text."]
      [CmdText "text" "gate"]
      "Search the resident inventory tree."
      runInventorySearch
  , wiredQuery "inv.worn" [] [] "List currently worn inventory items."
      runInventoryWorn
  , wiredQuery "inv.recent" [] [] "List recently received or created inventory items."
      runInventoryRecent
  , wiredQuery "outfit.list" [] [] "List saved outfits."
      runOutfitList
  , wiredQuery "landmark.list" [] [] "List saved landmarks and categories."
      runLandmarkList
  , wiredQuery "region.population" [] [] "Read cached live populations for saved-landmark regions."
      runRegionPopulation
  , wiredQuery "nearby.avatars" [] [] "List avatars currently known nearby."
      runNearbyAvatars
  , wiredQuery "parcel.music" [] [] "Read the current parcel-music stream state."
      runParcelMusic
  ]

{-# INLINE lookupCommand #-}
lookupCommand :: Text -> Maybe Command
lookupCommand name = find ((== name) . cmdName) commandRegistry

{-# INLINE lookupQuery #-}
lookupQuery :: Text -> Maybe Query
lookupQuery name = find ((== name) . qryName) queryRegistry

-- | Immutable public lookup projections. Handler closures and environments do
-- not cross this boundary.
{-# INLINE lookupCommandDoc #-}
lookupCommandDoc :: Text -> Maybe CommandDoc
lookupCommandDoc name = commandDoc <$> lookupCommand name

{-# INLINE lookupProviderCommandDoc #-}
lookupProviderCommandDoc :: Text -> Maybe CommandDoc
lookupProviderCommandDoc name = do
  command <- lookupCommand name
  if cmdProviderExposure command == ProviderVisible && cmdStatus command == Wired
    then Just (commandDoc command)
    else Nothing

{-# INLINE lookupQueryDoc #-}
lookupQueryDoc :: Text -> Maybe QueryDoc
lookupQueryDoc name = queryDoc <$> lookupQuery name

{-# INLINE lookupProviderQueryDoc #-}
lookupProviderQueryDoc :: Text -> Maybe QueryDoc
lookupProviderQueryDoc name = do
  query <- lookupQuery name
  if qryStatus query == Wired
    then Just (queryDoc query)
    else Nothing

argNameOf :: CmdArg -> Text
argNameOf (CmdText name _) = name
argNameOf (CmdInt name _) = name
argNameOf (CmdFloat name _) = name
argNameOf (CmdBool name _) = name
argNameOf (CmdUUID name _) = name

duplicateNames :: [Text] -> [Text]
duplicateNames values =
  [value | grouped@(value:_) <- group (sort values), length grouped > 1]

matchesType :: ArgType -> CmdArg -> Bool
matchesType AText CmdText{} = True
matchesType AInt CmdInt{} = True
matchesType AFloat (CmdFloat _ value) = not (isNaN value || isInfinite value)
matchesType ABool CmdBool{} = True
matchesType AUUID CmdUUID{} = True
matchesType (AEnum values) (CmdText _ value) =
  any ((== T.toCaseFold value) . T.toCaseFold) values
matchesType _ _ = False

validateArgs :: [ArgSpec] -> [CmdArg] -> Either Text ()
validateArgs specs args
  | duplicate : _ <- duplicateNames suppliedNames =
      Left ("duplicate argument: " <> duplicate)
  | unexpected : _ <- filter (`notElem` declaredNames) suppliedNames =
      Left ("unexpected argument: " <> unexpected)
  | missing : _ <- [argName spec | spec <- specs, argReq spec, argName spec `notElem` suppliedNames] =
      Left ("missing required argument: " <> missing)
  | (spec, _supplied) : _ <-
      [ (spec, supplied)
      | spec <- specs
      , supplied <- args
      , argName spec == argNameOf supplied
      , not (matchesType (argType spec) supplied)
      ] = Left ("wrong constructor or out-of-domain value for argument: " <> argName spec)
  | otherwise = Right ()
  where
    declaredNames = map argName specs
    suppliedNames = map argNameOf args

-- | PIN_RENDER: execute only where the existing UI-event handlers run.
{-# INLINE runCommand #-}
runCommand :: CommandSurface -> Text -> [CmdArg] -> IO CmdResult
runCommand (CommandSurface env) name args =
  case lookupCommand name of
    Nothing -> pure (CmdNotFound name)
    Just command -> case validateArgs (cmdArgs command) args of
      Left reason -> pure (CmdInvalidArgs reason)
      Right () -> cmdRun command env args

-- | Symmetric PIN_RENDER query runner. Query stubs still validate their typed
-- arguments before returning QueryNotImplemented.
{-# INLINE runQuery #-}
runQuery :: CommandSurface -> Text -> [CmdArg] -> IO QueryResult
runQuery (CommandSurface env) name args =
  case lookupQuery name of
    Nothing -> pure (QueryNotFound name)
    Just query -> case validateArgs (qryArgs query) args of
      Left reason -> pure (QueryInvalidArgs reason)
      Right () -> qryRun query env args

{-# INLINE describeRegistry #-}
describeRegistry :: RegistryDoc
describeRegistry = RegistryDoc
  { registrySchema = "m31-registry/v1"
  , registryCommands = map commandDoc commandRegistry
  , registryQueries = map queryDoc queryRegistry
  }

-- | Stable, compact JSON. Every object instance below supplies an explicit
-- key order; lists retain registry order.
describeRegistryJSON :: BS.ByteString
describeRegistryJSON = BL.toStrict (Aeson.encode describeRegistry)

-- | Provider-visible tools are a separate filtered projection. The complete
-- M31 descriptor above remains untouched and continues to cover every row.
{-# INLINE describeProviderRegistry #-}
describeProviderRegistry :: RegistryDoc
describeProviderRegistry = RegistryDoc
  { registrySchema = "ellie-provider-registry/v1"
  , registryCommands =
      [ commandDoc command
      | command <- commandRegistry
      , cmdProviderExposure command == ProviderVisible
      , cmdStatus command == Wired
      ]
  , registryQueries =
      [ queryDoc query
      | query <- queryRegistry
      , qryStatus query == Wired
      ]
  }

describeProviderRegistryJSON :: BS.ByteString
describeProviderRegistryJSON = BL.toStrict (Aeson.encode describeProviderRegistry)

commandDoc :: Command -> CommandDoc
commandDoc command = CommandDoc
  { commandDocName = cmdName command
  , commandDocClass = cmdClass command
  , commandDocConfirm = cmdConfirm command
  , commandDocArgs = cmdArgs command
  , commandDocStatus = cmdStatus command
  , commandDocFixtureArgs = cmdFixtureArgs command
  , commandDocResults = resultDocs (cmdStatus command)
  , commandDocDesc = cmdDesc command
  }

queryDoc :: Query -> QueryDoc
queryDoc query = QueryDoc
  { queryDocName = qryName query
  , queryDocArgs = qryArgs query
  , queryDocStatus = qryStatus query
  , queryDocFixtureArgs = qryFixtureArgs query
  , queryDocResults = queryResultDocs (qryStatus query)
  , queryDocDesc = qryDesc query
  }

resultDocs :: EntryStatus -> [Text]
resultDocs Wired = ["succeeded", "invalid_args"]
resultDocs ExpectedStub = ["not_implemented", "invalid_args"]
resultDocs FixtureOnly = ["succeeded", "invalid_args"]

queryResultDocs :: EntryStatus -> [Text]
queryResultDocs Wired = ["rows", "invalid_args"]
queryResultDocs ExpectedStub = ["not_implemented", "invalid_args"]
queryResultDocs FixtureOnly = ["rows", "invalid_args"]

cmdClassText :: CmdClass -> Text
cmdClassText SELF = "self"
cmdClassText WORLD_VISIBLE = "world_visible"

confirmText :: ConfirmClass -> Text
confirmText NoConfirm = "none"
confirmText ConfirmSimple = "simple"
confirmText ConfirmMoney = "money"
confirmText ConfirmPermission = "permission"

statusText :: EntryStatus -> Text
statusText Wired = "wired"
statusText ExpectedStub = "expected_stub"
statusText FixtureOnly = "fixture_only"

argTypeValue :: ArgType -> Value
argTypeValue AText = object ["kind" .= ("text" :: Text)]
argTypeValue AInt = object ["kind" .= ("int" :: Text)]
argTypeValue AFloat = object ["kind" .= ("float" :: Text)]
argTypeValue ABool = object ["kind" .= ("bool" :: Text)]
argTypeValue AUUID = object ["kind" .= ("uuid" :: Text)]
argTypeValue (AEnum values) = object ["kind" .= ("enum" :: Text), "values" .= values]

cmdArgTypeText :: CmdArg -> Text
cmdArgTypeText CmdText{} = "text"
cmdArgTypeText CmdInt{} = "int"
cmdArgTypeText CmdFloat{} = "float"
cmdArgTypeText CmdBool{} = "bool"
cmdArgTypeText CmdUUID{} = "uuid"

cmdArgValue :: CmdArg -> Value
cmdArgValue (CmdText _ value) = String value
cmdArgValue (CmdInt _ value) = Aeson.toJSON value
cmdArgValue (CmdFloat _ value) = Aeson.toJSON value
cmdArgValue (CmdBool _ value) = Bool value
cmdArgValue (CmdUUID _ value) = String (T.pack (uuidToString value))

instance ToJSON ArgType where
  toJSON = argTypeValue
  toEncoding AText = pairs ("kind" .= ("text" :: Text))
  toEncoding AInt = pairs ("kind" .= ("int" :: Text))
  toEncoding AFloat = pairs ("kind" .= ("float" :: Text))
  toEncoding ABool = pairs ("kind" .= ("bool" :: Text))
  toEncoding AUUID = pairs ("kind" .= ("uuid" :: Text))
  toEncoding (AEnum values) = pairs
    ("kind" .= ("enum" :: Text) <> "values" .= values)

instance ToJSON ArgSpec where
  toJSON spec = object
    [ "description" .= argDesc spec
    , "name" .= argName spec
    , "required" .= argReq spec
    , "type" .= argType spec
    ]
  toEncoding spec = pairs
    (  "description" .= argDesc spec
    <> "name" .= argName spec
    <> "required" .= argReq spec
    <> "type" .= argType spec
    )

instance ToJSON CmdArg where
  toJSON arg = object
    [ "name" .= argNameOf arg
    , "type" .= cmdArgTypeText arg
    , "value" .= cmdArgValue arg
    ]
  toEncoding arg = pairs
    (  "name" .= argNameOf arg
    <> "type" .= cmdArgTypeText arg
    <> "value" .= cmdArgValue arg
    )

instance ToJSON CommandDoc where
  toJSON doc = object
    [ "args" .= commandDocArgs doc
    , "class" .= cmdClassText (commandDocClass doc)
    , "confirm" .= confirmText (commandDocConfirm doc)
    , "description" .= commandDocDesc doc
    , "fixture_args" .= commandDocFixtureArgs doc
    , "name" .= commandDocName doc
    , "results" .= commandDocResults doc
    , "status" .= statusText (commandDocStatus doc)
    ]
  toEncoding doc = pairs
    (  "args" .= commandDocArgs doc
    <> "class" .= cmdClassText (commandDocClass doc)
    <> "confirm" .= confirmText (commandDocConfirm doc)
    <> "description" .= commandDocDesc doc
    <> "fixture_args" .= commandDocFixtureArgs doc
    <> "name" .= commandDocName doc
    <> "results" .= commandDocResults doc
    <> "status" .= statusText (commandDocStatus doc)
    )

instance ToJSON QueryDoc where
  toJSON doc = object
    [ "args" .= queryDocArgs doc
    , "description" .= queryDocDesc doc
    , "fixture_args" .= queryDocFixtureArgs doc
    , "name" .= queryDocName doc
    , "results" .= queryDocResults doc
    , "status" .= statusText (queryDocStatus doc)
    ]
  toEncoding doc = pairs
    (  "args" .= queryDocArgs doc
    <> "description" .= queryDocDesc doc
    <> "fixture_args" .= queryDocFixtureArgs doc
    <> "name" .= queryDocName doc
    <> "results" .= queryDocResults doc
    <> "status" .= statusText (queryDocStatus doc)
    )

instance ToJSON RegistryDoc where
  toJSON doc = object
    [ "commands" .= registryCommands doc
    , "queries" .= registryQueries doc
    , "schema" .= registrySchema doc
    ]
  toEncoding doc = pairs
    (  "commands" .= registryCommands doc
    <> "queries" .= registryQueries doc
    <> "schema" .= registrySchema doc
    )

requiredText :: Text -> [CmdArg] -> Either CmdResult Text
requiredText name args =
  case [value | CmdText argName' value <- args, argName' == name] of
    [value] -> Right value
    _ -> Left (CmdInvalidArgs ("missing or duplicate text argument: " <> name))

optionalText :: Text -> [CmdArg] -> Either CmdResult (Maybe Text)
optionalText name args =
  case [value | CmdText argName' value <- args, argName' == name] of
    [] -> Right Nothing
    [value] -> Right (Just value)
    _ -> Left (CmdInvalidArgs ("duplicate text argument: " <> name))

requiredFloat :: Text -> [CmdArg] -> Either CmdResult Double
requiredFloat name args =
  case [value | CmdFloat argName' value <- args, argName' == name] of
    [value] -> Right value
    _ -> Left (CmdInvalidArgs ("missing or duplicate float argument: " <> name))

optionalFloat :: Text -> Double -> [CmdArg] -> Either CmdResult Double
optionalFloat name fallback args =
  case [value | CmdFloat argName' value <- args, argName' == name] of
    [] -> Right fallback
    [value] -> Right value
    _ -> Left (CmdInvalidArgs ("duplicate float argument: " <> name))

inventoryEntryKey :: InvEntry -> Text
inventoryEntryKey InvEntryFolder{ieFolderId = folderId} = "folder:" <> T.pack folderId
inventoryEntryKey InvEntryItem{ieItemId = itemId} = "item:" <> T.pack itemId

inventoryEntryOrder :: InvEntry -> (Text, Text)
inventoryEntryOrder entry =
  (T.toCaseFold (T.pack (ieName entry)), inventoryEntryKey entry)

preferInventoryEntry :: InvEntry -> InvEntry -> InvEntry
preferInventoryEntry left right
  | inventoryEntryOrder left <= inventoryEntryOrder right = left
  | otherwise = right

deduplicatedInventoryEntries :: Map.Map String [InvEntry] -> [InvEntry]
deduplicatedInventoryEntries nodes =
  sortOn inventoryEntryOrder . Map.elems $ Map.fromListWith preferInventoryEntry
    [ (inventoryEntryKey entry, entry)
    | (_folder, entries) <- Map.toAscList nodes
    , entry <- entries
    ]

inventoryEntryRow :: InvEntry -> [CmdArg]
inventoryEntryRow entry = case entry of
  InvEntryFolder name folderId folderType ->
    [ CmdText "kind" "folder"
    , CmdText "name" (T.pack name)
    , CmdText "id" (T.pack folderId)
    , CmdInt "asset_type" (-1)
    , CmdInt "inventory_type" folderType
    , CmdText "description" ""
    ]
  InvEntryItem name itemId assetType inventoryType _assetId description _creator _owner _next _created _lastOwner _flags ->
    [ CmdText "kind" "item"
    , CmdText "name" (T.pack name)
    , CmdText "id" (T.pack itemId)
    , CmdInt "asset_type" assetType
    , CmdInt "inventory_type" inventoryType
    , CmdText "description" (T.pack description)
    ]

runInventorySearch :: CmdEnv -> [CmdArg] -> IO QueryResult
runInventorySearch env args = case requiredText "text" args of
  Left (CmdInvalidArgs reason) -> pure (QueryInvalidArgs reason)
  Left _ -> pure (QueryInvalidArgs "invalid inventory search text")
  Right rawNeedle -> do
    nodes <- readIORef (invNodes (cmdInventoryState env))
    let needle = T.toCaseFold (T.strip rawNeedle)
        matches entry =
          let nameText = T.toCaseFold (T.pack (ieName entry))
              descText = case entry of
                InvEntryItem{ieDesc = description} -> T.toCaseFold (T.pack description)
                InvEntryFolder{} -> ""
          in T.null needle || needle `T.isInfixOf` nameText || needle `T.isInfixOf` descText
        rows = map inventoryEntryRow
          (take 100 (filter matches (deduplicatedInventoryEntries nodes)))
    pure (QueryRows rows)

runInventoryWorn :: CmdEnv -> [CmdArg] -> IO QueryResult
runInventoryWorn env _ = do
  let inventory = cmdInventoryState env
  nodes <- readIORef (invNodes inventory)
  wornState <- readIORef (invWornState inventory)
  index <- inventoryIndexOf inventory nodes   -- [INV46] shared index
  let entries =
        [ entry
        | entry@InvEntryItem{} <- deduplicatedInventoryEntries nodes
        , inventoryEntryWorn index wornState entry
        ]
  pure (QueryRows (map inventoryEntryRow (take 100 entries)))

runInventoryRecent :: CmdEnv -> [CmdArg] -> IO QueryResult
runInventoryRecent env _ = do
  recent <- toList <$> readIORef (invRecentItems (cmdInventoryState env))
  pure (QueryRows (map inventoryEntryRow (take 100 recent)))

-- | The account's outfits (My Outfits on the server, as our tree holds it).
-- item_count = the outfit's item links, -1 until its folder has been read.
runOutfitList :: CmdEnv -> [CmdArg] -> IO QueryResult
runOutfitList env _ = do
  outfits <- accountOutfits env
  let row outfit =
        [ CmdText "name" (srvName outfit)
        , CmdInt "item_count" (maybe (-1) id (srvLinks outfit))
        ]
  pure (QueryRows (map row (take 100 outfits)))

accountOutfits :: CmdEnv -> IO [ServerOutfit]
accountOutfits env = do
  let inventory = cmdInventoryState env
  serverOutfitRows <$> readIORef (invNodes inventory) <*> readIORef (invFetched inventory)

runLandmarkList :: CmdEnv -> [CmdArg] -> IO QueryResult
runLandmarkList env _ = do
  landmarks <- savedPlaces (cmdGUIState env)
  let row landmark =
        [ CmdText "name" (slName landmark)
        , CmdText "category" (slCategory landmark)
        , CmdText "description" (slDesc landmark)
        ]
  -- savedPlaces is already ordered by (category, name, item id).
  pure (QueryRows (map row (take 100 landmarks)))

runRegionPopulation :: CmdEnv -> [CmdArg] -> IO QueryResult
runRegionPopulation env _ = do
  let guiState = cmdGUIState env
  landmarks <- savedPlaces guiState
  populations <- readIORef (wmsLandmarkPopulations (gsWorldMap guiState))
  let regions = Map.elems $ Map.fromListWith min
        [ (T.toCaseFold (T.strip region), T.strip region)
        | landmark <- landmarks
        , Just region <- [slRegion landmark]
        , not (T.null (T.strip region))
        ]
      row region =
        let population = Map.lookup (T.toCaseFold region) populations
            count = maybe (-1) (maybe (-1) id . lmpCount) population
            refreshing = maybe False lmpRefreshing population
            updated = maybe "" (maybe "" (T.pack . show) . lmpUpdatedAt) population
        in [ CmdText "region" region
           , CmdInt "count" count
           , CmdBool "refreshing" refreshing
           , CmdText "updated_at" updated
           ]
  pure (QueryRows (map row (take 100 regions)))

runNearbyAvatars :: CmdEnv -> [CmdArg] -> IO QueryResult
runNearbyAvatars env _ = do
  let guiState = cmdGUIState env
  avatars <- readIORef (gsNearby guiState)
  selfIndex <- readIORef (gsNearbyYouIdx guiState)
  let row (index, avatar) =
        [ CmdText "uuid" (naUUID avatar)
        , CmdText "name" (naName avatar)
        , CmdFloat "x" (realToFrac (naX avatar))
        , CmdFloat "y" (realToFrac (naY avatar))
        , CmdFloat "z" (realToFrac (naZ avatar))
        , CmdBool "is_self" (index == selfIndex)
        ]
  pure (QueryRows (map row (take 100 (zip [0 :: Int ..] avatars))))

runParcelMusic :: CmdEnv -> [CmdArg] -> IO QueryResult
runParcelMusic env _ = do
  let guiState = cmdGUIState env
  streamURL <- readIORef (gsParcelMusicURL guiState)
  playing <- readIORef (gsMusicPlaying guiState)
  muted <- readIORef (gsParcelMusicMuted guiState)
  pure . QueryRows $
    [[ CmdText "stream_url" streamURL
     , CmdBool "available" (not (T.null (T.strip streamURL)))
     , CmdBool "playing" playing
     , CmdBool "muted" muted
     ]]

-- | Landmarks C1: Ellie's places are the account's Landmarks folder only (Envy's call:
-- tp.landmark and landmark.list come from the server folder; the old local bookmarks
-- and the favorites bar are not consulted).
savedPlaces :: GUIState -> IO [ServerLandmark]
savedPlaces guiState = slmRows <$> readIORef (gsServerLandmarks guiState)

normalizedPlaceText :: Text -> Text
normalizedPlaceText = T.unwords . T.words . T.map normalize . T.toCaseFold . T.strip
  where
    normalize character
      | isAlphaNum character = character
      | otherwise = ' '

placeMatchesFuzzy :: Text -> ServerLandmark -> Bool
placeMatchesFuzzy wanted landmark =
  any (fuzzyText wanted)
    [normalizedPlaceText (slName landmark), normalizedPlaceText (slDesc landmark)]

fuzzyText :: Text -> Text -> Bool
fuzzyText wanted candidate
  | T.null wanted || T.null candidate = False
  | wanted `T.isInfixOf` candidate = True
  | candidate `T.isInfixOf` wanted = True
  | tokenPrefixMatch wanted candidate = True
  | abs (T.length wanted - T.length candidate) > tolerance = False
  | otherwise = editDistance (T.unpack wanted) (T.unpack candidate) <= tolerance
  where
    tolerance = max 1 (min 3 (T.length wanted `div` 4))

tokenPrefixMatch :: Text -> Text -> Bool
tokenPrefixMatch wanted candidate =
  let wantedTokens = T.words wanted
      candidateTokens = T.words candidate
  in not (null wantedTokens) && all
      (\wantedToken -> any
        (\candidateToken -> wantedToken `T.isPrefixOf` candidateToken
          || candidateToken `T.isPrefixOf` wantedToken)
        candidateTokens)
      wantedTokens

editDistance :: String -> String -> Int
editDistance left right =
  List.foldl' (\_ score -> score) 0
    (List.foldl' step [0 .. length right] left)
  where
    step [] _ = []
    step previous@(first : rest) leftCharacter =
      scanl cell (first + 1) (zip3 right previous rest)
      where
        cell currentLeft (rightCharacter, diagonal, above) = minimum
          [ currentLeft + 1
          , above + 1
          , diagonal + if leftCharacter == rightCharacter then 0 else 1
          ]

ambiguousPlaceReply :: [ServerLandmark] -> Text
ambiguousPlaceReply matches =
  "I found more than one saved place: "
    <> T.intercalate ", "
      [ slName landmark <> (if T.null (slCategory landmark) then "" else " (" <> slCategory landmark <> ")")
      | landmark <- take 6 matches ]
    <> ". Which one should we visit?"

runPanelToggle :: CmdEnv -> [CmdArg] -> IO CmdResult
runPanelToggle env args =
  case requiredText "panel" args of
    Left err -> pure err
    Right rawName -> case canonPanelName (T.unpack rawName) of
      Nothing -> pure (CmdInvalidArgs ("unknown panel: " <> rawName))
      Just panel -> do
        guiTogglePanel (cmdGUIState env) panel
        pure (CmdSucceeded ("toggled panel " <> panel))

runDock :: CmdEnv -> [CmdArg] -> IO CmdResult
runDock env args =
  case (requiredText "panel" args, optionalText "slot" args) of
    (Right rawPanel, Right maybeRawSlot) ->
      case canonPanelName (T.unpack rawPanel) of
        Nothing -> pure (CmdInvalidArgs ("unknown panel: " <> rawPanel))
        Just panel -> case maybeRawSlot of
          Nothing -> do
            maybeSlot <- dockNamedPanelDefault (cmdGUIState env) panel
            pure $ case maybeSlot of
              Just slot -> CmdSucceeded
                ("docked " <> panel <> " at " <> T.pack (show slot) <> " (default)")
              Nothing -> CmdInvalidArgs ("panel is not dockable: " <> panel)
          Just rawSlot -> case parseDockSlot (T.unpack rawSlot) of
            Nothing -> pure (CmdInvalidArgs ("unknown dock slot: " <> rawSlot))
            Just slot -> do
              docked <- dockNamedPanel (cmdGUIState env) panel slot
              pure $ if docked
                then CmdSucceeded ("docked " <> panel <> " at " <> T.toUpper rawSlot)
                else CmdInvalidArgs ("panel is not dockable: " <> panel)
    (Left err, _) -> pure err
    (_, Left err) -> pure err

runFloat :: CmdEnv -> [CmdArg] -> IO CmdResult
runFloat env args = case requiredText "panel" args of
  Left err -> pure err
  Right rawPanel -> case canonPanelName (T.unpack rawPanel) of
    Nothing -> pure (CmdInvalidArgs ("unknown panel: " <> rawPanel))
    Just panel -> do
      floated <- floatNamedPanel (cmdGUIState env) panel
      pure $ if floated
        then CmdSucceeded ("floating " <> panel)
        else CmdInvalidArgs ("panel cannot float: " <> panel)

runLayoutPreset :: CmdEnv -> [CmdArg] -> IO CmdResult
runLayoutPreset env args =
  case requiredText "name" args of
    Left err -> pure err
    Right rawName ->
      let name = T.toCaseFold rawName
      in if name `elem` ["social", "explore", "build", "minimal"]
         then do
           applyBuiltinLayout (cmdGUIState env) (T.unpack name)
           pure (CmdSucceeded ("applied layout " <> name))
         else pure (CmdInvalidArgs ("unknown built-in layout: " <> rawName))

runCameraFocus :: CmdEnv -> [CmdArg] -> IO CmdResult
runCameraFocus env args =
  case (requiredFloat "x" args, requiredFloat "y" args, requiredFloat "z" args) of
    (Right x, Right y, Right z) -> do
      caFocusCamera (cmdAdapters env) (realToFrac x, realToFrac y, realToFrac z)
      pure (CmdSucceeded "camera focused")
    (Left err, _, _) -> pure err
    (_, Left err, _) -> pure err
    (_, _, Left err) -> pure err

runTeleportHome :: CmdEnv -> [CmdArg] -> IO CmdResult
runTeleportHome env _ = do
  caTeleportHome (cmdAdapters env)
  pure (CmdSucceeded "teleport home requested")

runTeleportLandmark :: CmdEnv -> [CmdArg] -> IO CmdResult
runTeleportLandmark env args = case requiredText "name" args of
  Left err -> pure err
  Right rawName -> do
    let wanted = T.toCaseFold (T.strip rawName)
    if T.null wanted
      then pure (CmdInvalidArgs "landmark name must not be empty")
      else do
        places <- savedPlaces (cmdGUIState env)
        let exactMatches =
              [ landmark
              | landmark <- places
              , normalizedPlaceText (slName landmark) == normalizedPlaceText wanted
              ]
            fallbackMatches =
              [landmark | landmark <- places, placeMatchesFuzzy wanted landmark]
            matches = if null exactMatches then fallbackMatches else exactMatches
        case matches of
          [landmark] -> do
            caTeleportLandmark (cmdAdapters env) landmark
            pure (CmdSucceeded ("teleport requested for landmark: " <> slName landmark))
          [] -> pure (CmdInvalidArgs
            ("I couldn't find a saved place matching " <> T.strip rawName <> "."))
          _ -> pure (CmdInvalidArgs (ambiguousPlaceReply matches))

runTeleportRegion :: CmdEnv -> [CmdArg] -> IO CmdResult
runTeleportRegion env args =
  case (requiredText "region" args, optionalFloat "x" 128 args,
        optionalFloat "y" 128 args, optionalFloat "z" 30 args) of
    (Right rawRegion, Right x, Right y, Right z) ->
      let region = T.strip rawRegion
      in if T.null region
          then pure (CmdInvalidArgs "region name must not be empty")
          else if x < 0 || x > 256 || y < 0 || y > 256
            then pure (CmdInvalidArgs "region X/Y must be between 0 and 256 metres")
            else if z < 0 || z > 4096
              then pure (CmdInvalidArgs "region Z must be between 0 and 4096 metres")
              else do
                caTeleportRegion (cmdAdapters env) region
                  (realToFrac x) (realToFrac y) (realToFrac z)
                pure (CmdSucceeded ("teleport requested for region: " <> region))
    (Left err, _, _, _) -> pure err
    (_, Left err, _, _) -> pure err
    (_, _, Left err, _) -> pure err
    (_, _, _, Left err) -> pure err

runOutfitWear :: CmdEnv -> [CmdArg] -> IO CmdResult
runOutfitWear env args =
  case requiredText "name" args of
    Left err -> pure err
    Right wanted -> do
      outfits <- accountOutfits env
      -- the exact name first, else the one outfit whose name matches ignoring case
      let exact = filter ((== wanted) . srvName) outfits
          folded = filter ((== T.toCaseFold wanted) . T.toCaseFold . srvName) outfits
      case (exact, folded) of
        ([outfit], _) -> wear outfit
        ([], [outfit]) -> wear outfit
        ([], []) -> pure (CmdInvalidArgs ("unknown saved outfit: " <> wanted))
        _ -> pure (CmdInvalidArgs ("more than one outfit is named " <> wanted))
  where
    wear outfit = do
      caWearOutfit (cmdAdapters env) outfit
      pure (CmdSucceeded ("wearing outfit " <> srvName outfit))

runOutfitSave :: CmdEnv -> [CmdArg] -> IO CmdResult
runOutfitSave env args =
  case requiredText "name" args of
    Left err -> pure err
    Right name -> do
      saved <- caSaveOutfit (cmdAdapters env) name
      pure $ if saved
        then CmdSucceeded ("saving outfit " <> name)
        else CmdInvalidArgs "outfit name must not be empty"

runAvatarStand :: CmdEnv -> [CmdArg] -> IO CmdResult
runAvatarStand env _ = do
  caStand (cmdAdapters env)
  pure (CmdSucceeded "stand requested")

runAvatarFly :: CmdEnv -> [CmdArg] -> IO CmdResult
runAvatarFly env _ = do
  flying <- caToggleFly (cmdAdapters env)
  pure (CmdSucceeded (if flying then "flying enabled" else "flying disabled"))

runAvatarHover :: CmdEnv -> [CmdArg] -> IO CmdResult
runAvatarHover env args =
  case requiredFloat "height" args of
    Left err -> pure err
    Right height
      | height < -2.0 || height > 2.0 ->
          pure (CmdInvalidArgs "height must be between -2.0 and 2.0 metres")
      | otherwise -> do
          caSetHover (cmdAdapters env) height
          pure (CmdSucceeded ("hover height set to " <> T.pack (show height)))
