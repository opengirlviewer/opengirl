{-# LANGUAGE OverloadedStrings, ScopedTypeVariables #-}
-- | Derender panel — manage derendered objects, avatars, and particles.
-- Supports persistent derender lists (by fullID), avatar derender (hides
-- attachments), per-object particle suppression, and area-search integration.
module Viewer.GUI.Derender
  ( DerenderEntry(..)
  , DerenderType(..)
  , DerenderState(..)
  , newDerenderState
  , renderDerenderPanel
  , processDerenderEvents
  , derenderObject
  , derenderAvatar
  , derenderParticles
  , underender
  , clearAllDerender
  , isDerenderedByFullID
  , isDerenderedParticles
  , saveDerenderList
  , loadDerenderList
  , rebuildLocalIDSet
  ) where

import Data.IORef
import Data.Word (Word32)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Control.Monad (when)
import Control.Exception (catch, SomeException)
import System.IO (withFile, IOMode(..), hPutStrLn, hGetContents')
import System.Directory (doesFileExist)
import Text.Read (readMaybe)

import Viewer.UITypes
import Viewer.GUI.PanelSpec (panelWindowCommand)
import LLCommon.UUID (LLUUID, uuidToString)

-- | Type of derender action.
data DerenderType
  = DerenderObject     -- ^ Hide entire object
  | DerenderAvatar     -- ^ Hide avatar and all attachments
  | DerenderParticles  -- ^ Suppress particles from this object only
  deriving (Show, Read, Eq)

-- | A single entry in the persistent derender list.
data DerenderEntry = DerenderEntry
  { deFullID    :: !String      -- ^ UUID string (persists across sessions)
  , deLocalID   :: !Word32      -- ^ Current localID (changes per session)
  , deName      :: !Text        -- ^ Object/avatar display name
  , deType      :: !DerenderType -- ^ What kind of derender
  } deriving (Show)

-- | Mutable state for the derender system.
data DerenderState = DerenderState
  { dsEntries        :: !(IORef (Map.Map String DerenderEntry))
    -- ^ FullID string -> entry (persistent, keyed by fullID)
  , dsLocalIDSet     :: !(IORef (Set.Set Word32))
    -- ^ Fast lookup: localIDs currently hidden (rebuilt from entries)
  , dsParticleSuppressed :: !(IORef (Set.Set String))
    -- ^ FullID strings with particle suppression
  , dsSearchFilter   :: !(IORef Text)
    -- ^ Search/filter text in the panel
  }

-- | Create fresh derender state, optionally loading from disk.
{-# INLINE newDerenderState #-}
newDerenderState :: IO DerenderState
newDerenderState = do
  entries <- newIORef Map.empty
  localIDs <- newIORef Set.empty
  particles <- newIORef Set.empty
  searchFilter <- newIORef T.empty
  return DerenderState
    { dsEntries = entries
    , dsLocalIDSet = localIDs
    , dsParticleSuppressed = particles
    , dsSearchFilter = searchFilter
    }

-- | Derender an object by fullID and localID. Adds to persistent list.
{-# INLINE derenderObject #-}
derenderObject :: DerenderState -> String -> Word32 -> Text -> IO ()
derenderObject ds fullId localId name = do
  let entry = DerenderEntry
        { deFullID = fullId
        , deLocalID = localId
        , deName = name
        , deType = DerenderObject
        }
  modifyIORef' (dsEntries ds) $ Map.insert fullId entry
  modifyIORef' (dsLocalIDSet ds) $ Set.insert localId

-- | Derender an avatar by fullID and localID. Hides avatar + all attachments.
{-# INLINE derenderAvatar #-}
derenderAvatar :: DerenderState -> String -> Word32 -> Text -> IO ()
derenderAvatar ds fullId localId name = do
  let entry = DerenderEntry
        { deFullID = fullId
        , deLocalID = localId
        , deName = name
        , deType = DerenderAvatar
        }
  modifyIORef' (dsEntries ds) $ Map.insert fullId entry
  modifyIORef' (dsLocalIDSet ds) $ Set.insert localId

-- | Suppress particles from a specific object (by fullID).
{-# INLINE derenderParticles #-}
derenderParticles :: DerenderState -> String -> Word32 -> Text -> IO ()
derenderParticles ds fullId localId name = do
  let entry = DerenderEntry
        { deFullID = fullId
        , deLocalID = localId
        , deName = name
        , deType = DerenderParticles
        }
  modifyIORef' (dsEntries ds) $ Map.insert fullId entry
  modifyIORef' (dsParticleSuppressed ds) $ Set.insert fullId

-- | Remove a derender entry by fullID.
{-# INLINE underender #-}
underender :: DerenderState -> String -> IO ()
underender ds fullId = do
  entries <- readIORef (dsEntries ds)
  case Map.lookup fullId entries of
    Just entry -> do
      modifyIORef' (dsEntries ds) $ Map.delete fullId
      modifyIORef' (dsLocalIDSet ds) $ Set.delete (deLocalID entry)
      modifyIORef' (dsParticleSuppressed ds) $ Set.delete fullId
    Nothing -> pure ()

-- | Clear all derender entries.
{-# INLINE clearAllDerender #-}
clearAllDerender :: DerenderState -> IO ()
clearAllDerender ds = do
  writeIORef (dsEntries ds) Map.empty
  writeIORef (dsLocalIDSet ds) Set.empty
  writeIORef (dsParticleSuppressed ds) Set.empty

-- | Check if a fullID is derendered (object or avatar).
{-# INLINE isDerenderedByFullID #-}
isDerenderedByFullID :: DerenderState -> String -> IO Bool
isDerenderedByFullID ds fullId = do
  entries <- readIORef (dsEntries ds)
  case Map.lookup fullId entries of
    Just e  -> return (deType e /= DerenderParticles)
    Nothing -> return False

-- | Check if particles are suppressed for a given fullID.
{-# INLINE isDerenderedParticles #-}
isDerenderedParticles :: DerenderState -> String -> IO Bool
isDerenderedParticles ds fullId =
  Set.member fullId <$> readIORef (dsParticleSuppressed ds)

-- | Rebuild the localID set from current entries. Call after loading from
-- disk or when localIDs change (e.g., after region crossing).
{-# INLINE rebuildLocalIDSet #-}
rebuildLocalIDSet :: DerenderState -> IO ()
rebuildLocalIDSet ds = do
  entries <- readIORef (dsEntries ds)
  let localIDs = Set.fromList
        [ deLocalID e | e <- Map.elems entries, deType e /= DerenderParticles ]
      particles = Set.fromList
        [ deFullID e | e <- Map.elems entries, deType e == DerenderParticles ]
  writeIORef (dsLocalIDSet ds) localIDs
  writeIORef (dsParticleSuppressed ds) particles

-- | Save derender list to file. Format: fullID|name|type per line.
{-# INLINE saveDerenderList #-}
saveDerenderList :: DerenderState -> FilePath -> IO ()
saveDerenderList ds path = do
  entries <- readIORef (dsEntries ds)
  (withFile path WriteMode $ \h ->
    mapM_ (\e -> hPutStrLn h $ deFullID e ++ "|"
                             ++ T.unpack (deName e) ++ "|"
                             ++ show (deType e)) (Map.elems entries)
    ) `catch` \(_ :: SomeException) -> return ()

-- | Load derender list from file. LocalIDs are set to 0 (must be resolved
-- from scene graph after login).
{-# INLINE loadDerenderList #-}
loadDerenderList :: FilePath -> IO (Map.Map String DerenderEntry)
loadDerenderList path = do
  exists <- doesFileExist path
  if not exists then return Map.empty
  else (do
    contents <- withFile path ReadMode hGetContents'
    let entries = [ (deFullID e, e) | line <- lines contents
                  , e <- parseLine line ]
    return (Map.fromList entries)
    ) `catch` \(_ :: SomeException) -> return Map.empty
  where
    parseLine line = case splitOn '|' line of
      [fid, nm, ty] -> case readMaybe ty of
        Just dtype -> [DerenderEntry fid 0 (T.pack nm) dtype]
        Nothing    -> []
      _ -> []

-- | Split a string by a delimiter character.
splitOn :: Char -> String -> [String]
splitOn _ [] = [""]
splitOn delim s =
  let (token, rest) = break (== delim) s
  in token : case rest of
    []     -> []
    (_:rs) -> splitOn delim rs

-- ---------------------------------------------------------------------------
-- Panel rendering
-- ---------------------------------------------------------------------------

-- | Render the derender panel UI. Returns UICmd list.
{-# INLINE renderDerenderPanel #-}
renderDerenderPanel :: DerenderState -> IO [UICmd]
renderDerenderPanel ds = do
  entries <- readIORef (dsEntries ds)
  searchFilter <- readIORef (dsSearchFilter ds)
  let allEntries = Map.elems entries
      filtered = if T.null searchFilter
                 then allEntries
                 else filter (matchesEntry searchFilter) allEntries
      count = length filtered
      totalCount = Map.size entries
      objectEntries = [ e | e <- filtered, deType e == DerenderObject ]
      avatarEntries = [ e | e <- filtered, deType e == DerenderAvatar ]
      particleEntries = [ e | e <- filtered, deType e == DerenderParticles ]
      clearBtnId = 4001 :: Word32
      searchId = 4010 :: Word32
      -- Render sections
      objectCmds = if null objectEntries then []
                   else [ Separator, ColorText "Objects" 0.8 0.6 0.2 ]
                        ++ concatMap (renderEntry 4100) (zip [0..] objectEntries)
      avatarCmds = if null avatarEntries then []
                   else [ Separator, ColorText "Avatars" 0.6 0.8 0.2 ]
                        ++ concatMap (renderEntry 4400) (zip [0..] avatarEntries)
      particleCmds = if null particleEntries then []
                     else [ Separator, ColorText "Particles" 0.2 0.6 0.8 ]
                          ++ concatMap (renderEntry 4500) (zip [0..] particleEntries)
  return $ [ panelWindowCommand "Derender"
           , InputText searchId searchFilter
           , SameLine
           , UIText (T.pack $ show count ++ "/" ++ show totalCount ++ " entries")
           , SameLine
           , Button clearBtnId "Clear All"
           , Separator
           , BeginChild "##derender_scroll" 0 0 False
           , TableBegin 0 "##derender_tbl" 4
           , TableNextCol, ColorText "Name" 0.6 0.6 0.6
           , TableNextCol, ColorText "Type" 0.6 0.6 0.6
           , TableNextCol, ColorText "ID" 0.6 0.6 0.6
           , TableNextCol, ColorText "" 0.6 0.6 0.6
           ]
        ++ objectCmds
        ++ avatarCmds
        ++ particleCmds
        ++ [ TableEnd, EndChild, EndWindow ]

-- | Check if an entry matches the search filter.
matchesEntry :: Text -> DerenderEntry -> Bool
matchesEntry needle e =
  let lower = T.toLower needle
      nameLower = T.toLower (deName e)
      idLower = T.toLower (T.pack (deFullID e))
  in T.isInfixOf lower nameLower || T.isInfixOf lower idLower

-- | Render a single derender entry row.
renderEntry :: Word32 -> (Int, DerenderEntry) -> [UICmd]
renderEntry baseId (idx, entry) =
  let btnId = baseId + fromIntegral idx :: Word32
      name = if T.null (deName entry) then "(unknown)" else T.take 30 (deName entry)
      typeStr = case deType entry of
        DerenderObject    -> "Object"
        DerenderAvatar    -> "Avatar"
        DerenderParticles -> "Particles"
      idStr = T.take 12 (T.pack (deFullID entry)) <> "..."
  in [ TableNextCol, UIText name
     , TableNextCol, UIText typeStr
     , TableNextCol, ColorText idStr 0.5 0.5 0.5
     , TableNextCol, Button btnId ("Show##dr" <> T.pack (show idx))
     ]

-- ---------------------------------------------------------------------------
-- Event processing
-- ---------------------------------------------------------------------------

-- | Process UI events from the derender panel.
-- Returns True if derender list was modified (caller should save).
{-# INLINE processDerenderEvents #-}
processDerenderEvents :: DerenderState -> [UIEvent] -> String -> IO Bool
processDerenderEvents ds events lastInputText = do
  entries <- readIORef (dsEntries ds)
  let allEntries = Map.elems entries
      objectEntries = [ e | e <- allEntries, deType e == DerenderObject ]
      avatarEntries = [ e | e <- allEntries, deType e == DerenderAvatar ]
      particleEntries = [ e | e <- allEntries, deType e == DerenderParticles ]
  changed <- newIORef False
  mapM_ (handleEvent objectEntries avatarEntries particleEntries changed) events
  readIORef changed
  where
    handleEvent _ _ _ _ (TextChanged 4010) =
      writeIORef (dsSearchFilter ds) (T.pack lastInputText)
    handleEvent _ _ _ changed (ButtonClicked 4001) = do
      clearAllDerender ds
      writeIORef changed True
    handleEvent objs _ _ changed (ButtonClicked eid)
      | eid >= 4100 && eid < 4400 = do
          let idx = fromIntegral (eid - 4100) :: Int
          when (idx < length objs) $ do
            underender ds (deFullID (objs !! idx))
            writeIORef changed True
    handleEvent _ avs _ changed (ButtonClicked eid)
      | eid >= 4400 && eid < 4500 = do
          let idx = fromIntegral (eid - 4400) :: Int
          when (idx < length avs) $ do
            underender ds (deFullID (avs !! idx))
            writeIORef changed True
    handleEvent _ _ pts changed (ButtonClicked eid)
      | eid >= 4500 && eid < 4600 = do
          let idx = fromIntegral (eid - 4500) :: Int
          when (idx < length pts) $ do
            underender ds (deFullID (pts !! idx))
            writeIORef changed True
    handleEvent _ _ _ _ _ = pure ()
