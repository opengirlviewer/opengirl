{-# LANGUAGE BangPatterns #-}
-- | [LIB] The Linden Library in the Inventory panel (lane-GUI Library v1, 2026-12-18; paper
-- memory/lanes/lane-GUI_LIBRARY_COPY_DESIGN_2026-12-18.md, sha8 30dc63f4): browse the read-only
-- Library and copy ONE item into your own inventory. Folder copy is v2.
--
-- * The login reply names the Library root, its owner and its folder tree
--   ('Viewer.Login.LibraryLogin'); OpenGirl hands them to 'libInstall'.
-- * A folder's contents come from the region cap FetchLibDescendents2 (the FetchInventoryDescendents2
--   body with owner_id = the Library owner; SL wiki "Inventory API"), one OPENED folder at a time,
--   never recursively, so the cold-load bar is untouched.
-- * Copy = UDP CopyInventoryItem, Low 269 NotTrusted Zerocoded (public message template, 241,024 B,
--   sha256 1d133208d8efd2b9..., read verbatim):
--   AgentData Single {AgentID, SessionID};
--   InventoryData Variable {CallbackID U32, OldAgentID LLUUID, OldItemID LLUUID, NewFolderID LLUUID,
--   NewName Variable 1}. OldAgentID = the Library owner. The template comment says the sim sends a
--   bulk inventory update when done: the existing BulkUpdateInventory receive path.
--
-- The Library never enters invNodes: the preload, the search full-load, the [INVPRE] / [INV46] memos
-- and every write handler (Cut / Paste / Rename / Delete / Give look up invNodes) never see a Library
-- entry, so the Library is read-only by construction.
--
-- PIN classes: every pure function here is FREE. In 'LibraryState', lsRoot / lsOwner / lsNodes /
-- lsFetched / lsLoading are written under lsLock, each new value forced WHOLE on the writing thread
-- before it is published (the fetch worker, the login install, the render thread's click):
-- PIN_SOLE_FORCER(library-folders) - the render thread, the only reader, never forces a thunk a
-- writer made. lsCapUrl is written forced (applyAllCaps). lsOpen / lsRows / lsCtx / lsNextCb are
-- read and written on the render thread only (PIN_RENDER).
module Viewer.Library
  ( -- * State
    LibraryState(..)
  , newLibraryState
  , libInstall
  , libSetCap
  , libToggleFolder
  , libFindItem
  , libNextCallbackId
  , libCopyConfirm
  , libCopyConfirmWith
  , libCopyStartLine
    -- * Pure
  , libCopyLanded
  , libSkelNodes
  , LibRow(..)
  , libVisibleRows
  , libRowCap
  , libDestFolder
  , libCopyable
  , copyInventoryItemPacket
  ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Exception (SomeException, evaluate, try)
import Control.Monad (void, when)
import Data.Bits ((.&.), shiftR)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Char (toLower)
import Data.IORef
import Data.List (sortBy)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word8, Word32)
import System.IO (hFlush, stdout)

import LLCommon.UUID (LLUUID(..), nullUUID, isNull, uuidFromString, uuidToString)
import LLMessage.Circuit (pattern LL_RELIABLE_FLAG)
import LLMessage.ZeroCoding (setZeroCodingFlag, zeroCodeEncode)
import qualified Viewer.GUI.WidgetIds as W
import qualified Viewer.Inventory as Inv
import Viewer.InventoryModel (InvEntry(..), invItemEntry)

-- ---------------------------------------------------------------------------
-- State
-- ---------------------------------------------------------------------------

-- | The Library's panel state (one per session, inside InventoryState.invLib).
data LibraryState = LibraryState
  { lsRoot    :: !(IORef String)                       -- ^ Library root folder id; "" = no Library (no row)
  , lsOwner   :: !(IORef LLUUID)                       -- ^ the Library owner (OldAgentID of a copy; owner_id of a read)
  , lsCapUrl  :: !(IORef String)                       -- ^ FetchLibDescendents2 (TP-refreshed like invFetchCapUrl)
  , lsNodes   :: !(IORef (Map.Map String [InvEntry]))  -- ^ folder id -> children (skeleton folders + reads)
  , lsFetched :: !(IORef (Set.Set String))             -- ^ folders read OK this session
  , lsLoading :: !(IORef (Set.Set String))             -- ^ folders with a read in flight
  , lsOpen    :: !(IORef (Set.Set String))             -- ^ open folders (render thread only)
  , lsRows    :: !(IORef (Map.Map Int InvEntry))       -- ^ row button index -> the entry drawn there last frame (render only)
  , lsCtx     :: !(IORef (Maybe InvEntry))             -- ^ the Library item whose menu is open (render only)
  , lsNextCb  :: !(IORef Word32)                       -- ^ the next CopyInventoryItem CallbackID (render only)
  , lsLock    :: !(MVar ())                            -- ^ serialises the writers of the shared fields above
  }

{-# INLINE newLibraryState #-}
newLibraryState :: IO LibraryState
newLibraryState =
  LibraryState <$> newIORef "" <*> newIORef nullUUID <*> newIORef "" <*> newIORef Map.empty
               <*> newIORef Set.empty <*> newIORef Set.empty <*> newIORef Set.empty
               <*> newIORef Map.empty <*> newIORef Nothing <*> newIORef libFirstCallbackId
               <*> newMVar ()

-- | CallbackIDs of Library copies start here ("LI" in the high bytes), far from the landmark
-- creates' counter, so a log line's cb names its sender at a glance.
libFirstCallbackId :: Word32
libFirstCallbackId = 0x4C490001

-- | The login's Library (OpenGirl inventory init): root, owner and the skeleton folders as
-- (folder id, parent id, name, type_default). A null root installs no Library (no row).
{-# INLINE libInstall #-}
libInstall :: LibraryState -> LLUUID -> LLUUID -> [(LLUUID, LLUUID, String, Int)] -> IO ()
libInstall ls root owner skel = do
  let rootS = if isNull root then "" else uuidToString root
      nodes = if null rootS then Map.empty else libSkelNodes skel
  _ <- evaluate (forceStr rootS + forceNodes nodes)
  _ <- evaluate owner
  withMVar (lsLock ls) $ \_ -> do
    atomicWriteIORef (lsRoot ls) rootS
    atomicWriteIORef (lsOwner ls) owner
    atomicWriteIORef (lsNodes ls) nodes
    atomicWriteIORef (lsFetched ls) Set.empty
    atomicWriteIORef (lsLoading ls) Set.empty

-- | The region's FetchLibDescendents2 URL ("" = none): set at login and on every region change.
{-# INLINE libSetCap #-}
libSetCap :: LibraryState -> String -> IO ()
libSetCap ls url = evaluate (forceStr url) >> atomicWriteIORef (lsCapUrl ls) url

-- | A Library folder row was clicked (render thread): open <-> closed. Opening a folder that is
-- neither read nor in flight starts ONE FetchLibDescendents2 read on a worker (never recursive).
-- No cap, no owner, or a read already done: the open shows what is known.
{-# INLINE libToggleFolder #-}
libToggleFolder :: LibraryState -> String -> IO ()
libToggleFolder ls fid = do
  open <- readIORef (lsOpen ls)
  if Set.member fid open
    then writeIORef (lsOpen ls) $! Set.delete fid open
    else do
      _ <- evaluate (forceStr fid)
      writeIORef (lsOpen ls) $! Set.insert fid open
      cap <- readIORef (lsCapUrl ls)
      owner <- readIORef (lsOwner ls)
      start <- withMVar (lsLock ls) $ \_ -> do
        fetched <- readIORef (lsFetched ls)
        loading <- readIORef (lsLoading ls)
        if null cap || isNull owner || Set.member fid fetched || Set.member fid loading
          then pure False
          else do
            atomicWriteIORef (lsLoading ls) $! Set.insert fid loading
            pure True
      when (null cap) $
        putStrLn ("[LIB] fetch " ++ take 8 fid ++ " skipped: no FetchLibDescendents2 cap") >> hFlush stdout
      when start $ case uuidFromString fid of
        Just fu -> void (forkIO (libFetchWorker ls cap owner fid fu))
        Nothing -> withMVar (lsLock ls) $ \_ ->
          readIORef (lsLoading ls) >>= \l -> atomicWriteIORef (lsLoading ls) $! Set.delete fid l

-- | One folder read (forkIO worker). A good read replaces the folder's bucket with the reply
-- (keeping skeleton folders the reply did not list) and marks it read; a failed read merges nothing
-- and leaves it unread, so closing and opening the folder reads it again.
libFetchWorker :: LibraryState -> String -> LLUUID -> String -> LLUUID -> IO ()
libFetchWorker ls cap owner fid fu = do
  r <- try (Inv.fetchInventoryFolderR cap owner fu owner True)
  case (r :: Either SomeException (Either String ([Inv.InventoryFolder], [Inv.InventoryItem]))) of
    Right (Right (folders, items)) -> do
      let folderEs = [ InvEntryFolder (Inv.ifName f) (uuidToString (Inv.ifFolderId f)) (Inv.ifType f)
                     | f <- folders, not (isNull (Inv.ifFolderId f)), Inv.ifFolderId f /= fu ]
          itemEs = [ invItemEntry it
                   | it <- items, not (isNull (Inv.iiItemId it))
                   , isNull (Inv.iiParentId it) || Inv.iiParentId it == fu ]
          new = folderEs ++ itemEs
      _ <- evaluate (sum (map entryChars new))
      withMVar (lsLock ls) $ \_ -> do
        m <- readIORef (lsNodes ls)
        let newIds = Set.fromList (map entryId new)
            kept = [ e | e@InvEntryFolder{ieFolderId = k} <- Map.findWithDefault [] fid m
                       , Set.notMember k newIds ]
            bucket = kept ++ new
        _ <- evaluate (length bucket)
        m' <- evaluate (Map.insert fid bucket m)
        atomicWriteIORef (lsNodes ls) m'
        fetched <- readIORef (lsFetched ls)
        atomicWriteIORef (lsFetched ls) $! Set.insert fid fetched
        loading <- readIORef (lsLoading ls)
        atomicWriteIORef (lsLoading ls) $! Set.delete fid loading
      putStrLn ("[LIB] fetch " ++ take 8 fid ++ " folders=" ++ show (length folderEs)
                ++ " items=" ++ show (length itemEs)) >> hFlush stdout
    Right (Left why) -> failed why
    Left e -> failed (show e)
  where
    failed why = do
      withMVar (lsLock ls) $ \_ ->
        readIORef (lsLoading ls) >>= \l -> atomicWriteIORef (lsLoading ls) $! Set.delete fid l
      putStrLn ("[LIB] fetch " ++ take 8 fid ++ " failed: " ++ why ++ " (left unread; reopen retries)")
      hFlush stdout

-- | The Library item with this id, if a read has listed it.
{-# INLINE libFindItem #-}
libFindItem :: LibraryState -> String -> IO (Maybe InvEntry)
libFindItem ls iid = do
  m <- readIORef (lsNodes ls)
  pure $ case [ e | es <- Map.elems m, e@InvEntryItem{ieItemId = i} <- es, i == iid ] of
    (e : _) -> Just e
    [] -> Nothing

-- | The next CallbackID for a copy (render thread only).
{-# INLINE libNextCallbackId #-}
libNextCallbackId :: LibraryState -> IO Word32
libNextCallbackId ls = do
  cb <- readIORef (lsNextCb ls)
  writeIORef (lsNextCb ls) $! cb + 1
  pure cb

-- | Copy ONE Library item and confirm it on the server (paper sections 5 and 7.6): a forkIO worker
-- shaped like InventoryHandler's outfit workers (a server read, a UDP send, a read back, a line in
-- the console log). PIN_SOLE_FORCER(library-copy): it forces only its own reads; every string it is
-- handed was forced by the caller before the fork. Read the destination folder (FetchInventoryDescendents2),
-- send the copy, then read the folder again at 3, 6, 10 and 16 s until 'libCopyLanded' finds the copy.
-- A failed first read still sends the copy (unconfirmed): the UDP route does not need the cap.
-- The destination is marked stale at the end either way, so the tree shows what the server has.
-- Arguments: the person's line sink, the send, the stale-marker, the fetch cap, the agent, the
-- destination (id string, id, name), the Library item (id string, name).
--
-- ONE SINK (Envy 12-18): the start line ("Copying ...") and the ONE outcome line ("Copied ...",
-- "Couldn't confirm ...", "Sent ... couldn't check ...", "Not copied ...") all go through 'say', so
-- they reach the same place; the caller's 'say' is Chat + Console. Before this, the start line went
-- to Chat and the outcome to the Console only, so whoever started a copy never saw how it ended.
-- library-selftest case 7 runs 'libCopyConfirmWith' (this body) and checks both lines arrive at 'say'.
{-# INLINE libCopyConfirm #-}
libCopyConfirm :: (String -> IO ()) -> IO () -> ([String] -> IO ()) -> String -> LLUUID
               -> String -> LLUUID -> String -> String -> String -> IO ()
libCopyConfirm say send markStale cap agent destS destU destName itemS name =
  libCopyConfirmWith (libReadDest cap agent destU) (\s -> threadDelay (s * 1000000))
                     say send markStale agent destS destName itemS name

-- | The start line of a copy (said by 'libCopyConfirmWith', through the same sink as the outcome).
{-# INLINE libCopyStartLine #-}
libCopyStartLine :: String -> String -> String
libCopyStartLine name destName = "Copying \"" ++ name ++ "\" to your " ++ destName ++ " folder."

-- | 'libCopyConfirm' with the destination read and the sleep (seconds) passed in: the viewer passes
-- 'libReadDest' and threadDelay, library-selftest passes a scripted read and no sleep.
{-# INLINE libCopyConfirmWith #-}
libCopyConfirmWith :: IO (Either String [(String, String, String)]) -> (Int -> IO ()) -> (String -> IO ())
                   -> IO () -> ([String] -> IO ()) -> LLUUID -> String -> String -> String -> String -> IO ()
libCopyConfirmWith readDest sleep say send markStale agent destS destName itemS name = do
  say (libCopyStartLine name destName)
  r <- try body
  case r :: Either SomeException () of
    Right () -> pure ()
    Left e -> do
      line ("copy " ++ take 8 itemS ++ " failed: " ++ take 200 (show e))
      say ("Not copied: " ++ name ++ " (" ++ take 120 (show e) ++ ")")
  where
    agentS = uuidToString agent
    tag = "copy " ++ take 8 itemS ++ " dest=" ++ take 8 destS
    line s = putStrLn ("[LIB] " ++ s) >> hFlush stdout
    body = do
      before <- readDest
      case before of
        Left why -> do
          line (tag ++ " sent UNCONFIRMED: the read before the send failed: " ++ why)
          send
          sleep 3
          say ("Sent the copy of \"" ++ name ++ "\", but couldn't read your " ++ destName
               ++ " folder to check it. Look there in a moment.")
          markStale [destS]
        Right rows0 -> do
          line (tag ++ " before items=" ++ show (length rows0))
          send
          waitFor rows0 [3, 3, 4, 6]
    waitFor :: [(String, String, String)] -> [Int] -> IO ()
    waitFor _ [] = do
      line (tag ++ " NOT SEEN after 16 s")
      say ("Couldn't confirm the copy of \"" ++ name ++ "\": it isn't in your "
           ++ destName ++ " folder after 16 s.")
      markStale [destS]
    waitFor rows0 (s : rest) = do
      sleep s
      after <- readDest
      case after of
        Left why -> line (tag ++ " read-back failed: " ++ why) >> waitFor rows0 rest
        Right rows1 -> case libCopyLanded itemS name agentS rows0 rows1 of
          Right (newId, delta) -> do
            line (tag ++ " LANDED new=" ++ take 8 newId ++ " lib=" ++ take 8 itemS ++ " owner="
                  ++ take 8 agentS ++ " delta=" ++ show delta ++ " items=" ++ show (length rows0)
                  ++ "->" ++ show (length rows1) ++ " name=" ++ name)
            say ("Copied \"" ++ name ++ "\" to your " ++ destName ++ " folder.")
            markStale [destS]
          Left why -> line (tag ++ " not yet: " ++ why) >> waitFor rows0 rest

-- | The destination folder's items as (item id, name, owner id), from one FetchInventoryDescendents2
-- read with the agent as owner_id. Each tuple is forced whole before it is returned.
libReadDest :: String -> LLUUID -> LLUUID -> IO (Either String [(String, String, String)])
libReadDest cap agent destU
  | null cap = pure (Left "no FetchInventoryDescendents2 cap")
  | otherwise = do
      r <- try (Inv.fetchInventoryFolderR cap agent destU agent True)
      case (r :: Either SomeException (Either String ([Inv.InventoryFolder], [Inv.InventoryItem]))) of
        Left e -> pure (Left (take 200 (show e)))
        Right (Left why) -> pure (Left why)
        Right (Right (_, items)) -> do
          let rows = [ (uuidToString (Inv.iiItemId it), Inv.iiName it, uuidToString (Inv.iiOwnerId it))
                     | it <- items, not (isNull (Inv.iiItemId it)) ]
          _ <- evaluate (sum [ forceStr a + forceStr b + forceStr c | (a, b, c) <- rows ])
          pure (Right rows)

-- ---------------------------------------------------------------------------
-- Pure
-- ---------------------------------------------------------------------------

-- | The skeleton folders as parent id -> child folder entries (login order kept). The root itself
-- (null parent) is never a child.
{-# INLINE libSkelNodes #-}
libSkelNodes :: [(LLUUID, LLUUID, String, Int)] -> Map.Map String [InvEntry]
libSkelNodes skel = Map.fromListWith (flip (++))
  [ (uuidToString pid, [InvEntryFolder name (uuidToString fid) tdef])
  | (fid, pid, name, tdef) <- skel, not (isNull fid), not (isNull pid), fid /= pid ]

-- | One row of the Library subtree, in drawing order.
data LibRow
  = LibRowFolder !Int !InvEntry !Bool !Bool  -- ^ depth, the folder, open, read in flight
  | LibRowItem   !Int !InvEntry              -- ^ depth, the item
  | LibRowNote   !Int !String                -- ^ depth, "(loading...)" / "(empty)" / "(can't load ...)"
  deriving (Eq, Show)

-- | The most Library rows drawn in one frame (= the widget band's width).
libRowCap :: Int
libRowCap = W.libRowSpan

-- | The Library subtree's rows: the root row (depth 0) and, under every OPEN folder, its folders
-- then its items, each sorted by name. An open folder with no known children says why: still
-- loading, read and empty, or not readable (no cap, or the read failed). A folder already on the
-- path is not entered again (a cycle in the tree cannot repeat rows). No root = no rows.
{-# INLINE libVisibleRows #-}
libVisibleRows :: String -> Map.Map String [InvEntry] -> Set.Set String -> Set.Set String -> Set.Set String
               -> [LibRow]
libVisibleRows root nodes open loading fetched
  | null root = []
  | otherwise = go Set.empty 0 (InvEntryFolder "Library" root (-1))
  where
    go seen depth e = case e of
      InvEntryFolder{ieFolderId = fid}
        | depth > 64 -> []
        | otherwise ->
            let isOpen = Set.member fid open
                isLoading = Set.member fid loading
                kids = sortKids (Map.findWithDefault [] fid nodes)
                note
                  | isLoading = "(loading...)"
                  | Set.member fid fetched = "(empty)"
                  | otherwise = "(can't load this folder here)"
                below
                  | not isOpen || Set.member fid seen = []
                  | null kids = [LibRowNote (depth + 1) note]
                  | otherwise = concatMap (go (Set.insert fid seen) (depth + 1)) kids
            in LibRowFolder depth e isOpen isLoading : below
      _ -> [LibRowItem depth e]
    sortKids es =
      let folders = [ f | f@InvEntryFolder{} <- es ]
          items = [ i | i@InvEntryItem{} <- es ]
          byName = sortBy (comparing (map toLower . ieName))
      in byName folders ++ byName items

-- | Where "Copy to My Inventory" puts an item: the user's top-level folder whose type_default equals
-- the item's asset type (Notecards for a notecard, Textures for a texture, ...), else the root.
{-# INLINE libDestFolder #-}
libDestFolder :: String -> Map.Map String [InvEntry] -> InvEntry -> String
libDestFolder userRoot nodes item = case item of
  InvEntryItem{ieAssetType = at} ->
    case [ fid | InvEntryFolder{ieFolderId = fid, ieType = t} <- Map.findWithDefault [] userRoot nodes
               , t >= 0, t == at ] of
      (fid : _) -> fid
      [] -> userRoot
  _ -> userRoot

-- | A Library item may be copied only when its owner mask carries the copy bit (PERM_COPY 0x8000).
{-# INLINE libCopyable #-}
libCopyable :: InvEntry -> Bool
libCopyable InvEntryItem{iePermOwner = p} = p .&. 0x00008000 /= 0
libCopyable _ = False

-- | Did the copy land? Given the Library item's id and name, the agent id, and the destination's
-- (item id, name, owner id) rows read BEFORE and AFTER the send: the rows AFTER that BEFORE lacked
-- ("new") must include one with the Library item's name, an id that is NOT the Library item's, and
-- the agent as owner. Right = that row's id and the count of new rows (the leg's bar is exactly 1);
-- Left = why not. Fed the BEFORE read as the AFTER read it always says Left (the selftest's NEGCTL).
{-# INLINE libCopyLanded #-}
libCopyLanded :: String -> String -> String -> [(String, String, String)] -> [(String, String, String)]
              -> Either String (String, Int)
libCopyLanded libItem name agent before after =
  let seen = Set.fromList [ i | (i, _, _) <- before ]
      new = [ r | r@(i, _, _) <- after, Set.notMember i seen ]
      hits = [ i | (i, n, o) <- new, n == name, i /= libItem, o == agent ]
  in case hits of
       (i : _) -> Right (i, length new)
       []
         | null new -> Left "no new item in the folder"
         | otherwise -> Left (show (length new) ++ " new item(s), none named \"" ++ name
                              ++ "\" with a new id and you as owner")

-- | The whole CopyInventoryItem packet: header (reliable, sequence, no acks), Low 269, AgentData,
-- ONE InventoryData block in template order; zerocoded with the flag set, as the template marks it.
-- NewName = the item's name (it keeps its name), NUL-terminated Variable 1.
{-# INLINE copyInventoryItemPacket #-}
copyInventoryItemPacket :: LLUUID -> LLUUID -> Word32 -> Word32 -> LLUUID -> LLUUID -> LLUUID -> String
                        -> ByteString
copyInventoryItemPacket agentId sessionId seq_ callbackId oldAgentId oldItemId newFolderId newName =
  let nameBytes = take 254 (BS.unpack (TE.encodeUtf8 (T.pack newName))) ++ [0] :: [Word8]
      raw = BS.pack $ concat
        [ [LL_RELIABLE_FLAG]
        , u32be seq_
        , [0]                            -- no appended acks
        , [0xFF, 0xFF, 0x01, 0x0D]       -- Low #269: CopyInventoryItem
        -- AgentData (Single)
        , uu agentId, uu sessionId
        -- InventoryData (Variable): one block
        , [1]
        , u32le callbackId               -- CallbackID (U32, little-endian like every LL body U32)
        , uu oldAgentId                  -- OldAgentID = the Library owner
        , uu oldItemId                   -- OldItemID
        , uu newFolderId                 -- NewFolderID
        , [fromIntegral (length nameBytes)], nameBytes  -- NewName (Variable 1)
        ]
  in setZeroCodingFlag (zeroCodeEncode raw)
  where
    uu = BS.unpack . uuidBytes
    u32be w = [fromIntegral (w `shiftR` 24), fromIntegral (w `shiftR` 16), fromIntegral (w `shiftR` 8), fromIntegral w]
    u32le w = [fromIntegral w, fromIntegral (w `shiftR` 8), fromIntegral (w `shiftR` 16), fromIntegral (w `shiftR` 24)]

-- ---------------------------------------------------------------------------
-- Forcing helpers (sole-forcer publishes)
-- ---------------------------------------------------------------------------

forceStr :: String -> Int
forceStr = go 0
  where
    go !n [] = n
    go !n (c : cs) = c `seq` go (n + 1) cs

entryChars :: InvEntry -> Int
entryChars e = case e of
  InvEntryFolder{ieName = n, ieFolderId = f} -> forceStr n + forceStr f
  InvEntryItem{ieName = n, ieItemId = i, ieAssetId = a, ieDesc = d, ieCreatorId = c, ieLastOwnerId = lo} ->
    forceStr n + forceStr i + forceStr a + forceStr d + forceStr c + forceStr lo

forceNodes :: Map.Map String [InvEntry] -> Int
forceNodes = Map.foldrWithKey (\k es acc -> forceStr k + length es + sum (map entryChars es) + acc) 0

entryId :: InvEntry -> String
entryId InvEntryFolder{ieFolderId = f} = f
entryId InvEntryItem{ieItemId = i} = i
