{-# LANGUAGE OverloadedStrings #-}
-- | capture-release-selftest -- the capture-only build's capture writer calls the RELEASE (deny-by-default)
-- privacy filters (Envy GO 2026-12-19 00:3x, requirement 1; lane-SUITE).
--
-- BUILD: its cabal stanza compiles with -DBG_CAPTURE ONLY (never -DBG_DEV_TOOLS), so 'Viewer.NetworkCapture'
-- below IS the capture-only writer: privacy forced on, seal ON (the DPAPI key is made in a temp LOCALAPPDATA,
-- as capture-seal-selftest does). No network, no engine. A few seconds. Exit 0 = PASS.
--
-- P  PLANTS. One capture through the REAL writer, one made-up name per class. Each class must come out in its
--    release form (record dropped / field empty / txt#N token / NameValue line removed / body empty / body
--    sealed) AND its name must be in none of the four output files. NEG PER CLASS (every run): the SAME input
--    through the INTERNAL filters (NetCapPrivacy filterUdp / filterEqg / filterHttpBody = the dev flavour's
--    writer) must still show the name CLEAR. That is what proves the switch is real: the writer is stricter
--    than the internal filters on exactly these inputs.
--    12-19 (DEVTOOLS RELFILTER_REVIEW_a48e659c5): + C1 ObjectUpdateCompressed blob (hover empty, MediaURL
--    token, NameValue NickName removed, record kept; a truncated blob dropped), + L1 an array under a name key
--    tokened, + B1 group-chat participant ids as LLSD map KEYS and B2 RegionHandshake SimOwner swapped (both
--    filters learn these, so no NEG; scope checks B1s / B2s: a UUID key under another map and the region
--    CacheID stay clear, which also shows the search sees ids in those records).
--    12-19 (DEVTOOLS NEGCLASS_REVIEW_760018b3f, Envy: every Release class shown denying something real in a NEG):
--    + N1 a text-only layout cut inside a text field (Medium 10 Name) DROPPED, + N2 REQUEST bodies (JSON empty,
--    LLSD name tokened; the request call site passes no content type), + N3 an LLSD URI under an unknown key
--    tokened (the URI arm of the token walk).
--    12-19 late (Envy GO 23:1x, G4 on sealG2b INCOMPLETE): + C1-C5 CHILD-REGION records (a neighbour's raw
--    datagram / child event wrapped in one EQ record) get the same UDP / EQ filters as top-level records:
--    avatar name -> stand-in, unlearned agent id -> stand-in, SessionID -> stand-in, a type the UDP filter
--    drops -> record dropped, a child event's unknown string -> token. NEG each: the same record through
--    the EQ filter alone (the pre-fix path) keeps it clear. + the top-level SessionID -> stand-in (both
--    filters learn it, no NEG).
--    12-19 late (Envy's 23:3x ruling on the privacy paper, change #1): GROUP IDS. + G1-G5 a group id ->
--    stand-in (the slot itself is checked) in ObjectProperties (Medium 9) / ObjectPropertiesFamily (Medium 10)
--    GroupID, AgentDataUpdate ActiveGroupID, EQ ParcelProperties GroupID, an inventory item's permissions
--    group_id (LLSD HTTP); the EQ AgentGroupDataUpdate (the recorder's own group list) DROPPED, top-level (P8,
--    was "GroupName tokened") and inside a child record (G6). NEG each: the internal filter (release-only
--    change, so the internal output IS the pre-fix path) keeps the group id clear.
--    12-20 (Fable privacy audit, Envy GO 08:4x): the EQ writer is an ALLOW-LIST by event name. The plants
--    that exercise the token walk moved onto allowed names (GenericMessage, LargeGenericMessage,
--    ChatterBoxSessionStartReply, TeleportLocal / TeleportFailed, CrossedRegion; child event:
--    EstablishAgentCommunication), since the walk does not depend on the name. + A1 an event off the list
--    (a UUID under an unknown key) DROPPED, + A2 AvatarGroupsReply DROPPED, + A4 a child event off the list
--    -> record DROPPED, + R2 AvatarPropertiesReply (profile photo ids) DROPPED, + R4 a learn-only layout that
--    does not parse DROPPED, + R5 voice URIs TOKENED; NEG each: the internal filter keeps it clear.
--    Standalone: A3 every allowed name KEPT, R2s the dropped profile's AvatarID still swapped later,
--    SP1 the .meshfetch.jsonl header names the capture's file only (+ its NEG witness).
--    12-20 later (Duet 147 Lean model counterexamples, Envy GO): + TP1 TeleportFinish (Low 69) / TP2 TeleportLocal
--    (Low 64) whose AgentID appears in no earlier record -> stand-in in the slot, record kept (TP1: seed URL kept).
--    Both modes learn it now, so no internal-filter NEG; each has a NEG witness instead: the same bytes under a
--    no-layout allowed number (Low 73) through the release filter keep the id clear (the pre-fix path).
-- T  one name planted twice comes out as the same txt#N token both times.
-- S  SESSIONS. NetCapSynth random sessions (names, chat, IM, display names, agent ids, bake fetches) through
--    the writer: no secret in any output file; header byte 24 = 1 (filtered) and seal flag bit0 set; every bake
--    body sealed (content type carries "; x-bg-sealed=1", body not empty).
-- NEG --neg-internal: the per-class leak search of P reads the internal filters' output instead of the writer's
--    files; every class then leaks, and the run must print "FAIL n of m (NEG run: expected)" and exit 1.
module Main (main) where

import Control.Monad (forM, forM_, unless, when)
import Data.IORef
import Data.List (isPrefixOf, isInfixOf)
import Data.Maybe (fromMaybe)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Char8 as BS8
import qualified Data.Map.Strict as Map
import qualified Data.Vector as V
import System.Directory
import System.Environment (getArgs, setEnv)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (hFlush, stdout)
import Test.QuickCheck (choose, generate, resize, vectorOf)

import LLCommon.LLSD (LLSD(..))
import LLCommon.UUID (LLUUID(..))
import qualified LLCommon.LLSDSerialize as LLSDS
import qualified Viewer.NetCapPrivacy as P
import qualified Viewer.NetworkCapture as NC

import NetCapSynth

outputs :: FilePath -> [FilePath]
outputs p = [ p ++ ext | ext <- ["", ".idx", ".meshfetch.jsonl", ".rendermaterials.jsonl"] ]

readOutputs :: FilePath -> IO [BS.ByteString]
readOutputs p = forM (outputs p) $ \f -> do
  ex <- doesFileExist f
  if ex then BS.readFile f else pure BS.empty

removeOutputs :: FilePath -> IO ()
removeOutputs p = forM_ (outputs p) $ \f -> doesFileExist f >>= \e -> when e (removeFile f)

msgNumOf :: BS.ByteString -> Maybe P.MsgNum
msgNumOf p = fst <$> (P.splitUdp p >>= P.decodeMsgNum . P.upBody)

udpBodyOf :: BS.ByteString -> BS.ByteString
udpBodyOf p = maybe p P.upBody (P.splitUdp p)

llsdStrings :: LLSD -> [String]
llsdStrings v = case v of
  LLSDMap m    -> concatMap llsdStrings (Map.elems m)
  LLSDArray a  -> concatMap llsdStrings (V.toList a)
  LLSDString s -> [s]
  LLSDURI s    -> [s]
  _            -> []

-- | The record's strings carry a txt#N token and not the planted name.
tokened :: BS.ByteString -> Either String LLSD -> Bool
tokened name (Right v) = let ss = llsdStrings v
                         in any ("txt#" `isPrefixOf`) ss && all (\s -> not (BS8.unpack name `isInfixOf` s)) ss
tokened _ (Left _) = False

main :: IO ()
main = do
  args <- getArgs
  let neg   = "--neg-internal" `elem` args
      nSess = case dropWhile (/= "--sessions") args of
                (_ : k : _) -> read k
                _           -> 25 :: Int
  tmp <- getTemporaryDirectory
  let root = tmp </> "capture_release_selftest"
      lad  = root </> "localappdata"
  createDirectoryIfMissing True lad
  -- the seal key store (Viewer.DevRoot.userBaseDir) reads LOCALAPPDATA: set it before anything opens a capture
  setEnv "LOCALAPPDATA" lad
  passed <- newIORef (0 :: Int)
  failed <- newIORef ([] :: [String])
  let check name ok = do
        putStrLn ((if ok then "ok   " else "FAIL ") ++ name) >> hFlush stdout
        if ok then modifyIORef' passed (+ 1) else modifyIORef' failed (name :)
  putStrLn ("capture-release-selftest: capture-only writer (-DBG_CAPTURE, no BG_DEV_TOOLS)"
            ++ (if neg then " -- NEG RUN (--neg-internal): the leak search reads the internal filters' output" else ""))
  hFlush stdout

  -- ============================================================
  -- P: plants
  -- ============================================================
  sufs <- generate (vectorOf 30 (vectorOf 10 (choose ('A', 'Z'))))
  ids  <- generate (vectorOf 6 genId)
  ids2 <- generate (vectorOf 7 genId)
  ids3 <- generate (vectorOf 4 genId)
  ids4 <- generate (vectorOf 7 genId)
  ids5 <- generate (vectorOf 2 genId)
  ids6 <- generate (vectorOf 7 genId)
  ids7 <- generate (vectorOf 2 genId)
  ids8 <- generate (vectorOf 6 genId)
  fill <- generate (genBytes 64)
  let nm :: Int -> BS.ByteString
      nm i = BS8.pack ("Plnt" ++ show i ++ (sufs !! i))
      (iPrim, iOwner, iAv, iObj, iAgent, iTex) = case ids of
        [a, b, c, d, e, f] -> (a, b, c, d, e, f)
        _                  -> error "genId x6"
      (iEstate, iCache, iSess, iMemb1, iMemb2, iMat, iBlob) = case ids2 of
        [a, b, c, d, e, f, g] -> (a, b, c, d, e, f, g)
        _                     -> error "genId x7"
      (iChAv, iChAg, iSessC, iSessT) = case ids3 of
        [a, b, c, d] -> (a, b, c, d)
        _            -> error "genId x4"
      -- [GROUP-ID] one fresh group id per class (ObjectProperties, ObjectPropertiesFamily, AgentDataUpdate,
      -- ParcelProperties, inventory HTTP, the recorder's group list, a child-region group list)
      (iGrp9, iGrpF, iGrpAD, iGrpP, iGrpH, iGrpEq, iGrpC) = case ids4 of
        [a, b, c, d, e, f, g] -> (a, b, c, d, e, f, g)
        _                     -> error "genId x7"
      -- [GROUP-ID M1] a group seen only in its member list / only in its notices list
      (iGrpM, iGrpN) = case ids5 of
        [a, b] -> (a, b)
        _      -> error "genId x2"
      -- [EQ-ALLOW] / [PROFILE-IMAGES] / [FAIL-CLOSED] 12-20: an id under an unknown key in an unknown event, a
      -- group insignia id, a profile's AvatarID / ImageID / FLImageID, an id in a learn-only layout that does
      -- not parse, an id in an unknown child event
      (iUnk, iIns, iProf, iImg, iFlImg, iCut, iUnkC) = case ids6 of
        [a, b, c, d, e, f, g] -> (a, b, c, d, e, f, g)
        _                     -> error "genId x7"
      -- [TP-AGENTID] 12-20 (Duet 147): an agent id seen ONLY in a TeleportFinish / ONLY in a TeleportLocal
      (iTpF, iTpL) = case ids7 of
        [a, b] -> (a, b)
        _      -> error "genId x2"
      -- [ASSET-ID] 12-21: own-inventory asset ids (an inventory item's asset_id as an LLSD uuid / as a UUID
      -- string, a BulkUpdateInventory AssetID, an upload reply's new_asset, a landmark fetched by asset id)
      -- and a LINK's target item id (kept)
      (iAssA, iAssB, iAssC, iNewA, iLm, iLinkT) = case ids8 of
        [a, b, c, d, e, f] -> (a, b, c, d, e, f)
        _                  -> error "genId x6"
      -- an agent id in every form it can be written in (binary, text lower, text upper)
      idForms i = [i, idText False i, idText True i]
      idS i = BS8.unpack (idText False i)
      standInPfx = take 23 (idS (P.standInBytes 0))   -- the 10 fixed stand-in bytes in text form
      -- [B2] RegionHandshake: RegionFlags, SimAccess, SimName, SimOwner (the estate owner, a person: learned
      -- and swapped), IsEstateManager, WaterHeight, BillableFactor, CacheID (a region id, never learned: it
      -- stays clear, which shows the leak search sees an id in this record), then a raw tail
      pRegion   = datagram frm (low 148 <> B.word32LE 0 <> B.word8 13 <> v1 (z "Plant Region") <> bs iEstate
                                <> B.word8 0 <> B.word32LE 0 <> B.word32LE 0 <> bs iCache <> zeros 64)
      -- [C1] ObjectUpdateCompressed (High 13): RegionHandle, TimeDilation, [UpdateFlags, Data V2 blob]. The
      -- blob: 84 fixed bytes (FullID, LocalID, PCode 9, State, CRC, Material, ClickAction, Scale, Position,
      -- Rotation, flags at 64 = bit 2 text | bit 8 NameValue | bit 9 MediaURL, OwnerID at 68), hover text +
      -- TextColor, MediaURL, ExtraParams count 1 (type 0x10, 16 bytes), NameValue, path 16 + profile 7, TE.
      tColor    = BS.pack [0xEE, 0xDD, 0xCC, 0xFF]
      blobHead  = bs iBlob <> B.word32LE 77 <> B.word8 9 <> B.word8 0 <> B.word32LE 0 <> B.word8 3 <> B.word8 0
                  <> zeros 36 <> B.word32LE 772 <> bs iOwner
      blobNV    = "FirstName STRING RW SV Ann\nLastName STRING RW SV Bee\nNickName STRING RW SV " <> nm 16
      blobFull  = bld (blobHead <> bs (z (nm 14)) <> bs tColor <> bs (z ("https://media.example.invalid/" <> nm 15))
                       <> B.word8 1 <> B.word16LE 0x10 <> B.word32LE 16 <> zeros 16 <> bs (z blobNV)
                       <> zeros 23 <> B.word32LE 4 <> zeros 4)
      -- the same shape cut short after the NameValue (no path / profile / TE): must be DROPPED
      blobTrunc = bld (blobHead <> bs (z (nm 17)) <> bs tColor <> bs (z "https://media.example.invalid/x")
                       <> B.word8 0 <> bs (z "FirstName STRING RW SV Ann"))
      compr b   = datagram frm (high 13 <> bs (BS.take 8 fill) <> B.word16LE 0 <> B.word8 1 <> B.word32LE 0 <> v2 b)
      pBlob     = compr blobFull
      pBlobT    = compr blobTrunc
      -- [B1] group-chat participants are map KEYS; [scope] a UUID key under another map is NOT learned
      eChat     = LLSDMap (Map.fromList
                    [ ("session_id", uuidV iSess)
                    , ("agent_updates", LLSDMap (Map.fromList
                        [(idS iMemb1, LLSDMap (Map.fromList [("transition", LLSDString "ENTER")]))]))
                    , ("updates", LLSDMap (Map.fromList [(idS iMemb2, LLSDString "ENTER")])) ])
      eMatKeys  = LLSDMap (Map.fromList [("materials", LLSDMap (Map.fromList
                    [(idS iMat, LLSDMap (Map.fromList [("x", LLSDInteger 1)]))]))])
      -- [L1] a non-string value under a name key (an array of strings) is tokened, not kept
      eNameArr  = LLSDMap (Map.fromList [("display_name", LLSDArray (V.fromList [str (nm 18)]))])
      frm = Frm 0 1 []
      zeros k = bs (BS.replicate k 0)
      objHdr = high 12 <> bs (BS.take 8 fill) <> B.word16LE 0 <> B.word8 1
      -- UDP
      pNoLayout = datagram frm (med 250 <> bs "name:" <> bs (z (nm 0)))
      pHover    = datagram frm (objHdr <> objectDataBlock iPrim 9 "" (z (nm 1)) iOwner fill)
      -- ObjectPropertiesFamily: RequestFlags, ObjectID, OwnerID, GroupID, 5 masks, OwnershipCost, SaleType,
      -- SalePrice, Category, LastOwnerID, Name, Description
      pObjName  = datagram frm (med 10 <> B.word32LE 0 <> bs iObj <> bs iOwner <> bs iGrpF <> zeros 20
                                <> B.word32LE 0 <> B.word8 0 <> B.word32LE 0 <> B.word32LE 0 <> bs iOwner
                                <> v1 (z (nm 2)) <> v1 "\0")
      -- [N1] the same message cut INSIDE Name (length 40, 16 bytes follow): its layout's only text roles are
      -- TText (Release-only sensitive), so the internal filter keeps the raw record and the writer must DROP it
      pObjNameT = datagram frm (med 10 <> B.word32LE 0 <> bs iObj <> bs iOwner <> zeros 16 <> zeros 20
                                <> B.word32LE 0 <> B.word8 0 <> B.word32LE 0 <> B.word32LE 0 <> bs iOwner
                                <> B.word8 40 <> bs (nm 19))
      -- AgentDataUpdate: AgentID, FirstName, LastName, GroupTitle, ActiveGroupID, GroupPowers, GroupName
      pGroup    = datagram frm (low 387 <> bs iAgent <> v1 (z "Ann") <> v1 (z "Bee") <> v1 "\0" <> bs iGrpAD
                                <> zeros 8 <> v1 (z (nm 3)))
      -- [GROUP-ID] ObjectProperties (Medium 9, one ObjectData): ObjectID, CreatorID, OwnerID, GroupID,
      -- CreationDate, 5 masks, OwnershipCost, SaleType, SalePrice, AggregatePerms x3, Category,
      -- InventorySerial, ItemID, FolderID, FromTaskID, LastOwnerID, Name, Description, TouchName, SitName,
      -- TextureID. GroupID sits at body byte 51 (msg number 2 + count 1 + 3 ids).
      pObjProps = datagram frm (med 9 <> B.word8 1 <> bs iObj <> bs iOwner <> bs iOwner <> bs iGrp9 <> zeros 8
                                <> zeros 20 <> B.word32LE 0 <> B.word8 0 <> B.word32LE 0 <> zeros 3
                                <> B.word32LE 0 <> B.word16LE 0 <> zeros 48 <> bs iOwner
                                <> v1 "\0" <> v1 "\0" <> v1 "\0" <> v1 "\0" <> v1 "")
      -- [GROUP-ID M1] GroupMembersReply (Low 367): AgentID, {GroupID, RequestID, MemberCount}, one member
      -- {AgentID, Contribution, OnlineStatus V1, AgentPowers, Title V1, IsOwner}
      pGrpMemb  = datagram frm (low 367 <> bs iAgent <> bs iGrpM <> zeros 16 <> B.word32LE 1 <> B.word8 1
                                <> bs iOwner <> B.word32LE 0 <> v1 (z "Online") <> zeros 8 <> v1 "\0" <> B.word8 0)
      -- GroupNoticesListReply (Low 59): {AgentID, GroupID}, one notice {NoticeID, Timestamp, FromName V2,
      -- Subject V2, HasAttachment, AssetType}
      pGrpNotes = datagram frm (low 59 <> bs iAgent <> bs iGrpN <> B.word8 1 <> zeros 16 <> B.word32LE 0
                                <> v2 (z "Ann Bee") <> v2 (z "Notice") <> B.word8 0 <> B.word8 0)
      -- [PROFILE-IMAGES] R2 AvatarPropertiesReply (Low 171): {AgentID, AvatarID}, {ImageID, FLImageID,
      -- PartnerID, AboutText V2, FLAboutText V1, BornOn V1, ProfileURL V1, CharterMember V1, Flags}
      pProfile  = datagram frm (low 171 <> bs iAgent <> bs iProf <> bs iImg <> bs iFlImg <> zeros 16
                                <> v2 "\0" <> v1 "\0" <> v1 "\0" <> v1 "\0" <> v1 "\0" <> B.word32LE 0)
      -- [FAIL-CLOSED] R4 CoarseLocationUpdate (Medium 6, learn-only) claiming 255 locations with 1 present:
      -- the first block runs out, so the layout does not parse (deterministic); an unlearned id follows
      pCoarseCut = datagram frm (med 6 <> B.word8 255 <> B.word8 1 <> B.word8 2 <> B.word8 3 <> bs iCut)
      -- [TP-AGENTID] TeleportFinish (Low 69): Info{AgentID, LocationID, SimIP, SimPort (big-endian), RegionHandle,
      -- SeedCapability V2, SimAccess, TeleportFlags}; TeleportLocal (Low 64): Info{AgentID, LocationID, Position,
      -- LookAt, TeleportFlags}. Each id appears in no other record, so nothing earlier can have taught it.
      tpFinishInfo = bs iTpF <> B.word32LE 7 <> B.word32LE 0x0100000A <> B.word16BE 13001 <> B.word64LE 0
                     <> v2 (z tpSeed) <> B.word8 13 <> B.word32LE 0
      tpLocalInfo  = bs iTpL <> B.word32LE 7 <> zeros 12 <> zeros 12 <> B.word32LE 0
      tpSeed       = "https://seed.example.invalid/cap/147" :: BS.ByteString
      pTpFinish  = datagram frm (low 69 <> tpFinishInfo)
      pTpLocal   = datagram frm (low 64 <> tpLocalInfo)
      -- NEG witnesses: the SAME bytes under Low 73 (TeleportStart: still on 'releaseNoLayoutAllow', no layout)
      -- = how Low 69 / Low 64 were written before TP-AGENTID
      pTpFinishNL = datagram frm (low 73 <> tpFinishInfo)
      pTpLocalNL  = datagram frm (low 73 <> tpLocalInfo)
      -- avatar ObjectUpdate: the sim's DisplayName line (G4) and a key the allowlist does not know (DEVTOOLS L1)
      nvAv      = "DisplayName STRING RW DS " <> nm 4 <> "\nFirstName STRING RW SV Ann\nLastName STRING RW SV Bee"
                  <> "\nNickName STRING RW SV " <> nm 5 <> "\0"
      pAvatar   = datagram frm (objHdr <> objectDataBlock iAv 47 nvAv "" (BS.replicate 16 0) fill)
      -- event queue
      eParcel   = LLSDMap (Map.fromList [("ParcelData", LLSDArray (V.fromList
                    [LLSDMap (Map.fromList [ ("Name", str (nm 6)), ("LocalID", LLSDInteger 7)
                                           , ("GroupID", uuidV iGrpP) ])]))])
      eUnknown  = LLSDMap (Map.fromList [("planted_note", str (nm 7))])
      eGroupEq  = LLSDMap (Map.fromList
                    [ ("AgentData", LLSDArray (V.fromList [LLSDMap (Map.fromList [("AgentID", uuidV iAgent)])]))
                    , ("GroupData", LLSDArray (V.fromList [LLSDMap (Map.fromList
                        [("GroupID", uuidV iGrpEq), ("GroupName", str (nm 8))])])) ])
      eStableA  = LLSDMap (Map.fromList [("planted_a", str (nm 13))])
      eStableB  = LLSDMap (Map.fromList [("planted_b", str (nm 13))])
      -- [EQ-ALLOW] A1 an event the dispatcher has no arm for, carrying an id under a key no list knows;
      -- A2 a profile's group list (the insignia id is never learned); R2s a later record carrying the
      -- dropped profile's AvatarID under an unknown key (ObjectAnimation is on the list)
      eNewEv    = LLSDMap (Map.fromList [("who_ref", uuidV iUnk), ("note", str (nm 27))])
      eAvGroups = LLSDMap (Map.fromList
                    [ ("AgentData", LLSDArray (V.fromList [LLSDMap (Map.fromList [("AgentID", uuidV iAgent)])]))
                    , ("GroupData", LLSDArray (V.fromList [LLSDMap (Map.fromList
                        [("GroupInsigniaID", uuidV iIns), ("GroupName", str (nm 28))])])) ])
      eProfRef  = LLSDMap (Map.fromList [("planted_ref", uuidV iProf)])
      -- names the token-walk plants above are sent under (all on the allow-list); A3 plants every other
      -- allowed top-level name once, so the list itself is checked whatever it holds
      walkNames = [ "ParcelProperties", "ChatterBoxSessionAgentListUpdates", "GenericMessage"
                  , "ChatterBoxSessionStartReply", "LargeGenericMessage", "TeleportLocal", "TeleportFailed"
                  , "CrossedRegion", "ObjectAnimation", "BulkUpdateInventory" ] :: [String]
      allowTop  = [ n | n <- P.releaseEqgAllowNames, n `notElem` P.childRecordNames ]
      allowRest = [ n | n <- allowTop, n `notElem` walkNames ]
      eAllow    = LLSDMap (Map.fromList [("planted_allow", LLSDInteger 1)])
      -- [N3] an LLSD URI (not a string) under an unknown key: a URL can carry a name
      eUri      = LLSDMap (Map.fromList [("planted_link", LLSDURI ("https://media.example.invalid/" ++ BS8.unpack (nm 22)))])
      -- [N2] REQUEST bodies (our own requests carry names: new folder / item names, calling cards)
      bReqJ     = "{\"folder_name\":\"" <> nm 20 <> "\"}"
      bReqL     = LLSDS.serializeXML (LLSDMap (Map.fromList [("name", str (nm 21)), ("type", LLSDInteger 2)]))
      uReqJ     = "https://cap.example.invalid/reqjson/0"
      uReqL     = "https://cap.example.invalid/reqllsd/0"
      -- [CHILD-REGION] a neighbour region's traffic, wrapped as the viewer wraps it
      -- (LLMessage.ChildRegionCapture.encodeChildRecord's keys)
      childName = head P.childRecordNames
      bin8 k    = LLSDBinary (BS.pack [0, 0, 0, 0, 0, 0, 0, k])
      childRec act pay = LLSDMap (Map.fromList
                    [ ("version", LLSDInteger 1), ("home", bin8 1), ("epoch", bin8 1), ("generation", bin8 1)
                    , ("region", bin8 2), ("ip", LLSDBinary (BS.pack [10, 0, 0, 1])), ("port", LLSDInteger 13001)
                    , ("action", LLSDString act), ("payload", LLSDBinary pay) ])
      nvCh      = "FirstName STRING RW SV " <> nm 23 <> "\nLastName STRING RW SV Bee\0"
      pChAv     = datagram frm (objHdr <> objectDataBlock iChAv 47 nvCh "" (BS.replicate 16 0) fill)
      pChCoarse = datagram frm (med 6 <> B.word8 1 <> B.word8 1 <> B.word8 2 <> B.word8 3 <> B.word16LE 0
                                <> B.word16LE 0 <> B.word8 1 <> bs iChAg)
      agentUpd s = datagram frm (high 4 <> bs iAgent <> bs s <> zeros 82)   -- AgentID, SessionID, the rest
      pChDrop   = datagram frm (med 250 <> bs "name:" <> bs (z (nm 24)))
      envCh     = LLSDMap (Map.fromList [ ("message", LLSDString "EstablishAgentCommunication")
                                        , ("body", LLSDMap (Map.fromList [("planted_child", str (nm 25))])) ])
      recC1     = childRec "recv" pChAv
      recC2     = childRec "recv" pChCoarse
      recC3     = childRec "sent" (agentUpd iSessC)
      recC4     = childRec "recv" pChDrop
      recC5     = childRec "eqg" (LLSDS.serializeBinary envCh)
      -- [GROUP-ID] G6: a neighbour's AgentGroupDataUpdate child event (the release EQ filter drops the event,
      -- so the record is dropped)
      envGrp    = LLSDMap (Map.fromList [ ("message", LLSDString "AgentGroupDataUpdate")
                                        , ("body", LLSDMap (Map.fromList [("GroupData", LLSDArray (V.fromList
                                            [LLSDMap (Map.fromList [("GroupID", uuidV iGrpC), ("GroupName", str (nm 26))])]))])) ])
      recC6     = childRec "eqg" (LLSDS.serializeBinary envGrp)
      -- [EQ-ALLOW] A4: a neighbour's event the dispatcher has no arm for -> the record is dropped
      envNew    = LLSDMap (Map.fromList [ ("message", LLSDString "NewChildEventPlanted")
                                        , ("body", LLSDMap (Map.fromList [("who_ref", uuidV iUnkC)])) ])
      recC7     = childRec "eqg" (LLSDS.serializeBinary envNew)
      -- the legacy child-record name (captures made before the rename) is on the list too: an "open" record
      legacyName = last P.childRecordNames
      recLegacy  = childRec "open" BS.empty
      -- HTTP: a calling card in an inventory fetch (its item name is a person's name), a JSON body, an asset
      -- content type on a non-asset URL, and a real asset fetch (sealed)
      bCard     = LLSDS.serializeXML (LLSDMap (Map.fromList [("folders", LLSDArray (V.fromList
                    [LLSDMap (Map.fromList [("folder_id", uuidV iObj), ("items", LLSDArray (V.fromList
                      [LLSDMap (Map.fromList [ ("item_id", uuidV iTex), ("name", str (nm 9)), ("desc", str "")
                                             , ("type", LLSDInteger 2), ("inv_type", LLSDInteger 2)
                                             , ("permissions", LLSDMap (Map.fromList [("group_id", uuidV iGrpH)])) ])]))])]))]))
      bJson     = "{\"note\":\"" <> nm 10 <> "\"}"
      -- [VOICE-URI] R5 a voice provisioning response (a person-to-person URI can carry an agent id in base64)
      bVoice    = LLSDS.serializeXML (LLSDMap (Map.fromList
                    [ ("voice_server_url", str ("https://voice.example.invalid/" <> nm 29))
                    , ("channel_uri", str ("sip:" <> nm 29 <> "@voice.example.invalid")) ]))
      uVoice    = "https://cap.example.invalid/ProvisionVoiceAccountRequest/0"
      -- [ASSET-ID] AS1 an inventory fetch: a texture item (asset_id an LLSD uuid), a notecard item (asset_id a
      -- UUID STRING), a LINK (type 24: asset_id = its target ITEM id, kept); AS2 an EQ BulkUpdateInventory
      -- item (AssetID); AS3 an upload reply (new_asset); AS4 a landmark fetched by its asset id
      invItem kvs = LLSDMap (Map.fromList kvs)
      bInv      = LLSDS.serializeXML (LLSDMap (Map.fromList [("folders", LLSDArray (V.fromList
                    [LLSDMap (Map.fromList [("folder_id", uuidV iObj), ("items", LLSDArray (V.fromList
                      [ invItem [("asset_id", uuidV iAssA), ("type", LLSDInteger 0), ("inv_type", LLSDInteger 0)]
                      , invItem [("asset_id", str (idText False iAssB)), ("type", LLSDInteger 7), ("inv_type", LLSDInteger 7)]
                      , invItem [("asset_id", uuidV iLinkT), ("type", LLSDInteger 24), ("inv_type", LLSDInteger 18)] ]))])]))]))
      eBulkInv  = LLSDMap (Map.fromList
                    [ ("AgentData", LLSDArray (V.fromList [LLSDMap (Map.fromList [("AgentID", uuidV iAgent)])]))
                    , ("ItemData", LLSDArray (V.fromList [invItem [("AssetID", uuidV iAssC), ("Type", LLSDInteger 7)]])) ])
      bUpl      = LLSDS.serializeXML (invItem [("new_asset", uuidV iNewA)])
      uInv      = "https://cap.example.invalid/FetchInventoryDescendents2/1"
      uUpl      = "https://cap.example.invalid/NewFileAgentInventory/upl1"
      uLm       = "https://cap.example.invalid/ViewerAsset/?landmark_id=" ++ idS iLm
      j2c       = BS.pack [0xFF, 0x4F, 0xFF, 0x51]
      bAsset    = j2c <> nm 11
      bSealed   = j2c <> nm 12
      uCard     = "https://cap.example.invalid/FetchInventoryDescendents2/0"
      uJson     = "https://cap.example.invalid/json/0"
      uBlob     = "https://cap.example.invalid/blob/0"
      uTex      = "https://cap.example.invalid/GetTexture/?texture_id=" ++ BS8.unpack (P.uuidTextLower iTex)
      ctLlsd    = "application/llsd+xml"
      ctJ2c     = "image/x-j2c"
      path      = root </> "plants.nrpcap"
      httpResp u ct b = do rid <- NC.captureHttpReqAlloc "GET" u ""
                           NC.captureHttpResp rid 200 ct b
  removeOutputs path
  setEnv "OPENGIRL_NETCAPTURE_PATH" path
  NC.initCaptureFromEnv
  mapM_ NC.captureUdpRecv [pTpFinish, pTpLocal, pNoLayout, pHover, pObjName, pObjNameT, pGroup, pAvatar, pRegion, pBlob
                            , pBlobT, pObjProps, pGrpMemb, pGrpNotes, pProfile, pCoarseCut]
  NC.captureEqgEvent "ChatterBoxSessionAgentListUpdates" eChat
  NC.captureEqgEvent "GenericMessage" eMatKeys
  NC.captureEqgEvent "ChatterBoxSessionStartReply" eNameArr
  NC.captureEqgEvent "ParcelProperties" eParcel
  NC.captureEqgEvent "AgentGroupDataUpdate" eGroupEq
  NC.captureEqgEvent "LargeGenericMessage" eUnknown
  httpResp uCard ctLlsd bCard
  httpResp uJson "application/json" bJson
  httpResp uBlob ctJ2c bAsset
  httpResp uTex ctJ2c bSealed
  httpResp uVoice ctLlsd bVoice
  httpResp uInv ctLlsd bInv
  NC.captureEqgEvent "BulkUpdateInventory" eBulkInv
  httpResp uUpl ctLlsd bUpl
  httpResp uLm "application/octet-stream" "Landmark version 2\n"
  NC.captureEqgEvent "TeleportLocal" eStableA
  NC.captureEqgEvent "TeleportFailed" eStableB
  NC.captureEqgEvent "CrossedRegion" eUri
  NC.captureEqgEvent "NewSimEventPlanted" eNewEv
  NC.captureEqgEvent "AvatarGroupsReply" eAvGroups
  NC.captureEqgEvent "ObjectAnimation" eProfRef
  mapM_ (\n -> NC.captureEqgEvent n eAllow) allowRest
  mapM_ (NC.captureEqgEvent childName) [recC1, recC2, recC3, recC4, recC5, recC6, recC7]
  NC.captureEqgEvent legacyName recLegacy
  NC.captureUdpSend (agentUpd iSessT)
  _ <- NC.captureHttpReqAlloc "POST" uReqJ bReqJ
  _ <- NC.captureHttpReqAlloc "POST" uReqL bReqL
  NC.closeCaptureSingleton
  files <- readOutputs path
  let capB = head files
      allBytes = BS.concat files
  check "P0 the capture-only writer opened a capture (seal key from the temp LOCALAPPDATA)" (BS.length capB > 32)
  let (hdr, recs) = case P.parseCapture capB of
        Right r -> r
        Left _  -> (BS.empty, [])
  check "P0 the capture parses, header byte 24 = 1 (filtered), seal flag bit0 set"
    (not (null recs) && BS.length hdr >= 26 && BS.index hdr 24 == 1 && odd (BS.index hdr 25))
  let udps = [ p | P.CRUdp _ _ _ p <- recs ]
      udpOf mn = [ udpBodyOf p | p <- udps, msgNumOf p == Just mn ]
      eqgOf n = [ decodeEqg b | P.CREqg _ _ en b <- recs, en == n ]
      reqUrl = Map.fromList [ (rid, u) | P.CRHttpReq _ _ _ rid u _ <- recs ]
      respOf u = [ (ct, b) | P.CRHttpResp _ _ _ rid ct b <- recs, Map.lookup rid reqUrl == Just (BS8.pack u) ]
      reqOf u = [ b | P.CRHttpReq _ _ _ _ u' b <- recs, u' == BS8.pack u ]
      childOf act = [ p | Right (LLSDMap mp) <- eqgOf (BS8.pack childName), Map.lookup "action" mp == Just (LLSDString act)
                        , Just (LLSDBinary p) <- [Map.lookup "payload" mp] ]
      childMsg act mn = [ udpBodyOf p | p <- childOf act, msgNumOf p == Just mn ]
      pfx10 = BS.take 10 (P.standInBytes 0)
      sessIsStandIn b = BS.take 10 (BS.drop 17 b) == pfx10    -- High 4 body: msg number 1, AgentID 16, SessionID
      -- [GROUP-ID] helpers: a stand-in at a fixed body offset; how many stand-ins a body holds; every value
      -- under an LLSD key (at any depth) is a stand-in, and there is at least one
      slotIsStandIn off b = BS.take 10 (BS.drop off b) == pfx10
      countSub pat s = let (_, r) = BS.breakSubstring pat s
                       in if BS.null r then (0 :: Int) else 1 + countSub pat (BS.drop (BS.length pat) r)
      valsUnder k v = case v of
        LLSDMap mp  -> [ x | (k', x) <- Map.toList mp, k' == k ] ++ concatMap (valsUnder k) (Map.elems mp)
        LLSDArray a -> concatMap (valsUnder k) (V.toList a)
        _           -> []
      standInUnder k e = case e of
        Right v -> let xs = valsUnder k v
                   in not (null xs) && all (\x -> pfx10 `BS.isInfixOf` LLSDS.serializeBinary x) xs
        Left _  -> False
      -- [ASSET-ID] the two null-id forms; every value under a key is null (and there is one); the AS1 form:
      -- three asset_id values, both null forms present (each kept its LLSD form), the LINK's target kept
      nullIds = [LLSDUUID (LLUUID (BS.replicate 16 0)), LLSDString "00000000-0000-0000-0000-000000000000"]
      nullUnder k e = case e of
        Right v -> let xs = valsUnder k v in not (null xs) && all (`elem` nullIds) xs
        Left _  -> False
      invOk e = case e of
        Right v -> let xs = valsUnder "asset_id" v
                   in length xs == 3 && all (`elem` xs) nullIds && uuidV iLinkT `elem` xs
        Left _  -> False
      lmReqs = [ u | P.CRHttpReq _ _ _ _ u _ <- recs, "landmark_id=" `BS.isInfixOf` u ]
      lmOk u = "?landmark_id=txt%23" `BS.isInfixOf` u
      childEvOk p = case LLSDS.deserialize p of
        Right (LLSDMap e) -> Map.lookup "message" e == Just (LLSDString "EstablishAgentCommunication")
                             && maybe False (tokened (nm 25) . Right) (Map.lookup "body" e)
        _ -> False
      objUpd = udpOf (P.High 12)
      primRec = [ b | b <- objUpd, iPrim `BS.isInfixOf` b ]
      avRec   = [ b | b <- objUpd, "FirstName" `BS.isInfixOf` b ]
      one xs f = case xs of { [x] -> f x; _ -> False }
      st0 = P.emptyPrivState
      intUdp p = fromMaybe BS.empty (snd (P.filterUdp st0 p))
      intEqg n e = LLSDS.serializeBinary (snd (P.filterEqg st0 n e))
      intHttp ct b = snd (P.filterHttpBody st0 ct b)
      blobRec = udpOf (P.High 13)
      chatOk (Right (LLSDMap mp)) = case Map.lookup "agent_updates" mp of
        Just (LLSDMap au) -> case Map.toList au of
          [(k, LLSDMap inner)] -> take 23 k == standInPfx && Map.lookup "transition" inner == Just (LLSDString "ENTER")
          _                    -> False
        _ -> False
      chatOk _ = False
      -- (label, planted name(s), release-form check on the writer's file, the internal filter's output for the
      -- SAME input (Nothing = no NEG: the internal filter removes it too))
      classes :: [(String, [BS.ByteString], Bool, Maybe BS.ByteString)]
      classes =
        [ ("no-layout datagram (Medium 250): record DROPPED", [nm 0]
          , null (udpOf (P.Medium 250)), Just (intUdp pNoLayout))
        , ("ObjectUpdate hover text: EMPTY (record kept, no token)", [nm 1]
          , one primRec (not . ("txt#" `BS.isInfixOf`)), Just (intUdp pHover))
        , ("object name (ObjectPropertiesFamily Name): TOKENED", [nm 2]
          , one (udpOf (P.Medium 10)) ("txt#" `BS.isInfixOf`), Just (intUdp pObjName))
        , ("group name (AgentDataUpdate GroupName): TOKENED", [nm 3]
          , one (udpOf (P.Low 387)) ("txt#" `BS.isInfixOf`), Just (intUdp pGroup))
        , ("avatar NameValue unknown key (NickName): line REMOVED (allowlist)", [nm 5]
          , one avRec (not . ("NickName" `BS.isInfixOf`)), Just (intUdp pAvatar))
        , ("parcel name (EQ ParcelProperties Name): TOKENED", [nm 6]
          , one (eqgOf "ParcelProperties") (tokened (nm 6)), Just (intEqg "ParcelProperties" eParcel))
        , ("unknown LLSD string (EQ key planted_note): TOKENED", [nm 7]
          , one (eqgOf "LargeGenericMessage") (tokened (nm 7)), Just (intEqg "LargeGenericMessage" eUnknown))
        , ("AgentGroupDataUpdate (EQ, the recorder's own group list): event DROPPED (GROUP-ID; was: GroupName tokened)"
          , [nm 8] ++ idForms iGrpEq
          , null (eqgOf "AgentGroupDataUpdate"), Just (intEqg "AgentGroupDataUpdate" eGroupEq))
        , ("calling-card name (inventory fetch item name, LLSD HTTP): TOKENED", [nm 9]
          , one (respOf uCard) (\(_, b) -> tokened (nm 9) (LLSDS.deserialize b)), Just (intHttp ctLlsd bCard))
        , ("JSON HTTP body: EMPTY", [nm 10]
          , one (respOf uJson) (BS.null . snd), Just (intHttp "application/json" bJson))
        , ("asset content type on a non-asset URL: body EMPTY", [nm 11]
          , one (respOf uBlob) (BS.null . snd), Just (intHttp ctJ2c bAsset))
        , ("asset fetch (GetTexture ?texture_id=): body SEALED, not empty", [nm 12]
          , one (respOf uTex) (\(ct, b) -> "x-bg-sealed=1" `BS.isInfixOf` ct && BS.length b > BS.length bSealed)
          , Just (intHttp ctJ2c bSealed))
        -- [C1] the compressed object update: one record KEPT (the full blob), hover empty then the url token
        , ("compressed object (High 13) hover text: EMPTY, record KEPT", [nm 14]
          , one blobRec (("\0" <> tColor <> "txt#") `BS.isInfixOf`), Just (intUdp pBlob))
        , ("compressed object (High 13) MediaURL: TOKENED", [nm 15]
          , one blobRec ("txt#" `BS.isInfixOf`), Just (intUdp pBlob))
        , ("compressed object (High 13) NameValue NickName: line REMOVED, FirstName stand-in", [nm 16]
          , one blobRec (\b -> not ("NickName" `BS.isInfixOf` b) && "FirstName STRING RW SV Avatar" `BS.isInfixOf` b)
          , Just (intUdp pBlob))
        , ("compressed object (High 13) truncated blob: record DROPPED", [nm 17]
          , length blobRec == 1, Just (intUdp pBlobT))
        -- [L1] a non-string value under a name key
        , ("array of strings under a name key (EQ display_name): TOKENED", [nm 18]
          , one (eqgOf "ChatterBoxSessionStartReply") (tokened (nm 18)), Just (intEqg "ChatterBoxSessionStartReply" eNameArr))
        -- [B1] / [B2]: both filters learn these now (no NEG: see the CacheID / materials scope checks below)
        , ("group-chat participant ids (EQ agent_updates / updates map KEYS): stand-in key, transition kept"
          , idForms iMemb1 ++ idForms iMemb2, one (eqgOf "ChatterBoxSessionAgentListUpdates") chatOk, Nothing)
        , ("estate owner id (RegionHandshake SimOwner): swapped, record KEPT", idForms iEstate
          , one (udpOf (P.Low 148)) (iCache `BS.isInfixOf`), Nothing)
        , ("avatar DisplayName (G4): stand-in (both filters since 00a581cde)", [nm 4]
          , one avRec ("DisplayName STRING RW DS Avatar P" `BS.isInfixOf`), Nothing)
        -- [N1] / [N2] / [N3] (DEVTOOLS NEGCLASS_REVIEW_760018b3f)
        , ("text-only layout cut inside Name (Medium 10): record DROPPED", [nm 19]
          , length (udpOf (P.Medium 10)) == 1, Just (intUdp pObjNameT))
        , ("JSON REQUEST body: EMPTY", [nm 20]
          , one (reqOf uReqJ) BS.null, Just (intHttp "" bReqJ))
        , ("LLSD REQUEST body name: TOKENED", [nm 21]
          , one (reqOf uReqL) (tokened (nm 21) . LLSDS.deserialize), Just (intHttp "" bReqL))
        , ("LLSD URI under an unknown key (EQ planted_link): TOKENED", [nm 22]
          , one (eqgOf "CrossedRegion") (tokened (nm 22)), Just (intEqg "CrossedRegion" eUri))
        -- [CHILD-REGION] C1-C5 (NEG: the EQ filter alone = the pre-fix path) + the top-level SessionID
        , ("child record (neighbour ObjectUpdate): avatar FirstName -> stand-in, record KEPT", [nm 23]
          , one (childMsg "recv" (P.High 12)) ("FirstName STRING RW SV Avatar" `BS.isInfixOf`)
          , Just (intEqg childName recC1))
        , ("child record (neighbour CoarseLocationUpdate): unlearned agent id -> stand-in", idForms iChAg
          , one (childMsg "recv" (P.Medium 6)) (pfx10 `BS.isInfixOf`), Just (intEqg childName recC2))
        , ("child record (AgentUpdate send): SessionID -> stand-in", idForms iSessC
          , one (childMsg "sent" (P.High 4)) sessIsStandIn, Just (intEqg childName recC3))
        , ("child record carrying a type the UDP filter drops (Medium 250): record DROPPED", [nm 24]
          , null (childMsg "recv" (P.Medium 250)), Just (intEqg childName recC4))
        , ("child record (child event, unknown key planted_child): TOKENED", [nm 25]
          , one (childOf "eqg") childEvOk, Just (intEqg childName recC5))
        , ("SessionID (top-level AgentUpdate send): stand-in (both filters learn it)", idForms iSessT
          , one (udpOf (P.High 4)) sessIsStandIn, Nothing)
        -- [GROUP-ID] G1-G6 (NEG: the internal filter = the pre-fix path keeps the group id clear)
        , ("G1 ObjectProperties (Medium 9) GroupID: stand-in in the slot, record KEPT", idForms iGrp9
          , one (udpOf (P.Medium 9)) (slotIsStandIn 51), Just (intUdp pObjProps))
        , ("G2 ObjectPropertiesFamily (Medium 10) GroupID: stand-in in the slot", idForms iGrpF
          , one (udpOf (P.Medium 10)) (slotIsStandIn 38), Just (intUdp pObjName))
        , ("G3 AgentDataUpdate ActiveGroupID: stand-in (AgentID + ActiveGroupID = 2 stand-ins)", idForms iGrpAD
          , one (udpOf (P.Low 387)) ((>= 2) . countSub pfx10), Just (intUdp pGroup))
        , ("G4 EQ ParcelProperties GroupID: stand-in", idForms iGrpP
          , one (eqgOf "ParcelProperties") (standInUnder "GroupID"), Just (intEqg "ParcelProperties" eParcel))
        , ("G5 inventory item permissions group_id (LLSD HTTP): stand-in", idForms iGrpH
          , one (respOf uCard) (\(_, b) -> standInUnder "group_id" (LLSDS.deserialize b)), Just (intHttp ctLlsd bCard))
        , ("G6 child record (neighbour AgentGroupDataUpdate event): record DROPPED", [nm 26] ++ idForms iGrpC
          , length (childOf "eqg") == 1, Just (intEqg childName recC6))
        -- [GROUP-ID M1] (NEG: the internal filter keeps both records, group id clear)
        , ("G7 GroupMembersReply (Low 367, a group's member list): record DROPPED", idForms iGrpM
          , null (udpOf (P.Low 367)), Just (intUdp pGrpMemb))
        , ("G8 GroupNoticesListReply (Low 59, a group's notices list): record DROPPED", idForms iGrpN
          , null (udpOf (P.Low 59)), Just (intUdp pGrpNotes))
        -- [EQ-ALLOW] / [PROFILE-IMAGES] / [FAIL-CLOSED] / [VOICE-URI] 12-20 (NEG: the internal filter keeps it clear)
        , ("A1 EQ event off the allow-list (unknown name, a UUID under an unknown key): event DROPPED"
          , idForms iUnk ++ [nm 27], null (eqgOf "NewSimEventPlanted"), Just (intEqg "NewSimEventPlanted" eNewEv))
        , ("A2 EQ AvatarGroupsReply (a profile's group list, GroupInsigniaID never learned): event DROPPED"
          , idForms iIns ++ [nm 28], null (eqgOf "AvatarGroupsReply"), Just (intEqg "AvatarGroupsReply" eAvGroups))
        , ("A4 child record (child event off the allow-list): record DROPPED (C5 kept, G6 + A4 dropped)", idForms iUnkC
          , length (childOf "eqg") == 1, Just (intEqg childName recC7))
        , ("R2 AvatarPropertiesReply (Low 171, profile + real-life photo ids): record DROPPED", idForms iImg ++ idForms iFlImg
          , null (udpOf (P.Low 171)), Just (intUdp pProfile))
        , ("R4 learn-only layout that does not parse (CoarseLocationUpdate cut short): record DROPPED", idForms iCut
          , null (udpOf (P.Medium 6)), Just (intUdp pCoarseCut))
        , ("R5 voice URIs (LLSD HTTP voice_server_url / channel_uri): TOKENED", [nm 29]
          , one (respOf uVoice) (\(_, b) -> tokened (nm 29) (LLSDS.deserialize b)), Just (intHttp ctLlsd bVoice))
        -- [TP-AGENTID] 12-20 (Duet 147). No internal-filter NEG: both modes learn the AgentID now. The NEG is the
        -- TP1 / TP2 witness below (the same bytes with no layout keep the id clear).
        , ("TP1 TeleportFinish (Low 69), AgentID seen first here: stand-in, seed capability kept, record KEPT"
          , idForms iTpF, one (udpOf (P.Low 69)) (\b -> slotIsStandIn 4 b && tpSeed `BS.isInfixOf` b), Nothing)
        , ("TP2 TeleportLocal (Low 64), AgentID seen first here: stand-in, record KEPT"
          , idForms iTpL, one (udpOf (P.Low 64)) (slotIsStandIn 4), Nothing)
        -- [ASSET-ID] 12-21 (Envy GO 08:5x). NEG each: the internal filter (release-only change = the pre-fix
        -- path) keeps the asset id clear. The strip-off NEG + gate mocks follow the class loop.
        , ("AS1 inventory fetch asset_id (LLSD uuid + UUID string): ZEROED in its form, LINK target kept, record KEPT"
          , idForms iAssA ++ idForms iAssB, one (respOf uInv) (\(_, b) -> invOk (LLSDS.deserialize b))
          , Just (intHttp ctLlsd bInv))
        , ("AS2 EQ BulkUpdateInventory AssetID: ZEROED, event KEPT", idForms iAssC
          , one (eqgOf "BulkUpdateInventory") (nullUnder "AssetID"), Just (intEqg "BulkUpdateInventory" eBulkInv))
        , ("AS3 upload reply new_asset (LLSD HTTP): ZEROED", idForms iNewA
          , one (respOf uUpl) (\(_, b) -> nullUnder "new_asset" (LLSDS.deserialize b)), Just (intHttp ctLlsd bUpl))
        , ("AS4 landmark fetch URL (?landmark_id=): value TOKENED (txt%23N), request KEPT", idForms iLm
          , one lmReqs lmOk, Just (BS8.pack (snd (P.filterHttpUrl st0 uLm)))) ]
  forM_ (zip [1 :: Int ..] classes) $ \(k, (lbl, names, formOk, mInt)) -> do
    let searched = if neg then fromMaybe allBytes mInt else allBytes
        absent = not (any (`BS.isInfixOf` searched) names)
    check ("P" ++ show k ++ " " ++ lbl) formOk
    check ("P" ++ show k ++ "   name in no output file") absent
    case mInt of
      Nothing -> pure ()
      Just io -> check ("P" ++ show k ++ "   NEG: the same input through the INTERNAL filter keeps it clear (NEG FIRED)")
                       (any (`BS.isInfixOf` io) names)
  -- scope checks (they also show the leak search can see an id in these records)
  check "B2s RegionHandshake CacheID (a region id, not a person) is NOT learned: still clear in the writer's file"
    (any (`BS.isInfixOf` allBytes) (idForms iCache))
  check "B1s a UUID map key under another key (materials) is NOT learned: still clear in the writer's file"
    (idText False iMat `BS.isInfixOf` allBytes)
  let stable = [ s | P.CREqg _ _ en b <- recs, en `elem` ["TeleportLocal", "TeleportFailed"]
                   , Right (LLSDMap mp) <- [decodeEqg b], LLSDString s <- Map.elems mp ]
  check "T1 one name planted twice -> the same txt#N token both times"
    (case stable of { [a, b] -> a == b && "txt#" `isPrefixOf` a; _ -> False })
  check "T2 the writer issued tokens (the release walk ran: no txt# anywhere = the internal filter)"
    ("txt#" `BS.isInfixOf` allBytes)
  -- [EQ-ALLOW] A3: every allowed name came through (the plants above + one plant per remaining name + both
  -- child-record names); guards against an allow-list that drops what replay needs
  let missing = [ n | n <- allowTop ++ [childName, legacyName], null (eqgOf (BS8.pack n)) ]
  check ("A3 every allowed EQ event name is KEPT (" ++ show (length allowTop + 2) ++ " names)"
         ++ (if null missing then "" else " -- missing " ++ show missing)) (null missing && not (null allowTop))
  -- [PROFILE-IMAGES] R2s: the dropped profile's AvatarID was LEARNED before the drop, so the later record
  -- that carries it under an unknown key shows a stand-in (learn-first; holds before the fix too: no NEG)
  check "R2s the dropped AvatarPropertiesReply's AvatarID is still swapped in a later record (learn-first)"
    (one (eqgOf "ObjectAnimation") (standInUnder "planted_ref") && not (any (`BS.isInfixOf` allBytes) (idForms iProf)))
  -- [SIDECAR-PATH] SP1: the .meshfetch.jsonl header names the capture's FILE only. The selftest's capture sits in
  -- a folder named capture_release_selftest, so the old header (the full path) carried that folder name.
  let meshB = case drop 2 files of { (m : _) -> m; [] -> BS.empty }
  check "SP1 .meshfetch.jsonl header: \"capture\" is the file name only, no folder in the file"
    ("\"capture\":\"plants.nrpcap\"" `BS.isInfixOf` meshB && not ("capture_release_selftest" `BS.isInfixOf` meshB))
  check "SP1   NEG witness: the old header value (the full path) carries the folder name (NEG FIRED)"
    ("capture_release_selftest" `BS.isInfixOf` BS8.pack path)
  -- [TP-AGENTID] the TP1 / TP2 NEG: the same Info bytes under a no-layout allowed number (Low 73), through the
  -- RELEASE filter from an empty state, keep the first-seen AgentID CLEAR: the pre-fix path, and the leak the
  -- TP rows' "name in no output file" check would have caught (holds in both runs, like SP1's witness)
  let relNoLayout p = fromMaybe BS.empty (snd (P.filterUdpRelease st0 p))
  check "TP1   NEG witness: the same TeleportFinish bytes with no layout keep the AgentID clear (NEG FIRED)"
    (any (`BS.isInfixOf` relNoLayout pTpFinishNL) (idForms iTpF))
  check "TP2   NEG witness: the same TeleportLocal bytes with no layout keep the AgentID clear (NEG FIRED)"
    (any (`BS.isInfixOf` relNoLayout pTpLocalNL) (idForms iTpL))
  -- [ASSET-ID] scope: a LINK's asset_id is its target ITEM id, kept (the search sees ids in this body)
  check "AS1s a LINK's asset_id (type 24, its target item id) is NOT zeroed: still clear in the writer's file"
    (any (`BS.isInfixOf` allBytes) (idForms iLinkT))
  -- [ASSET-ID] strip-off NEG: the SAME release filter with an empty asset-key list (only the zeroing is off)
  -- keeps each id clear UNDER its asset key (the mechanism's witness), and each POS form check FAILS on that
  -- output (the gate mock: a broken zeroing would be caught). Holds in both runs, like the TP witnesses.
  let offInv = snd (P.filterHttpBodyReleaseWith [] st0 ctLlsd bInv)
      offUpl = snd (P.filterHttpBodyReleaseWith [] st0 ctLlsd bUpl)
      offEq  = snd (P.filterEqgReleaseWith [] st0 "BulkUpdateInventory" eBulkInv)
      under k e x = case e of { Right v -> x `elem` valsUnder k v; Left _ -> False }
  check "AS1   strip-off NEG: both asset ids clear under asset_id (NEG FIRED); gate mock: the AS1 check FAILS on it"
    (under "asset_id" (LLSDS.deserialize offInv) (uuidV iAssA)
     && under "asset_id" (LLSDS.deserialize offInv) (str (idText False iAssB))
     && not (invOk (LLSDS.deserialize offInv)))
  check "AS2   strip-off NEG: the AssetID clear under AssetID (NEG FIRED); gate mock: the AS2 check FAILS on it"
    (under "AssetID" (Right offEq) (uuidV iAssC) && not (nullUnder "AssetID" (Right offEq)))
  check "AS3   strip-off NEG: new_asset clear (NEG FIRED); gate mock: the AS3 check FAILS on it"
    (under "new_asset" (LLSDS.deserialize offUpl) (uuidV iNewA) && not (nullUnder "new_asset" (LLSDS.deserialize offUpl)))
  check "AS4   gate mock: the AS4 check FAILS on the pre-fix URL filter's output (the id clear in it)"
    (let u = BS8.pack (snd (P.filterHttpUrl st0 uLm)) in not (lmOk u) && idText False iLm `BS.isInfixOf` u)
  check "AS0 the release filter counts what it zeroes: 2 on the AS1 body (link kept), 0 with the strip off"
    (P.psAssetIdsZeroed (fst (P.filterHttpBodyRelease st0 ctLlsd bInv)) == 2
     && P.psAssetIdsZeroed (fst (P.filterHttpBodyReleaseWith [] st0 ctLlsd bInv)) == 0)
  removeOutputs path

  -- ============================================================
  -- S: synthetic sessions
  -- ============================================================
  sess <- generate (vectorOf nSess (resize 30 genSession))
  leakRef <- newIORef ([] :: [String])
  hdrBad <- newIORef (0 :: Int)
  bakeN <- newIORef (0 :: Int)
  bakeBad <- newIORef (0 :: Int)
  let spath = root </> "sess.nrpcap"
  forM_ (zip [1 :: Int ..] sess) $ \(k, s) -> do
    removeOutputs spath
    setEnv "OPENGIRL_NETCAPTURE_PATH" spath
    NC.initCaptureFromEnv
    forM_ (concatMap (render realView) (sEvents s)) $ \c -> case c of
      CFrame n -> NC.captureFrameMarker n
      CRecv p  -> NC.captureUdpRecv p
      CSend p  -> NC.captureUdpSend p
      CEqg n b -> NC.captureEqgEvent n b
      CHttp url rb st ct body -> do
        rid <- NC.captureHttpReqAlloc "GET" url rb
        NC.captureHttpResp rid st ct body
    NC.closeCaptureSingleton
    fs <- readOutputs spath
    let lk = leaks s (BS.concat fs)
    unless (null lk) $ modifyIORef' leakRef (("session " ++ show k ++ ": " ++ show lk) :)
    case P.parseCapture (head fs) of
      Left _ -> modifyIORef' hdrBad (+ 1)
      Right (h, rs) -> do
        when (BS.length h < 26 || BS.index h 24 /= 1 || even (BS.index h 25)) $ modifyIORef' hdrBad (+ 1)
        let urls = Map.fromList [ (rid, u) | P.CRHttpReq _ _ _ rid u _ <- rs ]
            bakes = [ (ct, b) | P.CRHttpResp _ _ _ rid ct b <- rs
                              , maybe False ("bake.example.invalid" `BS.isInfixOf`) (Map.lookup rid urls) ]
        modifyIORef' bakeN (+ length bakes)
        modifyIORef' bakeBad (+ length [ () | (ct, b) <- bakes
                                            , not ("x-bg-sealed=1" `BS.isInfixOf` ct) || BS.null b ])
  removeOutputs spath
  lks <- readIORef leakRef
  check ("S1 " ++ show nSess ++ " synthetic sessions: no name / chat / IM / agent-id byte in any output file"
         ++ (if null lks then "" else " -- " ++ take 400 (show (reverse lks)))) (null lks && nSess > 0)
  hb <- readIORef hdrBad
  check ("S2 every session capture parses, byte 24 = 1, seal bit0 set (" ++ show hb ++ " bad)") (hb == 0)
  bn <- readIORef bakeN
  bb <- readIORef bakeBad
  check ("S3 every bake body sealed and not empty (" ++ show bn ++ " bodies, " ++ show bb ++ " bad)") (bn > 0 && bb == 0)

  -- ============================================================
  np <- readIORef passed
  fl <- readIORef failed
  let total = np + length fl
  if null fl
    then putStrLn ("CAPTURE-RELEASE-SELFTEST PASS " ++ show np ++ "/" ++ show total) >> exitSuccess
    else do
      putStrLn ("CAPTURE-RELEASE-SELFTEST FAIL " ++ show (length fl) ++ " of " ++ show total
                ++ (if neg then " (NEG run: expected)" else ""))
      exitFailure

