{-# LANGUAGE OverloadedStrings #-}
-- | Shared synthetic-session model for the capture privacy selftests (moved out of
-- app/NetCapPrivacySelftest.hs unchanged by Duet item 77, 2026-12-13, so that the RELEASE-copy
-- selftest (app/NetCapReleaseSelftest.hs) drives the writer with exactly the same sessions).
--
-- A random SYNTHETIC session (no real capture, no real names): see the header of
-- app/NetCapPrivacySelftest.hs for the model, the stand-in contract and the "view" idea.
module NetCapSynth where

import Data.Bits (xor)
import Data.Char (toLower, toUpper)
import Data.List (foldl', nub)
import Data.Word (Word8, Word16, Word32)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as Map
import qualified Data.Vector as V
import Test.QuickCheck

import LLCommon.LLSD (LLSD(..))
import LLCommon.UUID (LLUUID(..))
import qualified LLCommon.LLSDSerialize as LLSDS
import LLMessage.ZeroCoding (zeroCodeEncode)
import qualified Viewer.NetCapPrivacy as P

-- ============================================================
-- Synthetic session model
-- ============================================================

type Id = BS.ByteString   -- 16 bytes

data Agent = Agent
  { agId    :: !Id
  , agFirst :: !BS.ByteString
  , agLast  :: !BS.ByteString
  , agDisp  :: !BS.ByteString   -- display name
  , agTitle :: !BS.ByteString   -- group title
  } deriving Show

-- | UDP framing chosen per datagram (kept when the expected filtered datagram is built).
data Frm = Frm { fFlags :: !Word8, fSeq :: !Word32, fAcks :: ![Word32] } deriving Show

data Ev
  = EFrame !Word32
  | EAmc Frm Id Id BS.ByteString                                -- self, session, filler 36 bytes
  | EChatAgent Frm Agent BS.ByteString BS.ByteString            -- speaker, text, filler(15)
  | EChatObj Frm Id BS.ByteString Id BS.ByteString BS.ByteString -- object, object name, owner, text, filler
  | EChatViewer Frm Id Id BS.ByteString                         -- self, session, text (send)
  | EImIn Frm Agent Id BS.ByteString BS.ByteString BS.ByteString -- from, self, text, bucket, filler(36)
  | EImOut Frm Agent Id Agent BS.ByteString BS.ByteString       -- self agent, session, to, text, filler
  | ENameReq Frm [Id]                                           -- send
  | ENameReply Frm [Agent]
  | EAgentData Frm Agent BS.ByteString BS.ByteString            -- self agent, group name, filler(24)
  | EObjAvatar Frm Agent BS.ByteString                          -- avatar, filler
  | EObjPrim Frm Id Id BS.ByteString BS.ByteString              -- prim, owner, hover text, filler
  | ECoarse Frm [Id]
  | ENoise Frm [Int] [(Id, Bool)] BS.ByteString                 -- picks (resolved later), (id, upper?) list, filler
  | EEqgInvite Agent Id BS.ByteString                           -- from, self, text
  | EEqgDisplay Agent
  | EHttpNames [Agent]
  | EHttpBake Id Id BS.ByteString                               -- agent, texture id, j2c-ish bytes
  deriving Show

data Session = Session
  { sSelf   :: Agent
  , sSess   :: Id
  , sOthers :: [Agent]
  , sEvents :: [Ev]
  } deriving Show

-- ------------------------------------------------------------
-- Generators
-- ------------------------------------------------------------

genId :: Gen Id
genId = BS.pack <$> vectorOf 16 (choose (1, 255))   -- never null, never the stand-in prefix (b9b9b9b9 0000)

genBytes :: Int -> Gen BS.ByteString
genBytes n = BS.pack <$> vectorOf n arbitrary

-- | A marker: "zq" + random lowercase letters. "zq" occurs in no stand-in or fixed string, so a
-- hit in the file is a leak of this marker and nothing else.
genMarker :: Int -> Gen BS.ByteString
genMarker n = do
  k  <- choose (n, n + 6)
  cs <- vectorOf k (elements ['a' .. 'z'])
  pure (BS8.pack ("zq" ++ cs))

genName :: Gen BS.ByteString
genName = do
  m <- genMarker 6
  cap <- arbitrary
  pure (if cap then BS8.cons (toUpper (BS8.head m)) (BS8.tail m) else m)

genAgent :: Gen Agent
genAgent = Agent <$> genId <*> genName <*> genName <*> ((<> " the great") <$> genMarker 6) <*> genMarker 5

genText :: Gen BS.ByteString
genText = do
  ws <- choose (1, 4) >>= \k -> vectorOf k (genMarker 4)
  pure (BS8.intercalate " " ws)

genFrm :: Gen Frm
genFrm = do
  zc  <- arbitrary
  rel <- arbitrary
  na  <- frequency [(2, pure 0), (1, choose (1, 3))]
  sq  <- arbitrary
  acks <- vectorOf na arbitrary
  let fl = (if zc then 0x80 else 0) + (if rel then 0x40 else 0) + (if na > 0 then 0x10 else 0)
  pure (Frm fl sq acks)

genSession :: Gen Session
genSession = do
  self   <- genAgent
  sess   <- genId
  nOther <- choose (1, 5)
  others <- vectorOf nOther genAgent
  objs   <- vectorOf 3 genId
  nEv    <- sized $ \n -> choose (4, 8 + n `div` 2)
  let anyOther = elements others
      someOthers = do { k <- choose (1, length others); take k <$> shuffle others }
      ev = frequency
        [ (4, EChatAgent <$> genFrm <*> anyOther <*> genText <*> genBytes 15)
        , (2, EChatAgent <$> genFrm <*> pure self <*> genText <*> genBytes 15)
        , (2, EChatObj <$> genFrm <*> elements objs <*> genText <*> (agId <$> anyOther) <*> genText <*> genBytes 15)
        , (2, EChatViewer <$> genFrm <*> pure (agId self) <*> pure sess <*> genText)
        , (3, EImIn <$> genFrm <*> anyOther <*> pure (agId self) <*> genText <*> genBucket <*> genBytes 36)
        , (3, EImOut <$> genFrm <*> pure self <*> pure sess <*> anyOther <*> genText <*> genBytes 36)
        , (2, ENameReq <$> genFrm <*> (map agId <$> someOthers))
        , (3, ENameReply <$> genFrm <*> someOthers)
        , (1, EAgentData <$> genFrm <*> pure self <*> genBytes 6 <*> genBytes 24)
        , (3, EObjAvatar <$> genFrm <*> elements (self : others) <*> genBytes 64)
        , (2, EObjPrim <$> genFrm <*> elements objs <*> (agId <$> anyOther) <*> genBytes 5 <*> genBytes 64)
        , (2, ECoarse <$> genFrm <*> (map agId <$> someOthers))
        , (3, ENoise <$> genFrm <*> (choose (1, 3) >>= \k -> vectorOf k arbitrary) <*> pure [] <*> genBytes 20)
        , (2, EEqgInvite <$> anyOther <*> pure (agId self) <*> genText)
        , (2, EEqgDisplay <$> anyOther)
        , (2, EHttpNames <$> someOthers)
        , (2, EHttpBake <$> (agId <$> elements (self : others)) <*> genId <*> genBytes 40)
        ]
  amc  <- EAmc <$> genFrm <*> pure (agId self) <*> pure sess <*> genBytes 36
  evs  <- vectorOf nEv ev
  -- at least one chat and one IM, so the negative control always has something to find
  must <- sequence [ EChatAgent <$> genFrm <*> anyOther <*> genText <*> genBytes 15
                   , EImIn <$> genFrm <*> anyOther <*> pure (agId self) <*> genText <*> genBucket <*> genBytes 36 ]
  body <- shuffle (evs ++ must)
  framed <- addFrames body
  pure (Session self sess others (resolveNoise (amc : framed)))
  where
    genBucket = frequency [(2, pure "\0"), (1, pure ""), (2, genMarker 6)]

addFrames :: [Ev] -> Gen [Ev]
addFrames = go 1
  where
    go _ [] = pure []
    go n (e : es) = do
      f <- frequency [(3, pure False), (1, pure True)]
      rest <- go (if f then n + 1 else n) es
      pure (if f then EFrame n : e : rest else e : rest)

-- ============================================================
-- The stand-in contract: ids learned in order of first appearance
-- ============================================================

xorId :: Id -> Id -> Id
xorId a b = BS.pack (BS.zipWith xor a b)

-- | Agent ids each record teaches, in field order (file order across records). This is the
-- contract the filter's numbering follows; property (b) checks the filter against it byte for byte.
learnOrder :: Ev -> [Id]
learnOrder e = case e of
  EFrame _                 -> []
  -- [SESSION-ID] 12-19: the SessionID beside the AgentID is learned too (AgentData{AgentID, SessionID});
  -- an incoming IM carries a null SessionID, which is never learned
  EAmc _ s ss _            -> [s, ss]
  EChatAgent _ a _ _       -> [agId a, agId a]
  EChatObj _ _ _ o _ _     -> [o]
  EChatViewer _ s ss _     -> [s, ss]
  EImIn _ a s _ _ _        -> [agId a, s, xorId (agId a) s]
  EImOut _ me ss to _ _    -> [agId me, ss, agId to, xorId (agId me) (agId to)]
  ENameReq _ ids           -> ids
  ENameReply _ as          -> map agId as
  EAgentData _ a _ _       -> [agId a]
  EObjAvatar _ a _         -> [agId a]
  EObjPrim _ _ o _ _       -> [o]
  ECoarse _ ids            -> ids
  ENoise {}                -> []
  EEqgInvite a s _         -> [agId a, xorId (agId a) s, s]
  EEqgDisplay a            -> [agId a]
  EHttpNames as            -> map agId as
  EHttpBake a _ _          -> [a]

type StandIns = Map.Map Id Int

standIns :: [Ev] -> StandIns
standIns = foldl' step Map.empty . concatMap learnOrder
  where step m i = if Map.member i m then m else Map.insert i (Map.size m + 1) m

-- | Noise packets carry ids that are already known when they are written (record-time cannot see
-- ahead; see the documented-limit check at the end).
resolveNoise :: [Ev] -> [Ev]
resolveNoise = go []
  where
    go _ [] = []
    go known (e : es) = case e of
      ENoise f picks _ fill ->
        let ks = nub known
            ids = if null ks then [] else [ (ks !! (abs p `mod` length ks), odd p) | p <- picks ]
        in ENoise f picks ids fill : go known es
      _ -> e : go (known ++ learnOrder e) es

-- ============================================================
-- A "view": the identity (what the session really said) or the privacy view (what the file must say)
-- ============================================================

data View = View
  { vId     :: Id -> Id
  , vFirst  :: Agent -> BS.ByteString
  , vLast   :: Agent -> BS.ByteString
  , vFull   :: Agent -> BS.ByteString
  , vUser   :: Agent -> BS.ByteString
  , vDisp   :: Agent -> BS.ByteString
  , vTitle  :: Agent -> BS.ByteString
  , vText   :: BS.ByteString -> BS.ByteString   -- chat / IM text
  , vObjSay :: BS.ByteString -> BS.ByteString   -- name on an object's chat line
  , vPriv   :: Bool
    -- Duet item 77 (release recorder). Identity in realView and privView, so the item-69 model is
    -- unchanged; netcap-release-selftest overrides them with the release filter's rules.
  , vGroup  :: BS.ByteString -> BS.ByteString   -- AgentDataUpdate GroupName field (NUL-terminated)
  , vHover  :: BS.ByteString -> BS.ByteString   -- ObjectUpdate hover Text field (NUL-terminated)
  , vAsset  :: BS.ByteString -> BS.ByteString   -- an asset HTTP body (bake texture)
  }

realView :: View
realView = View
  { vId = id
  , vFirst = agFirst, vLast = agLast
  , vFull = \a -> agFirst a <> " " <> agLast a
  , vUser = \a -> BS8.map toLower (agFirst a <> "." <> agLast a)
  , vDisp = agDisp, vTitle = agTitle
  , vText = id, vObjSay = id, vPriv = False
  , vGroup = id, vHover = id, vAsset = id }

privView :: StandIns -> View
privView m = View
  { vId = \i -> maybe i P.standInBytes (Map.lookup i m)
  , vFirst = \a -> BS8.pack (P.standInFirst (ix a))
  , vLast  = \a -> BS8.pack (P.standInLast (ix a))
  , vFull  = \a -> BS8.pack (P.standInFull (ix a))
  , vUser  = \a -> BS8.pack (P.standInUser (ix a))
  , vDisp  = \a -> BS8.pack (P.standInFull (ix a))
  , vTitle = const ""
  , vText  = const ""
  , vObjSay = const "Object"
  , vPriv = True
  , vGroup = id, vHover = id, vAsset = id }
  where ix a = Map.lookup (agId a) m

-- ============================================================
-- Record builders (our own message layouts, written out by hand)
-- ============================================================

bld :: B.Builder -> BS.ByteString
bld = LBS.toStrict . B.toLazyByteString

v1, v2 :: BS.ByteString -> B.Builder
v1 s = B.word8 (fromIntegral (BS.length s)) <> B.byteString s
v2 s = B.word16LE (fromIntegral (BS.length s)) <> B.byteString s

z :: BS.ByteString -> BS.ByteString   -- NUL-terminated SL string
z s = s <> "\0"

low, med, high :: Int -> B.Builder
low n  = B.word8 0xFF <> B.word8 0xFF <> B.word16BE (fromIntegral n)
med n  = B.word8 0xFF <> B.word8 (fromIntegral n)
high n = B.word8 (fromIntegral n)

datagram :: Frm -> B.Builder -> BS.ByteString
datagram (Frm fl sq acks) body =
  let pkt  = bld (B.word8 fl <> B.word32BE sq <> B.word8 0 <> body)
      enc  = if fl >= 0x80 then zeroCodeEncode pkt else pkt
      tl   = if null acks then BS.empty
             else bld (foldMap B.word32BE acks <> B.word8 (fromIntegral (length acks)))
  in enc <> tl

bs :: BS.ByteString -> B.Builder
bs = B.byteString

-- | Text form of an id, lower or upper case.
idText :: Bool -> Id -> BS.ByteString
idText up i = let t = P.uuidTextLower i in if up then BS8.map toUpper t else t

uuidV :: Id -> LLSD
uuidV = LLSDUUID . LLUUID

str :: BS.ByteString -> LLSD
str = LLSDString . BS8.unpack

-- | What the capture writer is asked to record.
data Call
  = CFrame Word32
  | CRecv BS.ByteString
  | CSend BS.ByteString
  | CEqg String LLSD
  | CHttp String BS.ByteString Word16 BS.ByteString BS.ByteString   -- url, req body, status, ctype, resp body
  deriving Show

render :: View -> Ev -> [Call]
render v e = case e of
  EFrame n -> [CFrame n]
  EAmc f s ss fill ->
    [CRecv (datagram f (low 250 <> bs (vId v s) <> bs (vId v ss) <> bs fill <> v2 "Sim\0"))]
  EChatAgent f a txt fill ->
    [CRecv (datagram f (low 139 <> v1 (z (vFull v a)) <> bs (vId v (agId a)) <> bs (vId v (agId a))
                        <> B.word8 1 <> B.word8 1 <> B.word8 1 <> bs (BS.take 12 fill) <> v2 (z (vText v txt))))]
  EChatObj f o oname owner txt fill ->
    [CRecv (datagram f (low 139 <> v1 (z (vObjSay v oname)) <> bs o <> bs (vId v owner)
                        <> B.word8 2 <> B.word8 1 <> B.word8 1 <> bs (BS.take 12 fill) <> v2 (z (vText v txt))))]
  EChatViewer f s ss txt ->
    [CSend (datagram f (low 80 <> bs (vId v s) <> bs (vId v ss) <> v2 (z (vText v txt)) <> B.word8 1 <> B.word32LE 0))]
  EImIn f a s txt bucket fill ->
    -- Every second one is a stored message (written while we were offline): the Offline mark and a time.
    let stored = odd (BS.head fill) in
    [CRecv (datagram f (low 254 <> bs (vId v (agId a)) <> bs (BS.replicate 16 0)
                        <> B.word8 0 <> bs (vId v s) <> B.word32LE 1 <> bs (BS.take 16 fill) <> bs (BS.take 12 (BS.drop 16 fill))
                        <> B.word8 (if stored then 1 else 0) <> B.word8 0 <> bs (vId v (xorId (agId a) s))
                        <> B.word32LE (if stored then 1766300000 else 0)
                        <> v1 (z (vFull v a)) <> v2 (z (vText v txt)) <> v2 (bucketV bucket)))]
  EImOut f me ss to txt fill ->
    [CSend (datagram f (low 254 <> bs (vId v (agId me)) <> bs (vId v ss)
                        <> B.word8 0 <> bs (vId v (agId to)) <> B.word32LE 1 <> bs (BS.take 16 fill) <> bs (BS.take 12 (BS.drop 16 fill))
                        <> B.word8 0 <> B.word8 0 <> bs (vId v (xorId (agId me) (agId to))) <> B.word32LE 0
                        <> v1 (z (vFull v me)) <> v2 (z (vText v txt)) <> v2 "\0"))]
  ENameReq f ids ->
    [CSend (datagram f (low 235 <> B.word8 (fromIntegral (length ids)) <> foldMap (bs . vId v) ids))]
  ENameReply f as ->
    [CRecv (datagram f (low 236 <> B.word8 (fromIntegral (length as))
                        <> foldMap (\a -> bs (vId v (agId a)) <> v1 (z (vFirst v a)) <> v1 (z (vLast v a))) as))]
  EAgentData f a grp fill ->
    [CRecv (datagram f (low 387 <> bs (vId v (agId a)) <> v1 (z (vFirst v a)) <> v1 (z (vLast v a))
                        <> v1 (z (vTitle v a)) <> bs (BS.take 16 fill) <> bs (BS.take 8 (BS.drop 16 fill))
                        <> v1 (vGroup v (z ("grp" <> BS8.pack (show (BS.unpack grp)))))))]
  EObjAvatar f a fill ->
    -- [G4] DisplayName first, as the sim sends it (sealG2 real recording, 2026-12-19)
    let nv = "DisplayName STRING RW DS " <> vDisp v a
             <> "\nFirstName STRING RW SV " <> vFirst v a <> "\nLastName STRING RW SV " <> vLast v a
             <> "\nTitle STRING RW SV " <> vTitle v a <> "\0"
    in [CRecv (datagram f (high 12 <> bs (BS.take 8 fill) <> B.word16LE 0 <> B.word8 1
                           <> objBlock (vId v (agId a)) 47 nv "" (BS.replicate 16 0) fill))]
  EObjPrim f p owner hover fill ->
    [CRecv (datagram f (high 12 <> bs (BS.take 8 fill) <> B.word16LE 0 <> B.word8 1
                        <> objBlock p 9 "" (vHover v (z ("hover " <> BS8.pack (show (BS.unpack hover))))) (vId v owner) fill))]
  ECoarse f ids ->
    [CRecv (datagram f (med 6 <> B.word8 (fromIntegral (length ids)) <> foldMap (const (bs "\1\2\3")) ids
                        <> B.word16LE 0xFFFF <> B.word16LE 0xFFFF
                        <> B.word8 (fromIntegral (length ids)) <> foldMap (bs . vId v) ids))]
  ENoise f _ ids fill ->
    [CRecv (datagram f (med 250 <> bs fill
                        <> foldMap (\(i, up) -> bs (vId v i) <> bs " id=" <> bs (idText up (vId v i)) <> bs ";") ids))]
  EEqgInvite a s txt ->
    let sid = xorId (agId a) s
        mp = LLSDMap (Map.fromList
               [ ("from_id", uuidV (vId v (agId a))), ("from_name", str (vFull v a)), ("id", uuidV (vId v sid))
               , ("message", str (vText v txt)), ("to_id", uuidV (vId v s)), ("timestamp", LLSDInteger 7) ])
    in [CEqg "ChatterBoxInvitation" (LLSDMap (Map.fromList
         [ ("from_id", uuidV (vId v (agId a))), ("from_name", str (vFull v a))
         , ("instantmessage", LLSDMap (Map.fromList [("message_params", mp)]))
         , ("session_id", uuidV (vId v sid)), ("session_name", str (vFull v a)) ]))]
  EEqgDisplay a ->
    [CEqg "DisplayNameUpdate" (LLSDMap (Map.fromList
       [ ("agent_id", uuidV (vId v (agId a)))
       , ("agent", nameRow a)
       , ("old_display_name", str (vDisp v a)) ]))]
  EHttpNames as ->
    let url = "https://cap.example.invalid/cap/0f1e/?" ++ concat
                [ (if k == 0 then "" else "&") ++ "ids=" ++ BS8.unpack (P.uuidTextLower (vId v (agId a)))
                | (k, a) <- zip [0 :: Int ..] as ]
        body = LLSDS.serializeXML (LLSDMap (Map.fromList
                 [ ("agents", LLSDArray (V.fromList (map nameRow as))), ("bad_ids", LLSDArray V.empty) ]))
    in [CHttp url "" 200 "application/llsd+xml" body]
  EHttpBake a tex blob ->
    let url = "https://bake.example.invalid/texture/" ++ BS8.unpack (P.uuidTextLower (vId v a))
              ++ "/head/" ++ BS8.unpack (P.uuidTextLower tex)
    in [CHttp url "" 200 "image/x-j2c" (vAsset v (BS.pack [0xFF, 0x4F, 0xFF, 0x51] <> blob))]
  where
    bucketV b | vPriv v = if BS.null b then b else if BS.last b == 0 then "\0" else ""
              | otherwise = b
    nameRow a = LLSDMap (Map.fromList
      [ ("id", uuidV (vId v (agId a))), ("display_name", str (vDisp v a))
      , ("legacy_first_name", str (vFirst v a)), ("legacy_last_name", str (vLast v a))
      , ("username", str (vUser v a)) ])
    -- ObjectUpdate ObjectData block in template order (UdpCircuit.parseOneObjectBlockTol)
    objBlock = objectDataBlock

-- | ObjectUpdate ObjectData block in template order (also used by netcap-release-selftest plants).
objectDataBlock :: Id -> Word8 -> BS.ByteString -> BS.ByteString -> Id -> BS.ByteString -> B.Builder
objectDataBlock fullId pcode nv hoverTxt owner fill =
      B.word32LE 1234 <> B.word8 0 <> bs fullId <> B.word32LE 9 <> B.word8 pcode <> B.word8 3 <> B.word8 0
      <> bs (BS.take 12 (BS.drop 8 fill)) <> v1 "" <> B.word32LE 0 <> B.word32LE 0
      <> bs (BS.take 23 (BS.drop 20 fill)) <> v2 "" <> v1 "" <> v2 nv <> v2 ""
      <> v1 hoverTxt <> B.word32LE 0 <> v1 "" <> v1 "" <> v1 ""
      <> bs (BS.replicate 16 0) <> bs owner <> B.word32LE 0 <> B.word8 0 <> B.word32LE 0 <> B.word8 0
      <> bs (BS.replicate 12 0) <> bs (BS.replicate 12 0)

-- ============================================================
-- Normalised records (timestamps, sequence numbers and request ids dropped)
-- ============================================================

data NRec
  = NFrame Word32
  | NUdp Word8 BS.ByteString
  | NReq Word8 BS.ByteString BS.ByteString
  | NResp Word16 BS.ByteString Body
  | NEqg BS.ByteString (Either String LLSD)
  deriving (Eq, Show)

data Body = BRaw BS.ByteString | BLlsd (Either String LLSD) deriving (Eq, Show)

body0 :: BS.ByteString -> BS.ByteString -> Body
body0 ct b = if "llsd" `BS.isInfixOf` ct then BLlsd (LLSDS.deserialize b) else BRaw b

normRec :: P.CapRec -> NRec
normRec r = case r of
  P.CRFrame n _                -> NFrame n
  P.CRUdp t _ _ p              -> NUdp t p
  P.CRHttpReq _ _ m _ u b      -> NReq m u b
  P.CRHttpResp _ _ st _ ct b   -> NResp st ct (body0 ct b)
  P.CREqg _ _ nm b             -> NEqg nm (decodeEqg b)

decodeEqg :: BS.ByteString -> Either String LLSD
decodeEqg b
  | "<?llsd/binary?>" `BS.isPrefixOf` b = LLSDS.deserializeBinary (BS.drop 1 (BS8.dropWhile (/= '\n') b))
  | otherwise = LLSDS.deserializeBinary b

expectedRecs :: [Call] -> [NRec]
expectedRecs = concatMap one
  where
    one c = case c of
      CFrame n -> [NFrame n]
      CRecv p  -> [NUdp 0 p]
      CSend p  -> [NUdp 1 p]
      CEqg n b -> [NEqg (BS8.pack n) (Right b)]
      CHttp url rb st ct b -> [NReq 0 (BS8.pack url) rb, NResp st ct (body0 ct b)]

-- | Request ids in the file pair each response with the request just before it.
reqIdsPair :: [P.CapRec] -> Bool
reqIdsPair rs = and [ q == p | (P.CRHttpReq _ _ _ q _ _, P.CRHttpResp _ _ _ p _ _) <- zip rs (drop 1 rs) ]
             && length [ () | P.CRHttpReq {} <- rs ] == length [ () | P.CRHttpResp {} <- rs ]


-- ============================================================
-- Leak search
-- ============================================================

-- | (a) Everything that must not survive, as byte strings to search for.
secrets :: Session -> [(String, BS.ByteString)]
secrets s =
  concat
    [ [ ("first name", agFirst a), ("last name", agLast a), ("display name", agDisp a)
      , ("group title", agTitle a), ("username", BS8.map toLower (agFirst a <> "." <> agLast a))
      , ("agent id (binary)", agId a), ("agent id (text)", idText False (agId a))
      , ("agent id (TEXT)", idText True (agId a)) ]
    | a <- sSelf s : sOthers s ]
  -- [SESSION-ID] 12-19: a live credential while the session runs; it must not survive in any form
  ++ [ ("session id (binary)", sSess s), ("session id (text)", idText False (sSess s))
     , ("session id (TEXT)", idText True (sSess s)) ]
  ++ concatMap evSecrets (sEvents s)
  where
    evSecrets e = case e of
      EChatAgent _ _ t _      -> [("chat text", t)]
      EChatObj _ _ _ _ t _    -> [("object chat text", t)]
      EChatViewer _ _ _ t     -> [("own chat text", t)]
      EImIn _ a me t b _      -> [("IM text", t), ("IM session id", xorId (agId a) me)]
                                 ++ [ ("IM binary bucket", b) | BS.length b > 2 ]
      EImOut _ me _ to t _    -> [("IM text (sent)", t), ("IM session id", xorId (agId me) (agId to))]
      EEqgInvite a me t       -> [("event-queue IM text", t), ("IM session id", xorId (agId a) me)]
      _                       -> []

leaks :: Session -> BS.ByteString -> [String]
leaks s file = nub [ what | (what, needle) <- secrets s, not (BS.null needle), needle `BS.isInfixOf` file ]
