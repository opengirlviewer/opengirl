{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE BangPatterns #-}
-- One bounded GET per primary capability epoch, then nearest-first POST misses.
-- Only immutable material values leave HTTP workers; publication stays PIN_RENDER.
module Viewer.MaterialCache
  ( MaterialDataCache, newMaterialDataCache, requestMaterials, lookupMaterialData
  , materialDataCacheStats, MaterialEvent(..), drainMaterialEvents
  , resetMaterialFailures, setMaterialRegion
  , parseMaterial, materialRequestBody, decodeMaterialInner, decodeMaterialResponse
  , MaterialJob(..), admitMaterialRequest, finishMaterialRequest, applyMaterialResponse
  , MaterialFailure(..), classifyMaterialFailure, failMaterialRequest, admitMaterialRequestAt
  , materialAttemptsMax, materialBackoffNs, materialRequestCounts
  ) where
import Control.Concurrent (forkIO)
import Control.Concurrent.STM
import Control.Exception (SomeException, try, evaluate, finally, onException, mask)
import Control.Monad (when)
import Data.List (foldl')
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import System.IO.Unsafe (unsafePerformIO)
import System.Environment (lookupEnv)
import Text.Read (readMaybe)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Vector as V
import qualified Viewer.ReplayHttpClient as HC
import qualified Network.HTTP.Client.TLS as TLS
import qualified Network.HTTP.Types.Status as HT
import qualified Codec.Compression.Zlib as Zlib
import System.IO (hFlush, stdout)
import LLCommon.UUID (LLUUID, isNull, uuidFromBytes, uuidFromString, uuidBytes, uuidToString)
import LLCommon.LLSD
import LLCommon.LLSDSerialize (serializeBinary, serializeXML, deserialize, deserializeBinaryConsumedStrict, binaryHeader)
import LLPrimitive.Material (LLMaterial(..), defaultMaterial)
import Viewer.HttpThrottle (HttpThrottle, withHttpSlot, httpRenderMaterialsCaptured)

data CacheEntry = Downloading | Ready !Int !LLMaterial | Failed deriving (Eq)
data GetPhase = GetPending | GetRunning | GetFinished deriving (Eq)
data CacheState = CacheState
  { epoch :: !Int, capability :: !String, getPhase :: !GetPhase
  , entries :: !(Map.Map LLUUID CacheEntry), attempts :: !(Map.Map LLUUID Int)
  , readyOrder :: !(Map.Map Int LLUUID), insertion :: !Int
  , decoded :: !Int, failed :: !Int
  , active :: !Int -- global worker reservations; never reset on epoch change
  , notBefore :: !(Map.Map LLUUID Word64) -- transient POST failure: earliest re-admission (monotonic ns)
  , postedIds :: !Int, attemptsMax :: !Int -- raw per-epoch counts for [MAT-REQUEST]
  }
-- | Why a request failed. Terminal: the same body gets the same answer (404 and the
-- other non-retryable statuses). Transient: 5xx, 408, 429, timeout, transport, decode.
data MaterialFailure = FailTerminal | FailTransient deriving (Eq, Show)
data MaterialEvent = MaterialReady !LLUUID !LLMaterial | MaterialRemoved !LLUUID
                   | MaterialEligibility !LLUUID !Bool !Bool -- eligible, cache owns entry/attempt record
                   | MaterialCompleted -- wake admission even when stats return to the same values
-- No Show instance: capability endpoints are private.
data MaterialJob = MaterialGet !Int !String | MaterialPost !Int !String ![LLUUID]
data MaterialDataCache = MaterialDataCache
  { state :: !(TVar CacheState), manager :: !HC.Manager
  , throttle :: !HttpThrottle, events :: !(TQueue MaterialEvent) }

{-# NOINLINE matCacheCap #-}
matCacheCap :: Int
matCacheCap = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_MAT_CACHE_CAP"
  pure $ case v >>= readMaybe of Just n | n>0 -> n; _ -> 8192

-- [REVIEW-FIX-1 R2-1] Strictness contract for the legacy-material-transport domain
-- (claim: Viewer.LegacyMaterialFrame.service). Readers are the service thread and
-- <=2 fetch workers. No DATA they share may be an unevaluated thunk (program
-- constants such as String literals are out of scope: see the claim):
--   * every TVar write is `$!` and every CacheState field is strict; the Maps are
--     built only with Data.Map.Strict, and their keys/values (LLUUID = strict
--     ByteString, Int, Word64, CacheEntry, LLMaterial: all strict fields) are NF at WHNF;
--   * every event is enqueued with `emit` (`$!`); MaterialEvent's fields are strict
--     over the same NF types, so a drained event is NF;
--   * the cap CAF is forced here, on the creating thread, before any worker exists.
-- There is no modifyTVar here, and `state` is not exported.
{-# INLINE newMaterialDataCache #-}
newMaterialDataCache :: HttpThrottle -> IO MaterialDataCache
newMaterialDataCache t = do
  _ <- evaluate matCacheCap
  tv <- newTVarIO $! CacheState 0 "" GetFinished Map.empty Map.empty Map.empty 0 0 0 0 Map.empty 0 0
  mgr <- TLS.newTlsManager
  q <- newTQueueIO
  evaluate (MaterialDataCache tv mgr t q)

-- Enqueue an event already in NF (see the contract above).
{-# INLINE emit #-}
emit :: MaterialDataCache -> MaterialEvent -> STM ()
emit mdc ev = writeTQueue (events mdc) $! ev

-- PIN_RENDER calls this before draining events. Old HTTP jobs retain their
-- slots until finally, but their old token cannot publish into a new region.
{-# INLINE setMaterialRegion #-}
setMaterialRegion :: MaterialDataCache -> String -> IO Int
setMaterialRegion mdc cap = atomically $ do
  s <- readTVar (state mdc)
  if capability s==cap then pure (epoch s) else do
    oldEvents <- drainSTM (events mdc)
    let oldIds=Set.fromList (Map.keys (entries s) ++ concatMap eventIds oldEvents)
        e=epoch s+1
    writeTVar (state mdc) $! CacheState e cap (if null cap then GetFinished else GetPending)
                            Map.empty Map.empty Map.empty 0 0 0 (active s) Map.empty 0 0
    mapM_ (emit mdc . MaterialRemoved) (Set.toList oldIds)
    pure e
  where eventIds (MaterialReady u _)=[u]
        eventIds (MaterialRemoved u)=[u]
        eventIds (MaterialEligibility u _ _)=[u]
        eventIds MaterialCompleted=[]

-- One GET and <=2 total workers. GET finishes before POST misses begin.
-- Every POST failure consumes one of <=3 attempts. A terminal failure (404) ends
-- them for the epoch; a transient one is admitted again only from its not-before
-- time. The service re-asks every <=25 ms (rich_material_requests' wait), so the
-- time check needs no timer of its own.
{-# INLINE admitMaterialRequest #-}
admitMaterialRequest :: MaterialDataCache -> String -> [LLUUID] -> IO (Maybe MaterialJob)
admitMaterialRequest mdc cap uuids = do
  now <- getMonotonicTimeNSec
  admitMaterialRequestAt mdc now cap uuids

-- | Admission at an explicit monotonic time (ns); the selftest drives the clock.
{-# INLINE admitMaterialRequestAt #-}
admitMaterialRequestAt :: MaterialDataCache -> Word64 -> String -> [LLUUID] -> IO (Maybe MaterialJob)
admitMaterialRequestAt mdc now cap uuids = atomically $ do
  s <- readTVar (state mdc)
  if null cap || capability s/=cap || active s>=2 then pure Nothing else
    case getPhase s of
      GetPending -> do
        writeTVar (state mdc) $! s {getPhase=GetRunning,active=active s+1}
        pure (Just $! MaterialGet (epoch s) cap)
      GetRunning -> pure Nothing
      GetFinished -> do
        let eligible u=not(isNull u) && Map.findWithDefault 0 u (attempts s)<materialAttemptsMax
              && Map.findWithDefault 0 u (notBefore s)<=now
              && case Map.lookup u (entries s) of
                   Nothing -> True; Just Failed -> True; _ -> False
            choose _ 0 _=[]
            choose _ _ []=[]
            choose seen n (u:us)
              | Set.member u seen || not(eligible u)=choose seen n us
              | otherwise=u:choose (Set.insert u seen) (n-1) us
            batch=choose Set.empty (50::Int) uuids
        if null batch then pure Nothing else do
          let att=foldl' (\m u->Map.insertWith (+) u 1 m) (attempts s) batch
          writeTVar (state mdc) $! s
            {entries=foldl' (\m u->Map.insert u Downloading m) (entries s) batch
            ,attempts=att
            ,postedIds=postedIds s+length batch
            ,attemptsMax=foldl' (\m u->max m (Map.findWithDefault 0 u att)) (attemptsMax s) batch
            ,active=active s+1}
          mapM_ (\u->emit mdc (MaterialEligibility u False True)) batch
          pure (Just $! MaterialPost (epoch s) cap batch)

{-# INLINE finishMaterialRequest #-}
finishMaterialRequest :: MaterialDataCache -> MaterialJob -> IO ()
finishMaterialRequest mdc job = atomically $ do
  s <- readTVar (state mdc)
  let isGet=case job of MaterialGet e _ -> e==epoch s; _ -> False
  writeTVar (state mdc) $! s {active=max 0 (active s-1)
                         ,getPhase=if isGet then GetFinished else getPhase s}
  -- A fast empty/failed GET may leave (decoded,failed,active) unchanged between
  -- frame samples. Completion is an event, not an invented material/failure.
  -- Old workers also wake admission when they release a global worker slot.
  emit mdc MaterialCompleted

{-# INLINE requestMaterials #-}
requestMaterials :: MaterialDataCache -> String -> [LLUUID] -> IO Int
requestMaterials mdc cap uuids = mask $ \restore -> do
  _ <- setMaterialRegion mdc cap
  job <- admitMaterialRequest mdc cap uuids
  case job of
    Nothing -> pure 0
    Just j -> do
      _ <- onException (forkIO (finally (restore (fetchMaterialJob mdc j)) (finishMaterialRequest mdc j)))
                       (finishMaterialRequest mdc j)
      pure $ case j of MaterialGet _ _ -> 0; MaterialPost _ _ xs -> length xs

-- Offline headerless candidate from Root3368. The measured response profile
-- motivates testing this; it does NOT establish server acceptance of a POST.
{-# INLINE materialRequestBody #-}
materialRequestBody :: [LLUUID] -> BS.ByteString
materialRequestBody ids = serializeXML $ LLSDMap $ Map.singleton "Zipped" $
  LLSDBinary $ LBS.toStrict $ Zlib.compress $ LBS.fromStrict $
    BS.drop (BS.length binaryHeader) $
      serializeBinary (LLSDArray (V.fromList (map (LLSDBinary . uuidBytes) ids)))

fetchMaterialJob :: MaterialDataCache -> MaterialJob -> IO ()
fetchMaterialJob mdc job = do
  let (e,cap,method,ids)=case job of
        MaterialGet n c -> (n,c,"GET",[])
        MaterialPost n c xs -> (n,c,"POST",xs)
      body=if method=="GET" then BS.empty else materialRequestBody ids
      headers=if method=="GET" then [("Accept","application/llsd+xml")]
              else [("Content-Type","application/llsd+xml"),("Accept","application/llsd+xml")]
  -- Raw per-epoch counts, cumulative incl. this job: on a 404 every id is posted once
  -- (postedIds == uniqueIds, attemptsMax 1). NA = the epoch moved on.
  counts <- materialRequestCounts mdc e
  putStrLn $ "[MAT-REQUEST] epoch="++show e++" method="++show method++" ids="++show(length ids)
    ++maybe " uniqueIds=NA postedIds=NA attemptsMax=NA"
         (\(uq,po,mx)->" uniqueIds="++show uq++" postedIds="++show po++" attemptsMax="++show mx) counts
  hFlush stdout
  result <- try $ do
    base <- HC.parseRequest cap
    let req=base {HC.method=method,HC.requestBody=HC.RequestBodyBS body,
                  HC.requestHeaders=headers,HC.responseTimeout=HC.responseTimeoutMicro(15*1000000)}
    resp <- withHttpSlot (throttle mdc) httpRenderMaterialsCaptured req (manager mdc)
    let code=HT.statusCode(HC.responseStatus resp)
    if code<200 || code>=300 then pure (Left (Just code,"HTTP "++show code))
    else either (\why->Left (Nothing,why)) Right
           <$> decodeMaterialResponse (LBS.toStrict(HC.responseBody resp))
  case result of
    Left ex -> let _=ex :: SomeException in failCurrent FailTransient "transport/decode exception" e ids
    Right (Left (code,why)) -> failCurrent (classifyMaterialFailure code) why e ids
    Right (Right definitions) -> do
      accepted <- applyMaterialResponse mdc e ids definitions
      putStrLn $ "[MAT-RESPONSE] epoch="++show e++" method="++show method
        ++" answered="++show(length definitions)++" decoded="++show(length[m|(_,Just m)<-definitions])
        ++" accepted-current-epoch="++show accepted
      hFlush stdout
  where
    failCurrent cls why e ids=do
      now <- getMonotonicTimeNSec
      _ <- failMaterialRequest mdc e ids cls now
      putStrLn $ "[MAT FAIL] epoch="++show e++" "++why++" class="++className cls
      hFlush stdout
    className FailTerminal="terminal"
    className FailTransient="transient"

-- | Attempts per POST id per epoch.
{-# INLINE materialAttemptsMax #-}
materialAttemptsMax :: Int
materialAttemptsMax = 3

-- | Wait after the n-th failed attempt of an id: 2 s, then 4 s (the third ends it).
{-# INLINE materialBackoffNs #-}
materialBackoffNs :: Int -> Word64
materialBackoffNs n = 2000000000 * (2 :: Word64) ^ max 0 (min 4 (n - 1))

-- | Nothing = no usable status (timeout, transport, decode).
{-# INLINE classifyMaterialFailure #-}
classifyMaterialFailure :: Maybe Int -> MaterialFailure
classifyMaterialFailure Nothing = FailTransient
classifyMaterialFailure (Just c)
  | c >= 500 || c == 408 || c == 429 = FailTransient
  | otherwise = FailTerminal

-- | FAILURE PATH ONLY (the success path is applyMaterialResponse, unchanged). A failed
-- POST marks its still-Downloading ids Failed. Terminal: their attempts jump to the
-- bound, so no id is admitted again this epoch (one POST per id on a 404). Transient:
-- an id keeps its attempt count and is admitted again only from now + backoff.
{-# INLINE failMaterialRequest #-}
failMaterialRequest :: MaterialDataCache -> Int -> [LLUUID] -> MaterialFailure -> Word64 -> IO Bool
failMaterialRequest mdc e requested cls now = atomically $ do
  s <- readTVar (state mdc)
  if epoch s/=e then pure False else do
    let missing=[u|u<-requested,Map.lookup u (entries s)==Just Downloading]
        att=case cls of
          FailTerminal -> foldl' (\m u->Map.insert u materialAttemptsMax m) (attempts s) missing
          FailTransient -> attempts s
        nb=case cls of
          FailTerminal -> notBefore s
          FailTransient -> foldl' (\m u->Map.insert u (now+materialBackoffNs (Map.findWithDefault 1 u att)) m)
                                  (notBefore s) missing
    writeTVar (state mdc) $! s
      {entries=foldl' (\m u->Map.insert u Failed m) (entries s) missing
      ,attempts=att,notBefore=nb,failed=failed s+length missing}
    mapM_ (\u->emit mdc
      (MaterialEligibility u (Map.findWithDefault 0 u att<materialAttemptsMax) True)) missing
    pure True

-- | Raw per-epoch POST counts (unique ids, ids posted, highest attempt admitted), or
-- Nothing when epoch e is no longer current. An evicted id keeps its membership.
{-# INLINE materialRequestCounts #-}
materialRequestCounts :: MaterialDataCache -> Int -> IO (Maybe (Int,Int,Int))
materialRequestCounts mdc e = atomically $ do
  s <- readTVar (state mdc)
  pure $ if epoch s/=e then Nothing else Just (Map.size (attempts s), postedIds s, attemptsMax s)

-- Publish a forced material batch atomically. Invalid fields stay answered but
-- undecoded. The selftest exercises this exact boundary without HTTP calls.
{-# INLINE applyMaterialResponse #-}
applyMaterialResponse :: MaterialDataCache -> Int -> [LLUUID] -> [(LLUUID,Maybe LLMaterial)] -> IO Bool
applyMaterialResponse mdc e requested definitions = atomically $ do
  s <- readTVar (state mdc)
  if epoch s/=e then pure False else do
    s1 <- foldInsert s [(u,m)|(u,Just m)<-definitions]
    let missing=[u|u<-requested,Map.lookup u (entries s1)==Just Downloading]
    writeTVar (state mdc) $! s1
      {entries=foldl' (\m u->Map.insert u Failed m) (entries s1) missing
      ,failed=failed s1+length missing}
    mapM_ (\u->emit mdc
      (MaterialEligibility u (Map.findWithDefault 0 u (attempts s1)<3) True)) missing
    pure True
  where
    foldInsert s []=pure s
    foldInsert s ((u,m):rest)=do
      let seqNo=insertion s+1
          prior=case Map.lookup u (entries s) of
            Just (Ready old _) -> Map.delete old (readyOrder s); _ -> readyOrder s
          (order,gone)=trim (Map.insert seqNo u prior) []
          trim xs ys | Map.size xs<=matCacheCap=(xs,ys)
                     | otherwise=case Map.minViewWithKey xs of
                         Nothing -> (xs,ys); Just((_,v),more)->trim more(v:ys)
          -- [REVIEW-FIX-1 R1-3] An eviction is not a failed attempt: a definition still in use
          -- is re-requested, and without a fresh budget its third eviction would leave the face
          -- without its material for the rest of the region. Records keep their membership.
          -- Loop bound: re-fetch RATE <= 2 workers x 50 ids per batch through HttpThrottle;
          -- TOTAL is bounded unless in-use definitions exceed matCacheCap (8192), then it churns:
          -- memory/lanes/lane-MAT_TICKET_MATCACHE_CHURN_2026-10-27.md (TestVenue peak 4377).
          next=s {entries=foldr Map.delete (Map.insert u (Ready seqNo m) (entries s)) gone
                 ,attempts=foldr (Map.adjust (const 0)) (attempts s) gone
                 ,readyOrder=order,insertion=seqNo,decoded=decoded s+1}
      emit mdc (MaterialReady u m)
      emit mdc (MaterialEligibility u False True)
      mapM_ (emit mdc . MaterialRemoved) gone
      mapM_ (\v->emit mdc
        (MaterialEligibility v (Map.findWithDefault 0 v (attempts next)<3) (Map.member v (attempts next)))) gone
      foldInsert next rest

{-# INLINE drainMaterialEvents #-}
drainMaterialEvents :: MaterialDataCache -> IO [MaterialEvent]
drainMaterialEvents mdc=atomically(drainSTM(events mdc))
drainSTM :: TQueue a -> STM [a]
drainSTM q=go [] where
  go xs=do v<-tryReadTQueue q;case v of Nothing->pure(reverse xs);Just x->go(x:xs)

{-# INLINE lookupMaterialData #-}
lookupMaterialData :: MaterialDataCache -> LLUUID -> IO (Maybe LLMaterial)
lookupMaterialData mdc u=atomically $ do
  s<-readTVar(state mdc)
  pure $ case Map.lookup u(entries s) of Just(Ready _ m)->Just m;_->Nothing

{-# INLINE materialDataCacheStats #-}
materialDataCacheStats :: MaterialDataCache -> IO (Int,Int,Int)
materialDataCacheStats mdc=atomically $ do
  s<-readTVar(state mdc);pure(decoded s,failed s,active s)

-- Compatibility API; region transitions MUST use setMaterialRegion.
{-# INLINE resetMaterialFailures #-}
resetMaterialFailures :: MaterialDataCache -> IO ()
resetMaterialFailures mdc=atomically $ do
  s<-readTVar(state mdc)
  let failedIds=[u|u<-Map.keys(attempts s),case Map.lookup u(entries s)of
                    Nothing->True;Just Failed->True;_->False]
  writeTVar (state mdc) $! s {entries=Map.filter (/=Failed)(entries s),attempts=Map.empty,notBefore=Map.empty}
  mapM_ (\u->emit mdc (MaterialEligibility u True False)) failedIds

{-# INLINE decodeMaterialResponse #-}
decodeMaterialResponse :: BS.ByteString -> IO (Either String [(LLUUID,Maybe LLMaterial)])
decodeMaterialResponse body = case deserialize body of
  Left _ -> pure(Left "outer LLSD")
  Right (LLSDMap m) | Just(LLSDBinary zipped)<-Map.lookup "Zipped" m -> do
    raw<-tryDecompress zipped
    pure $ raw >>= decodeMaterialInner >>= materialDefinitions
  Right value -> pure (materialDefinitions value)

materialDefinitions :: LLSD -> Either String [(LLUUID,Maybe LLMaterial)]
materialDefinitions (LLSDArray values)=mapM one(V.toList values)
  where
    one (LLSDMap m)=do
      u<-case Map.lookup "ID" m of
        Just(LLSDUUID v)->Right v
        Just(LLSDBinary b)->maybe(Left "material ID bytes")Right(uuidFromBytes b)
        _->Left "material ID absent"
      pure(u,Map.lookup "Material" m >>= parseMaterial)
    one _=Left "material entry shape"
materialDefinitions (LLSDMap m)=mapM one(Map.toList m)
  where one(k,v)=do u<-maybe(Left "material map ID")Right(uuidFromString k);pure(u,parseMaterial v)
materialDefinitions _=Left "material response shape"

-- | RenderMaterials protocol context supplies the format; do not change the
-- global headerless-notation default. Both owner captures on 2026-10-09 carry
-- raw 5b000000005d (an empty binary array), not a notation/header variant.
-- Exact consumption rejects truncated values and appended junk. Empty arrays
-- decode successfully but supply ZERO definitions; callers keep IDs unfound.
{-# INLINE decodeMaterialInner #-}
decodeMaterialInner :: BS.ByteString -> Either String LLSD
decodeMaterialInner bytes = do
  let payload = case BS.stripPrefix binaryHeader bytes of
        Just raw -> raw
        Nothing -> case BS.stripPrefix "<? LLSD/Binary ?>\n" bytes of
          Just raw -> raw
          Nothing -> bytes
  (value, consumed) <- deserializeBinaryConsumedStrict payload
  if consumed /= BS.length payload
    then Left "RenderMaterials binary LLSD has trailing bytes"
    else case value of
      LLSDArray _ -> Right value
      LLSDMap _ -> Right value
      _ -> Left "RenderMaterials binary LLSD must be an array or map"

-- | [MAT-INFLATE-CAP] Largest inflated RenderMaterials payload we accept.
-- A material entry is a few hundred bytes; a region's whole reply is far
-- under this.
maxMaterialInflateBytes :: Int
maxMaterialInflateBytes = 16 * 1024 * 1024

-- | Try to zlib decompress in IO, catching errors from lazy decompression.
-- Reads at most cap+1 inflated bytes; more than the cap is refused.
tryDecompress :: BS.ByteString -> IO (Either String BS.ByteString)
tryDecompress bs = do
  let capped = LBS.take (fromIntegral maxMaterialInflateBytes + 1)
                        (Zlib.decompress (LBS.fromStrict bs))
  result <- try (evaluate (LBS.toStrict capped))
  case result of
    Left e  -> pure (Left (take 200 (show (e :: SomeException))))
    Right d
      | BS.length d > maxMaterialInflateBytes ->
          pure (Left "RenderMaterials zipped payload inflates past cap")
      | otherwise -> pure (Right d)

-- | Decode authored values. Integer transforms are wire units /10000.
-- Strict ranges prevent a malformed reply from masquerading as decoded coverage.
{-# INLINE parseMaterial #-}
parseMaterial :: LLSD -> Maybe LLMaterial
parseMaterial (LLSDMap m) = do
  normal <- getUUID "NormMap"
  spec <- getUUID "SpecMap"
  nx <- scalar "NormOffsetX"; ny <- scalar "NormOffsetY"
  ns <- scalar "NormRepeatX"; nt <- scalar "NormRepeatY"; nr <- scalar "NormRotation"
  sx <- scalar "SpecOffsetX"; sy <- scalar "SpecOffsetY"
  ss <- scalar "SpecRepeatX"; st <- scalar "SpecRepeatY"; sr <- scalar "SpecRotation"
  color <- Map.lookup "SpecColor" m
  (r,g,b,a) <- case color of
    LLSDArray v | V.length v == 4 ->
      (,,,) <$> byte (v V.! 0) <*> byte (v V.! 1)
            <*> byte (v V.! 2) <*> byte (v V.! 3)
    _ -> Nothing
  ex <- fieldByte "SpecExp"; en <- fieldByte "EnvIntensity"
  mode <- fieldByte "DiffuseAlphaMode"; cut <- fieldByte "AlphaMaskCutoff"
  if mode > 3 then Nothing else Just $ defaultMaterial
    { matNormalID=normal, matSpecularID=spec
    , matNormalOffsetX=nx, matNormalOffsetY=ny
    , matNormalRepeatX=ns, matNormalRepeatY=nt, matNormalRotation=nr
    , matSpecularOffsetX=sx, matSpecularOffsetY=sy
    , matSpecularRepeatX=ss, matSpecularRepeatY=st, matSpecularRotation=sr
    , matSpecularColorR=r, matSpecularColorG=g, matSpecularColorB=b, matSpecularColorA=a
    , matSpecularExponent=ex, matEnvIntensity=en
    , matDiffuseAlphaMode=mode, matAlphaMaskCutoff=cut }
  where
    getUUID k = case Map.lookup k m of
      Just (LLSDUUID u) -> Just u
      Just (LLSDBinary b) | BS.length b == 16 -> uuidFromBytes b
      _ -> Nothing
    scalar k = do
      x <- case Map.lookup k m of
        Just (LLSDInteger i) -> Just (fromIntegral i / 10000)
        Just (LLSDReal r) -> Just (realToFrac r)
        _ -> Nothing
      if isNaN x || isInfinite x then Nothing else Just x
    byte (LLSDInteger i) | i >= 0 && i <= 255 = Just (fromIntegral i)
    byte _ = Nothing
    fieldByte k = Map.lookup k m >>= byte
parseMaterial _ = Nothing
