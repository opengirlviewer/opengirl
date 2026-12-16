{-# LANGUAGE OverloadedStrings #-}
module Main where
import qualified OpenGirl.Env
import Control.Exception (SomeException, try, finally)
import System.Environment (getArgs, setEnv, unsetEnv)
import Data.Maybe (isNothing)
import qualified Viewer.MaterialReplay as MR
import qualified Viewer.NetworkReplay as NR
import System.Directory (doesPathExist)
import qualified Viewer.NetworkCapture as NC
import qualified Viewer.ReplayHttpClient as HC
import Viewer.HttpThrottle (captureGenericRequest, captureMaterialRequest, newHttpThrottle)
import Control.Monad (unless, forM_)
import Data.Either (isLeft)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as M
import qualified Data.Vector as V
import qualified Codec.Compression.Zlib as Z
import LLCommon.LLSD
import LLCommon.LLSDSerialize (deserialize, serializeBinary, binaryHeader)
import LLCommon.UUID (uuidFromString,uuidBytes,uuidToString,uuidFromBytes,isNull,nullUUID)
import LLPrimitive.Material
import Viewer.MaterialCache

main :: IO ()
main = do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  let Just mid=uuidFromString "0ea3bab5-e7aa-35a4-09c4-fc80dde34be4"
      Just normal=uuidFromString "98e9befe-4d28-d1cf-b157-8083cc092114"
      fields=M.fromList
        ([("NormMap",LLSDBinary(uuidBytes normal)),("SpecMap",LLSDUUID normal),
          ("SpecColor",LLSDArray(V.fromList(map LLSDInteger [75,12,230,255]))),
          ("SpecExp",LLSDInteger 80),("EnvIntensity",LLSDInteger 0),
          ("DiffuseAlphaMode",LLSDInteger 2),("AlphaMaskCutoff",LLSDInteger 137)]
         ++[(k,LLSDInteger x)|(k,x)<-
          [("NormOffsetX",1250),("NormOffsetY",-2500),("NormRepeatX",20000),
           ("NormRepeatY",9990),("NormRotation",7000),
           ("SpecOffsetX",0),("SpecOffsetY",0),("SpecRepeatX",10000),
           ("SpecRepeatY",10000),("SpecRotation",0)]])
      check name ok=unless ok(fail name)
  case parseMaterial(LLSDMap fields) of
    Nothing->fail "authored material rejected"
    Just m->do
      check "binary/uuid texture IDs" (matNormalID m==normal && matSpecularID m==normal)
      check "wire integer units" (matNormalOffsetX m==0.125 && matNormalOffsetY m==(-0.25)
           && matNormalRepeatX m==2 && abs(matNormalRepeatY m-0.999)<0.000001)
      check "authored RGBA/gloss/environment" (matSpecularColorR m==75
           && matSpecularColorG m==12 && matSpecularColorB m==230 && matSpecularExponent m==80
           && matEnvIntensity m==0 && matDiffuseAlphaMode m==2 && matAlphaMaskCutoff m==137)
  let noMaps=M.insert "NormMap" (LLSDUUID nullUUID) (M.insert "SpecMap" (LLSDUUID nullUUID) fields)
  case parseMaterial(LLSDMap noMaps) of
    Just m->check "alpha/color-only material retained" (matIsEmpty m && matDiffuseAlphaMode m==2 && matSpecularColorR m==75)
    Nothing->fail "maps-null must not discard other authored fields"
  check "missing ID must not decode" (parseMaterial(LLSDMap(M.delete "NormMap" fields))==Nothing)
  check "bad alpha mode rejected" (parseMaterial(LLSDMap(M.insert "DiffuseAlphaMode" (LLSDInteger 4) fields))==Nothing)
  -- Independent literal byte vector: count/tag/length/UUID byte order are not
  -- reconstructed using serializeBinary or the candidate's inner decoder.
  let materialBytes ids = case deserialize (materialRequestBody ids) of
        Right (LLSDMap outer) -> case M.lookup "Zipped" outer of
          Just (LLSDBinary zipped) -> pure (LBS.toStrict (Z.decompress (LBS.fromStrict zipped)))
          _ -> fail "request Zipped envelope"
        _ -> fail "request XML envelope"
      literalMid = BS.pack [0x0e,0xa3,0xba,0xb5,0xe7,0xaa,0x35,0xa4,
                            0x09,0xc4,0xfc,0x80,0xdd,0xe3,0x4b,0xe4]
      literalNormal = BS.pack [0x98,0xe9,0xbe,0xfe,0x4d,0x28,0xd1,0xcf,
                               0xb1,0x57,0x80,0x83,0xcc,0x09,0x21,0x14]
      idNode rawId = BS.append (BS.pack [0x62,0,0,0,16]) rawId
      pairVector = BS.concat [BS.pack [0x5b,0,0,0,2],idNode literalMid,
                              idNode literalNormal,BS.singleton 0x5d]
  requestOne <- materialBytes [mid]
  let oneVector=BS.concat [BS.pack [0x5b,0,0,0,1],idNode literalMid,BS.singleton 0x5d]
  check "headerless one-ID wire bytes" (requestOne==oneVector)
  check "header-prefix planted negative differs" (BS.append binaryHeader requestOne/=oneVector)
  check "UUID-node planted negative differs"
    (BS.concat [BS.pack [0x5b,0,0,0,1,0x75],literalMid,BS.singleton 0x5d]/=oneVector)
  requestPair <- materialBytes [mid,normal]
  requestReverse <- materialBytes [normal,mid]
  check "headerless two-ID wire bytes preserve order" (requestPair==pairVector)
  check "reversed request preserves caller order"
    (requestReverse==BS.concat [BS.pack [0x5b,0,0,0,2],idNode literalNormal,idNode literalMid,BS.singleton 0x5d])
  check "headerless request decoded in binary protocol context"
    (decodeMaterialInner requestOne==Right(LLSDArray(V.singleton(LLSDBinary literalMid))))
  -- Actual captured HTTP body, deduplicated by SHA256:
  -- 20daab26c0e6610cf7824ef9bea2a25f553274e90020559655a959019aa1ec65
  -- 199 identical bodies verified offline: yRM2 C5EF9173 (92, two regions),
  -- owner4K AB41F764 (107, Nightfall only). No URLs/account data in this fixture.
  let capturedOuter=BS.pack [60,108,108,115,100,62,60,109,97,112,62,60,107,101,121,62,90,105,112,112,101,100,60,47,107,101,121,62,60,98,105,110,97,114,121,32,101,110,99,111,100,105,110,103,61,34,98,97,115,101,54,52,34,62,101,78,113,76,90,103,67,67,87,65,65,67,104,81,67,53,60,47,98,105,110,97,114,121,62,60,47,109,97,112,62,60,47,108,108,115,100,62,10]
  inner <- case deserialize capturedOuter of
    Right (LLSDMap envelope) -> case M.lookup "Zipped" envelope of
      Just (LLSDBinary zipped) -> pure (LBS.toStrict (Z.decompress (LBS.fromStrict zipped)))
      _ -> fail "captured Zipped field absent"
    _ -> fail "captured outer response rejected"
  check "actual captured binary bytes" (inner==BS.pack [0x5b,0,0,0,0,0x5d])
  check "old generic dispatch is a discriminating negative control" (isLeft (deserialize inner))
  check "actual response is a valid EMPTY array, not material coverage"
    (decodeMaterialInner inner==Right (LLSDArray V.empty))
  forM_ [0..BS.length inner-1] $ \n ->
    check ("truncated actual binary at byte "++show n) (isLeft(decodeMaterialInner(BS.take n inner)))
  forM_ [BS.snoc inner 0,BS.pack [0x5b,0,0,0,1,0x5d],
         BS.pack [0x5b,0,0,0,0,0x7d],BS.pack [0x5b,255,255,255,255,0x5d],
         "[]","[i1,i2]",BS.pack [0x69,0,0,0,7]] $ \bad ->
    check "malformed/wrong-format/trailing response rejected" (isLeft(decodeMaterialInner bad))
  check "explicit standard binary header retained"
    (decodeMaterialInner (BS.append binaryHeader inner)==Right(LLSDArray V.empty))
  check "explicit legacy binary header retained"
    (decodeMaterialInner (BS.append "<? LLSD/Binary ?>\n" inner)==Right(LLSDArray V.empty))
  check "global headerless notation default unchanged"
    (deserialize "[i1,i2]"==Right(LLSDArray(V.fromList[LLSDInteger 1,LLSDInteger 2])))
  -- Synthetic positive record tests non-empty traversal/field preservation.
  -- This is deliberately NOT called an owner material measurement.
  let record=LLSDMap(M.fromList[("ID",LLSDBinary(uuidBytes mid)),("Material",LLSDMap fields)])
      nonempty=LLSDArray(V.singleton record)
      binary=serializeBinary nonempty
      raw=BS.drop (BS.length binaryHeader) binary
  check "nonempty synthetic binary response" (decodeMaterialInner raw==Right nonempty)
  check "nonempty synthetic headered response" (decodeMaterialInner binary==Right nonempty)
  check "truncated synthetic record rejected" (isLeft(decodeMaterialInner(BS.init raw)))
  -- Delimiter/key controls exercise strict recursion, including nested maps.
  forM_ [BS.pack [123,0,0,0,0,93],
         BS.pack [123,0,0,0,1,120,0,0,0,1,97,49,125],
         BS.pack [91,0,0,0,1,123,0,0,0,0,93,93]] $ \bad ->
    check "bad map delimiter/key/nested delimiter" (isLeft (decodeMaterialInner bad))
  cacheControls mid normal
  fastGetCompletionControls mid
  failureClassControls mid normal
  replayControls capturedOuter
  args <- getArgs
  case args of
    [] -> pure ()
    ["--record-fixture",prefix] -> recordingFixture prefix
      (materialRequestBody [mid,normal]) (materialRequestBody [normal,mid]) capturedOuter
    ["--record-fixture",prefix,"--get-fixture",path] -> do
      recordingFixture prefix (materialRequestBody [mid,normal]) (materialRequestBody [normal,mid]) capturedOuter
      capturedGetControls path
    _ -> fail "usage: rich1-legacy-selftest [--record-fixture NEW_PREFIX [--get-fixture PATH]]"
  putStrLn "RICH1 captured-response dispatch controls PASS; actual distinct bodies=1; definitions=0; truncation/malformed and old-dispatch controls exercised"
  putStrLn "RICH1 legacy wire controls PASS"


-- Calls recording entrypoints directly, NEVER the HTTP transport or a viewer.
recordingFixture :: FilePath -> BS.ByteString -> BS.ByteString -> BS.ByteString -> IO ()
recordingFixture prefix first second capturedOuter = do
  let path=prefix++".nrpcap"
      outputs=[path,path++".idx",path++".meshfetch.jsonl",path++".rendermaterials.jsonl",
               prefix++".request.xml",prefix++".request-reversed.xml"]
  exists <- or <$> mapM doesPathExist outputs
  unless (not exists) (fail "fixture paths must be new")
  setEnv "OPENGIRL_NETCAPTURE_PATH" path
  NC.initCaptureFromEnv
  active <- NC.isCaptureActive
  unless active (fail "fixture recorder not active")
  let cleanup=NC.closeCaptureSingleton >> unsetEnv "OPENGIRL_NETCAPTURE_PATH"
  flip finally cleanup $ do
    base <- HC.parseRequest "https://fixture.invalid/render-materials"
    let post b=base {HC.method="POST", HC.requestHeaders=[("Content-Type","application/llsd+xml")],
                     HC.requestBody=HC.RequestBodyBS b}
        get=base {HC.method="GET",HC.requestHeaders=[],HC.requestBody=HC.RequestBodyBS BS.empty}
        check name ok=unless ok (fail name)
        reject req=do
          r <- try (captureMaterialRequest req) :: IO (Either SomeException NC.HttpReqId)
          check "unexpected material request refused before recording" (isLeft r)
    a <- captureMaterialRequest (post first)
    b <- captureMaterialRequest ((post second){HC.requestBody=HC.RequestBodyLBS(LBS.fromStrict second)})
    -- Deliberately complete in reverse order; reqId must drive pairing.
    NC.captureHttpResp b 403 "text/plain" "fixture-denied"
    NC.captureHttpResp a 200 "application/llsd+xml" capturedOuter
    c <- captureMaterialRequest get
    NC.captureHttpResp c 200 "application/llsd+xml" capturedOuter
    login <- HC.parseRequest "https://fixture.invalid/login"
    d <- captureGenericRequest login {HC.method="POST",
           HC.requestBody=HC.RequestBodyBS "GENERIC_BODY_MUST_NOT_BE_RECORDED"}
    NC.captureHttpResp d 204 "" BS.empty
    e <- captureMaterialRequest (post first) -- orphan represents transport failure
    check "unique allocated request IDs" ([a,b,c,d,e]==[1,2,3,4,5])
    reject ((post first){HC.method="PUT"})
    reject ((post first){HC.requestHeaders=[("Content-Type","application/json")]})
    reject (get {HC.requestBody=HC.RequestBodyBS first})
    BS.writeFile (prefix++".request.xml") first
    BS.writeFile (prefix++".request-reversed.xml") second
  before <- BS.readFile path
  inactive <- NC.captureHttpReqAlloc "POST" "https://fixture.invalid/inactive" first
  NC.captureHttpResp inactive 200 "" first
  after <- BS.readFile path
  unless (inactive==0 && before==after) (fail "inactive capture must be a no-op")
  rawReplayControls path first second capturedOuter
  putStrLn "RICH1 recorder fixture emitted: 5 requests, 4 paired responses, 1 orphan; no network"

-- Real cache admission/publication without starting requestMaterials/forkIO/HTTP.
cacheControls mid missing = do
  t<-newHttpThrottle;c<-newMaterialDataCache t
  e<-setMaterialRegion c "fixture-primary-a"
  Just getJob<-admitMaterialRequest c "fixture-primary-a" [mid]
  again<-admitMaterialRequest c "fixture-primary-a" [mid]
  unless(isNothing again)(fail "GET duplicate admission")
  ok<-applyMaterialResponse c e [] [(mid,Just defaultMaterial)]
  unless ok(fail "GET cache publication")
  finishMaterialRequest c getJob
  ready<-lookupMaterialData c mid
  unless(ready==Just defaultMaterial)(fail "GET data must become Ready")
  readyEvents<-drainMaterialEvents c
  unless([b|MaterialEligibility u b _<-readyEvents,u==mid]==[False])(fail "Ready must leave eligible frontier")
  forM_ [1..3::Int] $ \attempt -> do
    Just job@(MaterialPost token _ ids)<-admitMaterialRequest c "fixture-primary-a" [mid,missing,missing]
    unless(ids==[missing] && token==e)(fail "GET hits excluded/stable dedup")
    reserved<-drainMaterialEvents c
    unless([b|MaterialEligibility u b _<-reserved,u==missing]==[False])(fail "reservation must leave frontier")
    _<-applyMaterialResponse c e ids []
    failedEvents<-drainMaterialEvents c
    unless([b|MaterialEligibility u b _<-failedEvents,u==missing]==[attempt<3])(fail "retry frontier bound")
    finishMaterialRequest c job
  exhausted<-admitMaterialRequest c "fixture-primary-a" [missing]
  unless(isNothing exhausted)(fail "POST retry bound")
  _<-setMaterialRegion c "fixture-primary-b"
  Just lateGet<-admitMaterialRequest c "fixture-primary-b" []
  _<-setMaterialRegion c "fixture-primary-c"
  Just currentGet<-admitMaterialRequest c "fixture-primary-c" []
  stale<-applyMaterialResponse c e [] [(mid,Just defaultMaterial)]
  unless(not stale)(fail "old epoch published")
  (_,_,busy)<-materialDataCacheStats c
  unless(busy==2)(fail "old worker reservation survives epoch switch")
  finishMaterialRequest c lateGet
  duplicate<-admitMaterialRequest c "fixture-primary-c" [mid]
  unless(isNothing duplicate)(fail "old completion must not finish current GET")
  finishMaterialRequest c currentGet
  prior<-lookupMaterialData c mid
  unless(isNothing prior)(fail "old Ready survived epoch")
  ev<-drainMaterialEvents c
  unless(null[u|MaterialReady u _<-ev])(fail "old event survived epoch")
  c2<-newMaterialDataCache t
  e2<-setMaterialRegion c2 "fixture-batch-bounds"
  Just get2<-admitMaterialRequest c2 "fixture-batch-bounds" []
  finishMaterialRequest c2 get2
  let many=[u|i<-[65,64..1],Just u<-[uuidFromBytes(BS.replicate 15 0<>BS.singleton i)]]
  Just j1@(MaterialPost _ _ xs)<-admitMaterialRequest c2 "fixture-batch-bounds" (take 50 many++error "unbounded admission input forced")
  Just j2@(MaterialPost _ _ ys)<-admitMaterialRequest c2 "fixture-batch-bounds" many
  noSlot<-admitMaterialRequest c2 "fixture-batch-bounds" many
  unless(xs==take 50 many && ys==drop 50 many && isNothing noSlot)(fail "stable nearest-first50 / no duplicate inflight / two slots")
  _<-applyMaterialResponse c2 e2 xs [];finishMaterialRequest c2 j1
  _<-applyMaterialResponse c2 e2 ys [];finishMaterialRequest c2 j2
  putStrLn "RICH1 cache controls PASS: GET Ready, POST misses<=3, single GET, global slots and stale-epoch rejection"

replayControls capturedOuter = do
  let url="fixture-material-cap"
      rq=[(10,1,url,"POST-A"),(11,0,url,BS.empty),(12,1,url,BS.empty)]
      rp=[(11,200,"application/llsd+xml",capturedOuter),(10,503,"text/plain","busy"),(12,200,"","unobserved")]
      check why v=unless v(fail why)
  index<-either fail pure(MR.buildExactIndex rq rp)
  let (once,get)=MR.takeExactReply (0,url,BS.empty) index M.empty
      (_,post)=MR.takeExactReply (1,url,"POST-A") index M.empty
      (_,twice)=MR.takeExactReply (0,url,BS.empty) index once
      (_,wrongBody)=MR.takeExactReply (1,url,"POST-B") index M.empty
      (_,wrongMethod)=MR.takeExactReply (1,url,BS.empty) index M.empty
      (_,wrongCap)=MR.takeExactReply (0,"other",BS.empty) index M.empty
  check "exact GET request-id pairing" (get==Just(11,200,"application/llsd+xml",capturedOuter))
  check "POST preserves own status/body" (post==Just(10,503,"text/plain","busy"))
  check "GET once; method/body/cap mismatch; old body not match" (all isNothing [twice,wrongBody,wrongMethod,wrongCap])
  check "duplicate request ID rejected" (isLeft(MR.buildExactIndex (head rq:rq) rp))
  check "duplicate response ID rejected" (isLeft(MR.buildExactIndex rq (head rp:rp)))
  putStrLn "RICH1 exact replay controls PASS: method+URL+body+requestID; no FIFO fallback"

capturedGetControls path = do
  body<-BS.readFile path
  defs<-decodeMaterialResponse body >>= either fail pure
  let mats=[m|(_,Just m)<-defs]
      check why v=unless v(fail why)
  check "actual GET has2073 strictly decoded entries" (length defs==2073 && length mats==2073)
  check "actual map census" (length(filter(not.isNull.matNormalID)mats)==1563 && length(filter(not.isNull.matSpecularID)mats)==1662)
  check "actual alpha census" ([length(filter((==a).matDiffuseAlphaMode)mats)|a<-[0,1,2,3]]==[1421,357,295,0])
  t<-newHttpThrottle;c<-newMaterialDataCache t
  e<-setMaterialRegion c "fixture-blue-moon-primary"
  Just job<-admitMaterialRequest c "fixture-blue-moon-primary" []
  accepted<-applyMaterialResponse c e [] defs
  finishMaterialRequest c job
  check "actual GET accepted current epoch" accepted
  observed<-mapM (lookupMaterialData c . fst) defs
  check "every authored parsed material reaches cache unchanged" (observed==map snd defs)
  ev<-drainMaterialEvents c
  check "2073 cache Ready events; not GPU draw proof" (length[u|MaterialReady u _<-ev]==2073)
  let dest=path++".decoded.tsv"
  exists<-doesPathExist dest
  check "decoded TSV output must be new" (not exists)
  writeFile dest $ unlines
    [concat [uuidToString u,"\t",uuidToString(matNormalID m),"\t",uuidToString(matSpecularID m),"\t",
       show(matDiffuseAlphaMode m),"\t",show(matAlphaMaskCutoff m),"\t",show(matSpecularExponent m),"\t",
       show(matEnvIntensity m),"\t",show[matSpecularColorR m,matSpecularColorG m,matSpecularColorB m,matSpecularColorA m],"\t",
       show[matNormalOffsetX m,matNormalOffsetY m,matNormalRepeatX m,matNormalRepeatY m,matNormalRotation m],"\t",
       show[matSpecularOffsetX m,matSpecularOffsetY m,matSpecularRepeatX m,matSpecularRepeatY m,matSpecularRotation m]]
    |(u,Just m)<-defs]
  putStrLn "RICH1 actual GET2073 cache/field controls PASS; no renderer draw claim"

-- Exercise the compiled NRPCAP reader and actual method-aware lookup, not only
-- a pure index roundtrip. Generic FIFO would return the reverse-order503 here.
rawReplayControls path first second capturedOuter = do
  loaded<-NR.initReplayFromArgs ["--replay-mode","--replay-capture",path,"--replay-headless"]
  unless loaded(fail "raw replay fixture load")
  flip finally NR.closeReplaySingleton $ do
    let url="https://fixture.invalid/render-materials"
        check why v=unless v(fail why)
    get<-NR.lookupReplayMaterialResponse 0 url BS.empty
    post<-NR.lookupReplayMaterialResponse 1 url first
    reversePost<-NR.lookupReplayMaterialResponse 1 url second
    missing<-NR.lookupReplayMaterialResponse 1 url "wrong-body"
    check "raw GET must be request3, not FIFO503" (get==Just(3,200,"application/llsd+xml",capturedOuter))
    check "raw POST request1 matching" (post==Just(1,200,"application/llsd+xml",capturedOuter))
    check "raw POST request2 own error preserved" (reversePost==Just(2,403,"text/plain","fixture-denied"))
    check "raw exact miss has no fallback" (isNothing missing)
    exhausted<-NR.lookupReplayMaterialResponse 1 url first
    check "orphan request5 supplies no canned response" (isNothing exhausted)
  putStrLn "RICH1 compiled NRPCAP method/body/requestID controls PASS (no viewer)"

-- Failure classes at the admission boundary (ENVY_TICKET_MAT_RETRY_NO_BACKOFF_2026-10-28):
-- a 404 is terminal (one POST per id); a 503 is admitted again only from its not-before
-- time; never more than 3 attempts; the raw counts the [MAT-REQUEST] line prints.
-- Explicit clock: no sleeps, threads or HTTP.
failureClassControls a b = do
  let check why v=unless v(fail why)
      cap="fixture-fail-class"
  check "classify 404 / 403 terminal" (map (classifyMaterialFailure . Just) [404,403]==[FailTerminal,FailTerminal])
  check "classify 503 / 500 / 429 / 408 transient" (all ((==FailTransient) . classifyMaterialFailure . Just) [503,500,429,408])
  check "classify no status (timeout / transport / decode) transient" (classifyMaterialFailure Nothing==FailTransient)
  t<-newHttpThrottle;c<-newMaterialDataCache t
  e<-setMaterialRegion c cap
  Just g<-admitMaterialRequestAt c 0 cap []
  finishMaterialRequest c g
  -- 404: posted once, never again this epoch, even at the end of time.
  Just j1@(MaterialPost _ _ xs)<-admitMaterialRequestAt c 1000 cap [a]
  check "404 batch" (xs==[a])
  _<-drainMaterialEvents c
  ok<-failMaterialRequest c e xs FailTerminal 1000
  check "404 accepted current epoch" ok
  ev404<-drainMaterialEvents c
  check "404 leaves the frontier" ([el|MaterialEligibility u el _<-ev404,u==a]==[False])
  finishMaterialRequest c j1
  never<-admitMaterialRequestAt c maxBound cap [a]
  check "404 never re-admitted" (isNothing never)
  n404<-materialRequestCounts c e
  check "404 raw counts: uniqueIds 1 postedIds 1 attemptsMax 1" (n404==Just(1,1,1))
  -- 503: re-admitted exactly at its not-before time, not 1 ns earlier; 3 attempts max.
  let attempt n t0 = do
        Just j@(MaterialPost _ _ ys)<-admitMaterialRequestAt c t0 cap [a,b]
        check "503 batch skips the 404 id" (ys==[b])
        _<-drainMaterialEvents c
        _<-failMaterialRequest c e ys FailTransient t0
        evT<-drainMaterialEvents c
        check "503 eligibility = attempts left" ([el|MaterialEligibility u el _<-evT,u==b]==[n<(3::Int)])
        finishMaterialRequest c j
        let due=t0+materialBackoffNs n
        early<-admitMaterialRequestAt c (due-1) cap [b]
        check "503 not admitted before its not-before time" (isNothing early)
        pure due
  t1<-attempt 1 2000
  t2<-attempt 2 t1
  _<-attempt 3 t2
  late<-admitMaterialRequestAt c maxBound cap [b]
  check "503 bound: 3 attempts" (isNothing late)
  n503<-materialRequestCounts c e
  check "raw counts: uniqueIds 2 postedIds 4 attemptsMax 3" (n503==Just(2,4,3))
  check "backoff 2 s then 4 s" (map materialBackoffNs [1,2]==[2000000000,4000000000])
  putStrLn "RICH1 failure-class controls PASS: 404 terminal (1 POST per id), 503 not-before backoff, <=3 attempts, raw counts"

-- Deterministic scheduler ABA control: no sleeps, threads, scene/cap changes or
-- network. GET starts and completes wholly between two frame-side samples.
fastGetCompletionControls missing = forM_ [False,True] $ \failedGet -> do
  t<-newHttpThrottle;c<-newMaterialDataCache t
  e<-setMaterialRegion c "fixture-static-region"
  _<-drainMaterialEvents c
  before<-materialDataCacheStats c
  Just job<-admitMaterialRequest c "fixture-static-region" [missing]
  -- Empty success publishes zero definitions. Transport failure has no decode
  -- publication; both cases still pass through the actual completion boundary.
  unless failedGet $ do
    ok<-applyMaterialResponse c e [] []
    unless ok(fail "empty current GET rejected")
  finishMaterialRequest c job
  after<-materialDataCacheStats c
  wake<-drainMaterialEvents c
  let oldStatsPolicy=after/=before
      sameFrameAdmission=not(null wake) || after/=before
      completionCount=length[()|MaterialCompleted<-wake]
  unless (before==(0,0,0) && after==before && not oldStatsPolicy)
    (fail "planted old3-stat scheduler must stall")
  unless (sameFrameAdmission && completionCount==1)
    (fail "fast GET must explicitly wake unchanged frame")
  next<-if sameFrameAdmission then admitMaterialRequest c "fixture-static-region" [missing] else pure Nothing
  case next of
    Just post@(MaterialPost token _ ids) -> do
      unless(token==e && ids==[missing])(fail "wake did not admit actual POST miss")
      _<-applyMaterialResponse c e ids []
      finishMaterialRequest c post
    _ -> fail "POST misses stranded after fast empty/failed GET"
  putStrLn ("RICH1 fast GET completion control PASS: failed="++show failedGet++" old3-stat=STALL event=POST_ADMITTED")
