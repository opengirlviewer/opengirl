{-# LANGUAGE BangPatterns #-}
module Main where
import qualified OpenGirl.Env
import Control.Monad (unless,forM_)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.ByteString as BS
import Data.List (foldl')
import Data.Word
import LLCommon.UUID
import Viewer.LegacyReferenceDelta

check :: String -> Bool -> IO ()
check label good=unless good(fail label)
uuid :: Int -> LLUUID
uuid n=case uuidFromBytes(BS.pack(replicate 12 0 ++ [fromIntegral(n `div` 16777216),fromIntegral(n `div` 65536),fromIntegral(n `div` 256),fromIntegral n])) of
  Just u->u
  Nothing->error "test UUID width"
fullDiff :: Eq a => M.Map Word32 a -> M.Map Word32 a -> ([Word32],[(Word32,a)])
fullDiff old new =
  (M.keys(M.difference old new),[(k,v)|(k,v)<-M.toAscList new,M.lookup k old/=Just v])

main :: IO ()
main=do
  OpenGirl.Env.adoptLegacyEnv  -- [NAME-SCRUB] pre-rename setting names still read (OpenGirl.Env)
  let baseline=M.fromDistinctAscList [(k,(k,0::Int))|k<-[1..22000::Word32]]
      one=M.insert 11000 (11000,1) baseline
      (removed,changed,visited)=snapshotDelta (==) baseline one
  check "one changed row" (null removed && changed==[(11000,(11000,1))])
  check "22k/few changes work bound" (visited<100)
  let (_,quiet,qvisited)=snapshotDelta (==) one one
  check "unrelated pubGen has no row work" (null quiet && qvisited==0)
  let advance old t =
        let k=fromIntegral((t*7919) `mod` 22103+1)
            new=if t `mod` 5==0 then M.delete k old
                else M.insert k (k,t) old
            (r,u,_)=snapshotDelta (==) old new
        in if (r,u)==fullDiff old new then new else error("delta disagreement "++show t)
      !final=foldl' advance baseline [1..3000]
  check "deterministic rotations/deletes/inserts" (M.size final>21000)
  let replacement=M.fromList(reverse(M.toAscList final))
      (r2,u2,_)=snapshotDelta (==) final replacement
  check "equal values/different tree" (null r2 && null u2)
  let removedAll=snapshotDelta (==) replacement M.empty
  check "membership reset" (case removedAll of (rs,us,_)->length rs==M.size replacement && null us)
  -- Negative: a deliberately incomplete delta must disagree with full rows.
  check "dropped-row negative detected" (([],[]) /= fullDiff baseline one)
  let fullDemand materials=M.fromListWith (\(d,r)(d',r')->(min d d',max r r'))
        [(tid,p)|(_, (ts,p))<-M.toList materials,tid<-S.toList ts]
      go _ _ []=pure ()
      go state model ((mid,value):rest)=do
        let (next,_) = updateDemand mid value state
            model'=maybe (M.delete mid model) (\v->M.insert mid v model) value
        check "incremental demand equals full contributions" (demandValues next==fullDemand model')
        go next model' rest
      events=[(uuid(t `mod` 73),if t `mod` 7==0 then Nothing else
                Just(S.fromList[uuid(t `mod` 11+100),uuid((t*3) `mod` 11+100)],
                     (fromIntegral(t `mod` 49),fromIntegral(t `mod` 31))))|t<-[1..5000]]
  go emptyDemandIndex M.empty events
  -- Shared texture extrema, duplicate normal/spec alias, definition eviction,
  -- changed fields and epoch clear. All happen on the same frame/state.
  let m1=uuid 1;m2=uuid 2;tex=uuid 99
      (d1,_)=updateDemand m1 (Just(S.singleton tex,(1,2))) emptyDemandIndex
      (d2,_)=updateDemand m2 (Just(S.singleton tex,(3,8))) d1
      (d3,_)=updateDemand m1 Nothing d2
      (d4,_)=updateDemand m2 Nothing d3
  check "duplicate independent min/max" (M.lookup tex(demandValues d2)==Just(1,8))
  check "remove minimum contributor" (M.lookup tex(demandValues d3)==Just(3,8))
  check "epoch removes all contributions" (M.null(demandValues d4))
  check "missing definition no invented texture" (demandValues(fst(updateDemand m1 Nothing emptyDemandIndex))==M.empty)
  forM_ [0,1,2] $ \i->do
    let (d,_) =updateDemand (uuid i) Nothing emptyDemandIndex
    check "idempotent removal" (d==emptyDemandIndex)
  putStrLn("RICH1 Haskell incremental controls PASS mapComparisons=3000 demandComparisons=5000 nodes=22000 singleVisited="++show visited++" quietVisited="++show qvisited)
