{-# LANGUAGE BangPatterns, ForeignFunctionInterface #-}
-- Immutable queue pages. PIN_RENDER publishes; workers only pop a preordered head.
module Viewer.LegacyRequestQueue
 (Queue,PodKey(..),empty,fromList,publish,toList,size,pop,reprice,activate,mode,modeKnown
 ,retainMembers,queueStats,slotOf) where
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.IntMap.Strict as I
import qualified Data.IntSet as IS
import qualified Data.ByteString as B
import qualified Data.ByteString.Internal as BI
import qualified Data.ByteString.Unsafe as BU
import Data.List(foldl',groupBy)
import Foreign(pokeByteOff,peekByteOff,copyBytes,castPtr,sizeOf,Ptr)
import System.IO.Unsafe(unsafeDupablePerformIO)
import Foreign.C.Types(CUInt(..),CInt(..))
import Data.Int(Int64)
import Data.Word(Word8,Word32,Word64)
import Data.Bits
import GHC.Float(castFloatToWord32)
import LLCommon.UUID(LLUUID,uuidBytes)
class Ord u => PodKey u where podKey :: u -> B.ByteString
instance PodKey LLUUID where podKey=uuidBytes
instance PodKey Int where
 podKey n=let w=xor(fromIntegral n::Word64)0x8000000000000000
          in B.pack(replicate 8 0++[fromIntegral(shiftR w i)|i<-[56,48..0]])
foreign import ccall unsafe "rich_priority_order_batch"
 c_order :: Ptr Int64 -> Word64 -> Ptr Word8 -> Word64 -> CUInt -> Ptr Word8 -> Word64 -> IO CInt
data Chunk = Chunk !B.ByteString !B.ByteString !B.ByteString
data Queue u = Plain [u] | Indexed !(M.Map u Int) !(I.IntMap u) !(I.IntMap Chunk)
                                    !(S.Set(Int,u,Int)) !IS.IntSet !Int
width :: Int
width=32
blank :: Chunk
blank=Chunk(encodeKeys(B.replicate 256 0)[(i,maxBound)|i<-[0..31]])(B.replicate 512 0)B.empty
{-# INLINE keyAt #-}
keyAt :: B.ByteString -> Int -> Int
keyAt b i
 | i<0||i>=32||B.length b/=256=error "priority key bounds"
 | otherwise=fromIntegral(unsafeDupablePerformIO(BU.unsafeUseAsCString b(\p->peekByteOff(castPtr p)(i*8)::IO Int64)))
{-# INLINE encodeKeys #-}
encodeKeys :: B.ByteString -> [(Int,Int)] -> B.ByteString
encodeKeys prior changes=BI.unsafeCreate 256 $ \p->do
 if B.length prior/=256 then fail "priority key width" else BU.unsafeUseAsCString prior(\src->copyBytes p(castPtr src)256)
 let put []=pure ()
     put((i,v):rest)=if i<0||i>=32 then fail "priority key index"
                    else pokeByteOff p(i*8)(fromIntegral v::Int64)>>put rest
 put changes
{-# INLINE priorityCode #-}
priorityCode :: (Int,Float) -> Int
priorityCode(cl,p)
 | cl<0||cl>1||isNaN p=error "invalid texture priority key"
 | otherwise=let w=castFloatToWord32(if p==0 then 0 else p)
                 ordered=if testBit w 31 then complement w else xor w 0x80000000
             in shiftL cl 32 .|. fromIntegral ordered
{-# INLINE headOf #-}
headOf :: I.IntMap u -> Int -> Chunk -> Maybe(Int,u,Int)
headOf ids c(Chunk keys _ order)
 | B.null order=Nothing
 | otherwise=let i=fromIntegral(B.head order)
             in Just(keyAt keys i,ids I.! (c*width+i),c)

-- One FFI call for every dirty page in this publication. Scratch is scoped to
-- this call and bounded by checked dirty-page counts; output storage is NEW and
-- immutable, never reused while an old queue snapshot can retain a slice.
{-# INLINE batchApply #-}
batchApply :: Ord u => I.IntMap u -> I.IntMap u -> I.IntMap Chunk -> S.Set(Int,u,Int)
           -> I.IntMap[(Int,Int,Maybe B.ByteString)] -> (I.IntMap Chunk,S.Set(Int,u,Int))
batchApply oldIds ids chunks heads patches
 | I.null patches=(chunks,heads)
 | otherwise=
   let n=I.size patches
       checked factor=if n>div(maxBound::Int)factor || toInteger n>toInteger(maxBound::Word32)
                      then error "priority batch capacity" else n*factor
       !outN=checked 33;!uuidN=checked 512;!keyN=checked 32
       prepare c edits=
         let old@(Chunk keys bytes _)=I.findWithDefault blank c chunks
             !keys'=encodeKeys keys[(i,k)|(i,k,_)<-reverse edits]
             replacements=I.fromList[(i,b)|(i,_,Just b)<-reverse edits]
             !bytes'=if I.null replacements then bytes else B.concat
                [case I.lookup i replacements of
                   Just b | B.length b==16->b
                   Just _->error "priority UUID width"
                   Nothing->B.take 16(B.drop(i*16)bytes)|i<-[0..31]]
         in (c,old,keys',bytes')
       prepared=map(uncurry prepare)(I.toAscList patches)
       !uuidInput=B.concat[b|(_,_,_,b)<-prepared]
       !keyInput=B.concat[b|(_,_,b,_)<-prepared]
       !output=BI.unsafeCreate outN $ \out->
         if sizeOf(0::Int)/=8||B.length uuidInput/=uuidN then fail "priority batch input width"
         else BU.unsafeUseAsCString keyInput $ \keys->
           BU.unsafeUseAsCString uuidInput $ \uuids->do
             if B.length keyInput/=keyN*8 then fail "priority key POD size" else pure ()
             ok<-c_order(castPtr keys)(fromIntegral keyN)(castPtr uuids)(fromIntegral uuidN)
                         (fromIntegral n)out(fromIntegral outN)
             if ok/=1 then fail "priority batch refused" else pure ()
       finish (!cs,!hs) (j,(c,old,keys,bytes))=
         let count=fromIntegral(B.index output(j*33))
             !order=if count>32 then error "priority batch output count"
                    else B.copy(B.take count(B.drop(j*33+1)output))
             !new=Chunk keys bytes order
             !without=maybe hs(\h->S.delete h hs)(headOf oldIds c old)
             !with=maybe without(\h->S.insert h without)(headOf ids c new)
         in (if count==0 then I.delete c cs else I.insert c new cs,with)
   in foldl' finish(chunks,heads)(zip[0..]prepared)
empty :: Queue u
empty=Plain []
{-# INLINE fromList #-}
fromList :: PodKey u => Maybe(u->(Int,Float)) -> [u] -> [u] -> Queue u
fromList Nothing _ xs=Plain xs
fromList key sticky xs=publish key sticky xs (Indexed M.empty I.empty I.empty S.empty IS.empty 0)

-- Authoritative membership publication. Existing slots survive; freed slots
-- may be reused in arbitrary UUID order. Equal priorities use UUID bytes, not
-- slot numbers. Ordinary/plain producer order remains unchanged.
{-# INLINE publish #-}
publish :: PodKey u => Maybe(u->(Int,Float)) -> [u] -> [u] -> Queue u -> Queue u
publish Nothing _ xs _=Plain xs
publish key sticky xs(Plain _)=fromList key sticky xs
publish (Just key) sticky xs(Indexed oldSlots oldIds oldChunks oldHeads oldFree oldNext)=
 let !wanted=S.fromList xs
     pins=M.fromList(zip sticky[-length sticky..(-1)])
     code u=maybe(priorityCode(key u))id(M.lookup u pins)
     put slot k b=I.insertWith(++)(div slot width)[(mod slot width,k,b)]
     remove (!ss,!ii,!ff,!patches) (u,slot)=
       if S.member u wanted then(ss,ii,ff,patches)
       else(M.delete u ss,I.delete slot ii,IS.insert slot ff,put slot maxBound Nothing patches)
     (!kept,!keptIds,!free0,!patch0)=M.foldlWithKey'
       (\acc u slot->remove acc(u,slot))(oldSlots,oldIds,oldFree,I.empty)oldSlots
     insert (!ss,!ii,!ff,!nn,!patches) u=case M.lookup u ss of
       Just slot->(ss,ii,ff,nn,put slot(code u)Nothing patches)
       Nothing->
         let (!slot,!free',!next')=case IS.minView ff of
               Just(i,rest)->(i,rest,nn)
               Nothing->if nn==maxBound then error "queue slot capacity" else(nn,ff,nn+1)
         in(M.insert u slot ss,I.insert slot u ii,free',next',put slot(code u)(Just(podKey u))patches)
     -- Dedup in caller order; do not sort slots into a per-frame UUID rank.
     (_,uniqueRev)=foldl'(\(!seen,!us)u->if S.member u seen then(seen,us)else(S.insert u seen,u:us))(S.empty,[])xs
     (!slots,!ids,!free,!next,!patches)=foldl' insert(kept,keptIds,free0,oldNext,patch0)(reverse uniqueRev)
     (!chunks,!heads)=batchApply oldIds ids oldChunks oldHeads patches
 in if M.null slots then Indexed M.empty I.empty I.empty S.empty IS.empty 0
    else Indexed slots ids chunks heads free next
{-# INLINE size #-}
size :: Queue u -> Int
size(Plain xs)=length xs
size(Indexed slots _ _ _ _ _)=M.size slots
queueStats :: Queue u -> (Int,Int,Int)
queueStats(Plain xs)=(length xs,0,0)
queueStats(Indexed slots _ pages _ _ n)=(M.size slots,I.size pages,n)
slotOf :: Ord u => u -> Queue u -> Maybe Int
slotOf _(Plain _)=Nothing
slotOf u(Indexed slots _ _ _ _ _)=M.lookup u slots
toList :: Ord u => Queue u -> [u]
toList(Plain xs)=xs
toList(Indexed _ ids chunks heads _ _)=go heads(I.mapWithKey
 (\c(Chunk keys _ order)->[(keyAt keys i,ids I.! (c*width+i))|i<-map fromIntegral(B.unpack order)])chunks)
 where go hs tails=case S.minView hs of
        Nothing->[]
        Just((_,u,c),rest)->case I.findWithDefault [] c tails of
         []->error "queue head lifetime"
         (_:more)->let next=case more of []->rest;(k,v):_->S.insert(k,v,c)rest
                  in u:go next(I.insert c more tails)
{-# INLINE pop #-}
pop :: Ord u => Queue u -> Maybe(u,Queue u)
pop(Plain [])=Nothing
pop(Plain(u:us))=Just(u,Plain us)
pop(Indexed slots ids chunks heads free next)=case S.minView heads of
 Nothing->Nothing
 Just((_,u,c),rest)->case I.lookup c chunks of
  Just(Chunk keys bytes order)|not(B.null order)->
   let local=fromIntegral(B.head order);slot=c*width+local
       !new=Chunk(encodeKeys keys[(local,maxBound)])bytes(B.tail order)
       !slots'=M.delete u slots;!ids'=I.delete slot ids
       !heads'=maybe rest(\h->S.insert h rest)(headOf ids' c new)
       !chunks'=if B.null(B.tail order)then I.delete c chunks else I.insert c new chunks
       !q=if M.null slots' then Indexed M.empty I.empty I.empty S.empty IS.empty 0
          else Indexed slots' ids' chunks' heads'(IS.insert slot free)next
   in Just(u,q)
  _->error "queue empty head"
{-# INLINE reprice #-}
reprice :: PodKey u => (u->(Int,Float)) -> [u] -> Queue u -> Queue u
reprice _ _ q@(Plain _)=q
reprice key changed q=repriceKnown[(u,key u)|u<-changed]q
{-# INLINE repriceKnown #-}
repriceKnown :: Ord u => [(u,(Int,Float))] -> Queue u -> Queue u
repriceKnown _ q@(Plain _)=q
repriceKnown changed q@(Indexed slots ids chunks heads free next)
 | M.null slots=q
 | otherwise=
   let entries=[(c,(i,new,Nothing))|
          (u,(cl,p))<-changed,Just slot<-[M.lookup u slots],
          let c=div slot width,let i=mod slot width,
          let Chunk keys _ _=chunks I.! c,let old=keyAt keys i,old>=0,
          let !new=priorityCode(if cl==(-1)then(shiftR old 32,p)else(cl,p)),new/=old]
       groups=[(fst(head xs),reverse(map snd xs))|xs<-groupBy(\a b->fst a==fst b)entries]
       ordered=and(zipWith (<)(map fst groups)(drop 1(map fst groups)))
       !patches=if ordered then I.fromDistinctAscList groups else I.fromListWith(++)groups
       (!chunks',!heads')=batchApply ids ids chunks heads patches
   in Indexed slots ids chunks' heads' free next
activate :: PodKey u => (u->(Int,Float)) -> [u] -> Queue u -> Queue u
activate key sticky(Plain xs)=fromList(Just key)sticky xs
activate _ _ q=q
mode :: PodKey u => Bool -> (u->(Int,Float)) -> [u] -> [u] -> Queue u
     -> (Maybe(u->(Int,Float)),Queue u)
mode False _ _ _ q@(Plain _)=(Nothing,q)
mode False _ _ _ q=let xs=toList q;!n=length xs in seq n(Nothing,Plain xs)
mode True key sticky changed q=(Just key,reprice key changed(activate key sticky q))
modeKnown :: PodKey u => Bool -> (u->(Int,Float)) -> [u] -> [(u,(Int,Float))] -> Queue u
          -> (Maybe(u->(Int,Float)),Queue u)
modeKnown False key sticky _ q=mode False key sticky [] q
modeKnown True key sticky changed q=(Just key,repriceKnown changed(activate key sticky q))
retainMembers :: Ord u => Bool -> S.Set u -> [u] -> [u]
retainMembers False _ xs=xs
retainMembers True wanted xs=filter(flip S.member wanted)xs
