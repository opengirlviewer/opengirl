{-# LANGUAGE BangPatterns, MagicHash #-}
-- One immutable directory for the union of ordinary and legacy texture UUIDs.
-- A new legacy role on an existing ordinary texture does NOT allocate a slot.
module Viewer.TexturePriorityView
 (View,Pages,empty,seed,patchPages,advance,fromPages,plain,overrides,overrideSize
 ,lookup,findWithDefault,member,keysSet,size,toAscList,pageStats,slotOf) where
import Prelude hiding(lookup)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.IntMap.Strict as I
import qualified Data.IntSet as IS
import qualified Data.Array.Unboxed as U
import Data.List(foldl',groupBy)
import Data.Maybe(isJust)
import Data.Bits
import Data.Word(Word32)
import GHC.Exts(isTrue#,reallyUnsafePtrEquality#)
-- base-channel presence masks plus legacy ownership; effective-channel presence
-- is base OR legacy. Base arrays are retained unchanged on priority-only edits.
data Page=Page !Word32 !Word32 !Word32 !(U.UArray Int Float) !(U.UArray Int Float)
data Pages k=Pages !(M.Map k Int) !(I.IntMap Page) !IS.IntSet !Int
                  !(S.Set k) !(S.Set k) !(S.Set k) !Bool
                  !(M.Map k Float) !(M.Map k Float)
data View k=Plain !(M.Map k Float)|Paged !(M.Map k Float) !(Pages k) !Int
data Row k=Row !k !(Maybe Int) !Bool !Bool !Bool !Bool !Float !Float
                 !(Maybe Float) !(Maybe Float) !Bool
empty :: Pages k
empty=Pages M.empty I.empty IS.empty 0 S.empty S.empty S.empty False M.empty M.empty
same a b=isTrue#(reallyUnsafePtrEquality# a b)
{-# NOINLINE blank #-}
blank :: Page
blank=Page 0 0 0 zeros zeros where zeros=U.listArray(0,63)(replicate 64 0)
overrides(Plain _)=empty
overrides(Paged _ p _)=p
overrideSize(Pages _ _ _ _ _ _ owners _ _ _)=S.size owners
slotOf u(Pages ids _ _ _ _ _ _ _ _ _)=M.lookup u ids
pageStats(Pages ids pages _ n _ _ _ _ _ _)=(M.size ids,I.size pages,n)
plain=Plain
fromPages d r p=(Paged d p 0,Paged r p 1)
-- Preparation and application are ONE render-owned operation. Prepared slots
-- never escape or get applied against a different directory generation.
{-# INLINE prepare #-}
prepare :: Ord k => M.Map k Float -> M.Map k Float -> Pages k
        -> (k,Bool,Float,Float) -> Row k
prepare bd br(Pages ids pages _ _ _ _ _ init oldD oldR)(u,owned,d,r)=
 let oldSlot=M.lookup u ids
     (oldOwn,oldHasD,oldHasR,cachedD,cachedR)=case oldSlot of
       Nothing->(False,False,False,Nothing,Nothing)
       Just s->let Page md mr ml _ b=pages I.! div s 32;i=mod s 32
               in(testBit ml i,testBit(md .|. ml)i,testBit(mr .|. ml)i,
                  if testBit md i then Just(b U.! (i*2))else Nothing,
                  if testBit mr i then Just(b U.! (i*2+1))else Nothing)
     stableD=init&&same oldD bd;stableR=init&&same oldR br
     !baseD=if stableD then cachedD else M.lookup u bd
     !baseR=if stableR then cachedR else M.lookup u br
 in Row u oldSlot oldOwn oldHasD oldHasR owned d r baseD baseR(not stableD||not stableR||not(isJust oldSlot))
{-# INLINE advance #-}
advance :: Ord k => M.Map k Float -> M.Map k Float -> Maybe(S.Set k) -> S.Set k
        -> M.Map k(Float,Float) -> Pages k
        -> (Pages k,S.Set k,[(k,(Int,Float))],M.Map k Float)
advance bd br avatars requested demand old@(Pages _ _ _ _ _ _ _ init _ _)=
 let !affected=if init then requested else S.unions[requested,M.keysSet bd,M.keysSet br,M.keysSet demand]
     project u=
       let Row _ slot was hd hr _ _ _ bD bR dirty=prepare bd br old(u,False,0,0)
           (!owned,!d,!r)=case M.lookup u demand of
             Nothing->(False,maybe 1e10 id bD,maybe 1 id bR)
             Just(ld,lr)->(True,maybe ld(\x->min x ld)bD,maybe lr(\x->max x lr)bR)
       in Row u slot was hd hr owned d r bD bR dirty
     rows=map project(S.toAscList affected)
     !pages=applyRows bd br rows old
     prices=[(u,(maybe (-1)(\av->if S.member u av then 1 else 0) avatars,d/max 1(r*r)))|
              Row u _ _ _ _ _ d r _ _ _<-rows]
     stamps=M.fromDistinctAscList[(u,d)|Row u _ _ _ _ _ d _ _ _ _<-rows]
 in(pages,affected,prices,stamps)
seed :: Ord k => M.Map k Float -> M.Map k Float -> M.Map k(Float,Float) -> Pages k
seed d r owners=let(p,_,_,_)=advance d r Nothing S.empty owners empty in p
patchPages :: Ord k => M.Map k Float -> M.Map k Float
           ->[(k,Bool,Float,Float,Bool,Bool)]->Pages k->Pages k
patchPages d r rows old@(Pages _ _ _ _ _ _ _ init _ _)=
 let start=if init then old else let(p,_,_,_)=advance d r Nothing S.empty M.empty old in p
 in applyRows d r[prepare d r start(u,o,x,y)|(u,o,x,y,_,_)<-rows]start
{-# INLINE applyRows #-}
applyRows :: Ord k => M.Map k Float -> M.Map k Float -> [Row k] -> Pages k -> Pages k
applyRows bd br rows(Pages ids pages free next kd kr owners _ _ _)=
 let needed(Row _ _ _ _ _ own _ _ d r _)=own||isJust d||isJust r
     retired=[(u,s)|row@(Row u(Just s)_ _ _ _ _ _ _ _ _)<-rows,not(needed row)]
     newRows=[row|row@(Row _ Nothing _ _ _ _ _ _ _ _ _)<-rows,needed row]
     kept=[(s,row)|row@(Row _(Just s)_ _ _ _ _ _ _ _ _)<-rows,needed row]
     !available=IS.union free(IS.fromList(map snd retired))
     allocate(!ff,!nn,!added,!edits)row@(Row u _ _ _ _ _ _ _ _ _ _)=
       let(!s,!ff',!nn')=case IS.minView ff of
            Just(i,rest)->(i,rest,nn)
            Nothing->if nn==maxBound then error "priority slot capacity" else(nn,ff,nn+1)
       in(ff',nn',(u,s):added,(s,row):edits)
     (!free',!next',added,newEdits)=foldl' allocate(available,next,[],[])newRows
     !ids'=M.union(M.fromList(reverse added))(M.withoutKeys ids(S.fromList(map fst retired)))
     metadata channel ks=
       let oldHas(Row _ _ _ hd hr _ _ _ _ _ _)=if channel==0 then hd else hr
           newHas(Row _ _ _ _ _ o _ _ d r _)=o||isJust(if channel==0 then d else r)
       in S.union(S.fromList[u|row@(Row u _ _ _ _ _ _ _ _ _ _)<-rows,not(oldHas row),newHas row])
          (S.difference ks(S.fromList[u|row@(Row u _ _ _ _ _ _ _ _ _ _)<-rows,oldHas row,not(newHas row)]))
     !kd'=metadata 0 kd;!kr'=metadata 1 kr
     !owners'=S.union(S.fromList[u|Row u _ False _ _ True _ _ _ _ _<-rows])
               (S.difference owners(S.fromList[u|Row u _ True _ _ False _ _ _ _ _<-rows]))
     deadRows=[(s,Row u(Just s)False False False False 1e10 1 Nothing Nothing True)|(u,s)<-retired]
     entries=[(div s 32,(mod s 32,row))|(s,row)<-deadRows++kept++reverse newEdits]
     grouped=[(fst(head xs),reverse(map snd xs))|xs<-groupBy(\x y->fst x==fst y)entries]
     ordered=and(zipWith (<)(map fst grouped)(drop 1(map fst grouped)))
     !patches=if ordered then I.fromDistinctAscList grouped else I.fromListWith(++)grouped
     bit flag i w=if flag then setBit w i else clearBit w i
     apply acc c changes=
       let Page md mr ml values base=I.findWithDefault blank c acc
           !md'=foldl'(\m(i,Row _ _ _ _ _ _ _ _ d _ _)->bit(isJust d)i m)md(reverse changes)
           !mr'=foldl'(\m(i,Row _ _ _ _ _ _ _ _ _ r _)->bit(isJust r)i m)mr(reverse changes)
           !ml'=foldl'(\m(i,Row _ _ _ _ _ o _ _ _ _ _)->bit o i m)ml(reverse changes)
           !values'=values U.// concat[[(i*2,d),(i*2+1,r)]|(i,Row _ _ _ _ _ _ d r _ _ _)<-reverse changes]
           updates=concat[[(i*2,maybe 0 id d),(i*2+1,maybe 0 id r)]|(i,Row _ _ _ _ _ _ _ _ d r True)<-reverse changes]
           !base'=if Prelude.null updates then base else base U.// updates
       in if md'.|.mr'.|.ml'==0 then I.delete c acc else I.insert c(Page md' mr' ml' values' base')acc
     !pages'=I.foldlWithKey' apply pages patches
 in if M.null ids' then Pages M.empty I.empty IS.empty 0 kd' kr' owners' True bd br
    else Pages ids' pages' free' next' kd' kr' owners' True bd br
{-# INLINE lookup #-}
lookup :: Ord k=>k->View k->Maybe Float
lookup k(Plain base)=M.lookup k base
lookup k(Paged _ (Pages ids pages _ _ _ _ _ _ _ _) channel)=case M.lookup k ids of
 Nothing->Nothing
 Just s->let Page md mr ml values _=pages I.! div s 32;i=mod s 32;mask=(if channel==0 then md else mr).|.ml
         in if testBit mask i then Just(values U.! (i*2+channel))else Nothing
findWithDefault d k v=maybe d id(lookup k v)
member k(Plain base)=M.member k base
member k(Paged _ (Pages _ _ _ _ d r _ _ _ _) c)=S.member k(if c==0 then d else r)
keysSet(Plain base)=M.keysSet base
keysSet(Paged _ (Pages _ _ _ _ d r _ _ _ _) c)=if c==0 then d else r
size(Plain base)=M.size base
size(Paged _ (Pages _ _ _ _ d r _ _ _ _) c)=S.size(if c==0 then d else r)
toAscList(Plain base)=M.toAscList base
toAscList v@(Paged base(Pages _ _ _ _ _ _ owners _ _ _) _)=
 merge(M.toAscList base)[(u,findWithDefault(error "priority lifetime")u v)|u<-S.toAscList owners]
 where merge [] ys=ys
       merge xs []=xs
       merge xs@(x@(a,_):as)ys@(y@(b,_):bs)|a<b=x:merge as ys|a>b=y:merge xs bs|otherwise=y:merge as bs
