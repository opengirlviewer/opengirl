{-# LANGUAGE ForeignFunctionInterface #-}
module Main where
import qualified NrReadyFanPolicy as P
import qualified Data.IntSet as IS
import Data.Word
import Foreign
import Control.Monad
import System.Environment
import System.Exit
import Text.Printf

foreign import ccall "joint_saturation_setup" setup :: Word32 -> Word32 -> IO Word32
foreign import ccall "joint_saturation_drain" drain :: Ptr Word32 -> Word32 -> Ptr Word32 -> IO Word32
foreign import ccall "joint_binding_setup" bindingSetup :: Word32 -> IO Word32
foreign import ccall "joint_binding_step" bindingStep :: Word32 -> IO ()

-- Original fifteen workload/capacity pairs, now explicitly using the full v2 setter.
historicalRows :: [(Word32,Word32,Word32)]
historicalRows=[(i,if i==2||i==7||i==8 then 4096 else 64,0)|i<-[0..10]]
              ++[(2,1,0),(3,1,0),(8,1,0),(1,64,0)]
-- Keep material-key, owner-output and reverse-expansion saturation distinct.
newRows :: [(Word32,Word32,Word32)]
newRows=[(11,64,0),(12,64,0),(13,4096,0),(13,1,0),(16,64,0)]
        ++[(mode,64,slot)|mode<-[14,15],slot<-[0..9]]

family :: Word32 -> String
family mode
 | mode `elem` [2,7,8,13] = "owner-output"
 | mode `elem` [9,14,15] = "reverse-expansion"
 | mode `elem` [4,5,12,16] = "texture-key"
 | otherwise = "material-key"

-- Never trust an FFI count before bounding the read.
readBounded :: Ptr Word32 -> Word32 -> Word32 -> IO [Word32]
readBounded out cap n
 | n>cap = ioError(userError "fan returned count above output capacity")
 | otherwise = peekArray (fromIntegral n) out

saturation :: Bool -> (String,(Word32,Word32,Word32)) -> IO Int
saturation dropOverflow (origin,(mode,cap,slot))=do
 visibleCount<-setup mode slot
 let affected :: Int
     affected=if mode==2||mode==8 then 6000 else if mode==7 then 4096 else if mode==13 then 4097 else 1
     expected=IS.fromList [100000..100000+affected-1]
     visible=IS.insert (100000+affected) expected
     wantOverflow=mode `elem` [1,2,4,8,9,11,12,13,14]
 allocaArray (fromIntegral cap) $ \out->alloca $ \totalP->do
  invalid<-if mode `elem` [1,6,11] then do
    a<-drain nullPtr 0 totalP
    b<-drain out 0 totalP
    c<-drain nullPtr cap totalP
    d<-drain out cap nullPtr
    pure(a+b+c+d==0)
   else pure True
  n<-drain out cap totalP
  total<-peek totalP
  raw<-readBounded out cap n
  let overflow=P.overflowed raw total
      interpreted=if dropOverflow && overflow then fromIntegral(length raw) else total
      selected=P.resolve False raw interpreted visible
      missing=IS.size(IS.difference expected selected)
      complete=missing==0
      exact=if overflow then selected==visible else selected==expected
      placebo=P.resolve True raw total visible==IS.empty
      setupOK=visibleCount==fromIntegral(affected+1)
      boundOK=n<=cap && (not overflow || total==maxBound || total==cap+1)
  nextN<-drain out cap totalP
  nextTotal<-peek totalP
  let quiet=nextN==0&&nextTotal==0
      checks=[setupOK,invalid,complete,exact,placebo,boundOK,overflow==wantOverflow,quiet]
      fails=length(filter not checks)
  printf "{\"group\":\"%s\",\"family\":\"%s\",\"mode\":%d,\"slot\":%d,\"cap\":%d,\"affected\":%d,\"native_count\":%d,\"native_total\":%d,\"selected\":%d,\"missing\":%d,\"checks\":8,\"failures\":%d}\n"
   origin (family mode) mode slot cap affected n total (IS.size selected) missing fails
  pure fails

-- Independent exact-owner oracle: fixed expected sets, never supplied by native fixture.
bindingExpected :: [[Int]]
bindingExpected=[[100000,100001],[100000],[100001],[100000],[],[100000],[],
                 [100001],[],[100000],[100000],[100001],[]]

binding :: Word32 -> IO [Int]
binding slot=do
 count<-bindingSetup slot
 when(count/=3)(ioError(userError "binding setup must create exactly three roots"))
 forM (zip [0..] bindingExpected) $ \(phase,expectedOwners)->do
  bindingStep phase
  allocaArray 64 $ \out->alloca $ \totalP->do
   n<-drain out 64 totalP
   total<-peek totalP
   raw<-readBounded out 64 n
   let expected=IS.fromList expectedOwners
       visible=IS.fromList [100000,100001,100002]
       selected=P.resolve False raw total visible
   nextN<-drain out 64 totalP
   nextTotal<-peek totalP
   let checks=[selected==expected,IS.fromList(map fromIntegral raw)==expected,
               total==fromIntegral(length expectedOwners),n==fromIntegral(length expectedOwners),
               not(P.overflowed raw total),nextN==0&&nextTotal==0]
       fails=length(filter not checks)
   printf "{\"group\":\"new-ten-slot-v2-binding\",\"slot\":%d,\"phase\":%d,\"expected\":%s,\"selected\":%s,\"checks\":6,\"failures\":%d}\n"
    slot phase (show expectedOwners) (show(IS.toList selected)) fails
   pure fails

main :: IO ()
main=do
 args<-getArgs
 let dropOverflow="--drop-overflow" `elem` args
     rows=map ((,) "historical-workload-v2") historicalRows ++ map ((,) "new-boundary-v2") newRows
 results<-mapM (saturation dropOverflow) rows
 bindings<-concat <$> mapM binding [0..9]
 let failures=sum results+sum bindings
 printf "{\"saturation_cases\":%d,\"binding_cases\":%d,\"checks\":%d,\"failures\":%d,\"drop_overflow\":%s}\n"
  (length results) (length bindings) (8*length results+6*length bindings) failures (if dropOverflow then "true" else "false"::String)
 when(failures/=0)exitFailure
