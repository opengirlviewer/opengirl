{-# LANGUAGE ForeignFunctionInterface #-}
module Renderer.ReflectionWire (resetProbe,upsertProbe,removeProbe,commitProbes,queryProbe) where
import Foreign
import Data.Int
import Control.Concurrent (isCurrentThreadBound)
import Control.Exception (mask_)
import Renderer.ReflectionLayout
bound a=mask_ $ do b<-isCurrentThreadBound;if b then a else ioError(userError "reflection FFI requires bound OS thread")
foreign import ccall safe "renderer_reflection_reset_v1" rawReset::Word64->IO Int32
foreign import ccall safe "renderer_reflection_upsert_v1" rawUpsert::Ptr ()->IO Int32
foreign import ccall safe "renderer_reflection_remove_v1" rawRemove::Ptr ()->IO Int32
foreign import ccall safe "renderer_reflection_commit_v1" rawCommit::Ptr ()->IO Int32
foreign import ccall safe "renderer_reflection_query_v1" rawQuery::Ptr ()->Ptr ()->IO Int32
resetProbe e=bound(rawReset e)
upsertProbe p=bound(withProbe p rawUpsert)
removeProbe k=bound(withKey k rawRemove)
commitProbes e r n=bound(withPublication e r n rawCommit)
queryProbe k=bound $ withKey k $ \key->allocaBytesAligned 96 8 $ \out->do
 initializeObservation out
 rc<-rawQuery key out
 if rc/=0 then pure(Left rc) else Right <$> readObservation out
