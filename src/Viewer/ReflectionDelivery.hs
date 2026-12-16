module Viewer.ReflectionDelivery
 (noteReflectionMaterials,noteReflectionEnvironment,readReflectionDelivery) where
import Data.IORef
import Data.Word
import System.IO.Unsafe(unsafePerformIO)
import Renderer.Types(EnvironmentParams,SkyParams)
-- Counters describe returned CPU/native delivery calls, never GPU readiness.
-- Environment values exclude camera/projection and display postprocessing.
{-# NOINLINE delivery #-}
delivery :: IORef (Word64,Word64,Maybe(EnvironmentParams,SkyParams))
delivery=unsafePerformIO(newIORef(0,0,Nothing))
next n | n==maxBound=error "reflection delivery counter exhausted" | otherwise=n+1
-- atomicModifyIORef' forces only the outer triple: force the counters too, or each
-- lazy one keeps the previous value (one sky/env snapshot per frame) while no reader runs.
noteReflectionMaterials :: IO ()
noteReflectionMaterials=atomicModifyIORef' delivery $ \(m,e,v)->let m'=next m in m' `seq` ((m',e,v),())
noteReflectionEnvironment :: EnvironmentParams->SkyParams->IO ()
noteReflectionEnvironment env sky=atomicModifyIORef' delivery $ \(m,e,old)->
 let v=Just(env,sky); e'=if old==v then e else next e in e' `seq` ((m,e',v),())
readReflectionDelivery :: IO(Word64,Word64,Bool)
readReflectionDelivery=do (m,e,v)<-readIORef delivery;pure(m,e,maybe False(const True)v)
