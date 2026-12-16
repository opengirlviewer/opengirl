{-# LANGUAGE OverloadedStrings #-}
-- Default-off held replay fixture protocol; no scene/native effects here.
module ReflectionLifecycleProtocol (Command(..),acceptCommand,operations,readyMatches) where
import Data.Aeson
import Control.Monad(unless)
import qualified Renderer.ReflectionLayout as R

data Command=Command {nonce::String,step::Int,operation::String,frame::Int} deriving(Eq,Show)
operations :: [String]
operations=["baseline","revision","epoch-reset","recreate","restore","outside-view","restore-view"]
instance FromJSON Command where
 parseJSON=withObject "reflection lifecycle command" $ \o->do
  schema<-o .: "schema"
  unless(schema==("oa-reflection-lifecycle-v1"::String)) $ fail "lifecycle schema"
  Command <$> o .: "nonce" <*> o .: "step" <*> o .: "operation" <*> o .: "frame"

-- False is an identical, idempotent reread; never repeats a mutation.
acceptCommand :: String -> Maybe Command -> Bool -> Command -> Either String Bool
acceptCommand expected prior complete cmd
 | null expected || nonce cmd/=expected = Left "lifecycle nonce mismatch"
 | frame cmd/=2499 = Left "lifecycle requires frozen frame2499"
 | step cmd<0 || step cmd>=length operations = Left "lifecycle step out of range"
 | operation cmd/=operations!!step cmd = Left "lifecycle operation/order mismatch"
 | Just cmd==prior = Right False
 | step cmd/=maybe 0 ((+1).step) prior = Left "lifecycle stale/skipped/mutated step"
 | prior/=Nothing && not complete = Left "lifecycle prior phase incomplete"
 | otherwise = Right True

readyMatches :: R.Probe -> R.Observation -> Bool
readyMatches p o =
 R.obsState o==4 && R.obsStatus o==0 && R.obsMask o==63 && R.obsReady o>0 &&
 R.obsEpoch o==R.keyEpoch(R.probeKey p) &&
 R.obsObject o==R.keyGeneration(R.probeKey p) &&
 R.obsSource o==R.probeSource p && R.obsCaptured o==R.probeRevisions p
