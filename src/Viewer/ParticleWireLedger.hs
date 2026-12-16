module Viewer.ParticleWireLedger
 ( WireKey(..), WireEntry(..), WireLedger(..), emptyLedger, reconcileWires, reconcileFrame
 , particleRowReason ) where
import qualified Data.Map.Strict as M
import Data.Word
import Data.Int
import Renderer.ParticleWire (Wire(..))
import LLCommon.UUID (LLUUID,nullUUID)
import Control.Exception (SomeException,try,throwIO)

-- | Why a source does not draw ("" = it is drawn). Precedence: identity, parent pose,
-- simulation subset, sprite. The sprite comes LAST so that "SpriteNotPublished" means
-- "drawable as soon as its sprite is resident": exactly the set the sprite requester fetches.
particleRowReason :: Bool -> Bool -> Bool -> LLUUID -> Word64 -> String
particleRowReason matching posed supported tex handle
 | not matching = "MissingOrReusedSceneIdentity"
 | not posed = "UnresolvedParentTransform"
 | not supported = "UnsupportedSimulation"
 | tex==nullUUID = "UnboundNullSprite"
 | handle==0 = "SpriteNotPublished"
 | otherwise = ""
-- Each decision identity includes the actual published revision, resolved pose
-- and exact sprite handle. A failed admission is retained, not retried each frame.
data WireKey = WireKey !Integer !Integer !Wire deriving (Eq,Show)
data WireEntry = WireEntry !WireKey !(Either Int32 Word64) deriving (Eq,Show)
data WireLedger = WireLedger !Integer !(M.Map Word32 WireEntry) !(Maybe String) deriving Show
emptyLedger :: Integer -> WireLedger
emptyLedger e=WireLedger e M.empty Nothing
-- | One prepared frame. An UNSTABLE frame (a scene or publication write landed while it was prepared)
-- changes nothing: its rows are all unavailable, and reconciling them as "desired = none" would destroy
-- every live wire, restarting a busy live scene's particles from age 0 (lane-GRATE C4, 2026-11-04).
reconcileFrame :: Bool -> (Wire -> IO (Either Int32 Word64)) -> (Word64 -> IO Int32)
 -> (Word64 -> IO Int32) -> Integer -> M.Map Word32 WireKey
 -> WireLedger -> (WireLedger -> IO ()) -> IO WireLedger
reconcileFrame stable create destroy status epoch desired prior save
 | stable = reconcileWires create destroy status epoch desired prior save
 | otherwise = pure prior
reconcileWires :: (Wire -> IO (Either Int32 Word64)) -> (Word64 -> IO Int32)
 -> (Word64 -> IO Int32) -> Integer -> M.Map Word32 WireKey
 -> WireLedger -> (WireLedger -> IO ()) -> IO WireLedger
reconcileWires create destroy status epoch desired prior save = do
 let initial=case prior of WireLedger e _ _ | e/=epoch -> emptyLedger epoch; _ -> prior
 save initial
 retire initial (M.keys (entries initial)) >>= \s -> admit s (M.toAscList desired)
 where
 checked s action = do
  outcome<-try action
  case outcome of
   Right value -> pure value
   Left ex -> do
    let WireLedger e es _=s
    save (WireLedger e es (Just ("native effect outcome unknown: "++show (ex::SomeException))))
    throwIO ex
 samePublication (WireKey e r _) (WireKey e2 r2 _)=e==e2 && r==r2
 -- Position AND pose: a re-aimed static source is a moving source (same law, wire v2). Only ANGLE_CONE
 -- (pattern 8) carries a pose; every other pattern's Wire has identity (mkWire), so a rotation-only change
 -- leaves its key unchanged and it keeps its wire.
 position (WireKey _ _ (Wire _ _ pos rot _))=(pos,rot)
 entries (WireLedger _ es _)=es
 retire s []=pure s
 retire s@(WireLedger e es fault) (lid:rest)
  | fault/=Nothing = pure s
  | otherwise = case M.lookup lid es of
    Nothing -> retire s rest
    Just (WireEntry key result) | M.lookup lid desired==Just key -> do
      case result of
       Left _ -> retire s rest
       Right handle -> do
        code<-checked s (status handle)
        if code==0 then retire s rest else do
         let stopped=WireLedger e es (Just ("status unavailable: "++show code))
         save stopped;pure stopped
    Just (WireEntry oldKey result) -> do
      code<-checked s (either (const (pure 0)) destroy result)
      if code==0 || code==4 then do
       let moving=case M.lookup lid desired of
             Just key -> samePublication oldKey key &&
                         (position oldKey/=position key || result==Left 2)
             _ -> False
           nextEntries=case (moving,M.lookup lid desired) of
             (True,Just key) -> M.insert lid (WireEntry key (Left 2)) es
             _ -> M.delete lid es
           next=WireLedger e nextEntries Nothing
       save next;retire next rest
      else do
       let stopped=WireLedger e es (Just ("destroy unavailable: "++show code))
       save stopped;pure stopped
 admit s []=pure s
 admit s@(WireLedger e es fault) ((lid,key@(WireKey _ _ wire)):rest)
  | fault/=Nothing = pure s
  | M.member lid es = admit s rest
  | otherwise = do
    result<-checked s (create wire)
    let next=WireLedger e (M.insert lid (WireEntry key result) es) Nothing
    save next
    admit next rest
