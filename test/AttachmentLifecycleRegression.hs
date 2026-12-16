{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ForeignFunctionInterface #-}
module Main where

import Control.Monad (forM_, unless)
import Control.Concurrent (threadDelay)
import qualified Data.ByteString as B
import Data.IORef
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Time.Clock (getCurrentTime)
import Data.Word (Word32)
import Foreign
import Linear.Matrix (identity)
import System.Directory (createDirectoryIfMissing, withCurrentDirectory)
import LLCommon.UUID (LLUUID(..))
import Viewer.AvatarCache (CachedAttachment(..), snapshotAttachments)
import qualified Viewer.AvatarAttachmentCache as A
import Viewer.SceneTypes
import Viewer.SceneFFI
import Viewer.HudCache (newHudCache, hudCacheTick)

foreign import ccall "scene_part_shelter_admit" admit :: Word32 -> IO Word32

check label ok = unless ok (error label)
uuid tag = LLUUID (B.pack (tag : replicate 14 0 ++ [tag]))
object lid tag pc parent = allocaBytes cSceneObjectSize $ \p -> do
  fillBytes p 0 cSceneObjectSize
  c <- peek p
  pure (cToSceneObject c) {soLocalID=lid,soFullID=uuid tag,soPCode=pc,
    soParentID=parent,soState=if parent==0 then 0 else 1,
    soScaleX=1,soScaleY=1,soScaleZ=1,soRotW=1}

main = do
  body <- object 2000 81 47 0
  arm <- object 2001 82 9 2000
  sibling <- object 2002 83 9 2000
  child <- object 2003 84 9 2001
  let retained = arm {soLocalID=0xFFE00000}
      mixed = M.fromList [(soLocalID o,o) | o <- [body,arm,retained,child]]
      snapshot = snapshotAttachments mixed 2000 (uuid 81)
  check "UUID dedup preserves child edge through alternate parent LocalID"
    (any (\ca -> caFullID ca==uuid 84 && caParentFullID ca==uuid 82) snapshot)
  forM_ [1..3::Int] $ \login -> do
    sceneClear
    ac <- A.newAttachmentCache
    mapM_ sceneInsert [body,arm,sibling,child {soState=0}]
    now <- getCurrentTime
    A.snapshotAll ac now >>= check "full source cache" . (==3)
    sceneRemove 2003
    sceneRemove 2001
    scenePartShelterRefresh (uuid 81) 2000 >>= check "native coverage deliberately smaller" . (==1)
    forM_ [2100,2200,2000] $ \dest -> do
      scenePartShelterArm (uuid 81)
      sceneClear
      A.clearRestored ac
      -- The loading gate expires before the avatar packet. No timed retry.
      A.restoreCached ac (uuid 81)
      -- Even a zero TTL/cap cannot evict the absent-but-expected SELF.
      A.expireStale ac now 0 (S.singleton (uuid 81))
      A.enforceCap ac 0 (S.singleton (uuid 81))
      sceneInsert body {soLocalID=dest}
      al <- sceneFindByUUID (uuid 82)
      cl <- sceneFindByUUID (uuid 84)
      check "late body restores root and child" (al/=0 && cl/=0)
      ch <- sceneGetObject cl
      check "restored child has resolvable parent" (maybe False ((==al).csoParentId) ch)
      A.restoreCached ac (uuid 81) >>= check "restore remains idempotent" . (==0)
      sceneInsert arm {soLocalID=dest+1,soParentID=dest}
      sceneGetObject al >>= check "world copy waits for graph readiness" . maybe False (const True)
      admit (dest+1)
      sceneGetObject cl >>= check "child follows admitted parent" . maybe False ((==dest+1).csoParentId)
      sceneInsert sibling {soLocalID=dest+2,soParentID=dest}
      admit (dest+2)
      -- Snapshot while a missing child still depends on continuity.
      A.snapshotAll ac now
      stored <- readIORef (A.acAllRef ac)
      check "next TP retains child UUID edge" (any (\ca -> caFullID ca==uuid 84 && caParentFullID ca==uuid 82)
        (fst (stored M.! uuid 81)))
      scenePartShelterRefresh (uuid 81) dest
      pure ()
    -- Expiry after same-UUID/same-ID promotion must preserve live wire rows.
    cl <- sceneFindByUUID (uuid 84)
    sceneInsert child {soLocalID=cl,soParentID=2001}
    A.expireByFullID ac (uuid 84)
    A.drainExpireQueue ac
    sceneGetObject cl >>= check "deferred expiry preserves promoted live UUID/ID" . maybe False (const True)
    stored <- readIORef (A.acAllRef ac)
    check "explicit expiry prunes future cached resurrection"
      (all ((/=uuid 84).caFullID) (fst (stored M.! uuid 81)))
    putStrLn ("ATTACHMENT-LIFECYCLE login="++show login++" first/second/return TP PASS")
  hudFixture

readScene = allocaArray 64 $ \p -> do
  n <- sceneGetNearbyObjects 0 0 0 10000 p 64
  rows <- mapM (fmap cToSceneObject . peekElemOff p) [0..fromIntegral n-1]
  pure (M.fromList [(soLocalID o,o) | o <- rows])

hudFixture = do
  let scratch="_stage1_pass3/hud-runtime"
  createDirectoryIfMissing True scratch
  withCurrentDirectory scratch $ do
    sceneClear
    ac <- A.newAttachmentCache
    hc <- newHudCache (uuid 101)
    body <- object 5000 101 47 0
    root0 <- object 5001 102 9 5000
    one <- object 5002 103 9 5001
    two <- object 5003 104 9 5001
    let root=root0 {soState=0xF1}
        rows=[body,root,one,two]
        snapshot=M.fromList [(soLocalID o,o) | o <- rows]
        hud=[(o,identity,(0,0,0),1) | o <- [root,one,two]]
    mapM_ sceneInsert rows
    -- Exercise actual persisted HUD production/cache ingress, in a scratch cwd.
    hudCacheTick hc ac snapshot hud 5000 27
    threadDelay 3200000
    hudCacheTick hc ac snapshot hud 5000 57
    sceneClear
    mapM_ sceneInsert [body,root]
    hc2 <- newHudCache (uuid 101)
    readScene >>= \s -> hudCacheTick hc2 ac s [] 5000 27
    first <- sceneFindByUUID (uuid 103)
    second <- sceneFindByUUID (uuid 104)
    check "disk HUD children restored" (first/=0 && second/=0)
    scenePartShelterIsSynthetic first >>= check "disk HUD uses native provenance"
    -- Force relocation BELOW the old range test. Reconciliation must not
    -- misclassify the moved copy as a real child and expire the entire HUD.
    other <- object first 105 9 0
    sceneInsert other
    moved <- sceneFindByUUID (uuid 103)
    check "HUD copy relocates below historical cutoff" (moved<0xFFE00000)
    readScene >>= \s -> hudCacheTick hc2 ac s [] 5000 57
    A.drainExpireQueue ac
    sceneGetObject second >>= check "synthetic relocation does not yield sibling" . maybe False (const True)
    sceneInsert one
    readScene >>= \s -> hudCacheTick hc2 ac s [] 5000 87
    A.drainExpireQueue ac
    sceneGetObject second >>= check "one same-UUID arrival preserves missing HUD sibling" . maybe False (const True)
    sceneInsert two
    scenePartShelterIsSynthetic 5003 >>= check "arrived HUD child is authoritative" . not
    epoch <- sceneCachedAttachmentEpoch
    sceneExpireCachedAttachment (uuid 104) epoch >>= check "HUD copies retired individually" . (==0)
    putStrLn "HUD-CACHE-LIFECYCLE persistence/relocation/partial-arrival PASS"
