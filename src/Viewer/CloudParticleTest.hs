{-# LANGUAGE BangPatterns #-}

-- | Avatar cloud-placeholder wiring (DEFAULT-ON; opt-out @OPENGIRL_CLOUD_PLACEHOLDER=0@).
--
-- Replaces un-loaded ("held") avatars with the SL "you are a cloud" placeholder so a
-- loading avatar reads as a soft cloud instead of vanishing. Two render-thread jobs:
--
--   * 'tickCloudSprite' — one-time decode+upload of the shared cloud sprite
--     (@cloud-particle.j2c@) under a synthetic UUID, then retry-bind it to the engine
--     particle system's set-2 sampler until GPU-resident. Until bound, the particle
--     render pass no-ops, so this is a soft prerequisite (clouds appear once it binds).
--   * 'syncCloudPlaceholders' — reconcile the current held-avatar set (UUID + world
--     position) into stable per-UUID engine particle sources. The engine diffs the set
--     (create new / reposition existing / destroy departed), so per-avatar churn never
--     leaks allocator slots and a held avatar keeps ONE cloud that follows it.
--
-- Both fully self-disable when opted out, so the feature ships clean.
module Viewer.CloudParticleTest
  ( cloudPlaceholderEnabled
  , cloudDrawnEnabled
  , cloudUntilLoadedEnabled
  , readCloudKeepAvatarIds
  , filterHeldPresent
  , tickCloudSprite
  , syncCloudPlaceholders
    -- * Load-completeness signal (owner full-load bench fix, 2026-09-07)
  , recordCloudLoadState
  , readCloudHeldCount
  , readCloudTotalCount
  ) where

import Control.Exception (try, SomeException)
import Control.Monad (when)
import Data.IORef
import qualified Data.IntSet as IntSet
import Data.Word (Word32, Word64, Word8)
import Foreign (Ptr, allocaArray, castPtr, peekArray, withForeignPtr)
import Foreign.C.Types (CFloat)
import Foreign.Marshal.Array (withArray)
import System.Directory (doesFileExist)
import System.Environment (lookupEnv, getExecutablePath)
import System.FilePath (takeDirectory, (</>))
import System.IO (hPutStrLn, stderr)
import System.IO.Unsafe (unsafePerformIO)
import qualified Data.ByteString as BS

import LLImage.OpenJPEG (decodeJ2K)
import LLCommon.UUID (LLUUID, uuidFromString, uuidBytes)
import Renderer.FFI
  ( rendererQueueTextureUpload
  , rendererLookupTexture
  , rendererSetCloudParticleTexture
  , rendererSyncCloudParticleSources
  )

-- | Master opt-out. Default ON; @OPENGIRL_CLOUD_PLACEHOLDER=0@ disables the whole
-- feature (sprite upload + held-avatar sync). Per the project rule, features ship
-- default-ON and a flag, if any, is an opt-OUT.
{-# NOINLINE cloudPlaceholderEnabled #-}
cloudPlaceholderEnabled :: Bool
cloudPlaceholderEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_CLOUD_PLACEHOLDER"
  pure (v /= Just "0")

-- Retire the loading cloud once actual retained body commands exist, even
-- while the full asset audit is incomplete. Existing global cloud/load opt-outs
-- still apply; CLOUD_DRAWN=0 restores the previous strict cloud policy for A/B.
{-# NOINLINE cloudDrawnEnabled #-}
cloudDrawnEnabled :: Bool
cloudDrawnEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_CLOUD_DRAWN"
  pure (v /= Just "0")

-- | [MUDDY P] (lane-GUI 2026-12-20; owner: "supposed to stay there until they load"). A committed body part no longer
-- retires the cloud while the avatar census still keeps that avatar: [MUDDY P v2] (Envy 12-20, hole 2) the census's
-- CLOUD-KEEP set = waiting avatars that still owe body geometry or an own bake (permanently dropped and capture-limited
-- assets are not owed; other textures never keep it), never seen geometry-complete, inside a 180 s no-progress timeout
-- (engine/avatar_wait.cpp cloudKeepRec). A partial avatar keeps its cloud until ALL its owed geometry arrives. Default
-- ON; @OPENGIRL_CLOUD_UNTIL_LOADED=0@ restores the CLOUD_DRAWN rule exactly (any committed body part retires it).
{-# NOINLINE cloudUntilLoadedEnabled #-}
cloudUntilLoadedEnabled :: Bool
cloudUntilLoadedEnabled = unsafePerformIO $ do
  v <- lookupEnv "OPENGIRL_CLOUD_UNTIL_LOADED"
  pure (v /= Just "0")

foreign import ccall unsafe "engine_avwait_budget_held_ids"
  c_engine_avwait_budget_held_ids :: Ptr Word32 -> Word32 -> IO Word32

-- | [MUDDY P v2] the local ids of the last census's (every 120 frames) CLOUD-KEEP set. The export keeps its v1 name
-- (engine_avwait_budget_held_ids) so the FFI and its stubs do not change. One crossing, a copy taken under the census
-- registry's mutex; census and caller are both on hs-render (PIN_RENDER).
readCloudKeepAvatarIds :: IO IntSet.IntSet
readCloudKeepAvatarIds = allocaArray (fromIntegral cloudKeepCap) $ \buf -> do
  n <- c_engine_avwait_budget_held_ids buf cloudKeepCap
  ids <- peekArray (fromIntegral (min n cloudKeepCap)) buf
  pure $! IntSet.fromList (map fromIntegral ids)
  where cloudKeepCap = 1024 :: Word32

foreign import ccall unsafe "engine_cloud_held_filter"
  c_engine_cloud_held_filter :: Ptr Word8 -> Ptr Word32 -> Word32 -> Ptr Word8 -> IO Word32

-- | [MUDDY P v5 KILLFILTER] (Envy 12-21) a server kill beats EVERY cloud path. Given the non-self rows that passed
-- cloudHeld (uuid, local id), one Bool per row, in order: True = that avatar (same uuid AND lid) is in the engine's scene
-- store now. A killed avatar's swept row is False on the first frame after the kill, whichever cloudHeld clause held it.
-- Default ON; @OPENGIRL_CLOUD_KILL_FILTER=0@ (engine side) keeps every row (the MOCK arm) and only witnesses. Called once
-- per cloud block, also with no rows (the engine's ghost witness reads the held-row history). One crossing; PIN_RENDER
-- (the cloud block on hs-render). The result list is forced before return: no thunk leaves this call.
filterHeldPresent :: [(LLUUID, Word32)] -> IO [Bool]
filterHeldPresent rows = do
  let !n      = length rows
      !uuidBS = BS.concat (map (uuidBytes . fst) rows)            -- n*16 bytes
  BS.useAsCString uuidBS $ \uuidPtr ->
    withArray (map snd rows) $ \lidPtr ->
      allocaArray (max 1 n) $ \keepPtr -> do
        _ <- c_engine_cloud_held_filter (castPtr uuidPtr) lidPtr (fromIntegral n) keepPtr
        ks <- peekArray n keepPtr
        let bs = map (/= (0 :: Word8)) ks
        foldr seq () bs `seq` pure bs

-- ── Load-completeness signal (owner full-load bench fix, 2026-09-07) ────────────
--
-- The particle-cloud placeholder set IS the "scene not yet loaded" signal: an
-- avatar renders as a cloud precisely while its body is not yet drawn (held). The
-- CAM_STRESS settle gate reads the last-observed cloud (held-avatar) count to decide
-- when the scene is fully loaded and the torture movement may begin. These are
-- render-thread-only IORefs written by 'syncCloudPlaceholders''s caller each
-- cache-miss frame (the frame that recomputes the held set) and read by the camera
-- update block one frame later; both live on hs-render so no cross-thread hazard.
-- @-1@ = never computed yet (settle must not fire on the pre-population window).
{-# NOINLINE cloudHeldCountRef #-}
cloudHeldCountRef :: IORef Int
cloudHeldCountRef = unsafePerformIO (newIORef (-1))

{-# NOINLINE cloudTotalCountRef #-}
cloudTotalCountRef :: IORef Int
cloudTotalCountRef = unsafePerformIO (newIORef 0)

-- | Record this frame's cloud (held-avatar) count and total avatar count. Called on
-- the render thread from the cloud-sync leaf right after the held set is computed.
recordCloudLoadState :: Int -> Int -> IO ()
recordCloudLoadState !cloudN !totalAv = do
  writeIORef cloudHeldCountRef cloudN
  writeIORef cloudTotalCountRef totalAv
{-# INLINE recordCloudLoadState #-}

-- | Last-observed cloud (held-avatar) count. @-1@ until first computed. Scene fully
-- loaded ⟺ this reaches 0 (or a small floor).
readCloudHeldCount :: IO Int
readCloudHeldCount = readIORef cloudHeldCountRef
{-# INLINE readCloudHeldCount #-}

-- | Last-observed total avatar count (denominator for loaded%).
readCloudTotalCount :: IO Int
readCloudTotalCount = readIORef cloudTotalCountRef
{-# INLINE readCloudTotalCount #-}

-- One-time sprite-setup state machine.
data CloudSpriteState
  = CSInit       -- ^ not yet started
  | CSDisabled   -- ^ opted out, or a setup failure — permanent no-op
  | CSUploaded   -- ^ sprite queued for upload; retrying the sampler bind
  | CSBound      -- ^ bound — done
  deriving (Eq)

{-# NOINLINE cloudSpriteRef #-}
cloudSpriteRef :: IORef CloudSpriteState
cloudSpriteRef = unsafePerformIO (newIORef CSInit)

-- Synthetic UUID for the cloud sprite (won't collide with SL asset UUIDs).
cloudUuidStr :: String
cloudUuidStr = "c10dc10d-0000-4000-8000-000000000001"

-- Resolve the cloud sprite. The viewer chdir's to the exe dir at startup and copy_deps
-- deploys the asset there, so prefer the exe dir; fall back to the CWD (dev launch from
-- the repo root). Returns Nothing if it can't be found — the caller then disables cleanly.
resolveCloudAsset :: IO (Maybe FilePath)
resolveCloudAsset = do
  exeDir <- takeDirectory <$> getExecutablePath
  pickFirst [ exeDir </> "cloud-particle.j2c", "cloud-particle.j2c" ]
  where
    pickFirst []     = pure Nothing
    pickFirst (p:ps) = do e <- doesFileExist p; if e then pure (Just p) else pickFirst ps

-- | Called once per frame on the render thread. Decodes + uploads the cloud sprite,
-- then binds it to the particle sampler. No-op once bound or opted out.
tickCloudSprite :: IO ()
tickCloudSprite = do
  st <- readIORef cloudSpriteRef
  case st of
    CSDisabled -> pure ()
    CSBound    -> pure ()
    CSInit     ->
      if cloudPlaceholderEnabled
        then do
          ok <- uploadCloud
          writeIORef cloudSpriteRef (if ok then CSUploaded else CSDisabled)
        else writeIORef cloudSpriteRef CSDisabled
    CSUploaded -> do
      mh <- lookupCloudHandle
      case mh of
        Nothing -> writeIORef cloudSpriteRef CSDisabled
        Just h  -> do
          r <- rendererSetCloudParticleTexture h
          when (r == 1) $ do
            writeIORef cloudSpriteRef CSBound
            hPutStrLn stderr "[Cloud] sprite bound to particle system"

-- | Reconcile the held-avatar set into engine cloud sources. @held@ is every
-- currently-held/loading avatar as (UUID, world XYZ). An empty list destroys all
-- clouds (everyone loaded). No-op when opted out. Render thread.
syncCloudPlaceholders :: [(LLUUID, (Float, Float, Float))] -> IO ()
syncCloudPlaceholders held
  | not cloudPlaceholderEnabled = pure ()
  | otherwise = do
      let !n      = length held
          !uuidBS = BS.concat (map (uuidBytes . fst) held)            -- n*16 bytes
          posList = concatMap (\(_, (x,y,z)) ->
                                 [realToFrac x, realToFrac y, realToFrac z]) held :: [CFloat]
      BS.useAsCString uuidBS $ \uuidPtr ->
        withArray posList $ \posPtr ->
          rendererSyncCloudParticleSources (castPtr uuidPtr) posPtr (fromIntegral n)

-- Decode the cloud .j2c and queue it for GPU upload under the synthetic UUID. Fully
-- exception-safe: a missing/undecodable asset disables the feature (returns False) but
-- NEVER crashes the viewer — this runs on the render thread.
uploadCloud :: IO Bool
uploadCloud = do
  r <- try go :: IO (Either SomeException Bool)
  case r of
    Right ok -> pure ok
    Left e   -> hPutStrLn stderr ("[Cloud] sprite setup failed (disabling): " ++ show e)
                  >> pure False
  where
   go =
    case uuidFromString cloudUuidStr of
      Nothing -> hPutStrLn stderr "[Cloud] bad synthetic UUID" >> pure False
      Just uuid -> do
        mPath <- resolveCloudAsset
        case mPath of
          Nothing   -> do
            hPutStrLn stderr "[Cloud] cloud-particle.j2c not found (exe dir / CWD) — using GENERATED sprite"
            queueGenerated uuid
          Just path -> do
            j2c <- BS.readFile path
            mDec <- decodeJ2K j2c
            case mDec of
              Nothing -> do
                hPutStrLn stderr "[Cloud] J2K decode failed — using GENERATED sprite"
                queueGenerated uuid
              Just (w, h, rgbaFP) -> do
                let !uuidBS = uuidBytes uuid
                BS.useAsCString uuidBS $ \uuidPtr ->
                  withForeignPtr rgbaFP $ \rgbaPtr -> do
                    _ <- rendererQueueTextureUpload
                           (castPtr uuidPtr)
                           (castPtr rgbaPtr)
                           (fromIntegral w)
                           (fromIntegral h)
                           4                -- RGBA channels
                           0                -- discard level
                           (0.0 :: CFloat)  -- distSq: highest priority
                           0                -- inFrustum: unknown
                           0                -- allowDowngrade
                    hPutStrLn stderr ("[Cloud] queued cloud sprite upload "
                                      ++ show w ++ "x" ++ show h ++ " from " ++ path)
                    pure True

-- Queue the procedurally-generated fallback sprite. Per-machine provisioning of
-- the LL-copyrighted .j2c can lag (it never travels with the repo — gitignored);
-- the loading-cloud feature must not silently die with it (yeuph 2026-07-17).
queueGenerated :: LLUUID -> IO Bool
queueGenerated uuid = do
  let !uuidBS = uuidBytes uuid
      n = 64 :: Int
      !rgba = generateCloudRGBA n
  BS.useAsCString uuidBS $ \uuidPtr ->
    BS.useAsCString rgba $ \rgbaPtr -> do
      _ <- rendererQueueTextureUpload
             (castPtr uuidPtr)
             (castPtr rgbaPtr)
             (fromIntegral n)
             (fromIntegral n)
             4                -- RGBA channels
             0                -- discard level
             (0.0 :: CFloat)  -- distSq: highest priority
             0                -- inFrustum: unknown
             0                -- allowDowngrade
      hPutStrLn stderr ("[Cloud] queued GENERATED sprite " ++ show n ++ "x" ++ show n)
      pure True

-- 64x64 soft cloud puff: white, full alpha to r=0.35 then cosine falloff to the
-- rim, with a low-amplitude deterministic wisp modulation so it reads as vapor
-- rather than a flat disc. No RNG — byte-reproducible across runs. ~16KB once.
generateCloudRGBA :: Int -> BS.ByteString
generateCloudRGBA n = BS.pack (concatMap px [0 .. n*n - 1])
  where
    c = fromIntegral (n - 1) / 2 :: Float
    px i =
      let x = i `mod` n
          y = i `div` n
          dx = (fromIntegral x - c) / c
          dy = (fromIntegral y - c) / c
          d  = sqrt (dx*dx + dy*dy)
          t  = max 0 (min 1 ((d - 0.35) / 0.65))
          fall = 0.5 * (1 + cos (pi * t))
          wisp = 0.85 + 0.15 * sin (7.3*dx + 11.1*dy) * cos (9.7*dy - 5.3*dx)
          a  = round (200 * fall * wisp) :: Word8
      in [255, 255, 255, a]

-- Look up the cloud sprite's GPU handle (0 / INVALID_TEXTURE until resident).
lookupCloudHandle :: IO (Maybe Word64)
lookupCloudHandle =
  case uuidFromString cloudUuidStr of
    Nothing -> pure Nothing
    Just uuid -> do
      let !uuidBS = uuidBytes uuid
      h <- BS.useAsCString uuidBS $ \uuidPtr -> rendererLookupTexture (castPtr uuidPtr)
      pure (Just h)
