-- | Storable instances for Vulkan engine types.
-- Matches renderer_c_api.h struct layouts exactly.
-- Use renderer_sizeof_* FFI calls to verify sizes at runtime.
module Renderer.Types
  ( -- * Handle types
    BufferHandle
  , TextureHandle
  , MaterialHandle
  , pattern INVALID_BUFFER
  , pattern INVALID_TEXTURE
  , pattern INVALID_MATERIAL
    -- * Enums
  , RenderLayer(..)
  , renderLayerToWord32
  , AlphaMode(..)
  , alphaModeToWord32
  , BufferType(..)
    -- * Structs
  , PBRVertex(..)
  , defaultPBRVertex
  , SkinnedPBRVertex(..)
  , mkSkinnedVert
  , TextureTransform(..)
  , defaultTextureTransform
  , MaterialParams(..)
  , defaultMaterialParams
  , CameraParams(..)
  , defaultVfov
  , DrawCommand(..)
  , defaultDrawCommand
  , SkinnedDrawCommand(..)
  , defaultSkinnedDrawCommand
  , RendererConfig(..)
  , EnvironmentParams(..)
  , LightData(..)
  , LightType(..)
  , SkyParams(..)
  , WaterParams(..)
    -- * Particle types
  , ParticleSourceHandle
  , ParticleSourceParams(..)
  , defaultParticleSourceParams
  ) where

import Foreign
import Data.Word
import qualified Data.ByteString as BS
import Linear (V4(..), M44)
import LLCommon.UUID (LLUUID(..))

-- ----------------------------------------------------------------
-- Handle types
-- ----------------------------------------------------------------

type BufferHandle   = Word64
type TextureHandle  = Word64
type MaterialHandle = Word64

pattern INVALID_BUFFER :: BufferHandle
pattern INVALID_BUFFER = 0

pattern INVALID_TEXTURE :: TextureHandle
pattern INVALID_TEXTURE = 0

pattern INVALID_MATERIAL :: MaterialHandle
pattern INVALID_MATERIAL = 0

-- ----------------------------------------------------------------
-- Enums
-- ----------------------------------------------------------------

data RenderLayer = RenderOpaque | RenderTransparent
  deriving (Show, Eq)

renderLayerToWord32 :: RenderLayer -> Word32
renderLayerToWord32 RenderOpaque      = 0
renderLayerToWord32 RenderTransparent = 1

word32ToRenderLayer :: Word32 -> RenderLayer
word32ToRenderLayer 1 = RenderTransparent
word32ToRenderLayer _ = RenderOpaque

data AlphaMode = AlphaModeOpaque | AlphaModeBlend | AlphaModeMask
  deriving (Show, Eq)

alphaModeToWord32 :: AlphaMode -> Word32
alphaModeToWord32 AlphaModeOpaque = 0
alphaModeToWord32 AlphaModeBlend  = 1
alphaModeToWord32 AlphaModeMask   = 2

word32ToAlphaMode :: Word32 -> AlphaMode
word32ToAlphaMode 1 = AlphaModeBlend
word32ToAlphaMode 2 = AlphaModeMask
word32ToAlphaMode _ = AlphaModeOpaque

data BufferType = BufferVertex | BufferIndex
  deriving (Show, Eq)

bufferTypeToWord32 :: BufferType -> Word32
bufferTypeToWord32 BufferVertex = 0
bufferTypeToWord32 BufferIndex  = 1

data LightType = LightDirectional | LightPoint
  deriving (Show, Eq)

-- ----------------------------------------------------------------
-- PBRVertex (52 bytes)
-- ----------------------------------------------------------------

data PBRVertex = PBRVertex
  { pvPos      :: !(Float, Float, Float)
  , pvNormal   :: !(Float, Float, Float)
  , pvTexCoord :: !(Float, Float)
  , pvTangent  :: !(Float, Float, Float, Float)
  , pvColor    :: !(Word8, Word8, Word8, Word8)
  } deriving (Show, Eq)

defaultPBRVertex :: PBRVertex
defaultPBRVertex = PBRVertex (0,0,0) (0,1,0) (0,0) (1,0,0,1) (255,255,255,255)

instance Storable PBRVertex where
  sizeOf    _ = 52
  alignment _ = 4
  peek p = do
    let fp = castPtr p :: Ptr Float
        bp = castPtr (p `plusPtr` 48) :: Ptr Word8
    px <- peekElemOff fp 0; py <- peekElemOff fp 1; pz <- peekElemOff fp 2
    nx <- peekElemOff fp 3; ny <- peekElemOff fp 4; nz <- peekElemOff fp 5
    u  <- peekElemOff fp 6; v  <- peekElemOff fp 7
    tx <- peekElemOff fp 8; ty <- peekElemOff fp 9
    tz <- peekElemOff fp 10; tw <- peekElemOff fp 11
    cr <- peekElemOff bp 0; cg <- peekElemOff bp 1
    cb <- peekElemOff bp 2; ca <- peekElemOff bp 3
    return $ PBRVertex (px,py,pz) (nx,ny,nz) (u,v) (tx,ty,tz,tw) (cr,cg,cb,ca)
  poke p (PBRVertex (px,py,pz) (nx,ny,nz) (u,v) (tx,ty,tz,tw) (cr,cg,cb,ca)) = do
    let fp = castPtr p :: Ptr Float
        bp = castPtr (p `plusPtr` 48) :: Ptr Word8
    pokeElemOff fp 0 px; pokeElemOff fp 1 py; pokeElemOff fp 2 pz
    pokeElemOff fp 3 nx; pokeElemOff fp 4 ny; pokeElemOff fp 5 nz
    pokeElemOff fp 6 u;  pokeElemOff fp 7 v
    pokeElemOff fp 8 tx; pokeElemOff fp 9 ty
    pokeElemOff fp 10 tz; pokeElemOff fp 11 tw
    pokeElemOff bp 0 cr; pokeElemOff bp 1 cg
    pokeElemOff bp 2 cb; pokeElemOff bp 3 ca

-- ----------------------------------------------------------------
-- SkinnedPBRVertex (84 bytes)
-- Layout: 52 (PBRVertex) + 16 (joint indices, 4×Word8 stored as 4×Word32
--         for VK_FORMAT_R32G32B32A32_UINT alignment) + 16 (4×Float weights)
-- ----------------------------------------------------------------

data SkinnedPBRVertex = SkinnedPBRVertex
  { spvPos          :: !(Float, Float, Float)
  , spvNormal       :: !(Float, Float, Float)
  , spvTexCoord     :: !(Float, Float)
  , spvTangent      :: !(Float, Float, Float, Float)
  , spvColor        :: !(Word8, Word8, Word8, Word8)
  , spvJointIndices :: !(Word8, Word8, Word8, Word8)
  , spvJointWeights :: !(Float, Float, Float, Float)
  } deriving (Show, Eq)

instance Storable SkinnedPBRVertex where
  sizeOf    _ = 84
  alignment _ = 4
  peek p = do
    -- PBRVertex portion (52 bytes)
    let fp = castPtr p :: Ptr Float
        bp = castPtr (p `plusPtr` 48) :: Ptr Word8
    px <- peekElemOff fp 0; py <- peekElemOff fp 1; pz <- peekElemOff fp 2
    nx <- peekElemOff fp 3; ny <- peekElemOff fp 4; nz <- peekElemOff fp 5
    u  <- peekElemOff fp 6; v  <- peekElemOff fp 7
    tx <- peekElemOff fp 8; ty <- peekElemOff fp 9
    tz <- peekElemOff fp 10; tw <- peekElemOff fp 11
    cr <- peekElemOff bp 0; cg <- peekElemOff bp 1
    cb <- peekElemOff bp 2; ca <- peekElemOff bp 3
    -- Joint indices at offset 52: 4×Word32, read low byte of each
    let jp = castPtr (p `plusPtr` 52) :: Ptr Word32
    j0 <- peekElemOff jp 0; j1 <- peekElemOff jp 1
    j2 <- peekElemOff jp 2; j3 <- peekElemOff jp 3
    -- Weights at offset 68: 4×Float
    let wp = castPtr (p `plusPtr` 68) :: Ptr Float
    w0 <- peekElemOff wp 0; w1 <- peekElemOff wp 1
    w2 <- peekElemOff wp 2; w3 <- peekElemOff wp 3
    return $ SkinnedPBRVertex
      (px,py,pz) (nx,ny,nz) (u,v) (tx,ty,tz,tw) (cr,cg,cb,ca)
      (fromIntegral j0, fromIntegral j1, fromIntegral j2, fromIntegral j3)
      (w0,w1,w2,w3)
  poke p (SkinnedPBRVertex (px,py,pz) (nx,ny,nz) (u,v) (tx,ty,tz,tw) (cr,cg,cb,ca)
                           (j0,j1,j2,j3) (w0,w1,w2,w3)) = do
    -- PBRVertex portion (52 bytes)
    let fp = castPtr p :: Ptr Float
        bp = castPtr (p `plusPtr` 48) :: Ptr Word8
    pokeElemOff fp 0 px; pokeElemOff fp 1 py; pokeElemOff fp 2 pz
    pokeElemOff fp 3 nx; pokeElemOff fp 4 ny; pokeElemOff fp 5 nz
    pokeElemOff fp 6 u;  pokeElemOff fp 7 v
    pokeElemOff fp 8 tx; pokeElemOff fp 9 ty
    pokeElemOff fp 10 tz; pokeElemOff fp 11 tw
    pokeElemOff bp 0 cr; pokeElemOff bp 1 cg
    pokeElemOff bp 2 cb; pokeElemOff bp 3 ca
    -- Joint indices at offset 52: store as 4×Word32
    let jp = castPtr (p `plusPtr` 52) :: Ptr Word32
    pokeElemOff jp 0 (fromIntegral j0 :: Word32)
    pokeElemOff jp 1 (fromIntegral j1 :: Word32)
    pokeElemOff jp 2 (fromIntegral j2 :: Word32)
    pokeElemOff jp 3 (fromIntegral j3 :: Word32)
    -- Weights at offset 68: 4×Float
    let wp = castPtr (p `plusPtr` 68) :: Ptr Float
    pokeElemOff wp 0 w0; pokeElemOff wp 1 w1
    pokeElemOff wp 2 w2; pokeElemOff wp 3 w3

-- | Construct a SkinnedPBRVertex from a PBRVertex plus joint indices and weights.
mkSkinnedVert :: PBRVertex
              -> (Word8, Word8, Word8, Word8)   -- ^ joint indices
              -> (Float, Float, Float, Float)    -- ^ joint weights
              -> SkinnedPBRVertex
mkSkinnedVert (PBRVertex pos norm tc tang col) joints weights =
  SkinnedPBRVertex pos norm tc tang col joints weights

-- ----------------------------------------------------------------
-- TextureTransform (20 bytes)
-- ----------------------------------------------------------------

data TextureTransform = TextureTransform
  { ttOffset   :: !(Float, Float)
  , ttScale    :: !(Float, Float)
  , ttRotation :: !Float
  } deriving (Show, Eq)

defaultTextureTransform :: TextureTransform
defaultTextureTransform = TextureTransform (0,0) (1,1) 0

instance Storable TextureTransform where
  sizeOf    _ = 20
  alignment _ = 4
  peek p = do
    let fp = castPtr p :: Ptr Float
    ox <- peekElemOff fp 0; oy <- peekElemOff fp 1
    sx <- peekElemOff fp 2; sy <- peekElemOff fp 3
    r  <- peekElemOff fp 4
    return $ TextureTransform (ox,oy) (sx,sy) r
  poke p (TextureTransform (ox,oy) (sx,sy) r) = do
    let fp = castPtr p :: Ptr Float
    pokeElemOff fp 0 ox; pokeElemOff fp 1 oy
    pokeElemOff fp 2 sx; pokeElemOff fp 3 sy
    pokeElemOff fp 4 r

-- ----------------------------------------------------------------
-- MaterialParams
-- Layout: 36 bytes scalars + 4 pad + 32 bytes handles + 8 bytes enum/float
--       + 3 bytes bools + 1 pad + 80 bytes uvTransform + 9 bytes PBR channel
--       scalars/flag + 4 KHR-order flags + 4 sampler codes + 3 tail pad,
--       then the append-only 112-byte clearcoat payload = 296
-- NOTE: exact size verified at runtime via renderer_sizeof_material_params
-- ----------------------------------------------------------------

data MaterialParams = MaterialParams
  { mpBaseColor     :: !(Float, Float, Float, Float)
  , mpMetallic      :: !Float
  , mpRoughness     :: !Float
  , mpEmissive      :: !(Float, Float, Float)
  , mpAlbedoTex     :: !TextureHandle
  , mpNormalTex     :: !TextureHandle
  , mpMRTex         :: !TextureHandle
  , mpEmissiveTex   :: !TextureHandle
  , mpAlphaMode     :: !AlphaMode
  , mpAlphaCutoff   :: !Float
  , mpDoubleSided   :: !Bool
  , mpFullbright    :: !Bool
  , mpIsPBR         :: !Bool
  , mpUVTransform   :: !(TextureTransform, TextureTransform, TextureTransform, TextureTransform)
  , mpNormalScale   :: !Float
  , mpOcclusionStrength :: !Float
  , mpHasOcclusionTexture :: !Bool
  , mpUVTransformIsKHR :: !(Bool, Bool, Bool, Bool)
  , mpSamplerCodes :: !(Word8, Word8, Word8, Word8)
  , mpClearcoatTex :: !TextureHandle
  , mpClearcoatRoughnessTex :: !TextureHandle
  , mpClearcoatNormalTex :: !TextureHandle
  , mpClearcoatFactor :: !Float
  , mpClearcoatRoughness :: !Float
  , mpClearcoatNormalScale :: !Float
  , mpHasClearcoatTexture :: !Bool
  , mpHasClearcoatRoughnessTexture :: !Bool
  , mpHasClearcoatNormalTexture :: !Bool
  , mpClearcoat :: !Bool
  , mpClearcoatUVTransform :: !(TextureTransform, TextureTransform, TextureTransform)
  , mpClearcoatUVTransformIsKHR :: !(Bool, Bool, Bool)
  , mpClearcoatSamplerCodes :: !(Word8, Word8, Word8)
  , mpTransmissionTex :: !TextureHandle
  , mpThicknessTex :: !TextureHandle
  , mpTransmissionFactor :: !Float
  , mpThicknessFactor :: !Float
  , mpAttenuationDistance :: !Float
  , mpAttenuationColor :: !(Float, Float, Float)
  , mpIor :: !Float
  , mpHasTransmissionTexture :: !Bool
  , mpHasThicknessTexture :: !Bool
  , mpTransmission :: !Bool
  , mpVolume :: !Bool
  , mpTransmissionUVTransform :: !TextureTransform
  , mpThicknessUVTransform :: !TextureTransform
  , mpTransmissionUVTransformIsKHR :: !Bool
  , mpThicknessUVTransformIsKHR :: !Bool
  , mpTransmissionSamplerCode :: !Word8
  , mpThicknessSamplerCode :: !Word8
  , mpLegacyAuthored :: !Word8
  } deriving (Show, Eq)

defaultMaterialParams :: MaterialParams
defaultMaterialParams = MaterialParams
  (1,1,1,1) 0 0.5 (0,0,0)
  INVALID_TEXTURE INVALID_TEXTURE INVALID_TEXTURE INVALID_TEXTURE
  AlphaModeOpaque 0.5 False False False
  (defaultTextureTransform, defaultTextureTransform, defaultTextureTransform, defaultTextureTransform)
  1.0 1.0 False (False,False,False,False) (0,0,0,0)
  INVALID_TEXTURE INVALID_TEXTURE INVALID_TEXTURE 0 0 1
  False False False False
  (defaultTextureTransform, defaultTextureTransform, defaultTextureTransform)
  (False,False,False) (0,0,0)
  INVALID_TEXTURE INVALID_TEXTURE 0 0 (1/0) (1,1,1) 1.5
  False False False False defaultTextureTransform defaultTextureTransform
  False False 0 0 0

instance Storable MaterialParams where
  -- Size must match C++ sizeof(MaterialParams). Verified at runtime.
  sizeOf    _ = 392
  alignment _ = 8
  peek p = do
    let fp = castPtr p :: Ptr Float
    br <- peekElemOff fp 0; bg <- peekElemOff fp 1
    bb <- peekElemOff fp 2; ba <- peekElemOff fp 3
    met <- peekElemOff fp 4; rou <- peekElemOff fp 5
    er <- peekElemOff fp 6; eg <- peekElemOff fp 7; eb <- peekElemOff fp 8
    -- Handles at offset 40 (after 4 bytes padding at offset 36)
    let hp = castPtr (p `plusPtr` 40) :: Ptr Word64
    alb <- peekElemOff hp 0; nor <- peekElemOff hp 1
    mr  <- peekElemOff hp 2; emi <- peekElemOff hp 3
    -- alphaMode at offset 72
    am <- peek (castPtr (p `plusPtr` 72) :: Ptr Word32)
    ac <- peek (castPtr (p `plusPtr` 76) :: Ptr Float)
    ds <- peek (p `plusPtr` 80 :: Ptr Word8)
    fb <- peek (p `plusPtr` 81 :: Ptr Word8)
    pb <- peek (p `plusPtr` 82 :: Ptr Word8)
    la <- peek (p `plusPtr` 83 :: Ptr Word8)
    -- uvTransform[4] at offset 84
    uv0 <- peek (castPtr (p `plusPtr` 84))
    uv1 <- peek (castPtr (p `plusPtr` 104))
    uv2 <- peek (castPtr (p `plusPtr` 124))
    uv3 <- peek (castPtr (p `plusPtr` 144))
    ns <- peek (castPtr (p `plusPtr` 164) :: Ptr Float)
    os <- peek (castPtr (p `plusPtr` 168) :: Ptr Float)
    ho <- peek (p `plusPtr` 172 :: Ptr Word8)
    k0 <- peek (p `plusPtr` 173 :: Ptr Word8)
    k1 <- peek (p `plusPtr` 174 :: Ptr Word8)
    k2 <- peek (p `plusPtr` 175 :: Ptr Word8)
    k3 <- peek (p `plusPtr` 176 :: Ptr Word8)
    s0 <- peek (p `plusPtr` 177 :: Ptr Word8)
    s1 <- peek (p `plusPtr` 178 :: Ptr Word8)
    s2 <- peek (p `plusPtr` 179 :: Ptr Word8)
    s3 <- peek (p `plusPtr` 180 :: Ptr Word8)
    let chp = castPtr (p `plusPtr` 184) :: Ptr Word64
    cc <- peekElemOff chp 0; ccr <- peekElemOff chp 1; ccn <- peekElemOff chp 2
    ccf <- peek (castPtr (p `plusPtr` 208) :: Ptr Float)
    ccrf <- peek (castPtr (p `plusPtr` 212) :: Ptr Float)
    ccns <- peek (castPtr (p `plusPtr` 216) :: Ptr Float)
    hc <- peek (p `plusPtr` 220 :: Ptr Word8)
    hcr <- peek (p `plusPtr` 221 :: Ptr Word8)
    hcn <- peek (p `plusPtr` 222 :: Ptr Word8)
    cce <- peek (p `plusPtr` 223 :: Ptr Word8)
    ccuv0 <- peek (castPtr (p `plusPtr` 224))
    ccuv1 <- peek (castPtr (p `plusPtr` 244))
    ccuv2 <- peek (castPtr (p `plusPtr` 264))
    cck0 <- peek (p `plusPtr` 284 :: Ptr Word8)
    cck1 <- peek (p `plusPtr` 285 :: Ptr Word8)
    cck2 <- peek (p `plusPtr` 286 :: Ptr Word8)
    ccs0 <- peek (p `plusPtr` 287 :: Ptr Word8)
    ccs1 <- peek (p `plusPtr` 288 :: Ptr Word8)
    ccs2 <- peek (p `plusPtr` 289 :: Ptr Word8)
    let tvp = castPtr (p `plusPtr` 296) :: Ptr Word64
    tx <- peekElemOff tvp 0; th <- peekElemOff tvp 1
    txf <- peek (castPtr (p `plusPtr` 312) :: Ptr Float)
    thf <- peek (castPtr (p `plusPtr` 316) :: Ptr Float)
    ad <- peek (castPtr (p `plusPtr` 320) :: Ptr Float)
    ar <- peek (castPtr (p `plusPtr` 324) :: Ptr Float)
    ag <- peek (castPtr (p `plusPtr` 328) :: Ptr Float)
    ab <- peek (castPtr (p `plusPtr` 332) :: Ptr Float)
    io <- peek (castPtr (p `plusPtr` 336) :: Ptr Float)
    htx <- peek (p `plusPtr` 340 :: Ptr Word8)
    hth <- peek (p `plusPtr` 341 :: Ptr Word8)
    txe <- peek (p `plusPtr` 342 :: Ptr Word8)
    voe <- peek (p `plusPtr` 343 :: Ptr Word8)
    txuv <- peek (castPtr (p `plusPtr` 344))
    thuv <- peek (castPtr (p `plusPtr` 364))
    txk <- peek (p `plusPtr` 384 :: Ptr Word8)
    thk <- peek (p `plusPtr` 385 :: Ptr Word8)
    txs <- peek (p `plusPtr` 386 :: Ptr Word8)
    ths <- peek (p `plusPtr` 387 :: Ptr Word8)
    return $ MaterialParams
      (br,bg,bb,ba) met rou (er,eg,eb)
      alb nor mr emi
      (word32ToAlphaMode am) ac (ds /= 0) (fb /= 0) (pb /= 0)
      (uv0, uv1, uv2, uv3)
      ns os (ho /= 0) (k0 /= 0, k1 /= 0, k2 /= 0, k3 /= 0)
      (s0,s1,s2,s3)
      cc ccr ccn ccf ccrf ccns (hc /= 0) (hcr /= 0) (hcn /= 0) (cce /= 0)
      (ccuv0,ccuv1,ccuv2) (cck0 /= 0,cck1 /= 0,cck2 /= 0) (ccs0,ccs1,ccs2)
      tx th txf thf ad (ar,ag,ab) io (htx /= 0) (hth /= 0) (txe /= 0) (voe /= 0)
      txuv thuv (txk /= 0) (thk /= 0) txs ths la
  poke p (MaterialParams (br,bg,bb,ba) met rou (er,eg,eb) alb nor mr emi am ac ds fb pb
                         (uv0,uv1,uv2,uv3) ns os ho (k0,k1,k2,k3) (s0,s1,s2,s3)
                         cc ccr ccn ccf ccrf ccns hc hcr hcn cce
                         (ccuv0,ccuv1,ccuv2) (cck0,cck1,cck2) (ccs0,ccs1,ccs2)
                         tx th txf thf ad (ar,ag,ab) io htx hth txe voe
                         txuv thuv txk thk txs ths la) = do
    let fp = castPtr p :: Ptr Float
    pokeElemOff fp 0 br; pokeElemOff fp 1 bg
    pokeElemOff fp 2 bb; pokeElemOff fp 3 ba
    pokeElemOff fp 4 met; pokeElemOff fp 5 rou
    pokeElemOff fp 6 er; pokeElemOff fp 7 eg; pokeElemOff fp 8 eb
    -- 4 bytes padding at offset 36 (zero it)
    poke (castPtr (p `plusPtr` 36) :: Ptr Word32) (0 :: Word32)
    let hp = castPtr (p `plusPtr` 40) :: Ptr Word64
    pokeElemOff hp 0 alb; pokeElemOff hp 1 nor
    pokeElemOff hp 2 mr;  pokeElemOff hp 3 emi
    poke (castPtr (p `plusPtr` 72) :: Ptr Word32) (alphaModeToWord32 am)
    poke (castPtr (p `plusPtr` 76) :: Ptr Float) ac
    poke (p `plusPtr` 80 :: Ptr Word8) (if ds then 1 else 0)
    poke (p `plusPtr` 81 :: Ptr Word8) (if fb then 1 else 0)
    poke (p `plusPtr` 82 :: Ptr Word8) (if pb then 1 else 0)
    poke (p `plusPtr` 83 :: Ptr Word8) la
    poke (castPtr (p `plusPtr` 84))  uv0
    poke (castPtr (p `plusPtr` 104)) uv1
    poke (castPtr (p `plusPtr` 124)) uv2
    poke (castPtr (p `plusPtr` 144)) uv3
    poke (castPtr (p `plusPtr` 164) :: Ptr Float) ns
    poke (castPtr (p `plusPtr` 168) :: Ptr Float) os
    poke (p `plusPtr` 172 :: Ptr Word8) (if ho then 1 else 0)
    poke (p `plusPtr` 173 :: Ptr Word8) (if k0 then 1 else 0)
    poke (p `plusPtr` 174 :: Ptr Word8) (if k1 then 1 else 0)
    poke (p `plusPtr` 175 :: Ptr Word8) (if k2 then 1 else 0)
    poke (p `plusPtr` 176 :: Ptr Word8) (if k3 then 1 else 0)
    poke (p `plusPtr` 177 :: Ptr Word8) s0
    poke (p `plusPtr` 178 :: Ptr Word8) s1
    poke (p `plusPtr` 179 :: Ptr Word8) s2
    poke (p `plusPtr` 180 :: Ptr Word8) s3
    mapM_ (\off -> poke (p `plusPtr` off :: Ptr Word8) (0 :: Word8)) [181..183]
    let chp = castPtr (p `plusPtr` 184) :: Ptr Word64
    pokeElemOff chp 0 cc; pokeElemOff chp 1 ccr; pokeElemOff chp 2 ccn
    poke (castPtr (p `plusPtr` 208) :: Ptr Float) ccf
    poke (castPtr (p `plusPtr` 212) :: Ptr Float) ccrf
    poke (castPtr (p `plusPtr` 216) :: Ptr Float) ccns
    poke (p `plusPtr` 220 :: Ptr Word8) (if hc then 1 else 0)
    poke (p `plusPtr` 221 :: Ptr Word8) (if hcr then 1 else 0)
    poke (p `plusPtr` 222 :: Ptr Word8) (if hcn then 1 else 0)
    poke (p `plusPtr` 223 :: Ptr Word8) (if cce then 1 else 0)
    poke (castPtr (p `plusPtr` 224)) ccuv0
    poke (castPtr (p `plusPtr` 244)) ccuv1
    poke (castPtr (p `plusPtr` 264)) ccuv2
    poke (p `plusPtr` 284 :: Ptr Word8) (if cck0 then 1 else 0)
    poke (p `plusPtr` 285 :: Ptr Word8) (if cck1 then 1 else 0)
    poke (p `plusPtr` 286 :: Ptr Word8) (if cck2 then 1 else 0)
    poke (p `plusPtr` 287 :: Ptr Word8) ccs0
    poke (p `plusPtr` 288 :: Ptr Word8) ccs1
    poke (p `plusPtr` 289 :: Ptr Word8) ccs2
    mapM_ (\off -> poke (p `plusPtr` off :: Ptr Word8) (0 :: Word8)) [290..295]
    let tvp = castPtr (p `plusPtr` 296) :: Ptr Word64
    pokeElemOff tvp 0 tx; pokeElemOff tvp 1 th
    poke (castPtr (p `plusPtr` 312) :: Ptr Float) txf
    poke (castPtr (p `plusPtr` 316) :: Ptr Float) thf
    poke (castPtr (p `plusPtr` 320) :: Ptr Float) ad
    poke (castPtr (p `plusPtr` 324) :: Ptr Float) ar
    poke (castPtr (p `plusPtr` 328) :: Ptr Float) ag
    poke (castPtr (p `plusPtr` 332) :: Ptr Float) ab
    poke (castPtr (p `plusPtr` 336) :: Ptr Float) io
    poke (p `plusPtr` 340 :: Ptr Word8) (if htx then 1 else 0)
    poke (p `plusPtr` 341 :: Ptr Word8) (if hth then 1 else 0)
    poke (p `plusPtr` 342 :: Ptr Word8) (if txe then 1 else 0)
    poke (p `plusPtr` 343 :: Ptr Word8) (if voe then 1 else 0)
    poke (castPtr (p `plusPtr` 344)) txuv
    poke (castPtr (p `plusPtr` 364)) thuv
    poke (p `plusPtr` 384 :: Ptr Word8) (if txk then 1 else 0)
    poke (p `plusPtr` 385 :: Ptr Word8) (if thk then 1 else 0)
    poke (p `plusPtr` 386 :: Ptr Word8) txs
    poke (p `plusPtr` 387 :: Ptr Word8) ths
    mapM_ (\off -> poke (p `plusPtr` off :: Ptr Word8) (0 :: Word8)) [388..391]

-- ----------------------------------------------------------------
-- CameraParams (140 bytes)
-- ----------------------------------------------------------------

-- | Default vertical field-of-view: 60° in radians. Single source for the
-- camera projection (Viewer.Camera) and the texture screen-MIP floor
-- (Viewer.TextureCache screenFloorDiscard). The 60·π/180 form preserves the
-- camera's historic bit pattern (radians 60).
{-# INLINE defaultVfov #-}
defaultVfov :: Float
defaultVfov = 60 * pi / 180

data CameraParams = CameraParams
  { cpViewMatrix :: ![Float]  -- 16 floats, column-major
  , cpProjMatrix :: ![Float]  -- 16 floats, column-major
  , cpPosition   :: !(Float, Float, Float)
  } deriving (Show, Eq)

instance Storable CameraParams where
  sizeOf    _ = 140
  alignment _ = 4
  peek p = do
    let fp = castPtr p :: Ptr Float
    view <- mapM (peekElemOff fp) [0..15]
    proj <- mapM (peekElemOff fp) [16..31]
    px <- peekElemOff fp 32; py <- peekElemOff fp 33; pz <- peekElemOff fp 34
    return $ CameraParams view proj (px,py,pz)
  poke p (CameraParams view proj (px,py,pz)) = do
    let fp = castPtr p :: Ptr Float
    mapM_ (\(i,v) -> pokeElemOff fp i v) (zip [0..] (take 16 (view ++ repeat 0)))
    mapM_ (\(i,v) -> pokeElemOff fp i v) (zip [16..] (take 16 (proj ++ repeat 0)))
    pokeElemOff fp 32 px; pokeElemOff fp 33 py; pokeElemOff fp 34 pz

-- ----------------------------------------------------------------
-- DrawCommand (128 bytes)
-- ----------------------------------------------------------------

data DrawCommand = DrawCommand
  { dcVertexBuffer :: !BufferHandle
  , dcIndexBuffer  :: !BufferHandle
  , dcFirstVertex  :: !Word32
  , dcVertexCount  :: !Word32
  , dcFirstIndex   :: !Word32
  , dcIndexCount   :: !Word32
  , dcMaterial     :: !MaterialHandle
  , dcModelMatrix  :: !(M44 Float)  -- poked as column-major
  , dcWorldCenter  :: !(Float, Float, Float)
  , dcWorldRadius  :: !Float
  , dcRenderLayer  :: !RenderLayer
  , dcIndex32      :: !Bool
  } deriving (Show, Eq)

defaultDrawCommand :: DrawCommand
defaultDrawCommand = DrawCommand
  INVALID_BUFFER INVALID_BUFFER
  0 0 0 0 INVALID_MATERIAL
  (V4 (V4 1 0 0 0) (V4 0 1 0 0) (V4 0 0 1 0) (V4 0 0 0 1))
  (0,0,0) 0 RenderOpaque False

instance Storable DrawCommand where
  sizeOf    _ = 128
  alignment _ = 8
  peek p = do
    let wp = castPtr p :: Ptr Word64
    vb <- peekElemOff wp 0
    ib <- peekElemOff wp 1
    let u32p = castPtr (p `plusPtr` 16) :: Ptr Word32
    fv <- peekElemOff u32p 0; vc <- peekElemOff u32p 1
    fi <- peekElemOff u32p 2; ic <- peekElemOff u32p 3
    mat <- peek (castPtr (p `plusPtr` 32) :: Ptr Word64)
    let fp = castPtr (p `plusPtr` 40) :: Ptr Float
    -- Read column-major floats back into row-major M44
    c00 <- peekElemOff fp 0;  c10 <- peekElemOff fp 1
    c20 <- peekElemOff fp 2;  c30 <- peekElemOff fp 3
    c01 <- peekElemOff fp 4;  c11 <- peekElemOff fp 5
    c21 <- peekElemOff fp 6;  c31 <- peekElemOff fp 7
    c02 <- peekElemOff fp 8;  c12 <- peekElemOff fp 9
    c22 <- peekElemOff fp 10; c32 <- peekElemOff fp 11
    c03 <- peekElemOff fp 12; c13 <- peekElemOff fp 13
    c23 <- peekElemOff fp 14; c33 <- peekElemOff fp 15
    let mm = V4 (V4 c00 c01 c02 c03)
                (V4 c10 c11 c12 c13)
                (V4 c20 c21 c22 c23)
                (V4 c30 c31 c32 c33)
    cx <- peekElemOff fp 16; cy <- peekElemOff fp 17; cz <- peekElemOff fp 18
    wr <- peekElemOff fp 19
    rl <- peek (castPtr (p `plusPtr` 120) :: Ptr Word32)
    i32 <- peek (p `plusPtr` 124 :: Ptr Word8)
    return $ DrawCommand vb ib fv vc fi ic mat mm (cx,cy,cz) wr
                         (word32ToRenderLayer rl) (i32 /= 0)
  poke p (DrawCommand vb ib fv vc fi ic mat mm (cx,cy,cz) wr rl i32) = do
    let wp = castPtr p :: Ptr Word64
    pokeElemOff wp 0 vb
    pokeElemOff wp 1 ib
    let u32p = castPtr (p `plusPtr` 16) :: Ptr Word32
    pokeElemOff u32p 0 fv; pokeElemOff u32p 1 vc
    pokeElemOff u32p 2 fi; pokeElemOff u32p 3 ic
    poke (castPtr (p `plusPtr` 32) :: Ptr Word64) mat
    -- Poke M44 as column-major (transpose row-major M44)
    let V4 (V4 r00 r01 r02 r03)
           (V4 r10 r11 r12 r13)
           (V4 r20 r21 r22 r23)
           (V4 r30 r31 r32 r33) = mm
        fp = castPtr (p `plusPtr` 40) :: Ptr Float
    pokeElemOff fp 0  r00; pokeElemOff fp 1  r10
    pokeElemOff fp 2  r20; pokeElemOff fp 3  r30
    pokeElemOff fp 4  r01; pokeElemOff fp 5  r11
    pokeElemOff fp 6  r21; pokeElemOff fp 7  r31
    pokeElemOff fp 8  r02; pokeElemOff fp 9  r12
    pokeElemOff fp 10 r22; pokeElemOff fp 11 r32
    pokeElemOff fp 12 r03; pokeElemOff fp 13 r13
    pokeElemOff fp 14 r23; pokeElemOff fp 15 r33
    pokeElemOff fp 16 cx; pokeElemOff fp 17 cy; pokeElemOff fp 18 cz
    pokeElemOff fp 19 wr
    poke (castPtr (p `plusPtr` 120) :: Ptr Word32) (renderLayerToWord32 rl)
    poke (p `plusPtr` 124 :: Ptr Word8) (if i32 then 1 else 0)
    -- Zero trailing padding
    poke (p `plusPtr` 125 :: Ptr Word8) 0
    poke (p `plusPtr` 126 :: Ptr Word8) 0
    poke (p `plusPtr` 127 :: Ptr Word8) 0

-- ----------------------------------------------------------------
-- SkinnedDrawCommand (128 bytes, matches C++ SkinnedDrawCommand)
-- ----------------------------------------------------------------

data SkinnedDrawCommand = SkinnedDrawCommand
  { sdcVertexBuffer  :: !BufferHandle
  , sdcIndexBuffer   :: !BufferHandle
  , sdcFirstVertex   :: !Word32
  , sdcVertexCount   :: !Word32
  , sdcFirstIndex    :: !Word32
  , sdcIndexCount    :: !Word32
  , sdcMaterial      :: !MaterialHandle
  , sdcModelMatrix   :: !(M44 Float)     -- poked as column-major
  , sdcRenderLayer   :: !RenderLayer
  , sdcIndex32       :: !Bool
  , sdcJointCount    :: !Word32
  , sdcJointMatrices :: !WordPtr        -- Ptr Float (pointer to joint matrices)
  -- OPENGIRL_GPU_SKIN_SPLIT: per-mesh invBind palette (Ptr Float). 0 ⇒ legacy
  -- pre-baked draw (engine writes a 0xFFFFFFFF sentinel offset; shader reads
  -- jointMatrices directly). MUST stay in lockstep with C++ SkinnedDrawCommand
  -- (renderer_types.h): jointMatrices @120, invBindMatrices @128, sizeof 136.
  , sdcInvBindMatrices :: !WordPtr      -- Ptr Float per-mesh invBind159; 0 when split OFF
  } deriving (Show)

defaultSkinnedDrawCommand :: SkinnedDrawCommand
defaultSkinnedDrawCommand = SkinnedDrawCommand 0 0 0 0 0 0 0
                              (V4 (V4 0 0 0 0) (V4 0 0 0 0) (V4 0 0 0 0) (V4 0 0 0 0))
                              RenderOpaque False 0 0 0

instance Storable SkinnedDrawCommand where
  sizeOf    _ = 136   -- OPENGIRL_GPU_SKIN_SPLIT: +invBindMatrices @128 (was 128)
  alignment _ = 8
  peek p = do
    let wp = castPtr p :: Ptr Word64
    vb <- peekElemOff wp 0
    ib <- peekElemOff wp 1
    let u32p = castPtr (p `plusPtr` 16) :: Ptr Word32
    fv <- peekElemOff u32p 0; vc <- peekElemOff u32p 1
    fi <- peekElemOff u32p 2; ic <- peekElemOff u32p 3
    mat <- peek (castPtr (p `plusPtr` 32) :: Ptr Word64)
    let fp = castPtr (p `plusPtr` 40) :: Ptr Float
    c00 <- peekElemOff fp 0;  c10 <- peekElemOff fp 1
    c20 <- peekElemOff fp 2;  c30 <- peekElemOff fp 3
    c01 <- peekElemOff fp 4;  c11 <- peekElemOff fp 5
    c21 <- peekElemOff fp 6;  c31 <- peekElemOff fp 7
    c02 <- peekElemOff fp 8;  c12 <- peekElemOff fp 9
    c22 <- peekElemOff fp 10; c32 <- peekElemOff fp 11
    c03 <- peekElemOff fp 12; c13 <- peekElemOff fp 13
    c23 <- peekElemOff fp 14; c33 <- peekElemOff fp 15
    let mm = V4 (V4 c00 c01 c02 c03)
                (V4 c10 c11 c12 c13)
                (V4 c20 c21 c22 c23)
                (V4 c30 c31 c32 c33)
    rl <- peek (castPtr (p `plusPtr` 104) :: Ptr Word32)
    i32 <- peek (p `plusPtr` 108 :: Ptr Word8)
    jc <- peek (castPtr (p `plusPtr` 112) :: Ptr Word32)
    jp <- peek (castPtr (p `plusPtr` 120) :: Ptr WordPtr)
    ibp <- peek (castPtr (p `plusPtr` 128) :: Ptr WordPtr)  -- OPENGIRL_GPU_SKIN_SPLIT
    return $ SkinnedDrawCommand vb ib fv vc fi ic mat mm
               (word32ToRenderLayer rl) (i32 /= 0) jc jp ibp
  poke p (SkinnedDrawCommand vb ib fv vc fi ic mat mm rl i32 jc jp ibp) = do
    let wp = castPtr p :: Ptr Word64
    pokeElemOff wp 0 vb
    pokeElemOff wp 1 ib
    let u32p = castPtr (p `plusPtr` 16) :: Ptr Word32
    pokeElemOff u32p 0 fv; pokeElemOff u32p 1 vc
    pokeElemOff u32p 2 fi; pokeElemOff u32p 3 ic
    poke (castPtr (p `plusPtr` 32) :: Ptr Word64) mat
    -- Poke M44 as column-major (transpose row-major M44)
    let V4 (V4 r00 r01 r02 r03)
           (V4 r10 r11 r12 r13)
           (V4 r20 r21 r22 r23)
           (V4 r30 r31 r32 r33) = mm
        fp = castPtr (p `plusPtr` 40) :: Ptr Float
    pokeElemOff fp 0  r00; pokeElemOff fp 1  r10
    pokeElemOff fp 2  r20; pokeElemOff fp 3  r30
    pokeElemOff fp 4  r01; pokeElemOff fp 5  r11
    pokeElemOff fp 6  r21; pokeElemOff fp 7  r31
    pokeElemOff fp 8  r02; pokeElemOff fp 9  r12
    pokeElemOff fp 10 r22; pokeElemOff fp 11 r32
    pokeElemOff fp 12 r03; pokeElemOff fp 13 r13
    pokeElemOff fp 14 r23; pokeElemOff fp 15 r33
    -- Zero padding between matrix end and renderLayer
    pokeElemOff fp 16 0; pokeElemOff fp 17 0; pokeElemOff fp 18 0; pokeElemOff fp 19 0
    poke (castPtr (p `plusPtr` 104) :: Ptr Word32) (renderLayerToWord32 rl)
    poke (p `plusPtr` 108 :: Ptr Word8) (if i32 then 1 else 0)
    -- Zero padding bytes 109-111
    poke (p `plusPtr` 109 :: Ptr Word8) 0
    poke (p `plusPtr` 110 :: Ptr Word8) 0
    poke (p `plusPtr` 111 :: Ptr Word8) 0
    poke (castPtr (p `plusPtr` 112) :: Ptr Word32) jc
    -- Zero padding bytes 116-119
    poke (p `plusPtr` 116 :: Ptr Word8) 0
    poke (p `plusPtr` 117 :: Ptr Word8) 0
    poke (p `plusPtr` 118 :: Ptr Word8) 0
    poke (p `plusPtr` 119 :: Ptr Word8) 0
    poke (castPtr (p `plusPtr` 120) :: Ptr WordPtr) jp
    poke (castPtr (p `plusPtr` 128) :: Ptr WordPtr) ibp  -- OPENGIRL_GPU_SKIN_SPLIT (@128, ends @136)

-- ----------------------------------------------------------------
-- RendererConfig
-- ----------------------------------------------------------------

data RendererConfig = RendererConfig
  { rcWindowHandle      :: !WordPtr
  , rcWidth             :: !Word32
  , rcHeight            :: !Word32
  , rcUseExternalSurface :: !Bool
  , rcVkSurfaceKHR      :: !WordPtr
  } deriving (Show, Eq)

instance Storable RendererConfig where
  -- void* + uint32 + uint32 + bool + pad + void* = 8+4+4+1+7+8 = 32 on 64-bit
  sizeOf    _ = 32
  alignment _ = 8
  peek p = do
    wh <- peek (castPtr p :: Ptr WordPtr)
    w  <- peek (castPtr (p `plusPtr` 8) :: Ptr Word32)
    h  <- peek (castPtr (p `plusPtr` 12) :: Ptr Word32)
    es <- peek (p `plusPtr` 16 :: Ptr Word8)
    sf <- peek (castPtr (p `plusPtr` 24) :: Ptr WordPtr)
    return $ RendererConfig wh w h (es /= 0) sf
  poke p (RendererConfig wh w h es sf) = do
    -- Zero the struct first to clear all padding
    let bp = castPtr p :: Ptr Word8
    mapM_ (\i -> pokeElemOff bp i (0 :: Word8)) [0..31]
    poke (castPtr p :: Ptr WordPtr) wh
    poke (castPtr (p `plusPtr` 8) :: Ptr Word32) w
    poke (castPtr (p `plusPtr` 12) :: Ptr Word32) h
    poke (p `plusPtr` 16 :: Ptr Word8) (if es then 1 else 0)
    poke (castPtr (p `plusPtr` 24) :: Ptr WordPtr) sf

-- ----------------------------------------------------------------
-- EnvironmentParams (28 bytes)
-- ----------------------------------------------------------------

data EnvironmentParams = EnvironmentParams
  { epSunDirection    :: !(Float, Float, Float)
  , epSunColor        :: !(Float, Float, Float)
  , epAmbientIntensity :: !Float
  } deriving (Show, Eq)

instance Storable EnvironmentParams where
  sizeOf    _ = 28
  alignment _ = 4
  peek p = do
    let fp = castPtr p :: Ptr Float
    sx <- peekElemOff fp 0; sy <- peekElemOff fp 1; sz <- peekElemOff fp 2
    cr <- peekElemOff fp 3; cg <- peekElemOff fp 4; cb <- peekElemOff fp 5
    ai <- peekElemOff fp 6
    return $ EnvironmentParams (sx,sy,sz) (cr,cg,cb) ai
  poke p (EnvironmentParams (sx,sy,sz) (cr,cg,cb) ai) = do
    let fp = castPtr p :: Ptr Float
    pokeElemOff fp 0 sx; pokeElemOff fp 1 sy; pokeElemOff fp 2 sz
    pokeElemOff fp 3 cr; pokeElemOff fp 4 cg; pokeElemOff fp 5 cb
    pokeElemOff fp 6 ai

-- ----------------------------------------------------------------
-- LightData (72 bytes) — lock-step with engine LightData / LightData_C
-- ----------------------------------------------------------------

-- | [LLAW 2026-10-01] Point lights carry AUTHORED SL values: intensity is the
-- wire byte /255 (the legacy law's x2 now lives in the engine's legacy arm),
-- falloff is the authored LIGHT falloff, and the projector fields come from the
-- LIGHT_IMAGE extra param ('ldConeCos' <= -1.5 = not a projector).
data LightData = LightData
  { ldType       :: !LightType
  , ldDirection  :: !(Float, Float, Float)
  , ldPosition   :: !(Float, Float, Float)
  , ldColor      :: !(Float, Float, Float)
  , ldIntensity  :: !Float
  , ldRadius     :: !Float
  , ldFalloff    :: !Float                  -- ^ authored LIGHT falloff (0-2)
  , ldAmbiance   :: !Float                  -- ^ projector ambiance
  , ldConeCos    :: !Float                  -- ^ projector cos(FOV/2); <= -1.5 = omni
  , ldAxis       :: !(Float, Float, Float)  -- ^ projector emission direction, engine space
  } deriving (Show, Eq)

instance Storable LightData where
  sizeOf    _ = 72
  alignment _ = 4
  peek p = do
    let fp = castPtr p :: Ptr Float
    t <- peek (castPtr p :: Ptr Word32)
    dx <- peekElemOff fp 1; dy <- peekElemOff fp 2; dz <- peekElemOff fp 3
    px <- peekElemOff fp 4; py <- peekElemOff fp 5; pz <- peekElemOff fp 6
    cr <- peekElemOff fp 7; cg <- peekElemOff fp 8; cb <- peekElemOff fp 9
    i  <- peekElemOff fp 10; r <- peekElemOff fp 11
    fo <- peekElemOff fp 12; am <- peekElemOff fp 13; cc <- peekElemOff fp 14
    ax <- peekElemOff fp 15; ay <- peekElemOff fp 16; az <- peekElemOff fp 17
    return $ LightData (if t == 0 then LightDirectional else LightPoint)
                       (dx,dy,dz) (px,py,pz) (cr,cg,cb) i r fo am cc (ax,ay,az)
  poke p (LightData t (dx,dy,dz) (px,py,pz) (cr,cg,cb) i r fo am cc (ax,ay,az)) = do
    let fp = castPtr p :: Ptr Float
    poke (castPtr p :: Ptr Word32) (case t of LightDirectional -> 0; LightPoint -> 1)
    pokeElemOff fp 1 dx; pokeElemOff fp 2 dy; pokeElemOff fp 3 dz
    pokeElemOff fp 4 px; pokeElemOff fp 5 py; pokeElemOff fp 6 pz
    pokeElemOff fp 7 cr; pokeElemOff fp 8 cg; pokeElemOff fp 9 cb
    pokeElemOff fp 10 i; pokeElemOff fp 11 r
    pokeElemOff fp 12 fo; pokeElemOff fp 13 am; pokeElemOff fp 14 cc
    pokeElemOff fp 15 ax; pokeElemOff fp 16 ay; pokeElemOff fp 17 az

-- ----------------------------------------------------------------
-- SkyParams (180 bytes)
-- ----------------------------------------------------------------

data SkyParams = SkyParams
  { spSunDirection       :: !(Float, Float, Float)
  , spMoonDirection      :: !(Float, Float, Float)
  , spSunlightColor      :: !(Float, Float, Float)
  , spAmbientColor       :: !(Float, Float, Float)
  , spBlueDensity        :: !(Float, Float, Float)
  , spBlueHorizon        :: !(Float, Float, Float)
  , spHazeDensity        :: !Float
  , spHazeHorizon        :: !Float
  , spCloudColor         :: !(Float, Float, Float)
  , spCloudShadow        :: !Float
  , spCloudScale         :: !Float
  , spSunScale           :: !Float
  , spGamma              :: !Float
  , spGlow               :: !(Float, Float, Float)
  , spMaxY               :: !Float
  , spDensityMultiplier  :: !Float
  , spDistanceMultiplier :: !Float
  , spMoonBrightness     :: !Float
  , spStarBrightness     :: !Float
  , spCloudDensity       :: !Float  -- bug-fsi-cloudy-sky 2026-05-17: scales procedural cloud coverage (0=clear sky, 1=heavy clouds). Parsed from cloud_pos_density1 in EEPParser.
  , spMoonScale          :: !Float
  , spSunTextureId       :: !LLUUID
  , spMoonTextureId      :: !LLUUID
  } deriving (Show, Eq)

instance Storable SkyParams where
  sizeOf    _ = 180  -- 37 floats plus two 16-byte UUIDs
  alignment _ = 4
  peek p = do
    let fp = castPtr p :: Ptr Float
    let g i = peekElemOff fp i
    sd  <- (,,) <$> g 0  <*> g 1  <*> g 2
    md  <- (,,) <$> g 3  <*> g 4  <*> g 5
    slc <- (,,) <$> g 6  <*> g 7  <*> g 8
    ac  <- (,,) <$> g 9  <*> g 10 <*> g 11
    bd  <- (,,) <$> g 12 <*> g 13 <*> g 14
    bh  <- (,,) <$> g 15 <*> g 16 <*> g 17
    hd  <- g 18; hh <- g 19
    cc  <- (,,) <$> g 20 <*> g 21 <*> g 22
    cs  <- g 23; csc <- g 24; ss <- g 25; gam <- g 26
    gl  <- (,,) <$> g 27 <*> g 28 <*> g 29
    my <- g 30; dm <- g 31; dim <- g 32; mb <- g 33; sb <- g 34
    cd <- g 35; ms <- g 36
    let readUUID offset = LLUUID . BS.pack <$>
          mapM (peekByteOff p . (offset +)) [0 .. 15]
    sunId <- readUUID 148
    moonId <- readUUID 164
    return $ SkyParams sd md slc ac bd bh hd hh cc cs csc ss gam gl my dm dim mb sb cd ms sunId moonId
  poke p (SkyParams (sd1,sd2,sd3) (md1,md2,md3) (sl1,sl2,sl3) (ac1,ac2,ac3)
                    (bd1,bd2,bd3) (bh1,bh2,bh3) hd hh (cc1,cc2,cc3) cs csc ss gam
                    (gl1,gl2,gl3) my dm dim mb sb cd ms sunId moonId) = do
    let fp = castPtr p :: Ptr Float
    let s i v = pokeElemOff fp i v
    s 0 sd1; s 1 sd2; s 2 sd3
    s 3 md1; s 4 md2; s 5 md3
    s 6 sl1; s 7 sl2; s 8 sl3
    s 9 ac1; s 10 ac2; s 11 ac3
    s 12 bd1; s 13 bd2; s 14 bd3
    s 15 bh1; s 16 bh2; s 17 bh3
    s 18 hd; s 19 hh
    s 20 cc1; s 21 cc2; s 22 cc3
    s 23 cs; s 24 csc; s 25 ss; s 26 gam
    s 27 gl1; s 28 gl2; s 29 gl3
    s 30 my; s 31 dm; s 32 dim; s 33 mb; s 34 sb
    s 35 cd; s 36 ms
    let writeUUID offset (LLUUID bytes) =
          mapM_ (\(i, byte) -> pokeByteOff p (offset + i) byte)
                (zip [0 :: Int ..] (BS.unpack bytes))
    writeUUID 148 sunId
    writeUUID 164 moonId

-- ----------------------------------------------------------------
-- WaterParams (96 bytes: the engine UBO's 5×vec4, then a texture id)
-- ----------------------------------------------------------------
--
-- Storable layout (matches WaterParams_C in renderer_types.h and the
-- engine SceneUBO waterParam0..4 vec4 slots in vk_context.h):
--
--   waterParam0: waterHeight, fogColor.rgb
--   waterParam1: fogDensity, normalScale.xyz
--   waterParam2: fresnelScale, fresnelOffset, phaseTime, blurMultiplier
--   waterParam3: waveDir1.xy, waveDir2.xy
--   waterParam4: scaleAbove, scaleBelow, underwaterFogMod, _pad
--   bytes 80..95: the id of the region's own wave picture, zeros = it uses the standard one

data WaterParams = WaterParams
  { wpWaterHeight      :: !Float
  , wpFogColor         :: !(Float, Float, Float)
  , wpFogDensity       :: !Float
  , wpNormalScale      :: !(Float, Float, Float)
  , wpFresnelScale     :: !Float
  , wpFresnelOffset    :: !Float
  , wpPhaseTime        :: !Float
  , wpBlurMultiplier   :: !Float
  , wpWaveDir1         :: !(Float, Float)
  , wpWaveDir2         :: !(Float, Float)
  , wpScaleAbove       :: !Float
  , wpScaleBelow       :: !Float
  , wpUnderwaterFogMod :: !Float
  , wpWaveTextureId    :: !LLUUID  -- ^ a creator's own wave picture, null = the standard one
  } deriving (Show, Eq)

instance Storable WaterParams where
  sizeOf    _ = 96  -- 5 vec4 × 16 bytes = 20 floats (19 used + 1 pad), then a 16-byte id
  alignment _ = 4
  peek p = do
    let fp = castPtr p :: Ptr Float
    let g i = peekElemOff fp i
    wh  <- g 0
    fc  <- (,,) <$> g 1 <*> g 2 <*> g 3
    fd  <- g 4
    ns  <- (,,) <$> g 5 <*> g 6 <*> g 7
    fsl <- g 8;  fo <- g 9;  pt <- g 10; bm <- g 11
    w1  <- (,) <$> g 12 <*> g 13
    w2  <- (,) <$> g 14 <*> g 15
    sa  <- g 16; sb <- g 17; um <- g 18
    waves <- LLUUID . BS.pack <$> mapM (peekByteOff p) [80 .. 95]
    return $ WaterParams wh fc fd ns fsl fo pt bm w1 w2 sa sb um waves
  poke p (WaterParams wh (fc1,fc2,fc3) fd (n1,n2,n3) fsl fo pt bm
                      (w11,w12) (w21,w22) sa sb um (LLUUID waves)) = do
    let fp = castPtr p :: Ptr Float
    let s i v = pokeElemOff fp i v
    s 0  wh
    s 1  fc1; s 2  fc2; s 3  fc3
    s 4  fd
    s 5  n1;  s 6  n2;  s 7  n3
    s 8  fsl; s 9  fo;  s 10 pt;  s 11 bm
    s 12 w11; s 13 w12; s 14 w21; s 15 w22
    s 16 sa;  s 17 sb;  s 18 um
    s 19 0.0  -- explicit pad-write so the byte is deterministic
    mapM_ (uncurry (pokeByteOff p)) (zip [80 ..] (BS.unpack waves))

-- ----------------------------------------------------------------
-- Particle types
-- ----------------------------------------------------------------

-- | Opaque handle to a particle source in the engine.
type ParticleSourceHandle = Word32

-- | Parameters for a particle source.  Matches ParticleSourceParams_C layout.
data ParticleSourceParams = ParticleSourceParams
  { pspPosition      :: !(Float, Float, Float)
  , pspVelocity      :: !(Float, Float, Float)
  , pspAcceleration  :: !(Float, Float, Float)
  , pspStartColor    :: !(Float, Float, Float, Float)
  , pspEndColor      :: !(Float, Float, Float, Float)
  , pspStartSize     :: !Float
  , pspEndSize       :: !Float
  , pspLifetime      :: !Float
  , pspBurstRate     :: !Float
  , pspBurstRadius   :: !Float
  , pspBurstSpeedMin :: !Float
  , pspBurstSpeedMax :: !Float
  , pspWindWeight    :: !Float
  , pspTexture       :: !Word64   -- ^ TextureHandle
  , pspMaxParticles  :: !Word32   -- ^ particle pool size (C: maxParticles @112)
  , pspFlags         :: !Word32   -- ^ bit0 additive, bit1 follow-source, bit2 ribbon (C: flags @116)
  } deriving (Show, Eq)

defaultParticleSourceParams :: ParticleSourceParams
defaultParticleSourceParams = ParticleSourceParams
  { pspPosition      = (0, 0, 0)
  , pspVelocity      = (0, 0, 0)
  , pspAcceleration  = (0, 0, 0)
  , pspStartColor    = (1, 1, 1, 1)
  , pspEndColor      = (1, 1, 1, 0)
  , pspStartSize     = 0.1
  , pspEndSize       = 0.1
  , pspLifetime      = 5.0
  , pspBurstRate     = 10.0
  , pspBurstRadius   = 0.0
  , pspBurstSpeedMin = 0.0
  , pspBurstSpeedMax = 1.0
  , pspWindWeight    = 0.0
  , pspTexture       = 0
  , pspMaxParticles  = 256
  , pspFlags         = 0
  }

-- | Size: 120 bytes (25 floats + 4 pad + uint64 texture + 2×uint32, 8-byte aligned).
-- H12 fix: previously declared 112 and omitted maxParticles/flags, so the
-- moment a Haskell call site marshalled it the C side (ParticleSourceParams_C,
-- renderer_c_api.h: maxParticles @112, flags @116) would read 8 bytes past the
-- Haskell-allocated struct. Layout now matches the C ABI exactly.
instance Storable ParticleSourceParams where
  sizeOf    _ = 120
  alignment _ = 8
  peek p = do
    let fp = castPtr p :: Ptr Float
    let g i = peekElemOff fp i
    pos  <- (,,)  <$> g 0  <*> g 1  <*> g 2
    vel  <- (,,)  <$> g 3  <*> g 4  <*> g 5
    acc  <- (,,)  <$> g 6  <*> g 7  <*> g 8
    sc   <- (,,,) <$> g 9  <*> g 10 <*> g 11 <*> g 12
    ec   <- (,,,) <$> g 13 <*> g 14 <*> g 15 <*> g 16
    ss <- g 17; es <- g 18; lt <- g 19; br <- g 20
    rad <- g 21; smin <- g 22; smax <- g 23; ww <- g 24
    -- texture at offset 104 (25 floats = 100 bytes + 4 padding)
    tex <- peekByteOff p 104 :: IO Word64
    mp  <- peekByteOff p 112 :: IO Word32
    fl  <- peekByteOff p 116 :: IO Word32
    return $ ParticleSourceParams pos vel acc sc ec ss es lt br rad smin smax ww tex mp fl
  poke p (ParticleSourceParams (px,py,pz) (vx,vy,vz) (ax,ay,az)
            (sc1,sc2,sc3,sc4) (ec1,ec2,ec3,ec4)
            ss es lt br rad smin smax ww tex mp fl) = do
    let fp = castPtr p :: Ptr Float
    let s i v = pokeElemOff fp i v
    s 0 px; s 1 py; s 2 pz
    s 3 vx; s 4 vy; s 5 vz
    s 6 ax; s 7 ay; s 8 az
    s 9 sc1; s 10 sc2; s 11 sc3; s 12 sc4
    s 13 ec1; s 14 ec2; s 15 ec3; s 16 ec4
    s 17 ss; s 18 es; s 19 lt; s 20 br
    s 21 rad; s 22 smin; s 23 smax; s 24 ww
    -- zero the 4 pad bytes (100-103) so the marshalled struct is deterministic
    pokeByteOff p 100 (0 :: Word32)
    -- texture @104, then maxParticles @112, flags @116 (matches the C ABI)
    pokeByteOff p 104 (tex :: Word64)
    pokeByteOff p 112 (mp :: Word32)
    pokeByteOff p 116 (fl :: Word32)
