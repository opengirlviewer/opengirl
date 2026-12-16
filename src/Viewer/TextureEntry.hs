-- | TextureEntry binary parser for ObjectUpdate packets.
-- Implements the "default + exception bitmask" decompression scheme
-- used by the SL protocol to pack per-face texture data.
--
-- Field order in the binary blob:
--   1. image_ids     (UUID, 16 bytes)
--   2. colors        (4 bytes: R G B A, each 0-255)
--   3. scale_s       (float32 LE, 4 bytes)
--   4. scale_t       (float32 LE, 4 bytes)
--   5. offset_s      (int16 LE, 2 bytes → float: val / 32767.0)
--   6. offset_t      (int16 LE, 2 bytes → float: val / 32767.0)
--   7. rotation      (int16 LE, 2 bytes → float: val * TWO_PI / 65536.0)
--   8. bump_shiny    (uint8, 1 byte: bump[0:4] | fullbright[5] | shiny[6:7])
--   9. media_flags   (uint8, 1 byte: media[0] | texgen[1:2])
--  10. glow          (uint8, 1 byte → float: val / 255.0)
--  11. material_id   (UUID, 16 bytes — optional, newer protocol)
module Viewer.TextureEntry
  ( parseTextureIDs
  , parseTextureEntry
  , parseTextureEntryWithIDs
  , parseTextureEntryWithIDsSpec
  ) where

import Control.Monad.ST (ST, runST)
import Data.Bits ((.&.), (.|.), shiftL, shiftR, testBit)
import Data.Int (Int16)
import Data.Word (Word8, Word16, Word32)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import GHC.Float (castWord32ToFloat)
import qualified Data.Vector as V
import qualified Data.Vector.Mutable as MV

import LLCommon.UUID (LLUUID, uuidFromBytes, nullUUID)
import LLPrimitive.TextureEntry (LLTextureEntry(..), defaultTextureEntry)

-- | Maximum faces per prim in the SL protocol.
maxTEs :: Int
maxTEs = 45

-- | Parse only texture UUIDs from a TE blob.
-- Returns all 45 slots (maxTEs) so avatar baked texture indices (8-44) are accessible.
parseTextureIDs :: ByteString -> [LLUUID]
parseTextureIDs blob = map teID (parseTextureEntry maxTEs blob)

-- | Parse a TE blob ONCE and return both the per-face records and the texture
-- UUIDs. Equivalent to @(parseTextureEntry 0 blob, parseTextureIDs blob)@ — note
-- @parseTextureEntry 0@ auto-expands to @maxTEs@ faces, identical to the @maxTEs@
-- count @parseTextureIDs@ uses — but shares the single underlying 45-record parse
-- instead of building it twice. The ObjectUpdate / ObjectUpdateCompressed hot path
-- needs both the face list (soFaceData) and the UUID list (soTextureIDs) per object;
-- calling this once halves the per-object TE allocation versus two separate parses.
parseTextureEntryWithIDs :: ByteString -> ([LLTextureEntry], [LLUUID])
parseTextureEntryWithIDs blob =
  let faces = parseTextureEntry 0 blob
  in (faces, map teID faces)

-- | List-based reference implementation retained as a bit-exact test oracle.
parseTextureEntryWithIDsSpec :: ByteString -> ([LLTextureEntry], [LLUUID])
parseTextureEntryWithIDsSpec blob =
  let faces = parseTextureEntrySpec 0 blob
  in (faces, map teID faces)

-- | Parse the full TextureEntry binary blob into per-face LLTextureEntry records.
-- expectedFaces: number of faces from the prim geometry (0 = auto-detect from data).
-- Returns empty list on malformed input.
parseTextureEntry :: Int -> ByteString -> [LLTextureEntry]
parseTextureEntry expectedFaces blob
  | BS.length blob < 16 = []
  | otherwise =
      let -- Field 1: image_ids (UUID, 16 bytes each)
          (uuids, off1) = unpackFieldVector blob 0 16 decodeUUID nullUUID
          -- Use expected face count if provided, otherwise maxTEs to preserve all wire data.
          -- Extra entries beyond actual geometry faces are harmless (nullUUID, filtered out).
          faceCount = if expectedFaces > 0 then expectedFaces else maxTEs

          -- Field 2: colors (4 bytes each: RGBA)
          (colors, off2) = unpackFieldVector blob off1 4 decodeColor (1.0, 1.0, 1.0, 1.0)

          -- Field 3: scale_s (float32 LE, 4 bytes)
          (scaleS, off3) = unpackFieldVector blob off2 4 decodeF32LE 1.0

          -- Field 4: scale_t (float32 LE, 4 bytes)
          (scaleT, off4) = unpackFieldVector blob off3 4 decodeF32LE 1.0

          -- Field 5: offset_s (int16 LE, 2 bytes)
          (offS, off5) = unpackFieldVector blob off4 2 decodeOffsetS16 0.0

          -- Field 6: offset_t (int16 LE, 2 bytes)
          (offT, off6) = unpackFieldVector blob off5 2 decodeOffsetS16 0.0

          -- Field 7: rotation (int16 LE, 2 bytes)
          (rots, off7) = unpackFieldVector blob off6 2 decodeRotationS16 0.0

          -- Field 8: bump_shiny_fullbright (uint8, 1 byte)
          (bumps, off8) = unpackFieldVector blob off7 1 decodeU8 0

          -- Field 9: media_flags (uint8, 1 byte)
          (medias, off9) = unpackFieldVector blob off8 1 decodeU8 0

          -- Field 10: glow (uint8, 1 byte)
          (glows, off10) = unpackFieldVector blob off9 1 decodeGlowU8 0.0

          -- Field 11: material_id (UUID, 16 bytes — optional, newer protocol)
          (matIDs, _off11) = if off10 < BS.length blob
            then unpackFieldVector blob off10 16 decodeUUID nullUUID
            else (V.empty, off10)

          -- Build LLTextureEntry list
          buildFace i = defaultTextureEntry
            { teID        = getAtVector uuids i nullUUID
            , teColorR    = cr
            , teColorG    = cg
            , teColorB    = cb
            , teColorA    = ca
            , teScaleS    = getAtVector scaleS i 1.0
            , teScaleT    = getAtVector scaleT i 1.0
            , teOffsetS   = getAtVector offS i 0.0
            , teOffsetT   = getAtVector offT i 0.0
            , teRotation  = getAtVector rots i 0.0
            , teBump      = getAtVector bumps i 0
            , teMediaFlags = getAtVector medias i 0
            , teGlow      = getAtVector glows i 0.0
            , teMaterialID = getAtVector matIDs i nullUUID
            }
            where (cr, cg, cb, ca) = getAtVector colors i (1.0, 1.0, 1.0, 1.0)

       in map buildFace [0 .. faceCount - 1]

getAtVector :: V.Vector a -> Int -> a -> a
getAtVector values i def
  | i < V.length values = V.unsafeIndex values i
  | otherwise = def

-- | Decode one field into a fixed mutable lane. Exception rows update only the
-- selected slots, rather than rebuilding all 45 values with each bitmask.
unpackFieldVector :: ByteString -> Int -> Int -> (ByteString -> Int -> a) -> a -> (V.Vector a, Int)
unpackFieldVector bs off valSize decode _defVal
  | BS.length bs < off + valSize = (V.empty, off)
  | otherwise = runST $ do
      values <- MV.replicate maxTEs (decode bs off)
      endOff <- readFieldExceptionsVector bs (off + valSize) values valSize decode
      frozen <- V.unsafeFreeze values
      pure (frozen, endOff)

readFieldExceptionsVector
  :: ByteString -> Int -> MV.MVector s a -> Int -> (ByteString -> Int -> a) -> ST s Int
readFieldExceptionsVector bs off values valSize decode
  | off >= BS.length bs = pure off
  | BS.index bs off == 0 = pure (off + 1)
  | otherwise =
      let (bitmask, bmEnd) = readVarBitmask bs off
      in if bitmask == 0
           then pure bmEnd
           else if BS.length bs < bmEnd + valSize
             then pure bmEnd
             else do
               applyBitmaskVector bitmask (decode bs bmEnd) values
               readFieldExceptionsVector bs (bmEnd + valSize) values valSize decode

applyBitmaskVector :: Int -> a -> MV.MVector s a -> ST s ()
applyBitmaskVector bitmask val values = go 0
  where
    go i
      | i >= maxTEs = pure ()
      | otherwise = do
          if testBit bitmask i then MV.unsafeWrite values i val else pure ()
          go (i + 1)

-- | Original list-based parser used by 'parseTextureEntryWithIDsSpec'.
parseTextureEntrySpec :: Int -> ByteString -> [LLTextureEntry]
parseTextureEntrySpec expectedFaces blob
  | BS.length blob < 16 = []
  | otherwise =
      let (uuids, off1) = unpackFieldSpec blob 0 16 decodeUUID nullUUID
          faceCount = if expectedFaces > 0 then expectedFaces else maxTEs
          (colors, off2) = unpackFieldSpec blob off1 4 decodeColor (1.0, 1.0, 1.0, 1.0)
          (scaleS, off3) = unpackFieldSpec blob off2 4 decodeF32LE 1.0
          (scaleT, off4) = unpackFieldSpec blob off3 4 decodeF32LE 1.0
          (offS, off5) = unpackFieldSpec blob off4 2 decodeOffsetS16 0.0
          (offT, off6) = unpackFieldSpec blob off5 2 decodeOffsetS16 0.0
          (rots, off7) = unpackFieldSpec blob off6 2 decodeRotationS16 0.0
          (bumps, off8) = unpackFieldSpec blob off7 1 decodeU8 0
          (medias, off9) = unpackFieldSpec blob off8 1 decodeU8 0
          (glows, off10) = unpackFieldSpec blob off9 1 decodeGlowU8 0.0
          (matIDs, _off11) = if off10 < BS.length blob
            then unpackFieldSpec blob off10 16 decodeUUID nullUUID
            else ([], off10)
          buildFace i = defaultTextureEntry
            { teID = getAtSpec uuids i nullUUID
            , teColorR = cr
            , teColorG = cg
            , teColorB = cb
            , teColorA = ca
            , teScaleS = getAtSpec scaleS i 1.0
            , teScaleT = getAtSpec scaleT i 1.0
            , teOffsetS = getAtSpec offS i 0.0
            , teOffsetT = getAtSpec offT i 0.0
            , teRotation = getAtSpec rots i 0.0
            , teBump = getAtSpec bumps i 0
            , teMediaFlags = getAtSpec medias i 0
            , teGlow = getAtSpec glows i 0.0
            , teMaterialID = getAtSpec matIDs i nullUUID
            }
            where (cr, cg, cb, ca) = getAtSpec colors i (1.0, 1.0, 1.0, 1.0)
      in map buildFace [0 .. faceCount - 1]

-- | Safe index into a list with default. Walks at most i+1 elements and stops
-- — the old @if i < length xs@ form forced the ENTIRE field spine (all 45
-- maxTEs cons) on every access, even though most faces past the prim's real
-- face count are never read. Equivalent result for the i >= 0 indices used here.
getAtSpec :: [a] -> Int -> a -> a
getAtSpec xs0 i0 def = go xs0 i0
  where
    go (x:_)  0 = x
    go (_:xs) i = go xs (i - 1)
    go []     _ = def

-- ================================================================
-- Generic field unpacker
-- ================================================================

-- | Unpack a field using the "default + exception bitmask" scheme.
-- Returns (values, endOffset).
unpackFieldSpec :: ByteString -> Int -> Int -> (ByteString -> Int -> a) -> a -> ([a], Int)
unpackFieldSpec bs off valSize decode _defVal
  | BS.length bs < off + valSize = ([], off)  -- not enough data
  | otherwise =
      let defV = decode bs off
          initial = replicate maxTEs defV
          (result, endOff, _maxFace) = readFieldExceptionsSpec bs (off + valSize) initial valSize decode 0
      in (result, endOff)

-- | Read exception bitmask + value pairs until 0x00 terminator or EOF.
readFieldExceptionsSpec :: ByteString -> Int -> [a] -> Int -> (ByteString -> Int -> a) -> Int -> ([a], Int, Int)
readFieldExceptionsSpec bs off faces valSize decode maxFace
  | off >= BS.length bs             = (faces, off, maxFace)
  | BS.index bs off == 0            = (faces, off + 1, maxFace)
  | otherwise =
      let (bitmask, bmEnd) = readVarBitmask bs off
      in if bitmask == 0
         then (faces, bmEnd, maxFace)
         else if BS.length bs < bmEnd + valSize
              then (faces, bmEnd, maxFace)
              else
                let val     = decode bs bmEnd
                    nextOff = bmEnd + valSize
                    faces'  = applyBitmaskSpec bitmask val faces
                    maxFace' = max maxFace (msb bitmask + 1)
                in readFieldExceptionsSpec bs nextOff faces' valSize decode maxFace'

-- | Apply a bitmask: for each set bit i, replace faces[i] with the value.
applyBitmaskSpec :: Int -> a -> [a] -> [a]
applyBitmaskSpec bitmask val = zipWith setFace [0..]
  where
    setFace i old
      | i < maxTEs && testBit bitmask i = val
      | otherwise = old

-- | Read a variable-length bitmask (7 bits per byte, bit 7 = continuation).
-- MSB-first: first byte has highest bits, matching C++ pack_TEField order.
readVarBitmask :: ByteString -> Int -> (Int, Int)
readVarBitmask bs off = go 0 off
  where
    go acc i
      | i >= BS.length bs = (acc, i)
      | otherwise =
          let byte = BS.index bs i
              acc' = (acc `shiftL` 7) .|. fromIntegral (byte .&. 0x7F)
          in if testBit byte 7
             then go acc' (i + 1)
             else (acc', i + 1)

-- | Most significant bit position (0-indexed). msb 1 = 0, msb 3 = 1, msb 8 = 3.
msb :: Int -> Int
msb n
  | n <= 0    = 0
  | otherwise = go 0 n
  where
    go pos 1 = pos
    go pos x = go (pos + 1) (x `shiftR` 1)

-- ================================================================
-- Value decoders
-- ================================================================

-- | Decode a UUID from 16 bytes.
decodeUUID :: ByteString -> Int -> LLUUID
decodeUUID bs off =
  case uuidFromBytes (BS.take 16 (BS.drop off bs)) of
    Just u  -> u
    Nothing -> nullUUID

-- | Decode color from TextureEntry wire format.
-- SL stores colors inverted: wire_byte = 255 - (color * 255)
-- So actual_color = 1.0 - wire_byte/255.0
decodeColor :: ByteString -> Int -> (Float, Float, Float, Float)
decodeColor bs off =
  ( 1.0 - fromIntegral (BS.index bs off)       / 255.0
  , 1.0 - fromIntegral (BS.index bs (off + 1)) / 255.0
  , 1.0 - fromIntegral (BS.index bs (off + 2)) / 255.0
  , 1.0 - fromIntegral (BS.index bs (off + 3)) / 255.0
  )

-- | Decode a little-endian float32.
decodeF32LE :: ByteString -> Int -> Float
decodeF32LE bs off =
  let b0 = fromIntegral (BS.index bs off)       :: Word32
      b1 = fromIntegral (BS.index bs (off + 1)) :: Word32
      b2 = fromIntegral (BS.index bs (off + 2)) :: Word32
      b3 = fromIntegral (BS.index bs (off + 3)) :: Word32
      w  = b0 + (b1 `shiftL` 8) + (b2 `shiftL` 16) + (b3 `shiftL` 24)
  in castWord32ToFloat w

-- | Decode int16 LE → float offset (val / 32767.0).
-- H15: was /32768.0; SL maps the offset to [-1,1] over the signed-16 range as
-- s/32767 (offset 1.0 <-> s 32767), matching this file's header doc. The /32768
-- form mis-scaled the extreme and disagreed with the documented contract.
decodeOffsetS16 :: ByteString -> Int -> Float
decodeOffsetS16 bs off =
  let lo = fromIntegral (BS.index bs off)       :: Word16
      hi = fromIntegral (BS.index bs (off + 1)) :: Word16
      u  = lo + (hi `shiftL` 8)
      s  = fromIntegral (fromIntegral u :: Int16) :: Float
  in s / 32767.0

-- | Decode int16 LE → float rotation. Divisor 32768 = LL's
-- TEXTURE_ROTATION_PACK_FACTOR (0x8000, llprimitive.cpp:134); pack is
-- @round(fmod(rot,2π)/2π · 32768)@, unpack @image_rot/32768 · 2π@ (:1466). The
-- S16 is SIGNED (C fmod preserves sign, so negative rotations pack negative) —
-- matches the Int16 conversion below.
--
-- ⚠ 2026-07-11: was /65536 (the "H15" change), which HALVED every texture
-- rotation — a HUD face authored at 90° (π/2, image_rot 8192) decoded to 45°,
-- and combined with LL's rotate-then-scale-about-centre under a non-uniform
-- scale that shears the map into the "rotated + squished" side-menu artifact
-- yeuph reported. Measured live: side-panel faces showed rot=0.7854 (45°) that
-- Firestorm decodes as 90°. H15's "/32768 was 2×" note was a misdiagnosis made
-- without an FS ground-truth; the FS pack/unpack (32768) is authoritative.
decodeRotationS16 :: ByteString -> Int -> Float
decodeRotationS16 bs off =
  let lo = fromIntegral (BS.index bs off)       :: Word16
      hi = fromIntegral (BS.index bs (off + 1)) :: Word16
      u  = lo + (hi `shiftL` 8)
      s  = fromIntegral (fromIntegral u :: Int16) :: Float
  in s * (2.0 * pi / 32768.0)

-- | Decode uint8 → Word8 (identity).
decodeU8 :: ByteString -> Int -> Word8
decodeU8 bs off = BS.index bs off

-- | Decode uint8 → float glow (val / 255.0).
decodeGlowU8 :: ByteString -> Int -> Float
decodeGlowU8 bs off = fromIntegral (BS.index bs off) / 255.0
