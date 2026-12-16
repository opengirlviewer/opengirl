{-# LANGUAGE BangPatterns #-}

-- | Classic Second Life "Linden legacy tree" + grass species → texture mapping.
--
-- A legacy tree/grass prim (wire PCode 0xFF\/0x5F) carries only its /species index/
-- in the object update — tree: @Data[0]@; grass: the @State@ byte. The leaf\/blade
-- texture is NOT sent on the wire; every grid viewer maps species → a grid texture
-- asset and streams it via the normal GetTexture cap.
--
-- The texture @UUID@s below are those shared grid asset addresses, and the species
-- names are the grid's names — referencing both is functional interop with the grid,
-- not LL code (confirmed OK by the project owner, 2026-06-21).
--
-- IMPORTANT — clean-room boundary: the per-species SIZES here (width\/height) are
-- OUR OWN values, chosen so each plant looks right; they are deliberately NOT copied
-- from any LL tuning table. v1 renders each species as a crossed-quad billboard
-- scaled to (width, height) — see "Viewer.PrimGeom".
--
-- Unknown species fall back to the first entry (matching SL's sparse-map behavior).
module LLPrimitive.TreeSpecies
  ( TreeSpecies(..)
  , GrassSpecies(..)
  , treeSpecies
  , grassSpecies
  , treeSpeciesTexture
  , grassSpeciesTexture
  , treeSpeciesCount
  , grassSpeciesCount
  ) where

import Data.Word (Word8)
import Data.Maybe (fromMaybe)
import LLCommon.UUID (LLUUID, uuidFromString)

-- | A legacy tree species: grid name + grid texture asset (interop), plus our own
-- billboard size.
data TreeSpecies = TreeSpecies
  { tsName      :: !String   -- ^ Grid species name
  , tsTextureID :: !LLUUID   -- ^ Grid texture asset UUID (interop reference)
  , tsWidth     :: !Float    -- ^ Our billboard width, metres
  , tsHeight    :: !Float    -- ^ Our billboard height, metres
  } deriving (Show, Eq)

-- | A legacy grass species.
data GrassSpecies = GrassSpecies
  { grName      :: !String
  , grTextureID :: !LLUUID
  , grWidth     :: !Float    -- ^ Our patch width, metres
  , grHeight    :: !Float    -- ^ Our patch height, metres
  } deriving (Show, Eq)

-- Hardcoded-UUID helper (all literals are valid grid asset IDs; bad data = bug).
mk :: String -> LLUUID
mk s = fromMaybe (error ("TreeSpecies: bad hardcoded UUID: " ++ s)) (uuidFromString s)
{-# INLINE mk #-}

-- | Tree species table, indexed by the wire species byte (0..N-1).
-- Names + texture UUIDs are grid-interop facts; the width\/height are OUR values.
treeSpeciesTable :: [TreeSpecies]
treeSpeciesTable =
  [ TreeSpecies "Pine 1"          (mk "0187babf-6c0d-5891-ebed-4ecab1426683")  6.0 18.0
  , TreeSpecies "Oak"             (mk "8a515889-eac9-fb55-8eba-d2dc09eb32c8")  9.0 10.0
  , TreeSpecies "Tropical Bush 1" (mk "5bc11cd6-2f40-071e-a8da-0903394204f9")  4.0  3.0
  , TreeSpecies "Palm 1"          (mk "ca4e8c27-473c-eb1c-2f5d-50ee3f07d85c")  7.0 12.0
  , TreeSpecies "Dogwood"         (mk "64367bd1-697e-b3e6-0b65-3f862a577366")  6.0  7.0
  , TreeSpecies "Tropical Bush 2" (mk "cdd9a9fc-6d0b-f90d-8416-c72b6019bca8")  4.0  3.0
  , TreeSpecies "Palm 2"          (mk "2d784476-d0db-9979-0cff-9408745a7cf3")  7.0 13.0
  , TreeSpecies "Cypress 1"       (mk "fb2ae204-3fd1-df33-594f-c9f882830e66")  6.0 16.0
  , TreeSpecies "Cypress 2"       (mk "30047cec-269d-408e-0c30-b2603b887268")  7.0 14.0
  , TreeSpecies "Pine 2"          (mk "d691a01c-13b7-578d-57c0-5caef0b4e7e1")  7.0 16.0
  , TreeSpecies "Plumeria"        (mk "6de37e4e-7029-61f5-54b8-f5e63f983f58")  6.0  7.0
  , TreeSpecies "Winter Pine 1"   (mk "10d2a01a-0818-84b9-4b96-c2eb63256519")  5.0  9.0
  , TreeSpecies "Winter Aspen"    (mk "7c0cf89b-44b1-1ce2-dd74-07102a98ac2a")  5.0 10.0
  , TreeSpecies "Winter Pine 2"   (mk "67931331-0c02-4876-1255-28770896c6a2")  4.0  7.0
  , TreeSpecies "Eucalyptus"      (mk "a6162133-724b-54df-a12f-51cd070ad6f3")  8.0 16.0
  , TreeSpecies "Fern"            (mk "8872f2b8-31db-42d8-580a-b3e4a91262de")  3.0  3.0
  , TreeSpecies "Eelgrass"        (mk "96b4de31-f4fa-337d-ec78-451e3609769e")  3.0  4.0
  , TreeSpecies "Sea Sword"       (mk "5894e2e7-ab8d-edfa-e61c-18cf16854ba3")  2.0  3.0
  , TreeSpecies "Kelp 1"          (mk "2caf1179-7861-6ff3-4b7d-46e17780bdfa")  3.0  5.0
  , TreeSpecies "Beach Grass 1"   (mk "18fb888b-e8f1-dce7-7da7-321d651ea6b0")  2.0  3.0
  , TreeSpecies "Kelp 2"          (mk "2a4880b6-b7a3-690a-2049-bfbe38eafb9f")  3.0  5.0
  ]

-- | Grass species table, indexed by the wire State byte.
grassSpeciesTable :: [GrassSpecies]
grassSpeciesTable =
  [ GrassSpecies "Grass 0"       (mk "6c4727b8-ac79-ba44-3b81-f9aa887b47eb") 1.5 1.2
  , GrassSpecies "Grass 1"       (mk "79504bf5-c3ec-0763-6563-d843de66d0a1") 1.2 0.8
  , GrassSpecies "Grass 2"       (mk "6c4727b8-ac79-ba44-3b81-f9aa887b47eb") 2.0 1.5
  , GrassSpecies "Grass 3"       (mk "99bd60a2-3250-efc9-2e39-2fbcadefbecc") 1.2 1.0
  , GrassSpecies "Grass 4"       (mk "7a2b3a4a-53c2-53ac-5716-aac7d743c020") 2.2 1.8
  , GrassSpecies "undergrowth_1" (mk "8f458549-173b-23ff-d4ff-bfaa5ea2371b") 2.0 1.5
  ]

-- | Number of tree species (for clamping).
treeSpeciesCount :: Int
treeSpeciesCount = length treeSpeciesTable
{-# INLINE treeSpeciesCount #-}

-- | Number of grass species (for clamping).
grassSpeciesCount :: Int
grassSpeciesCount = length grassSpeciesTable
{-# INLINE grassSpeciesCount #-}

-- | Look up a tree species by index; out-of-range falls back to the first entry
-- (matching SL's sparse-map behavior, NOT a modulo wrap).
treeSpecies :: Word8 -> TreeSpecies
treeSpecies !sp =
  let i = fromIntegral sp
  in if i < treeSpeciesCount then treeSpeciesTable !! i else head treeSpeciesTable
{-# INLINE treeSpecies #-}

-- | Look up a grass species by index (out-of-range falls back to the first entry).
grassSpecies :: Word8 -> GrassSpecies
grassSpecies !sp =
  let i = fromIntegral sp
  in if i < grassSpeciesCount then grassSpeciesTable !! i else head grassSpeciesTable
{-# INLINE grassSpecies #-}

-- | The grid texture asset UUID for a tree species byte.
treeSpeciesTexture :: Word8 -> LLUUID
treeSpeciesTexture = tsTextureID . treeSpecies
{-# INLINE treeSpeciesTexture #-}

-- | The grid texture asset UUID for a grass species byte.
grassSpeciesTexture :: Word8 -> LLUUID
grassSpeciesTexture = grTextureID . grassSpecies
{-# INLINE grassSpeciesTexture #-}
