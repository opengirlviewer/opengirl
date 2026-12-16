-- | Pure representation of the fat asset fields recovered from the native
-- scene store for an S6-slim 'SceneObject'.  S6 deliberately leaves
-- @soTextureIDs@, @soGLTFOverrides@, and @soRenderMaterials@ empty; callers
-- must use the S4 accessor as the authoritative replacement for those fields.
module Viewer.SightedAssets
  ( SightedAssets(..)
  , emptySightedAssets
  , makeSightedAssets
  , sightedAssetsEmpty
  , materialIdsForSlimRow
  ) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word8)

import LLCommon.UUID (LLUUID, isNull)

data SightedAssets = SightedAssets
  { sightedTextureIds  :: ![LLUUID]
  , sightedMaterialIds :: ![LLUUID]
  } deriving (Eq, Show)

emptySightedAssets :: SightedAssets
emptySightedAssets = SightedAssets [] []

-- | Null-drop and deduplicate both S4 field groups before they reach any
-- request accumulator.  The native accessor intentionally returns fixed-width
-- texture rows with duplicates; render-material rows can also repeat one UUID
-- across faces.
makeSightedAssets :: [LLUUID] -> [LLUUID] -> SightedAssets
makeSightedAssets textureIds materialIds = SightedAssets
  { sightedTextureIds = dedupe textureIds
  , sightedMaterialIds = dedupe materialIds
  }
 where
  dedupe = Set.toList . Set.fromList . filter (not . isNull)

sightedAssetsEmpty :: SightedAssets -> Bool
sightedAssetsEmpty assets =
  null (sightedTextureIds assets) && null (sightedMaterialIds assets)

-- | Exact material input for an object-row request admission.  Full rows keep
-- their boxed per-face map; slim world rows recover the otherwise-dropped
-- material UUIDs from S4.  Set union makes a hydrated/full row and its S4
-- witness idempotent.
materialIdsForSlimRow :: Map.Map Word8 LLUUID -> SightedAssets -> [LLUUID]
materialIdsForSlimRow boxedMaterials sighted = Set.toList $ Set.fromList
  (Map.elems boxedMaterials ++ sightedMaterialIds sighted)
