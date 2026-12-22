-- | Viewer.AssetUrlClass -- the asset classes and the pure asset-URL classifier, moved out of
-- "Viewer.ReplayAssets" (which re-exports them unchanged) so that "Viewer.NetworkCapture" can ask
-- "is this an asset URL?" (SEAL r2: which response bodies get sealed) without importing the replay
-- machinery. Pure; no imports beyond base. The definitions are byte-for-byte the ones that were in
-- ReplayAssets.
module Viewer.AssetUrlClass
  ( AssetClass(..)
  , classifyAssetUrl
  , looksLikeUuid
  , isSealedAssetUrl
  ) where

import Data.Char (isHexDigit)
import Data.Maybe (isJust)
import Data.List (isPrefixOf)

-- | The asset classes a replay can be asked to serve. The class determines the
-- bundle filename extension and appears in the witness line, so a @[REPLAY-MISS]@
-- sweep can be bucketed without re-parsing URLs.
--
-- 'ACSculpt' and 'ACBake' both ride the GetTexture\/bake-texture endpoints and
-- their bytes are J2C exactly like 'ACTex' — they are separate classes because
-- the CONSUMER differs, and knowing which consumer starved is the diagnostic.
data AssetClass
  = ACTex        -- ^ GetTexture @?texture_id=@ — J2C
  | ACMesh       -- ^ GetMesh2 @?mesh_id=@
  | ACSculpt     -- ^ sculpt map: a J2C fetched through GetTexture by "Viewer.SculptCache"
  | ACAnim       -- ^ ViewerAsset @?animatn_id=@
  | ACBake       -- ^ bake-texture @\/texture\/\<agent\>\/\<slot\>\/\<uuid\>@ — J2C
  | ACHttp       -- ^ anything else routed through the capture wrapper
  deriving (Eq, Ord, Show)

-- ---------------------------------------------------------------------------
-- URL classification (pure — the unit-testable core)
-- ---------------------------------------------------------------------------

-- | Classify an asset-fetch URL into @(class, uuid)@.
--
-- Two URL shapes exist on Agni and both are handled:
--
--   * query form — @\<capBase\>\/?texture_id=\<uuid\>@, likewise @mesh_id@,
--     @animatn_id@. This is what "Viewer.TextureCache", "Viewer.MeshCache",
--     "Viewer.SculptCache" and "Viewer.AnimationCache" construct.
--   * bake path form — @\<host\>\/texture\/\<agentUuid\>\/\<slot\>\/\<uuid\>@,
--     issued by the baked-avatar-texture path. The asset id is the LAST segment;
--     the first is the AGENT, and keying on it would collide every slot of one
--     avatar onto a single bundle entry.
--
-- 'Nothing' for anything else (seed-cap POSTs, inventory, EQG long-poll) — those
-- are 'ACHttp' at the call site and are served from the canned capture only.
--
-- Total and pure: this is the function the property test pins.
{-# INLINE classifyAssetUrl #-}
classifyAssetUrl :: String -> Maybe (AssetClass, String)
classifyAssetUrl url = case queryForm markers of
    Just r  -> Just r
    Nothing -> bakeForm
  where
    markers =
      [ ("?texture_id=", ACTex)
      , ("?mesh_id=",    ACMesh)
      , ("?animatn_id=", ACAnim)
      ]

    queryForm [] = Nothing
    queryForm ((m, cls) : rest) = case breakOn m url of
      Just after ->
        let uuid = takeWhile (/= '&') after
        in if looksLikeUuid uuid then Just (cls, uuid) else Nothing
      Nothing -> queryForm rest

    -- @/texture/<agent>/<slot>/<uuid>@ — take the last segment, and only when the
    -- path actually has the 3 segments after "/texture/" (a 2-segment variant
    -- would put the AGENT id in the last slot and silently mis-key the bundle).
    bakeForm = case breakOn "/texture/" url of
      Nothing -> Nothing
      Just after ->
        let segs = splitOn '/' (takeWhile (/= '?') after)
        in case segs of
             [_agent, _slot, assetId] | looksLikeUuid assetId -> Just (ACBake, assetId)
             _ -> Nothing

-- | Substring search returning the remainder AFTER the first match.
{-# INLINE breakOn #-}
breakOn :: String -> String -> Maybe String
breakOn pat = go
  where
    go [] = Nothing
    go s@(_ : rest)
      | pat `isPrefixOf` s = Just (drop (length pat) s)
      | otherwise          = go rest

{-# INLINE splitOn #-}
splitOn :: Char -> String -> [String]
splitOn c s = case break (== c) s of
  (a, [])       -> [a]
  (a, _ : rest) -> a : splitOn c rest

-- | Canonical SL UUID text form: 8-4-4-4-12 hex with dashes.
--
-- Checked rather than assumed because the uuid becomes a FILENAME. A malformed
-- id must not be able to write outside the bundle directory.
{-# INLINE looksLikeUuid #-}
looksLikeUuid :: String -> Bool
looksLikeUuid s =
  length s == 36
  && all okAt (zip [0 :: Int ..] s)
  where
    okAt (i, ch)
      | i == 8 || i == 13 || i == 18 || i == 23 = ch == '-'
      | otherwise                               = isHexDigit ch

-- | [SEAL] r2 (Envy 2026-12-19, MUST-FIX M1 of the DEVTOOLS review: every asset body a recording keeps is
-- sealed). True for the replay classifier's classes (texture / mesh / animation / bake) AND every other
-- ViewerAsset-style fetch @?<kind>_id=<uuid>@: sound, material, landmark, clothing, bodypart, gesture, settings
-- (the cap's asset kinds), plus SoundCache's fallback @?asset_id=<uuid>@. Only the capture WRITER asks this
-- (which response bodies to seal); replay opens any record carrying the ctype marker and never consults it.
-- Caps / LLSD / event URLs (agent_id, session_id ... parameters) stay clear: only the kinds below count.
isSealedAssetUrl :: String -> Bool
isSealedAssetUrl url = isJust (classifyAssetUrl url) || any hit sealMarkers
  where
    hit m = case breakOn m url of
      Just after -> looksLikeUuid (takeWhile (/= '&') after)
      Nothing    -> False

sealMarkers :: [String]
sealMarkers =
  [ "?" ++ k ++ "_id="
  | k <- [ "texture", "mesh", "animatn", "sound", "material", "landmark"
         , "clothing", "bodypart", "gesture", "settings", "asset" ] ]
