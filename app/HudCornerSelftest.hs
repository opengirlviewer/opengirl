-- | hud-corner-selftest (lane-AVATAR, 2026-12-23): every HUD at the corner of its attachment point.
--
-- Until 2026-12-23 a HUD on "Top Left" (and on the five other points with a corner) was drawn around the middle of
-- the window. The checks compare the SHIPPED functions ('Viewer.HudHit', 'Viewer.HudMove', 'Viewer.HudPlaces', the
-- model matrix of 'Viewer.PrimGeom') with Linden's numbers, written out here a second time, at three window shapes:
--
--   1 corners     each of the 8 points, avatar known and avatar not streamed yet
--   2 clicks      a click on the drawn place of the plate and of its two buttons hits exactly that prim, with and
--                 without a drag; a click where the old program drew the HUD hits nothing
--   3 children    a button keeps its place on the plate (the corner is added once, not once per prim)
--   4 old drags   a drag saved by the old program, changed, puts the HUD on the same pixel as the old program did
--   5 parked      a HUD whose maker parked it outside the picture stays outside
--   6 neighbours  two HUDs on one point keep their distance, dragged or not, and neither leaves the window
--   7 bars        what shows in Linden's picture shows in ours, clear of our bars, also with a second HUD at the other
--                 end of the same point and while that one is pulled; what is cut or parked there is so here
--   8 first pull  a HUD follows the mouse from its corner, also beside one that is parked on the border; only an edge
--                 near a border snaps; one that is higher than the picture can't be pulled out of it
--   9 disk        real files: changed once and only in a file of their own, with an old program in between, a HUD that
--                 comes later, and a pull before the change
--
-- Eleven planted faults (the old program is the first) must each turn at least one of the checks 1-8 red.
-- One PASS/FAIL line; exit 0 = PASS. Needs sl-engine-dll.dll beside the exe or on PATH (nothing in it is called).
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (forM_, replicateM_)
import Data.Bits (shiftL, shiftR, (.|.))
import qualified Data.ByteString.Char8 as BS8
import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromJust, listToMaybe)
import Data.Word (Word32, Word8)
import Linear (M44)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removeFile)
import System.Exit (exitFailure)

import LLCommon.UUID (uuidFromString)
import Viewer.Camera (Vec3)
import Viewer.HudHit
import Viewer.HudMove (applyHudOffsetDelta, decodeHudPositions, encodeHudPositions, translateHudMatrix)
import Viewer.HudPlaces (hudPlacesLoad, hudPlacesNow, hudPlacesSettle, hudPlacesTake)
import Viewer.PrimGeom (buildHUDObjectDraw)
import Viewer.SceneTypes (SceneObject(..), defaultVolumeParams)

type Objs   = Map.Map Word32 SceneObject
type Row    = (SceneObject, M44 Float, Vec3, Float)
type Places = Map.Map Word8 (Float, Float)
type Ways   = HudLayout -> Places -> Objs -> [Row] -> Map.Map Word32 (Float, Float)   -- by the root's local id

-- | What is under test. A planted fault swaps one of the three.
data Sut = Sut
  { sWays   :: Ways                                                             -- ^ drawing
  , sClick  :: HudLayout -> Places -> Objs -> [Row] -> (Float, Float) -> Maybe Word32
  , sChange :: HudLayout -> Objs -> [Row] -> Places -> Places                   -- ^ old drags to new ones
  }

shipped :: Sut
shipped = Sut
  { sWays   = hudRootDeltas
  , sClick  = \hl pl objs rows at -> soLocalID . hcObject <$> listToMaybe (fst (hudPickAt hl pl objs rows at))
  , sChange = hudPlacesFromMiddle }

-- ---------------------------------------------------------------------------
-- Linden's numbers (avatar_lad.xml, points 31-38): y (left) in halves of the width, z (up) in halves of the height
-- ---------------------------------------------------------------------------

linden :: [(Word8, String, Float, Float)]
linden =
  [ (31, "Center 2", 0, 0),       (32, "Top Right", -0.5, 0.5),    (33, "Top", 0, 0.5)
  , (34, "Top Left", 0.5, 0.5),   (35, "Center", 0, 0),            (36, "Bottom Left", 0.5, -0.5)
  , (37, "Bottom", 0, -0.5),      (38, "Bottom Right", -0.5, -0.5) ]

-- | A window: name, width, height, UI scale, lower edge of the menu bar.
data View = View String Int Int Float Float

views :: [View]
views = [View "2032x1074" 2032 1074 1 30, View "1000x1200" 1000 1200 1 30, View "3440x1440" 3440 1440 1.5 44]

layoutOf :: View -> HudLayout
layoutOf (View _ w h scale menu) = hudLayout w h scale menu

-- | Lower edge of the stats strip, upper edge of the toolbar (px).
barsOf :: View -> (Float, Float)
barsOf (View _ _ h scale menu) = (menu + strip 24, fromIntegral h - strip 23)
  where strip b = fromIntegral (ceiling (b * 1.5 * scale :: Float) :: Int)

-- | Where Linden's viewer has the centre of a HUD with the own position (y, z), px. The picture starts under our
-- bars and ends at our toolbar.
lindenPx :: View -> (Float, Float) -> (Float, Float) -> (Float, Float)
lindenPx v@(View _ w h _ _) (cy, cz) (y, z) = (wF / 2 - cy * wF - y * hF, edge - z * hF)
  where
    (wF, hF) = (fromIntegral w, fromIntegral h)
    (top, bottom) = barsOf v
    edge | cz > 0 = top
         | cz < 0 = bottom
         | otherwise = hF / 2

-- ---------------------------------------------------------------------------
-- Scenes
-- ---------------------------------------------------------------------------

state :: Word8 -> Word8
state p = (p `shiftL` 4) .|. (p `shiftR` 4)

prim :: Word32 -> Word8 -> Word32 -> Word8 -> (Float, Float, Float) -> (Float, Float, Float) -> SceneObject
prim lid pcode parent st (px, py, pz) (sx, sy, sz) = SceneObject
  { soLocalID = lid, soFullID = fromJust (uuidFromString "00000000-0000-0000-0000-000000000001"), soPCode = pcode
  , soMaterial = 0, soClickAction = 0, soState = st, soParentID = parent, soUpdateFlags = 0
  , soScaleX = sx, soScaleY = sy, soScaleZ = sz, soPosX = px, soPosY = py, soPosZ = pz
  , soRotX = 0, soRotY = 0, soRotZ = 0, soRotW = 1, soVelX = 0, soVelY = 0, soVelZ = 0
  , soAngVelX = 0, soAngVelY = 0, soAngVelZ = 0
  , soVolume = defaultVolumeParams, soTextureIDs = [], soFaceData = [], soMeshID = Nothing
  , soIsSculpt = False, soSculptID = Nothing, soSculptType = 0
  , soRenderMaterials = Map.empty, soGLTFOverrides = Map.empty
  , soSoundUUID = Nothing, soSoundGain = 0, soSoundFlags = 0
  , soReflectionExtraParams = Nothing, soTextureAnimBlock = Nothing, soParticleBlock = Nothing
  , soHoverText = Nothing, soSoundRadius = 0 }

avatar :: SceneObject
avatar = prim 1 47 0 0 (128, 128, 25) (0.45, 0.6, 1.9)

hud :: Word32 -> Word8 -> (Float, Float, Float) -> (Float, Float, Float) -> SceneObject
hud lid p = prim lid 9 1 (state p)

objsOf :: [SceneObject] -> Objs
objsOf sos = Map.fromList [ (soLocalID so, so) | so <- sos ]

-- | The rows as the scene resolve makes them ('Viewer.SceneResolve': everything that has a HUD transform).
rowsOf :: Objs -> [Row]
rowsOf objs = [ (so, mm, wc, wr) | so <- Map.elems objs, soPCode so /= 47
              , Just (mm, wc, wr) <- [buildHUDObjectDraw objs so] ]

-- | A plate with two buttons in front of it; the plate's own position is (y, z).
plate :: Word8 -> (Float, Float) -> [SceneObject]
plate p (y, z) =
  [ hud 100 p (0, y, z) (0.02, 0.20, 0.10)
  , prim 101 9 100 (state p) (-0.02, 0.06, 0.02) (0.01, 0.04, 0.03)
  , prim 102 9 100 (state p) (-0.02, -0.05, -0.01) (0.01, 0.05, 0.02) ]

-- | An own position that lies inside the picture for each corner.
inward :: (Float, Float) -> (Float, Float)
inward (cy, cz) = (negate (sign cy) * 0.17, negate (sign cz) * 0.12)
  where sign c = if c < 0 then -1 else 1

-- | The rectangle on the screen, by the renderer's arithmetic ('Viewer.Frame.HudRender').
drawn :: Ways -> HudLayout -> Places -> Objs -> Word32 -> HudRect
drawn ways hl pl objs lid = head
  [ hudPrimRect hl (0, 0) (translateHudMatrix (dx, dy) mm) (x + dx, y + dy, z)
  | (so, mm, (x, y, z), _) <- rows, soLocalID so == lid
  , let (dx, dy) = hudWayOf (ways hl pl objs rows) objs so ]
  where rows = rowsOf objs

centre :: HudRect -> (Float, Float)
centre (HudRect x0 y0 x1 y1) = ((x0 + x1) / 2, (y0 + y1) / 2)

near :: (Float, Float) -> (Float, Float) -> Bool
near (a, b) (c, d) = abs (a - c) < 0.5 && abs (b - d) < 0.5

minusP :: (Float, Float) -> (Float, Float) -> (Float, Float)
minusP (a, b) (c, d) = (a - c, b - d)

-- ---------------------------------------------------------------------------
-- The old program (master e59deeb0f, Viewer.HudHit), word for word: check 4's yardstick and the first planted fault
-- ---------------------------------------------------------------------------

oldSnap :: HudLayout -> Float -> Float -> Float -> Float -> (Float, Float)
oldSnap hl sx sy halfW halfH =
  let snapPx = 300
      winWf  = hlWinW hl
      gap    = hlGap hl
      sx' | sx < snapPx                       = halfW + gap
          | sx > winWf - snapPx               = winWf - halfW - gap
          | otherwise                         = sx
      sy' | sy < hlTopBarBot hl + snapPx      = hlTopBarBot hl + halfH + gap
          | sy > hlBotBarTop hl - snapPx      = hlBotBarTop hl - halfH - gap
          | otherwise                         = sy
  in (sx', sy')

oldWays :: Ways
oldWays hl hudOffsets objectsRaw hudRes = Map.fromList
  [ (soLocalID so, way) | (so, _, _, _) <- hudRes, hudIsRootPrim objectsRaw so
                        , Just way <- [Map.lookup (soState so) (oldByPoint hl hudOffsets objectsRaw hudRes)] ]

oldByPoint :: HudLayout -> Places -> Objs -> [Row] -> Map.Map Word8 (Float, Float)
oldByPoint hl hudOffsets objectsRaw hudRes = Map.fromList
  [ (soState so, (ddx, ddy))
  | (so, _mm, (wcx, wcy, _), _wr) <- hudRes
  , hudIsRootPrim objectsRaw so
  , let (dpy, dpz) = Map.findWithDefault (0, 0) (soState so) hudOffsets
        rawWcx = wcx + (-dpy); rawWcy = wcy + dpz
        rawSx  = (rawWcx / hlAspect hl + 0.5) * hlWinW hl
        rawSy  = (-rawWcy + 0.5) * hlWinH hl
        halfW  = soScaleY so * 0.5 * hlWinH hl
        halfH  = soScaleZ so * 0.5 * hlWinH hl
        (snSx, snSy) = oldSnap hl rawSx rawSy halfW halfH
        snWcx  = (snSx / hlWinW hl - 0.5) * hlAspect hl
        snWcy  = -(snSy / hlWinH hl - 0.5)
        ddx    = snWcx - wcx
        ddy    = snWcy - wcy ]

-- ---------------------------------------------------------------------------
-- Checks 1-8: the list of what is wrong, empty = green
-- ---------------------------------------------------------------------------

type Check = (String, Sut -> [String])

checks :: [Check]
checks =
  [ ("1 corners", \sut ->
      [ vn ++ " " ++ name ++ known ++ ": drawn at " ++ show got ++ ", Linden's " ++ show want
      | v@(View vn _ _ _ _) <- views, (p, name, cy, cz) <- linden
      , (known, base) <- [("", [avatar]), (" (avatar not there yet)", [])]
      , let own  = inward (cy, cz)
            got  = centre (drawn (sWays sut) (layoutOf v) Map.empty (objsOf (base ++ plate p own)) 100)
            want = lindenPx v (cy, cz) own
      , not (near got want) ])
  , ("2 clicks", \sut ->
      [ vn ++ " " ++ name ++ " drag " ++ show (Map.elems pl) ++ ": " ++ what
      | v@(View vn w h _ _) <- views, (p, name, cy, cz) <- linden
      , pl <- [Map.empty, Map.singleton (state p) (0.03, -0.02), Map.singleton (state p) (-0.35, 0.30)]
      , let hl    = layoutOf v
            own   = inward (cy, cz)
            objs  = objsOf (avatar : plate p own)
            rows  = rowsOf objs
            hit   = sClick sut hl pl objs rows
            rectOf = drawn (sWays sut) hl pl objs
            HudRect px0 py0 _ _ = rectOf 100
            oldAt = ( fromIntegral w / 2 - fst own * fromIntegral h, fromIntegral h / 2 - snd own * fromIntegral h )
      , what <- [ "a click on the plate hits " ++ show (hit (px0 + 2, py0 + 2)) | hit (px0 + 2, py0 + 2) /= Just 100 ]
             ++ [ "a click on button " ++ show b ++ " hits " ++ show (hit (centre (rectOf b)))
                | b <- [101, 102], hit (centre (rectOf b)) /= Just b ]
             ++ [ "a click where the old program drew it hits " ++ show (hit oldAt)
                | Map.null pl, (cy, cz) /= (0, 0), hit oldAt /= Nothing ] ])
  , ("3 children", \sut ->
      [ vn ++ " " ++ name ++ ": button " ++ show b ++ " stands " ++ show got ++ " px from its plate, not " ++ show want
      | v@(View vn _ h _ _) <- views, (p, name, cy, cz) <- linden
      , pl <- [Map.empty, Map.singleton (state p) (0.1, 0.1)]
      , (b, (y, z)) <- [(101, (0.06, 0.02)), (102, (-0.05, -0.01))]
      , let at   = centre . drawn (sWays sut) (layoutOf v) pl (objsOf (avatar : plate p (inward (cy, cz))))
            got  = at b `minusP` at 100
            want = (negate y * fromIntegral h, negate z * fromIntegral h)
      , not (near got want) ])
  , ("4 old drags", \sut ->
      [ vn ++ " " ++ name ++ " old drag " ++ show drag ++ ": was at " ++ show was ++ ", now at " ++ show now
      | v@(View vn _ _ _ _) <- views, (p, name, _, _) <- linden
      , drag <- [(0.05, 0.01), (0.3, -0.2), (-0.31, 0.12), (-0.8, 0.45), (1.2, -0.6)]
      , own <- [(0, 0), (0.1, -0.05)]
      , let hl   = layoutOf v
            objs = objsOf (avatar : plate p own)
            old  = Map.singleton (state p) drag
            was  = centre (drawn oldWays hl old objs 101)
            now  = centre (drawn (sWays sut) hl (sChange sut hl objs (rowsOf objs) old) objs 101)
      , not (near was now) ])
  , ("5 parked", \sut ->
      [ vn ++ " " ++ name ++ " is in the picture: " ++ showHudRect r
      | v@(View vn w h _ _) <- views
      , (name, so) <- [ ("bridge on Center 2", hud 200 31 (2, 2, 2) (0.01, 0.01, 0.01))
                      , ("square on Top Left", hud 200 34 (0, 0.1, 0.1) (0.05, 0.05, 0.05))
                      , ("square on Bottom Right", hud 200 38 (0, -0.1, -0.1) (0.05, 0.05, 0.05)) ]
      , let r@(HudRect x0 y0 x1 y1) = drawn (sWays sut) (layoutOf v) Map.empty (objsOf [avatar, so]) 200
      , x1 > 0 && x0 < fromIntegral w && y1 > 0 && y0 < fromIntegral h ])
  , ("6 neighbours", \sut ->
      [ vn ++ " drag " ++ show (Map.elems pl) ++ ": " ++ showHudRect ra ++ " " ++ showHudRect rb
      | v@(View vn w h _ _) <- views, (a, b) <- [(300, 301), (301, 300)]
      , pl <- [Map.empty, Map.singleton (state 34) (0.02, -0.01), Map.singleton (state 34) (0.2, 0.1)]
      , let objs = objsOf [ avatar, hud a 34 (0, -0.05, -0.05) (0.02, 0.06, 0.06)
                          , hud b 34 (0, -0.25, -0.05) (0.02, 0.06, 0.06) ]
            ra = drawn (sWays sut) (layoutOf v) pl objs a
            rb = drawn (sWays sut) (layoutOf v) pl objs b
            inside (HudRect x0 y0 x1 y1) = x0 >= 0 && y0 >= 0 && x1 <= fromIntegral w && y1 <= fromIntegral h
      , not (near (centre rb `minusP` centre ra) (0.2 * fromIntegral h, 0)) || not (inside ra) || not (inside rb) ])
  , ("7 bars", \sut ->
      [ vn ++ " z " ++ show z ++ ": " ++ showHudRect r
      | v@(View vn _ h _ _) <- views, p <- [31, 35], (z, tall) <- [(0.47, 0.04), (-0.48, 0.03), (0.3, 0.1), (0, 0.98)]
      , let r@(HudRect _ y0 _ y1) = drawn (sWays sut) (layoutOf v) Map.empty (objsOf [avatar, hud 400 p (0, 0.2, z) (0.01, 0.1, tall)]) 400
            (top, bottom) = barsOf v
            raw = fromIntegral h * (0.5 - z)
            stays = abs ((y0 + y1) / 2 - raw) < 0.5
      , if abs z > 0.4 then y0 < top - 0.1 || y1 > bottom + 0.1 else not stays ]
      ++
      [ vn ++ " point " ++ show p ++ " z " ++ show z ++ " drag " ++ show (Map.elems pl) ++ ": " ++ showHudRect far ++ " and " ++ showHudRect other
      | v@(View vn _ _ _ _) <- views
      , (p, z, tall) <- [(32, -0.95, 0.04), (33, -0.97, 0.05), (34, -0.95, 0.04), (36, 0.95, 0.04), (37, 0.97, 0.05), (38, 0.95, 0.04)]
      , pl <- [Map.empty, Map.singleton (state p) (0, 0.01), Map.singleton (state p) (0, -0.01)]
      , let objs  = objsOf [ avatar, hud 400 p (0, 0, z) (0.01, 0.1, tall), hud 401 p (0, 0.3, signum z * 0.05) (0.01, 0.1, 0.04) ]
            far   = drawn (sWays sut) (layoutOf v) pl objs 400
            other = drawn (sWays sut) (layoutOf v) pl objs 401
            (top, bottom) = barsOf v
      , any (\(HudRect _ y0 _ y1) -> y0 < top - 0.1 || y1 > bottom + 0.1) [far, other] ]
      ++
      [ vn ++ " point " ++ show p ++ " z " ++ show z ++ ": " ++ show got ++ " px show, in Linden's picture " ++ show want
      | v@(View vn _ h _ _) <- views
      , (p, z, tall, part) <- [ (35, 0.49, 0.04, 0.03), (35, -0.49, 0.04, 0.03), (35, 0.5, 0.1, 0.05)
                              , (32, -1.1, 0.05, 0), (36, 1.1, 0.05, 0), (35, 0.7, 0.05, 0), (35, -0.7, 0.05, 0) ]
      , let HudRect _ y0 _ y1 = drawn (sWays sut) (layoutOf v) Map.empty (objsOf [avatar, hud 400 p (0, 0, z) (0.01, 0.1, tall)]) 400
            (top, bottom) = barsOf v
            got  = max 0 (min y1 bottom - max y0 top)
            want = part * fromIntegral h
      , abs (got - want) > 0.5 ])
  , ("8 first pull", \sut ->
      [ vn ++ " " ++ name ++ " pulled by " ++ show (dx, dy) ++ " px: from " ++ show at0 ++ " to " ++ show at1
      | v@(View vn _ h _ _) <- views, (p, name, cy, cz) <- linden
      , let own  = (fst (inward (cy, cz)) / 0.17 * 0.2, snd (inward (cy, cz)) / 0.12 * 0.2)
            objs = objsOf [avatar, hud 500 p (0, fst own, snd own) (0.01, 0.12, 0.12)]
            at pl = centre (drawn (sWays sut) (layoutOf v) pl objs 500)
            at0  = at Map.empty
      , (dx, dy) <- [(30, 0), (-30, 0), (0, 30), (0, -30), (3, -2)]
      , let at1 = at (Map.singleton (state p) (negate dx / fromIntegral h, negate dy / fromIntegral h))
      , not (near at1 (fst at0 + dx, snd at0 + dy)) ]
      ++
      [ vn ++ " " ++ name ++ ": the edge is " ++ show away ++ " px from the border and shows at " ++ show (bx, by)
      | v@(View vn w h scale _) <- views, (p, name, cy, cz) <- linden, (cy, cz) `elem` [ (a, b) | a <- [-0.5, 0.5], b <- [-0.5, 0.5] ]
      , (away, snaps) <- [(10 * scale, True), (-40 * scale, True), (40 * scale, False)]
      , let way  = away / fromIntegral h + 0.06
            objs = objsOf [avatar, hud 500 p (0, negate (signum cy) * way, negate (signum cz) * way) (0.01, 0.12, 0.12)]
            HudRect x0 y0 x1 y1 = drawn (sWays sut) (layoutOf v) (Map.singleton (state p) (0, 0)) objs 500
            (top, bottom) = barsOf v
            bx = if cy > 0 then x0 else fromIntegral w - x1
            by = if cz > 0 then y0 - top else bottom - y1
            want = if snaps then 5 * scale else away
      , not (near (bx, by) (want, want)) ]
      ++
      -- The second HUD of the point is parked so that its edge lies exactly on the border: it shows nothing and has no say.
      [ vn ++ " " ++ name ++ ": beside a parked HUD " ++ show tall ++ " high the first pull goes from " ++ show at0 ++ " to " ++ show at1
      | v@(View vn _ h _ _) <- views, (p, name, cy, cz) <- linden, abs cz == 0.5
      , tall <- [ fromIntegral k / 100 | k <- [1 .. 30 :: Int] ]
      , let own  = (fst (inward (cy, cz)) / 0.17 * 0.2, snd (inward (cy, cz)) / 0.12 * 0.2)
            objs = objsOf [ avatar, hud 500 p (0, fst own, snd own) (0.01, 0.12, 0.12)
                          , hud 501 p (0, fst own, cz * tall) (0.01, 0.12, tall) ]
            at pl = centre (drawn (sWays sut) (layoutOf v) pl objs 500)
            at0  = at Map.empty
            at1  = at (Map.singleton (state p) (negate 3 / fromIntegral h, 2 / fromIntegral h))
      , not (near at1 (fst at0 + 3, snd at0 - 2)) ]
      ++
      [ vn ++ " " ++ name ++ ": a HUD higher than the window, pulled away by " ++ show far ++ ", shows from " ++ show y0 ++ " to " ++ show y1
      | v@(View vn _ _ scale _) <- views, (p, name, _, _) <- linden, far <- [-3, 3]
      , let HudRect _ y0 _ y1 = drawn (sWays sut) (layoutOf v) (Map.singleton (state p) (0, far)) (objsOf [avatar, hud 500 p (0, 0, 0) (0.01, 0.2, 1.3)]) 500
            (top, bottom) = barsOf v
      , not (y1 > top + 19 * scale && y0 < bottom - 19 * scale) ])
  ]

-- ---------------------------------------------------------------------------
-- Planted faults
-- ---------------------------------------------------------------------------

planted :: [(String, Sut)]
planted =
  [ ("the old program: no corner", shipped { sWays = oldWays })
  , ("left and right swapped", moved (\hl st (dx, dy) -> (dx + 2 * fst (hudCorner hl st), dy)))
  , ("half a height instead of half a width", moved (\hl st (dx, dy) ->
        let c = fst (hudCorner hl st) in (dx + c - signum c * 0.5, dy)))
  , ("snap also for a HUD nobody dragged", shipped { sWays = \hl pl objs rows ->
        let every = Map.fromList [ (st, let (cy, cz) = hudCorner hl st; (y, z) = Map.findWithDefault (0, 0) st pl
                                        in (cy + y, cz + z)) | (_, st) <- [ (n, state n) | (n, _, _, _) <- linden ] ]
        in oldWays hl every objs rows })
  , ("clicks without the corner", shipped { sClick = \hl pl objs rows at ->
        let ways = oldWays hl pl objs rows
        in listToMaybe [ soLocalID so | (so, mm, wc, _) <- reverse rows
                       , hudRectContains (hudPrimRect hl (hudWayOf ways objs so) mm wc) at ] })
  , ("old drags not changed", shipped { sChange = \_ _ _ pl -> pl })
  , ("old drags changed twice", shipped { sChange = \hl objs rows ->
        hudPlacesFromMiddle hl objs rows . hudPlacesFromMiddle hl objs rows })
  , ("old drags: the raw number, not the place that was shown", shipped { sChange = \hl _ _ ->
        Map.mapWithKey (\st (y, z) -> let (cy, cz) = hudCorner hl st in (y - cy, z - cz)) })
  , ("a dragged HUD snaps from 300 px", shipped { sWays = \hl -> hudRootDeltas hl { hlSnapPx = 300 } })
  , ("a HUD that only touches the border counts as seen", shipped { sWays = \hl -> hudRootDeltas hl { hlSeenPx = 0 } })
  , ("one way for all HUDs of a point", shipped { sWays = \hl pl objs rows ->
        let ways = hudRootDeltas hl pl objs rows
        in Map.mapWithKey (\lid _ -> last [ w | (other, w) <- Map.toList ways, stateOf objs other == stateOf objs lid ]) ways })
  ]
  where
    stateOf objs lid = soState (objs Map.! lid)
    moved f = shipped { sWays = \hl pl objs rows ->
      Map.mapWithKey (\lid w -> f hl (stateOf objs lid) w) (hudRootDeltas hl pl objs rows) }

-- ---------------------------------------------------------------------------
-- Check 9: the files
-- ---------------------------------------------------------------------------

disk :: IO [String]
disk = do
  tmp <- getTemporaryDirectory
  let dir   = tmp ++ "/hud-corner-selftest"
      newF  = dir ++ "/hud_places.json"
      oldF  = dir ++ "/hud_positions.json"
      (a, b) = (layoutOf (head views), layoutOf (views !! 1))
      -- As an old program wrote them. The HUD of the third point is not worn at first.
      worn   = Map.fromList [(state 32, (-0.31, 0.12)), (state 34, (0.8, 0.45))]
      old    = Map.insert (state 36) (0.3, -0.2) worn
      oldText = encodeHudPositions old
      objs   = objsOf [avatar, hud 600 32 (0, 0.1, -0.05) (0.01, 0.1, 0.1), hud 601 34 (0, 0, 0) (0.01, 0.2, 0.1)]
      later  = Map.insert 602 (hud 602 36 (0, 0, 0) (0.01, 0.1, 0.1)) objs
      changed l os = hudPlacesFromMiddle l os (rowsOf os)
      now l os    = hudPlacesNow l os (rowsOf os)
      settle l os = hudPlacesSettle l os (rowsOf os)
      slurp p = either (\e -> const "" (e :: SomeException)) BS8.unpack <$> try (BS8.readFile p)
      waitFor p ok = go (150 :: Int)
        where go n = do t <- slurp p
                        if ok t || n == 0 then pure t else threadDelay 20000 >> go (n - 1)
      gone p = try (removeFile p) >>= \r -> pure (either (\e -> const () (e :: SomeException)) id r)
  createDirectoryIfMissing True dir
  forM_ [newF, oldF] gone
  BS8.writeFile oldF (BS8.pack oldText)
  -- A pull before the change: one HUD whose number waits, one on a point without a number.
  pulled <- hudPlacesLoad dir >>= newIORef
  settle a objs pulled
  hudPlacesTake a objs (rowsOf objs) (state 32) pulled
  taken <- readIORef pulled
  modifyIORef' pulled (applyHudOffsetDelta (state 38) (0.05, 0.02))
  afterPull <- now a objs pulled
  -- The change itself. The window opens small and then gets its shape.
  ref <- hudPlacesLoad dir >>= newIORef
  first <- now a objs ref
  replicateM_ 30 (settle a objs ref)
  midway <- readIORef ref
  replicateM_ 62 (settle b objs ref)
  after <- readIORef ref
  newText <- waitFor newF (not . null)
  oldThen <- slurp oldF
  -- An old program in between writes its own file again; then a HUD on the third point.
  BS8.writeFile oldF (BS8.pack (encodeHudPositions (Map.insert (state 32) (0.1, 0.1) old)))
  ref2 <- hudPlacesLoad dir >>= newIORef
  replicateM_ 62 (settle a objs ref2)
  again <- now a objs ref2
  replicateM_ 62 (settle b later ref2)
  third <- readIORef ref2
  let want = changed b objs worn
  pure $
    [ "the pulled HUD: " ++ show taken              | taken /= Map.filterWithKey (\st _ -> st == state 32) (changed a objs worn) ] ++
    [ "after a pull at a HUD without a number: " ++ show afterPull
                                                    | afterPull /= Map.insert (state 38) (0.05, 0.02) (changed a objs worn) ] ++
    [ "first frame: " ++ show first                 | first /= changed a objs worn ] ++
    [ "changed before the window stood still"       | not (Map.null midway) ] ++
    [ "after a second: " ++ show after              | after /= want ] ++
    [ "the new file: " ++ show newText              | decodeHudPositions newText /= want ] ++
    [ "the old file was written: " ++ show oldThen  | oldThen /= oldText ] ++
    [ "after an evening with an old program: " ++ show again | again /= want ] ++
    [ "the HUD that came later: " ++ show third     | third /= want `Map.union` changed b later (Map.singleton (state 36) (0.3, -0.2)) ]

main :: IO ()
main = do
  onDisk <- disk
  let results = [ (name, run shipped) | (name, run) <- checks ] ++ [("9 disk", onDisk)]
      caught  = [ (name, [ c | (c, run) <- checks, not (null (run sut)) ]) | (name, sut) <- planted ]
      bad     = [ r | r@(_, _ : _) <- results ]
      missed  = [ name | (name, []) <- caught ]
  forM_ results $ \(name, wrong) -> do
    putStrLn ("  " ++ name ++ ": " ++ (if null wrong then "ok" else show (length wrong) ++ " wrong"))
    mapM_ (putStrLn . ("      " ++)) (take 4 wrong)
  forM_ caught $ \(name, reds) ->
    putStrLn ("  planted: " ++ name ++ " -> " ++ (if null reds then "NOT CAUGHT" else "red in " ++ show reds))
  if null bad && null missed
    then putStrLn ("hud-corner-selftest: PASS (" ++ show (length results) ++ " checks, " ++ show (length planted)
                   ++ " of " ++ show (length planted) ++ " planted faults caught)")
    else do
      putStrLn ("hud-corner-selftest: FAIL (" ++ show (length bad) ++ " checks red, " ++ show (length missed) ++ " planted faults missed)")
      exitFailure
