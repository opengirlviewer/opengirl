{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
-- | What a creator should know about a model before it is uploaded, and how to put it right in Blender. One finding for
-- each kind of trouble, the worst first. Each shape is measured once, however many objects share it.
--
-- Where a number is a limit of Second Life, the comment names the place it comes from. A file with lines is one of the
-- Second Life Viewer (which version: THIRD-PARTY-NOTICES.md).
module Viewer.Upload.Check
  ( checkScene
  , fewTriangles, longestSide, missingLevels, levelsMade, levelsHeavy
  ) where

import qualified Data.ByteString as BS
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (maximumBy, minimumBy, sortOn)
import Data.Maybe (catMaybes, fromMaybe, mapMaybe)
import Data.Ord (comparing)
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Unboxed as VU
import qualified Data.Vector.Unboxed.Mutable as VUM
import GHC.Float (float2Double)

import Viewer.Upload.Asset (Block(..))
import Viewer.Upload.Bones
import Viewer.Upload.Model
import Viewer.Upload.Plan (Family(..), Role(..), familiesOf, roleOf)
import Viewer.Upload.Rig (otherBuild)
import Viewer.Upload.Words

-- | Materials on one object; points of one material; bones of one object (release notes of the Second Life Viewer
-- 2025.05; https://wiki.secondlife.com/wiki/Limits).
mostMaterials, mostPoints, mostBones :: Int
mostMaterials = 8
mostPoints    = 65535
mostBones     = 110

-- | Objects that are linked into one thing: the same page. It counts when they are linked by hand (llselectmgr.cpp:111 and 729), but the
-- uploader of the Second Life Viewer does not ask for it, and we do not know what the server does with more. So this is advice.
mostLinked :: Int
mostLinked = 256

-- | Picture side in pixels (line 167); object side in metres, largest and smallest; name in bytes (line 169).
mostPixels, mostNameBytes :: Int
mostPixels    = 2048
mostNameBytes = 63

-- | The largest side of a picture that we unpack to make it smaller. Not a limit of Second Life: 8192 x 8192 pixels take 256 MB,
-- and a file of a few KB can claim billions.
mostUnpacked :: Int
mostUnpacked = 8192

-- | A hair more and a hair less, because a size worked out from scales and turns is rarely exact: 64 m must not be too large.
longestSide, shortestSide :: Double
longestSide  = 64 * 1.00001
shortestSide = 0.01 / 1.00001

-- | Not a limit of Second Life, only our advice: far more triangles than one thing in a scene should have.
manyTriangles :: Int
manyTriangles = 50000

-- | With so few triangles a model costs next to nothing, also without lower levels.
fewTriangles :: Int
fewTriangles = 32

-- | Objects whose lower levels are missing; True: they have none at all.
missingLevels :: Bool -> [T.Text] -> Finding
missingLevels none who = Finding NoLowerLevels ShouldFix who
  (counted (length who) "object has" "objects have" <> (if none
     then " no lower levels of detail. Second Life then shows the full model from any distance, and that raises the land impact."
     else " no lowest level of detail. From far away Second Life then shows the next better one, and that raises the land impact."))
  ownLevels

-- | The same objects after we have made the levels. That is no trouble, but creators have to know whose work the small pictures show.
levelsMade :: [T.Text] -> Finding
levelsMade who = Finding LevelsMade GoodToKnow who
  (counted (length who) "object does" "objects do" <> " not bring all lower levels of detail, so we have made the missing ones. Click a small picture to see it from where Second Life begins to use it.")
  ("If one of them does not look right, make your own: what your file brings is always used." : ownLevels)

-- | Objects whose lowest level we could not make much simpler than the full model: every loose part keeps a few triangles.
levelsHeavy :: [T.Text] -> Finding
levelsHeavy who = Finding NoLowerLevels ShouldFix who
  (counted (length who) "object has" "objects have" <> " so many loose parts that the lower levels of detail we have made are still heavy. That raises the land impact.")
  ("Try Lighter and Lightest first, the buttons over the four small pictures. You see at once what people would see then." : ownLevels)

ownLevels :: [T.Text]
ownLevels =
  [ "In Blender: duplicate the object once for each level (Shift D), and name the copies like the object with _LOD2 (medium), _LOD1 (low) or _LOD0 (lowest) at the end."
  , "Give the copies fewer triangles: Modifiers > Add Modifier > Generate > Decimate. Then open the small arrow menu of the modifier and choose Apply. Without that they stay as heavy as the object."
  , "Select the object and its levels together. " <> exportAgain ]

-- | The list is lazy, and a big model takes a while: work it out ('Control.DeepSeq.force') on the thread that read the file.
checkScene :: Scene -> [Finding]
checkScene scene = map withFewerNames (sortOn findingLevel (catMaybes
  [ noTriangles, tooManyMaterials, materialTooHeavy, tooLarge, manyObjects, unknownBones, tooManyBones, skeletonSize, otherSkeleton
  , noLowerLevels, levelAlone, objectHeavy, tooSmall, noThickness, noUvMap, emptyTriangles, loosePoints, insideOut
  , pointsWithoutWeight, weightsCut, pictureTooLarge, pictureFormat, emptyMaterial, longNames, onlyColour, notUsed scene ]))
  where
    objects  = V.toList (sceneObjects scene)
    partsOf  = meshParts . objectMesh scene
    solid    = [ o | o <- objects, measuredTriangles (measureOf o) > 0 ]

    -- One entry for each shape, so that ten thousand objects with the same shape do not look at its parts again.
    measured  = V.map (\m -> [ (p, measurePart p) | p <- meshParts m ]) (sceneMeshes scene)
    measures  = V.map (measureMesh . map snd) measured
    materials = V.map (\m -> IS.fromList [ partMaterial p | p <- meshParts m, triangleCount p > 0 ]) (sceneMeshes scene)
    -- Points of the part that has the most. Each part becomes a face of its own, also when two of them have one material. Points that
    -- no triangle uses do not count, they are never uploaded.
    heaviest  = V.map (\ps -> maximum (0 : [ vertexCount p - measuredLoose m | (p, m) <- ps ])) measured
    withoutUv = V.map (\m -> bareParts [ p | p <- meshParts m, triangleCount p > 0, VS.null (partUvs p) ]) (sceneMeshes scene)
    ofShape :: V.Vector a -> a -> Object -> a
    ofShape table none o = fromMaybe none (table V.!? objectMeshId o)
    measureOf   = ofShape measures nothingMeasured
    materialsOf = ofShape materials IS.empty
    pointsOf    = ofShape heaviest 0
    -- One object for each shape that is really used.
    firstUsers  = IM.elems (IM.fromListWith (\_ first -> first) [ (objectMeshId o, o) | o <- solid ])

    sidesOf o = sides (restPlacement scene o) (measureOf o)
    longest o = let Vec3 x y z = sidesOf o in maximum [x, y, z]
    names    = map objectName

    -- A finding about the objects for which something holds.
    about keep say = case filter keep solid of
      [] -> Nothing
      os -> Just (say os (names os))
    -- Nobody sees a physics shape, so most of what can be wrong with a thing that people look at is no trouble there.
    families = fst (familiesOf (sceneObjects scene))
    unseen   = S.fromList [ objectName o | family <- families, (PhysicsBlock, o) <- familyLevels family ]
    aboutSeen keep = about (\o -> keep o && S.notMember (objectName o) unseen)
    theObjects os one many = counted (length os) "object" "objects" <> (if length os == 1 then one else many)

    noTriangles
      | null solid = Just (Finding NoTriangles MustFix [] "There is nothing in this file that Second Life could show: no triangles."
          [ "Was anything selected when you exported? With Include > Selected Objects, Blender writes only what is selected."
          , "In Blender: select the objects you want. " <> exportAgain ])
      | otherwise  = Nothing

    tooManyMaterials = aboutSeen ((> mostMaterials) . IS.size . materialsOf) $ \os ws ->
      Finding TooManyMaterials MustFix ws
        (theObjects os " has" " have" <> " more than 8 materials (" <> rounded (maximum (map (IS.size . materialsOf) os)) <> "). Second Life allows 8 on one object.")
        [ "In Blender: let parts that look alike use the same material. Each material counts only once."
        , "Still more than 8? Press Tab, then A, then P and choose By Material. Now every material is its own object."
        , "Press Tab again, select up to 8 of them at a time and choose Object > Join. Apply modifiers first, joining drops them." ]

    tooHeavy     = (> mostPoints) . pointsOf
    materialTooHeavy = aboutSeen tooHeavy $ \os ws ->
      Finding MaterialTooHeavy MustFix ws
        ((if length os == 1 then "One material of this object has " else "In " <> rounded (length os) <> " objects one material has up to ") <> rounded (maximum (map pointsOf os))
          <> " points. Second Life can hold 65,535 for each material. Blender shows fewer, because at seams and sharp edges a point counts again.")
        (fewerTriangles ++ ["Or give a part of the object another material: press Tab, select the part, then Properties > Material > + and Assign."])
    objectHeavy  = aboutSeen (\o -> measuredTriangles (measureOf o) > manyTriangles && not (tooHeavy o)) $ \os ws ->
      Finding ObjectHeavy ShouldFix ws
        (theObjects os " has" " have" <> " very many triangles (" <> rounded (maximum (map (measuredTriangles . measureOf) os)) <> "). That is heavy: slow to draw for everybody near it, and a high land impact.")
        fewerTriangles
    fewerTriangles =
      [ "In Blender: Properties > Modifiers (the wrench) > Add Modifier > Generate > Decimate, then lower Ratio until it just looks good."
      , "Open the small arrow menu of the modifier and choose Apply. Without that the file keeps all triangles." ]

    tooLarge = about ((> longestSide) . longest) $ \os ws ->
      Finding TooLarge MustFix ws
        (theObjects os " is" " are" <> " longer than 64 m (" <> metres (maximum (map longest os)) <> "). That is the largest size in Second Life.")
        [ "In Blender: select the object, press N and look at Dimensions. If it was made in other units, press S, type 0.01 (or 0.1) and press Enter."
        , "If it has to be this large, cut it into pieces: press Tab, select a part, then Mesh > Separate > Selection." ]
    tooSmall = about ((< shortestSide) . longest) $ \os ws ->
      Finding TooSmall ShouldFix ws
        (theObjects os " is" " are" <> " smaller than 1 cm on every side (" <> metres (minimum (map longest os)) <> "). Nothing in Second Life can be that small.")
        ["In Blender: select the object, press N and look at Dimensions. If it was made in other units, press S, type 100 (or 10) and press Enter.", exportAgain]
    -- A lower level and a physics shape are no objects of their own, and what has no triangles stays behind ("Viewer.Upload.Solid").
    manyObjects
      | many <= mostLinked = Nothing
      | otherwise          = Just (Finding ManyObjects ShouldFix []
          ("This model has " <> rounded many <> " objects. Second Life links at most 256 into one thing, so it may refuse to take all of them at once.")
          [ "In Blender: select objects that belong together, then Object > Join. Apply modifiers first, joining drops them. One object can have 8 materials."
          , "Or upload the model in parts: select some of the objects, then export them with Include > Selected Objects." ])
      where many = length [ () | Family o _ _ <- families, measuredTriangles (measureOf o) > 0 ]
    -- When front and back lie there both, as in a flag or a leaf, all is well.
    noThickness = aboutSeen (\o -> let Vec3 x y z = sidesOf o in minimum [x, y, z] <= 1e-5 * longest o && not (allAround (measureOf o))) $ \os ws ->
      Finding NoThickness GoodToKnow ws
        (theObjects os " is" " are" <> " completely flat. People will see " <> (if length os == 1 then "it" else "them") <> " from one side only.")
        ["If it should have thickness, in Blender: Properties > Modifiers > Add Modifier > Generate > Solidify, then Apply."]

    -- Nothing = every part has UVs. Just True = one that has none shows a picture.
    bareParts ps = if null ps then Nothing else Just (any (maybe False (not . null . mapsOf) . (sceneMaterials scene V.!?) . partMaterial) ps)
    mapsOf m     = filter (>= 0) [materialColourMap m, materialNormalMap m, materialRoughMap m, materialGlowMap m]
    uvTrouble    = ofShape withoutUv Nothing
    noUvMap = aboutSeen ((/= Nothing) . uvTrouble) $ \os ws ->
      let needed = any ((== Just True) . uvTrouble) os
      in Finding NoUvMap (if needed then ShouldFix else GoodToKnow) ws
           (theObjects os " has" " have" <> " no UV map, so " <> (if needed then "the pictures on it cannot be placed." else "pictures put on it later cannot be placed."))
           ["In Blender: select the object, press Tab, then A, then U and choose Smart UV Project.", exportAgain]

    emptyTriangles = countedPoints EmptyTriangles measuredEmpty "triangle has no area. Nobody can see it." "triangles have no area. Nobody can see them."
      ["In Blender: select the object, press Tab, then A. Then Mesh > Clean Up > Degenerate Dissolve."]
    loosePoints    = countedPoints LoosePoints measuredLoose "point belongs to no triangle. Nobody can see it." "points belong to no triangle. Nobody can see them."
      ["In Blender: select the object, press Tab, then A. Then Mesh > Clean Up > Delete Loose."]
    -- Objects that share a shape share its faults, so each shape counts once.
    countedPoints kind count one many fix = case sum [ count (measureOf o) | o <- firstUsers ] of
      0 -> Nothing
      n -> Just (Finding kind GoodToKnow (names [ o | o <- firstUsers, count (measureOf o) > 0 ]) (counted n one many) fix)

    insideOut = aboutSeen (measuredInsideOut . measureOf) $ \os ws ->
      Finding InsideOut ShouldFix ws
        (theObjects os " looks" " look" <> " inside out: people would look through the front and see only the inside.")
        [ "In Blender: select the object, press Tab, then A. Then Mesh > Normals > Recalculate Outside (Shift+N)."
        , "To see it: Viewport Overlays > Face Orientation. Red is the back of a surface." ]

    -- The strange names among the bones that pull on something. Thousands of shapes can hang on one skin, so its names come
    -- up only once.
    pulling os     = IM.fromListWith IS.union [ (objectSkin o, measuredBones (measureOf o)) | o <- os ]
    strangersOf os = S.toList (S.fromList [ n | (s, js) <- IM.toList (pulling os), Just k <- [sceneSkins scene V.!? s], j <- IS.toList js
                                              , Just n <- [skinJoints k V.!? j], S.notMember n knownBones ])
    boneCount      = IS.size . measuredBones . measureOf
    -- An object that follows no bone of the body has nothing to hang on. It becomes an ordinary one ("Viewer.Upload.Plan").
    familiar       = IM.fromList [ (s, IS.fromList [ j | (j, n) <- V.toList (V.indexed (skinJoints k)), S.member n knownBones ])
                                 | s <- IS.toList (IS.fromList (map objectSkin solid)), Just k <- [sceneSkins scene V.!? s] ]
    -- Those that the body has. The others are dropped ("Viewer.Upload.Rig"), so they do not count against the limit.
    bodyBones o    = maybe 0 (IS.size . IS.intersection (measuredBones (measureOf o))) (IM.lookup (objectSkin o) familiar)
    ordinary o     = boneCount o > 0 && maybe False (IS.disjoint (measuredBones (measureOf o))) (IM.lookup (objectSkin o) familiar)
    unknownBones   = case (strangersOf (filter (not . ordinary) firstUsers), filter ordinary solid) of
      ([], []) -> Nothing
      ([], os) -> Just (Finding UnknownBones ShouldFix (take 8 (strangersOf (filter ordinary firstUsers))) (notWorn os) [renameBones])
      (ns, os) -> Just (Finding UnknownBones ShouldFix (take 8 ns)
        (counted (length ns) "bone has a name" "bones have names" <> " Second Life does not know: " <> T.intercalate ", " (map (T.take 40) (take 8 ns))
          <> (if length ns > 8 then " and " <> rounded (length ns - 8) <> " more." else ".") <> (if null os then "" else " " <> notWorn os))
        [ renameBones
        , "Bones that only help you to pose do not belong in the file: File > Export > glTF 2.0, open Data > Armature and tick Export Deformation Bones Only." ])
    renameBones    = "In Blender: rename the bones to the names of the Second Life skeleton, for example mPelvis, mChest, mHead, mElbowLeft."
    notWorn os     = "Second Life knows none of the bones of " <> listed (map (T.take 40 . objectName) os) <> ", so "
      <> (if length os == 1 then "it goes up as an ordinary object" else "they go up as ordinary objects") <> " and not as something worn on the body."
    listed ws      = case splitAt 2 ws of
      ([a, b], [])   -> a <> " and " <> b
      ([a, b], more) -> a <> ", " <> b <> " and " <> counted (length more) "more object" "more objects"
      (few, _)       -> T.concat few
    tooManyBones = about ((> mostBones) . bodyBones) $ \os ws ->
      Finding TooManyBones MustFix ws
        (theObjects os " follows" " follow" <> " more than 110 bones (" <> rounded (maximum (map bodyBones os)) <> "). Second Life allows 110 for one object.")
        ["In Blender: cut the object into two, for example at the waist: press Tab, select one half, then Mesh > Separate > Selection.", exportAgain]

    -- What is worn goes where the body has the bones, wherever the file has them. Then it can look quite different from what Blender shows.
    builds       = IM.fromList [ (s, otherBuild k) | s <- IM.keys familiar, Just k <- [sceneSkins scene V.!? s] ]
    buildOf o
      | bodyBones o > mostBones = Nothing     -- it cannot go up anyway, and this takes time for each bone
      | otherwise               = IM.lookup (objectSkin o) builds >>= ($ measuredBones (measureOf o))
    otherSize (times, _) = times > 3 || times < 1 / 3
    skeletonSize  = about (maybe False otherSize . buildOf) $ \os ws ->
      let times = maximumBy (comparing (abs . log)) (1 : map fst (mapMaybe buildOf os))
          whole = rounded . round . min 1000000
      in Finding SkeletonSize ShouldFix ws
        (theObjects os " hangs" " hang" <> " on a skeleton that is " <> (if times > 1 then whole times <> " times as large as" else whole (1 / times) <> " times smaller than")
          <> " the body of Second Life. Worn, each part goes to its own bone of the body, and nothing fits together.")
        [ "In Blender: in Object Mode select the skeleton and all that hangs on it. Press S and scale them until the skeleton is as tall as a person: about 1.9 m, press N to see the Dimensions."
        , "Then Object > Apply > Scale. " <> exportAgain ]
    otherSkeleton = about (maybe False farOff . buildOf) $ \os ws ->
      let (bone, far) = maximumBy (comparing snd) (map snd (filter farOff (mapMaybe buildOf os)))
      in Finding OtherSkeleton (if far > 0.15 then ShouldFix else GoodToKnow) ws
        (theObjects os " hangs" " hang" <> " on a skeleton of another build than the body of Second Life. Worn, each part goes to its own bone of the body: up to " <> metres far
          <> " from where it is in Blender (" <> bone <> ").")
        [ "Clothes for everybody: fit them in Blender to a body with the usual Second Life skeleton. It stands upright and stretches its arms out to the sides."
        , "A body of its own build has to bring the places of its bones along. This version cannot do that yet." ]
    -- Bodies of all shapes wear the same clothes, so a few centimetres are nothing.
    farOff build@(_, (_, far)) = not (otherSize build) && far > 0.05

    pointsWithoutWeight = weightFinding partUnweighted $ \os ws n ->
      Finding PointsWithoutWeight ShouldFix ws
        (counted n "point" "points" <> (if length os == 1 then "" else " on " <> rounded (length os) <> " objects") <> (if n == 1 then " has" else " have") <> " no bone. "
          <> (if n == 1 then "It follows" else "They follow") <> " the first bone instead, so " <> (if n == 1 then "it" else "they") <> " can stretch or hang when the avatar moves.")
        [ "In Blender: Object > Clean Up > Clean Vertex Group Weights. Then press Tab and choose Select > Select All by Trait > Ungrouped Vertices to see them."
        , "Give them a bone: Properties > Data > Vertex Groups, choose the bone, then Assign. Or in Weight Paint Mode: Weights > Assign Automatic from Bones." ]
    weightsCut = weightFinding partOverweight $ \_ ws n ->
      Finding WeightsCut GoodToKnow ws
        ("More than 4 bones pull on " <> counted n "point" "points" <> ". Second Life allows 4, so we keep the 4 strongest.")
        ["To see the same in Blender: Object > Clean Up > Limit Total Vertex Groups (Limit 4), then in Weight Paint Mode: Weights > Normalize All."]
    weightFinding count say = case [ o | o <- firstUsers, sum (map count (partsOf o)) > 0 ] of
      [] -> Nothing
      os -> Just (say os (names os) (sum (map count (concatMap partsOf os))))

    -- Only pictures that a material shows. Blender can write a second, compressed copy of each for other programs.
    shown    = IS.fromList (concatMap mapsOf (V.toList (sceneMaterials scene)))
    pictures = [ i | (k, i) <- V.toList (V.indexed (sceneImages scene)), IS.member k shown, not (BS.null (imageBytes i)) ]
    readable i = imageMime i `elem` ["image/png", "image/jpeg"] && all (\side -> side > 0 && side <= mostUnpacked) [imageWidth i, imageHeight i]
    pictureTooLarge = case [ i | i <- pictures, readable i, max (imageWidth i) (imageHeight i) > mostPixels ] of
      [] -> Nothing
      is -> Just (Finding PictureTooLarge GoodToKnow (map imageName is)
        (counted (length is) "picture is" "pictures are" <> " larger than 2048 x 2048 pixels (" <> pixels (maximum (map (max <$> imageWidth <*> imageHeight) is))
          <> "). Second Life shows no more, so we will make " <> (if length is == 1 then "it" else "them") <> " smaller.") [])
    pixels n = T.pack (show n) <> " on a side"
    pictureFormat = case filter (not . readable) pictures of
      [] -> Nothing
      is -> Just (Finding PictureFormat ShouldFix (map imageName is)
        (counted (length is) "picture" "pictures" <> " cannot be used. We read PNG and JPEG with up to " <> T.pack (show mostUnpacked) <> " pixels on a side.")
        [ "In Blender: File > Export > glTF 2.0, open Data > Material and set Images to JPEG Format."
        , "Is it too large? Open it in the Image Editor and choose Image > Resize. Second Life shows at most 2048 x 2048.", exportAgain ])

    used = IS.unions (map materialsOf firstUsers)
    emptyMaterial = case [ m | (i, m) <- V.toList (V.indexed (sceneMaterials scene)), IS.notMember i used ] of
      [] -> Nothing
      ms -> Just (Finding EmptyMaterial GoodToKnow (map materialName ms)
        (counted (length ms) "material is" "materials are" <> " in the file, but no part of the model uses " <> (if length ms == 1 then "it." else "them."))
        ["In Blender: Object > Clean Up > Remove Unused Material Slots."])

    longNames = about ((> mostNameBytes) . BS.length . TE.encodeUtf8 . objectName) $ \os ws ->
      Finding LongNames GoodToKnow ws
        (theObjects os " has a name" " have names" <> " longer than Second Life keeps (63 letters; letters like \252 count as two). We will shorten "
          <> (if length os == 1 then "it." else "them.")) []

    -- A level that is missing counts as the next better one, and the lowest one counts for nearly the whole area in which a
    -- thing can be seen (llmeshrepository.cpp:5361-5517). What people wear has no land impact.
    noLowerLevels = case IM.elems (IM.fromListWith (\_ first -> first)
        [ (objectMeshId model, (model, null lower)) | Family _ model levels <- families, objectSkin model < 0 || ordinary model
        , let lower = [ level | level@(block, _) <- levels, block /= PhysicsBlock ], all ((/= LowestBlock) . fst) lower
        , let farAway = snd (minimumBy (comparing fst) ((HighBlock, model) : lower)), measuredTriangles (measureOf farAway) > fewTriangles ]) of
      []    -> Nothing
      found -> Just (missingLevels (all snd found) (names (map fst found)))

    -- Such an object is shown like any other ("Viewer.Upload.Plan"). A low table can mean to be called "table_low", but nobody wants to see
    -- a physics shape.
    levelAlone = case [ (o, roleBlock role) | Family o _ _ <- families, let role = roleOf (objectName o), roleBlock role /= HighBlock ] of
      []    -> Nothing
      alone -> let one = length alone == 1 in Just (Finding LevelAlone (if any ((== PhysicsBlock) . snd) alone then ShouldFix else GoodToKnow) (names (map fst alone))
        (counted (length alone) "object has a name" "objects have names" <> " like a lower level or a physics shape, but the object that " <> (if one then "it belongs to" else "they belong to")
          <> " is not in this file. So " <> (if one then "it goes up as an object of its own." else "they go up as objects of their own."))
        [ "In Blender: give the object and all its levels the same name up to the ending, for example Chair, Chair_LOD1 and Chair_PHYS."
        , "Select the object and its levels together. " <> exportAgain ])

    -- The pictures of the upload window (Viewer.Upload.Preview) leave the same things out.
    onlyColour = case [ m | (i, m) <- V.toList (V.indexed (sceneMaterials scene)), IS.member i used, not (null (staysBehind m)) ] of
      [] -> Nothing
      ms -> Just (Finding OnlyColour GoodToKnow (map materialName ms)
        ("Only the base colour of a material and its picture go up with a model. " <> counted (length ms) "material has" "materials have" <> " more than that, and it stays behind: "
          <> T.intercalate ", " (S.toList (S.fromList (concatMap staysBehind ms))) <> ".")
        ["To have it in Second Life too, put a PBR material on these faces after the upload."])
    -- Without a number for metal a glTF material is all metal; Blender leaves the number out when it is 1.
    staysBehind :: Material -> [T.Text]
    staysBehind m = [ thing | (thing, True) <- [ ("a normal map", materialNormalMap m >= 0), ("metal", materialMetallic m > 0), ("a picture of the roughness", materialRoughMap m >= 0)
                                               , ("emission", materialGlowMap m >= 0 || materialEmissive m /= Vec3 0 0 0) ] ]

-- | One quiet line.
notUsed :: Scene -> Maybe Finding
notUsed scene = case mapMaybe say
    [ (unusedAnimations, "animation", "animations"), (unusedShapeKeys, "shape key", "shape keys"), (unusedCameras, "camera", "cameras")
    , (unusedLights, "light", "lights"), (unusedColours, "set of vertex colours", "sets of vertex colours"), (unusedUvMaps, "extra UV map", "extra UV maps")
    , (unusedLines, "group of loose lines or points", "groups of loose lines or points") ] of
  []    -> Nothing
  parts -> Just (Finding NotUsed GoodToKnow [] ("Not used by Second Life: " <> T.intercalate ", " parts <> ".") [])
  where say (count, one, many) = let n = count (sceneUnused scene) in if n > 0 then Just (counted n one many) else Nothing

-- ------------------------------------------------------------------------------------------------ measuring

-- | What the triangles of a shape add up to, in its own space.
data Measured = Measured
  { measuredLow, measuredHigh :: !Vec3   -- ^ the box around all triangles
  , measuredArea      :: !Double
  , measuredVolume    :: !Double         -- ^ negative when the surface faces inward
  , measuredLean      :: !Vec3           -- ^ the sum of all surface directions: 0 for a closed surface
  , measuredTriangles :: !Int
  , measuredEmpty     :: !Int
  , measuredLoose     :: !Int
  , measuredInsideOut :: !Bool
  , measuredBones     :: !IS.IntSet      -- ^ bones that really pull on something
  }

nothingMeasured :: Measured
nothingMeasured = Measured (Vec3 inf inf inf) (Vec3 (-inf) (-inf) (-inf)) 0 0 (Vec3 0 0 0) 0 0 0 False IS.empty
  where inf = 1 / 0

-- | A mesh from its parts.
measureMesh :: [Measured] -> Measured
measureMesh parts = whole { measuredInsideOut = measuredInsideOut whole || facesInward whole }
  where whole = foldl' join nothingMeasured parts
        join a b = Measured (both min (measuredLow a) (measuredLow b)) (both max (measuredHigh a) (measuredHigh b)) (measuredArea a + measuredArea b)
                     (measuredVolume a + measuredVolume b) (both (+) (measuredLean a) (measuredLean b)) (measuredTriangles a + measuredTriangles b)
                     (measuredEmpty a + measuredEmpty b) (measuredLoose a + measuredLoose b) (measuredInsideOut a || measuredInsideOut b)
                     (IS.union (measuredBones a) (measuredBones b))

both :: (Double -> Double -> Double) -> Vec3 -> Vec3 -> Vec3
both f (Vec3 a b c) (Vec3 x y z) = Vec3 (f a x) (f b y) (f c z)
{-# INLINE both #-}

-- | Closed, and with clearly negative volume. A sphere has a volume of area ^ 1.5 / 10.6, a cube of area ^ 1.5 / 14.7, so
-- this asks for a small part of that. An open surface has no inside, whatever the number says.
facesInward :: Measured -> Bool
facesInward m = allAround m && measuredVolume m < -0.2 * measuredArea m ** 1.5 / 36

-- | As much of the surface looks one way as the other: it is closed, or everything has a front and a back.
allAround :: Measured -> Bool
allAround m = sqrt (x * x + y * y + z * z) <= 0.01 * measuredArea m
  where Vec3 x y z = measuredLean m

measurePart :: Part -> Measured
measurePart p = sums { measuredInsideOut = facesInward sums, measuredLoose = vertexCount p - VU.length (VU.filter id touched), measuredBones = bones }
  where
    sums = go 0 nothingMeasured
    go :: Int -> Measured -> Measured
    go !i !m
      | i + 2 >= VS.length order = m
      | otherwise = go (i + 3) (addTriangle (point i) (point (i + 1)) (point (i + 2)) m)
    order   = partIndices p
    at k    = float2Double (partPositions p VS.! k)
    point i = let k = 3 * fromIntegral (order VS.! i) in Vec3 (at k) (at (k + 1)) (at (k + 2))
    touched = marks (vertexCount p) (VS.length order) (\i -> fromIntegral (order VS.! i))
    joints  = partJoints p
    -- On a point that is uploaded: one that no triangle uses is not.
    pulls i = partWeights p VS.! i > 0 && fromMaybe False (touched VU.!? (i `quot` 4))
    joint i = fromIntegral (joints VS.! i) :: Int
    -- One mark for each bone is quick, but not for thousands of small parts on a skeleton with thousands of bones.
    bones
      | VS.null joints             = IS.empty
      | highest > VS.length joints = IS.fromList [ joint i | i <- [0 .. VS.length joints - 1], pulls i ]
      | otherwise                  = IS.fromDistinctAscList (VU.toList (VU.findIndices id (marks (highest + 1) (VS.length joints) (\i -> if pulls i then joint i else -1))))
      where highest = fromIntegral (VS.maximum joints)

-- | Which of n numbers a list of so many names. Numbers outside are skipped.
marks :: Int -> Int -> (Int -> Int) -> VU.Vector Bool
marks n count pick = VU.create $ do
  v <- VUM.replicate n False
  let go i | i >= count = pure ()
           | otherwise  = do
               let k = pick i
               if k >= 0 && k < n then VUM.write v k True else pure ()
               go (i + 1)
  go 0
  pure v
{-# INLINE marks #-}

addTriangle :: Vec3 -> Vec3 -> Vec3 -> Measured -> Measured
addTriangle a@(Vec3 ax ay az) b@(Vec3 bx by bz) c@(Vec3 cx cy cz) m = m
  { measuredLow       = both min (measuredLow m) (both min a (both min b c))
  , measuredHigh      = both max (measuredHigh m) (both max a (both max b c))
  , measuredArea      = measuredArea m + twice / 2
  , measuredVolume    = measuredVolume m + (ax * (by * cz - bz * cy) + ay * (bz * cx - bx * cz) + az * (bx * cy - by * cx)) / 6
  , measuredLean      = both (+) (measuredLean m) (Vec3 (nx / 2) (ny / 2) (nz / 2))
  , measuredTriangles = measuredTriangles m + 1
  , measuredEmpty     = if twice <= 1e-6 * longest then measuredEmpty m + 1 else measuredEmpty m }
  where
    (ux, uy, uz) = (bx - ax, by - ay, bz - az)
    (vx, vy, vz) = (cx - ax, cy - ay, cz - az)
    (nx, ny, nz) = (uy * vz - uz * vy, uz * vx - ux * vz, ux * vy - uy * vx)
    twice        = sqrt (nx * nx + ny * ny + nz * nz)
    longest      = max (ux * ux + uy * uy + uz * uz) (vx * vx + vy * vy + vz * vz)     -- square of the longer side

-- | Length, width and height of an object along its own axes, which is how Second Life states its size.
sides :: Affine -> Measured -> Vec3
sides world m = both (*) (both (-) (measuredHigh m) (measuredLow m)) (Vec3 (len x) (len y) (len z))
  where (x, y, z) = columns world
        len (Vec3 a b c) = sqrt (a * a + b * b + c * c)
