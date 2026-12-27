{-# LANGUAGE OverloadedStrings #-}
-- | Words for creators: numbers the way people say them, and what the reader of model files has to say. Each sentence
-- must make sense to somebody who has never read a manual about 3D files.
module Viewer.Upload.Words
  ( rounded, counted, beyond, megabytes, metres, tidy, withFewerNames
  , exportAgain, readerSays, readerSaysOf, tooBig, textTooLong, tooDetailed, tooMany, needsExtension, missingData, refusedData
  ) where

import Data.Char (isControl)
import Data.Text (Text)
import qualified Data.Text as T
import Numeric (showFFloat)

import Viewer.Upload.Model

-- | 850, 3,592, 207 thousand, 8.3 million.
rounded :: Int -> Text
rounded n
  | n < 0        = "0"
  | n < 1000     = shown n
  | n < 10000    = shown (n `quot` 1000) <> "," <> T.justifyRight 3 '0' (shown (n `rem` 1000))
  | n < 999500   = shown ((n + 500) `quot` 1000) <> " thousand"
  | otherwise    = tenths ((n + 50000) `quot` 100000) <> " million"

-- | A number of tenths, without a useless ".0".
tenths :: Int -> Text
tenths n = shown (n `quot` 10) <> (if n `rem` 10 == 0 then "" else "." <> shown (n `rem` 10))

shown :: Int -> Text
shown = T.pack . show

-- | "1 object", "12 objects".
counted :: Int -> Text -> Text -> Text
counted n one many = rounded n <> " " <> (if n == 1 then one else many)

megabytes :: Int -> Text
megabytes n = rounded (max 1 ((n + 524288) `quot` 1048576)) <> " MB"

-- | A length: 100 m, 64.05 m, 2.5 m, 12 cm, 4 mm. Near the limits of Second Life it has to say on which side of them it is.
metres :: Double -> Text
metres x
  | not (x < 1.0e9) = "more than a million kilometres"
  | x >= 99.95      = rounded (round x) <> " m"
  | x >= 0.995      = decimals 2 x <> " m"
  | x >= 0.01       = decimals 1 (x * 100) <> " cm"
  | x >= 0.0001     = decimals 1 (x * 1000) <> " mm"
  | otherwise       = "less than 0.1 mm"

-- | At most so many places behind the point, and none that are only zeros.
decimals :: Int -> Double -> Text
decimals places x = T.dropWhileEnd (== '.') (T.dropWhileEnd (== '0') (T.pack (showFFloat (Just places) x "")))

-- | What a file has, against the most we take. When both would read the same, it says "more than".
beyond :: (Int -> Text) -> Int -> Int -> Text
beyond say has most = if say has == say most then "more than " <> say most else say has

-- | Text out of a stranger's file that people will see: so many letters at most, and nothing that breaks the line or turns
-- the words around it. A copy, so that it does not keep the whole file in memory.
tidy :: Int -> Text -> Text
tidy most = T.map (\c -> if harmful c then ' ' else c) . T.take most
  where harmful c = isControl c || c >= '\x2028' && c <= '\x202E' || c >= '\x2066' && c <= '\x2069'

-- | Nobody reads more than ten thousand names, and a file can have half a million materials. The sentence keeps the true
-- number.
withFewerNames :: Finding -> Finding
withFewerNames f = f { findingWhere = take 10000 (findingWhere f) }

exportAgain :: Text
exportAgain = "In Blender: File > Export > glTF 2.0 (.glb/.gltf), over the same file. This window follows by itself."

must, should, know :: Kind -> [Text] -> Text -> [Text] -> Finding
must   kind = Finding kind MustFix
should kind = Finding kind ShouldFix
know   kind = Finding kind GoodToKnow

-- | What to say about a file, or about the things in it with these names.
readerSays :: Kind -> [Text] -> Finding
readerSays kind names = readerSaysOf (length names) kind names

-- | The same about so many things, for which there need not be a name each.
readerSaysOf :: Int -> Kind -> [Text] -> Finding
readerSaysOf count kind names = case kind of
  FileNotOpened -> must kind names "We could not open this file."
    ["Check that the file is still there and that no other program is writing it.", "Is it very deep in folders? Copy it to a short place like C:\\models and open it there."]
  NotAModel -> must kind names "This is not a model file we can read. We read .glb and .gltf files." [exportAgain]
  OldFormat -> must kind names "This file is in an old form of glTF (version 1). We read version 2, the one Blender writes."
    ["Open the model in Blender and export it again.", exportAgain]
  FileCutOff -> must kind names "The end of this file is missing. It was probably not copied or downloaded completely."
    ["Copy or download the file again.", "If you made it yourself, export it again. " <> exportAgain]
  DamagedText -> must kind names "The part of this file that describes the model is damaged, so we cannot read it."
    ["Copy or download the file again.", "If you made it yourself, export it again. " <> exportAgain]
  StrangeText -> must kind names "This file is built in a way no real model needs, so we do not open it."
    ["If this is your own model, open it in Blender and export it again.", exportAgain]
  CompressedModel -> must kind names "The shapes in this file are compressed, and we cannot read compressed shapes."
    ["In Blender: File > Export > glTF 2.0 (.glb/.gltf).", "On the right, open Data and turn off Draco Compression and Meshopt Compression. Then export again."]
  TreeTooDeep -> must kind names "The objects in this file hang on each other in a chain more than 256 long."
    ["In Blender: select the objects, then Object > Parent > Clear and Keep Transformation.", exportAgain]
  DamagedPart -> should kind names (some "object has a part that is damaged in this file. We left that part out."
                                       "objects have parts that are damaged in this file. We left those parts out.") again
  BadTriangles -> should kind names (some "object has triangles that use points it does not have. We left that part out."
                                        "objects have triangles that use points they do not have. We left those parts out.") again
  BadPositions -> should kind names (some "object has points without a real position. We left that part out."
                                        "objects have points without a real position. We left those parts out.")
    again
  FlatScale -> should kind names (some "object is squashed flat: its scale is 0 in one direction. We left it out."
                                     "objects are squashed flat: their scale is 0 in one direction. We left them out.")
    [ "In Blender: select the object, press N and look at Scale. No number may be 0. Look at the objects it is parented to as well."
    , "Then Object > Apply > Scale, and export again." ]
  DamagedBones -> should kind names (some "object is tied to bones that are damaged or missing in this file. When it is worn it can sit in the wrong place."
                                        "objects are tied to bones that are damaged or missing in this file. When they are worn they can sit in the wrong place.")
    [ "In Blender: select the mesh and look at Properties > Modifiers: the Armature modifier must name your skeleton."
    , "Export again with the skeleton: if you use Include > Selected Objects, select both." ]
  DamagedTree -> should kind names (some "object is linked to others in a way that makes no sense (in a circle, or twice). We used it once."
                                         "objects are linked to each other in a way that makes no sense (in a circle, or twice). We used each one once.") again
  BadPlacement -> should kind names (some "object has a place, rotation or scale that cannot be right. We put it in the middle."
                                          "objects have a place, rotation or scale that cannot be right. We put them in the middle.")
    ["In Blender: select the object, press N and set Location, Rotation and Scale again.", exportAgain]
  DamagedDetail -> should kind names (some "object has shading or picture positions that are damaged in this file. We left them out."
                                           "objects have shading or picture positions that are damaged in this file. We left them out.") again
  PictureMissing -> should kind names (some "picture could not be opened. The model will show without it."
                                            "pictures could not be opened. The model will show without them.")
    [ "Keep the pictures where they were made: in the same folder as the model, or in the folder beside it that they came in."
    , "Easier: in Blender choose the format glTF Binary (.glb) when you export, and open that file here. It holds the model and the pictures in one file."
    , "Is it a .glb already? Then the picture in it is damaged: export the model again." ]
  CopiesMissing -> should kind names (some "object stands for several copies, which this file holds in a short form we cannot read. We show it only once."
                                         "objects stand for several copies each, which this file holds in a short form we cannot read. We show each only once.")
    ["In Blender: File > Export > glTF 2.0, open Data > Scene Graph and turn off GPU Instances. Then export again."]
  MovedPicture -> should kind names (some "material moves, turns or scales its picture. Second Life does not take that over, so the picture will sit differently."
                                          "materials move, turn or scale their pictures. Second Life does not take that over, so the pictures will sit differently.")
    [ "In Blender: select the object, press Tab, then A. In the UV Editor set Pivot Point to 2D Cursor and press A. Press S and type the Scale of the Mapping node; R turns, G moves."
    , "Set the Mapping node back (Shader Editor: Location 0, Rotation 0, Scale 1). When the picture sits as before, export again." ]
  SeveralUvMaps -> should kind names (some "material puts its pictures on more than one UV map. Second Life has one for each surface, so some of them will sit differently."
                                           "materials put their pictures on more than one UV map. Second Life has one for each surface, so some of them will sit differently.")
    ["In Blender: open the Shader Editor and let all pictures of the material use the same UV map (the UV Map node in front of each). Then export again."]
  ShapeKeysOn -> should kind names (some "object has shape keys turned on. Second Life has no shape keys, so it will show the shape without them."
                                         "objects have shape keys turned on. Second Life has no shape keys, so it will show the shapes without them.")
    ["In Blender: save a copy of your file. Then Properties > Data > Shape Keys, open the small arrow menu and choose Apply All. That keeps the shape you see.", exportAgain]
  NormalsMended -> know kind names (some "object has normals that point nowhere. We worked those out from the triangles around them and kept the rest."
                                         "objects have normals that point nowhere. We worked those out from the triangles around them and kept the rest.") []
  _ -> know kind names "Something in this file is unusual." []
  where
    again = ["Export the model again. " <> exportAgain
            , "If this comes back, the program that made the file has a fault: open the file in Blender (File > Import > glTF 2.0) and export it from there."]
    some one many = counted count one many

tooBig :: [Text] -> Int -> Int -> Finding
tooBig names has most = must FileTooBig names
  ("This model takes " <> beyond megabytes has most <> " on disk. The most we can open is " <> megabytes most <> ".")
  [ "In Blender: select only what you want to upload, then export with Include > Selected Objects."
  , "Very large pictures make a file big. Second Life shows at most 2048 x 2048 pixels." ]

-- | The JSON of a model alone is over its limit. @True@ = it is a .gltf. Such a file can hold its pictures as text and get
-- there without any fault of its maker, so the way out comes first.
textTooLong :: Bool -> Int -> Int -> Finding
textTooLong gltf has most = must FileTooBig []
  ((if gltf then "This .gltf file takes " else "The part of this file that describes the model takes ") <> beyond megabytes has most
    <> ". The most we can read " <> (if gltf then "in this form " else "") <> "is " <> megabytes most <> ".")
  ([ "In Blender: File > Export > glTF 2.0, choose glTF Binary (.glb) as the Format, and open that file here. It holds the same model with its pictures in less space, and we can open far larger ones." | gltf ]
   ++ [ "In Blender: select only what you want to upload, then export with Include > Selected Objects."
      , "Turn off Animation in the same window. A model in Second Life cannot use it." ])

-- | The JSON of a model holds more values than we read.
tooDetailed :: Int -> Finding
tooDetailed most = must FileTooBig []
  ("The part of this file that describes the model has more than " <> rounded most <> " entries. That is more than we can open.")
  [ "In Blender: select only what you want to upload, then export with Include > Selected Objects."
  , "Turn off Animation in the same window. A model in Second Life cannot use it." ]

-- | @tooMany kind has most "triangles"@.
tooMany :: Kind -> Int -> Int -> Text -> Finding
tooMany kind has most what = must kind []
  ("This file has " <> beyond rounded has most <> " " <> what <> ". The most we can open is " <> rounded most <> ".")
  ("In Blender: select only what you want to upload, then export with Include > Selected Objects."
   : [ "Turn off or lower modifiers that add triangles (Properties > Modifiers: Subdivision Surface, Array), then export again."
     | kind `elem` [TooManyPoints, TooManyTriangles] ])

needsExtension :: [Text] -> Finding
needsExtension wanted = must NeedsExtension names
  ("This file can only be read by programs that know " <> T.intercalate ", " (take 5 names) <> ". We do not.")
  ["Export the model again with Blender's standard settings. " <> exportAgain]
  where names = map (tidy 60) (take 20 wanted)

missingData :: Text -> Finding
missingData name = must DataFileMissing [name]
  ("This model needs the file \"" <> T.take 80 name <> "\", but that file does not lie beside it.")
  [ "Put all files of the model into one folder and open it again."
  , "Easier: in Blender choose the format glTF Binary (.glb) when you export, and open that file here. It holds everything in one file." ]

-- | The sentence comes from the rule that refused the name.
refusedData :: Text -> Text -> Finding
refusedData name why = must DataFileRefused [name] why
  ["In Blender choose the format glTF Binary (.glb) when you export, and open that file here. It holds everything in one file."]
