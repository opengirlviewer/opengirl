{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
-- | What lies between the upload window and the work behind it. The window says what it would like to see ('Wishes'), the
-- work answers with what there is ('Shown', 'PriceNow').
--
-- Plain data and nothing else: the window never reads a file and never waits, and whoever makes one of these values works
-- it out completely before he hands it over ('NFData'), so that no unfinished value is ever looked at by two threads.
module Viewer.Upload.Shown
  ( -- * What the window would like to see
    Wishes(..), Page(..), Solidity(..), Lightness(..), usualWishes
    -- * What there is
  , Shown(..), FileNow(..), ShownModel(..), Detail(..), Impact(..), nothingShown, mayBeLighter, lightImpact
    -- * What it costs
  , PriceNow(..), Price(..)
    -- * The pictures by number
  , Slot, bigSlot, detailSlot, solidSlot, allSlots, emptySlot
  ) where

import Control.DeepSeq (NFData)
import Data.Text (Text)
import GHC.Generics (Generic)

import Viewer.Upload.Model (Finding, Vec3(..))

-- ------------------------------------------------------------------------------------------------ what the window would like to see

-- | Sent once in every frame. Nothing in it has to be possible: a shape that this model does not offer, or a distance from
-- the last model, simply gives the usual one.
data Wishes = Wishes
  { wishPage   :: !Page               -- ^ what the large picture shows
  , wishAway   :: !(Maybe Double)     -- ^ metres from the eye to the model; it also decides which level of detail is seen. Nothing =
                                      --   nobody has touched the slider yet: from where the whole model fits the picture
  , wishYaw    :: !Double             -- ^ radians, how far the model was turned from the usual view
  , wishPitch  :: !Double
  , wishZoom   :: !Double             -- ^ 1 = as large as the eye sees it from there, 2 = twice as large
  , wishSolid  :: !(Maybe Solidity)   -- ^ Nothing = the usual one of this model
  , wishLight  :: !Lightness          -- ^ how light the levels should be that we make
  , wishBig    :: !(Int, Int)         -- ^ pixels of the large picture, 0 = it is not on the screen
  , wishSmall  :: !(Int, Int)         -- ^ of each of the four pictures of the levels
  , wishSolids :: !(Int, Int)         -- ^ of each picture of a physics shape
  } deriving (Show, Eq, Generic, NFData)

data Page
  = LookPage          -- ^ as Second Life will show it
  | TrianglesPage     -- ^ with the edges of its triangles
  | InsideOutPage     -- ^ with a warning colour wherever a back side can be seen
  | SolidPage         -- ^ faint, under the shape that people bump into
  deriving (Show, Eq, Ord, Enum, Bounded, Generic, NFData)

-- | The shape that people bump into.
data Solidity
  = FromFile          -- ^ the one the file brings
  | OneBox
  | OneWrap           -- ^ as if somebody had put foil around it
  | LooseParts        -- ^ a wrap of its own around each part that hangs together
  | ExactTriangles
  deriving (Show, Eq, Ord, Enum, Bounded, Generic, NFData)

-- | How light the lower levels are that we make for a model ("Viewer.Upload.Levels"). A level that the file brings is never touched.
data Lightness
  = AsItLooks         -- ^ from where they take over, they look like the model itself
  | Lighter           -- ^ they may be twice as far off, and loose leaves become fewer and larger
  | Lightest          -- ^ four times as far off
  deriving (Show, Eq, Ord, Enum, Bounded, Generic, NFData)

usualWishes :: Wishes
usualWishes = Wishes LookPage Nothing 0 0 1 Nothing AsItLooks (0, 0) (0, 0) (0, 0)

-- ------------------------------------------------------------------------------------------------ what there is

data Shown = Shown
  { shownFile    :: !FileNow
  , shownModel   :: !(Maybe ShownModel)   -- ^ the one in the pictures. It stays while a newer file is read, and when that one is broken
  , shownFilled  :: ![Slot]               -- ^ the pictures that are there
  , shownDrawing :: !Bool                 -- ^ the large picture is older than the wishes
  , shownHeavy   :: !Bool                 -- ^ drawing took too long, so there are no pictures of this model
  , shownMaking  :: !Bool                 -- ^ the levels of this model are being made as light as the window wishes. Never for ever
  } deriving (Show, Eq, Generic, NFData)

-- | Each with the name of the file, without its folder.
data FileNow
  = NoFile
  | ReadingFile !Text
  | FileIsRead !Text
  | FileNotRead !Text !Finding     -- ^ nothing of it can be shown
  | NewerNotRead !Text !Finding    -- ^ the file has changed, and the new one cannot be read (yet): the old model stays
  deriving (Show, Eq, Generic, NFData)

data ShownModel = ShownModel
  { modelNumber   :: !Int              -- ^ another number = another model, also when the same file was read again
  , modelName     :: !Text             -- ^ of its only object, or of the file without its ending
  , modelSize     :: !Vec3             -- ^ metres: from left to right, from front to back, high
  , modelWorn     :: !Bool             -- ^ it hangs on the body
  , modelObjects  :: !Int              -- ^ how many objects it will be in Second Life
  , modelFindings :: ![Finding]        -- ^ the worst first; one MustFix = Second Life would refuse it
  , modelDetails  :: ![Detail]         -- ^ always four, the near one first
  , modelSolids   :: ![Solidity]       -- ^ the shapes that this model offers, at most four
  , modelSolid    :: !Solidity         -- ^ the one that counts now
  , modelAway     :: !Double           -- ^ metres: where the large picture is seen from now
  , modelReach    :: !(Double, Double) -- ^ the nearest and the farthest place for the slider
  , modelImpact   :: !Impact
  , modelLeaves   :: !Bool             -- ^ mostly loose cards, like the leaves of a tree ("Viewer.Upload.Levels")
  , modelLight    :: !Lightness        -- ^ how light the levels are that we have made: those of the pictures and numbers here
  , modelLights   :: ![(Lightness, [(Solidity, Impact)])]
                                       -- ^ what the land impact would be with other levels, with each shape, as far as it has been worked out.
                                       --   Without any shape = there are no such levels for this model
  } deriving (Show, Eq, Generic, NFData)

-- | A level of detail.
data Detail = Detail
  { detailFrom      :: !Double   -- ^ metres: people see it from here on, until the next one begins
  , detailTriangles :: !Int      -- ^ of all objects together
  , detailOwn       :: !Bool     -- ^ the file brings it. If not, Second Life shows the next lower one here, or if there is none, the next better one
  , detailMade      :: !Bool     -- ^ we have made it, for all objects that have it here
  , detailShare     :: !Double   -- ^ 0 to 1: its part of what the shape adds to the land impact
  } deriving (Show, Eq, Generic, NFData)

-- | Our own estimate of the land impact. Second Life has the last word.
data Impact = Impact
  { impactAbout :: !Int              -- ^ a whole number, at least 1
  , impactShape :: !Double           -- ^ what the triangles weigh
  , impactSolid :: !(Maybe Double)   -- ^ what the physics shape weighs; Nothing = only Second Life knows it (exact triangles)
  } deriving (Show, Eq, Generic, NFData)

nothingShown :: Shown
nothingShown = Shown NoFile Nothing [] False False False

-- | Could other levels change anything? What people wear has no land impact, and a level that the file brings is never touched. Of loose
-- leaves we can make some even where the true look has none.
mayBeLighter :: ShownModel -> Bool
mayBeLighter m = not (modelWorn m) && (modelLeaves m || any detailMade (modelDetails m))

-- | The land impact with levels that are as light as this, and with the shape of now. Nothing = not worked out yet, Just Nothing = there are
-- no such levels.
lightImpact :: ShownModel -> Lightness -> Maybe (Maybe Impact)
lightImpact m light
  | light == modelLight m = Just (Just (modelImpact m))
  | otherwise             = lookup (modelSolid m) <$> lookup light (modelLights m)

-- ------------------------------------------------------------------------------------------------ what it costs

-- | The words of a refusal come from the server or from us: what happened, and what one can do.
data PriceNow
  = NoUploadYet                      -- ^ this version looks and checks, it does not upload
  | NotAsked
  | AskingPrice
  | NoPrice !Text ![Text]            -- ^ no price came back. Nothing was charged
  | Priced !Price
  | Sending !Price
  | Uploaded !Text !Int              -- ^ the item in the inventory, and what was paid
  | Refused !Text ![Text]            -- ^ nothing was charged
  | NotKnown !Text                   -- ^ it was sent, and no answer came: nobody knows yet whether it went through. The name to look for
  deriving (Show, Eq, Generic, NFData)

-- | From the server, for exactly the model and the shape that are shown.
data Price = Price
  { priceLinden  :: !Int
  , priceBalance :: !(Maybe Int)     -- ^ what the creator has before
  , priceImpact  :: !Int
  } deriving (Show, Eq, Generic, NFData)

-- ------------------------------------------------------------------------------------------------ the pictures by number

-- | The place of a picture in the engine ("Renderer.FFI", rendererUiPictureSet).
type Slot = Int

bigSlot :: Slot
bigSlot = 0

-- | For level 0 (near) to 3 (far).
detailSlot :: Int -> Slot
detailSlot level = 1 + level

-- | One for each shape, whether a model offers it or not.
solidSlot :: Solidity -> Slot
solidSlot solid = 5 + fromEnum solid

allSlots :: [Slot]
allSlots = bigSlot : map detailSlot [0 .. 3] ++ map solidSlot [minBound .. maxBound]

-- | Nobody ever fills this one, so the engine draws a plain box for it. A slot keeps its picture until a new one comes, and that
-- can be one of the file before.
emptySlot :: Slot
emptySlot = 23
