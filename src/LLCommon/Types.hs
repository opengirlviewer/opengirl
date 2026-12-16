{-# LANGUAGE PatternSynonyms #-}
-- | stdtypes.h + indra_constants.h + lldefs.h
-- Exact port of all type aliases and constants used by newview.
module LLCommon.Types
  ( -- * Numeric type aliases (stdtypes.h)
    S8, U8, S16, U16, S32, U32, S64, U64, F32, F64
  , KEY, MASK, TPACKETID, LLPCode

    -- * Numeric limits
  , s8Max, u8Max, s16Max, u16Max, s32Max, u32Max
  , s8Min, u8Min, s16Min, u16Min, s32Min, u32Min
  , f32Max, f64Max, f32Min, f64Min

    -- * Vector/color indices (lldefs.h)
  , pattern VX, pattern VY, pattern VZ, pattern VW, pattern VS
  , pattern VRED, pattern VGREEN, pattern VBLUE, pattern VALPHA

    -- * Direction constants (lldefs.h)
  , pattern INVALID_DIRECTION
  , pattern EAST, pattern NORTH, pattern WEST, pattern SOUTH
  , pattern NORTHEAST, pattern NORTHWEST, pattern SOUTHWEST, pattern SOUTHEAST
  , pattern MIDDLE

    -- * Direction bitmasks
  , pattern EAST_MASK, pattern NORTH_MASK, pattern WEST_MASK, pattern SOUTH_MASK
  , pattern NORTHEAST_MASK, pattern NORTHWEST_MASK
  , pattern SOUTHWEST_MASK, pattern SOUTHEAST_MASK

    -- * Direction lookup tables
  , dirOpposite, dirAdjacent, dirAxes, dirMasks

    -- * Box sides (lldefs.h)
  , pattern NO_SIDE, pattern FRONT_SIDE, pattern BACK_SIDE
  , pattern LEFT_SIDE, pattern RIGHT_SIDE, pattern TOP_SIDE, pattern BOTTOM_SIDE

    -- * Sound flags (lldefs.h)
  , pattern LL_SOUND_FLAG_NONE, pattern LL_SOUND_FLAG_LOOP
  , pattern LL_SOUND_FLAG_SYNC_MASTER, pattern LL_SOUND_FLAG_SYNC_SLAVE
  , pattern LL_SOUND_FLAG_SYNC_PENDING, pattern LL_SOUND_FLAG_QUEUE
  , pattern LL_SOUND_FLAG_STOP, pattern LL_SOUND_FLAG_SYNC_MASK

    -- * Buffer sizes (lldefs.h)
  , pattern LL_MAX_PATH, pattern STD_STRING_BUF_SIZE
  , pattern STD_STRING_STR_LEN, pattern MAX_STRING, pattern MAXADDRSTR

    -- * Region/agent dimensions (indra_constants.h)
  , pattern REGION_WIDTH_METERS, pattern REGION_WIDTH_UNITS
  , pattern REGION_WIDTH_U32, pattern REGION_HEIGHT_METERS
  , pattern DEFAULT_AGENT_DEPTH, pattern DEFAULT_AGENT_WIDTH
  , pattern DEFAULT_AGENT_HEIGHT, pattern DEFAULT_WATER_HEIGHT
  , pattern CHAT_NORMAL_RADIUS

    -- * Simulator access levels (indra_constants.h)
  , pattern SIM_ACCESS_MIN, pattern SIM_ACCESS_PG
  , pattern SIM_ACCESS_MATURE, pattern SIM_ACCESS_ADULT
  , pattern SIM_ACCESS_DOWN, pattern SIM_ACCESS_MAX

    -- * Keyboard modifier masks (indra_constants.h)
  , pattern MASK_NONE, pattern MASK_CONTROL, pattern MASK_ALT
  , pattern MASK_SHIFT, pattern MASK_NORMALKEYS
  , pattern MASK_MAC_CONTROL, pattern MASK_MODIFIERS

    -- * Key constants (indra_constants.h)
  , pattern KEY_SPECIAL, pattern KEY_RETURN, pattern KEY_LEFT, pattern KEY_RIGHT
  , pattern KEY_UP, pattern KEY_DOWN, pattern KEY_ESCAPE, pattern KEY_BACKSPACE
  , pattern KEY_DELETE, pattern KEY_SHIFT, pattern KEY_CONTROL, pattern KEY_ALT
  , pattern KEY_HOME, pattern KEY_END, pattern KEY_PAGE_UP, pattern KEY_PAGE_DOWN
  , pattern KEY_HYPHEN, pattern KEY_EQUALS, pattern KEY_INSERT, pattern KEY_CAPSLOCK
  , pattern KEY_TAB, pattern KEY_ADD, pattern KEY_SUBTRACT
  , pattern KEY_MULTIPLY, pattern KEY_DIVIDE, pattern KEY_CONTEXT_MENU
  , pattern KEY_F1, pattern KEY_F2, pattern KEY_F3, pattern KEY_F4
  , pattern KEY_F5, pattern KEY_F6, pattern KEY_F7, pattern KEY_F8
  , pattern KEY_F9, pattern KEY_F10, pattern KEY_F11, pattern KEY_F12
  , pattern KEY_NONE, pattern KEY_COUNT

    -- * Agent control indices and bitmasks (indra_constants.h)
  , pattern CONTROL_AT_POS_INDEX, pattern CONTROL_AT_NEG_INDEX
  , pattern CONTROL_LEFT_POS_INDEX, pattern CONTROL_LEFT_NEG_INDEX
  , pattern CONTROL_UP_POS_INDEX, pattern CONTROL_UP_NEG_INDEX
  , pattern CONTROL_FLY_INDEX, pattern CONTROL_STOP_INDEX
  , pattern CONTROL_MOUSELOOK_INDEX, pattern CONTROL_AWAY_INDEX
  , pattern TOTAL_CONTROLS
  , pattern AGENT_CONTROL_AT_POS, pattern AGENT_CONTROL_AT_NEG
  , pattern AGENT_CONTROL_LEFT_POS, pattern AGENT_CONTROL_LEFT_NEG
  , pattern AGENT_CONTROL_UP_POS, pattern AGENT_CONTROL_UP_NEG
  , pattern AGENT_CONTROL_FLY, pattern AGENT_CONTROL_STOP
  , pattern AGENT_CONTROL_MOUSELOOK, pattern AGENT_CONTROL_AWAY
  , pattern AGENT_CONTROL_LBUTTON_DOWN, pattern AGENT_CONTROL_LBUTTON_UP

    -- * God levels (indra_constants.h)
  , pattern GOD_MAINTENANCE, pattern GOD_FULL, pattern GOD_LIAISON
  , pattern GOD_CUSTOMER_SERVICE, pattern GOD_LIKE, pattern GOD_NOT

    -- * Click actions (indra_constants.h)
  , pattern CLICK_ACTION_NONE, pattern CLICK_ACTION_TOUCH
  , pattern CLICK_ACTION_SIT, pattern CLICK_ACTION_BUY
  , pattern CLICK_ACTION_PAY, pattern CLICK_ACTION_OPEN
  , pattern CLICK_ACTION_PLAY, pattern CLICK_ACTION_OPEN_MEDIA
  , pattern CLICK_ACTION_ZOOM, pattern CLICK_ACTION_DISABLED
  , pattern CLICK_ACTION_IGNORE

    -- * Terrain brush types
  , ETerrainBrushType(..)

    -- * Mouse click types
  , EMouseClickType(..)

    -- * Utility functions (lldefs.h)
  , llclamp, llclampf
  ) where

import Data.Int  (Int8, Int16, Int32, Int64)
import Data.Word (Word8, Word16, Word32, Word64)
import Data.Array (Array, listArray)

-- ============================================================
-- Numeric type aliases (stdtypes.h)
-- ============================================================

type S8  = Int8
type U8  = Word8
type S16 = Int16
type U16 = Word16
type S32 = Int32
type U32 = Word32
type S64 = Int64
type U64 = Word64
type F32 = Float
type F64 = Double

type KEY       = U8
type MASK      = U32
type TPACKETID = U32
type LLPCode   = U8

-- Numeric limits
s8Max, s8Min :: S8
s8Max = 127; s8Min = -128

u8Max, u8Min :: U8
u8Max = 255; u8Min = 0

s16Max, s16Min :: S16
s16Max = 32767; s16Min = -32768

u16Max, u16Min :: U16
u16Max = 65535; u16Min = 0

s32Max, s32Min :: S32
s32Max = 2147483647; s32Min = -2147483648

u32Max, u32Min :: U32
u32Max = 4294967295; u32Min = 0

f32Max, f32Min :: F32
f32Max = 3.40282347e+38; f32Min = 1.17549435e-38

f64Max, f64Min :: F64
f64Max = 1.7976931348623157e+308; f64Min = 2.2250738585072014e-308

-- ============================================================
-- Vector/color component indices (lldefs.h)
-- ============================================================

pattern VX, VY, VZ, VW, VS :: U32
pattern VX = 0; pattern VY = 1; pattern VZ = 2; pattern VW = 3; pattern VS = 3

pattern VRED, VGREEN, VBLUE, VALPHA :: U32
pattern VRED = 0; pattern VGREEN = 1; pattern VBLUE = 2; pattern VALPHA = 3

-- ============================================================
-- Direction constants (lldefs.h)
-- ============================================================

pattern INVALID_DIRECTION :: U32
pattern INVALID_DIRECTION = 0xFFFFFFFF

pattern EAST, NORTH, WEST, SOUTH :: U32
pattern EAST = 0; pattern NORTH = 1; pattern WEST = 2; pattern SOUTH = 3

pattern NORTHEAST, NORTHWEST, SOUTHWEST, SOUTHEAST, MIDDLE :: U32
pattern NORTHEAST = 4; pattern NORTHWEST = 5
pattern SOUTHWEST = 6; pattern SOUTHEAST = 7
pattern MIDDLE = 8

-- Direction bitmasks
pattern EAST_MASK, NORTH_MASK, WEST_MASK, SOUTH_MASK :: U8
pattern EAST_MASK  = 0x01; pattern NORTH_MASK = 0x02
pattern WEST_MASK  = 0x04; pattern SOUTH_MASK = 0x08

pattern NORTHEAST_MASK, NORTHWEST_MASK, SOUTHWEST_MASK, SOUTHEAST_MASK :: U8
pattern NORTHEAST_MASK = 0x03; pattern NORTHWEST_MASK = 0x06
pattern SOUTHWEST_MASK = 0x0C; pattern SOUTHEAST_MASK = 0x09

-- Direction lookup tables
dirOpposite :: Array Int U32
dirOpposite = listArray (0,7) [2, 3, 0, 1, 6, 7, 4, 5]

dirAdjacent :: Array Int (U32, U32)
dirAdjacent = listArray (0,7)
  [ (4,7), (4,5), (5,6), (6,7), (0,1), (1,2), (2,3), (0,3) ]

dirAxes :: Array Int (S32, S32)
dirAxes = listArray (0,7)
  [ (1,0), (0,1), (-1,0), (0,-1), (1,1), (-1,1), (-1,-1), (1,-1) ]

dirMasks :: Array Int U8
dirMasks = listArray (0,7) [1, 2, 4, 8, 3, 6, 12, 9]

-- ============================================================
-- Box sides (lldefs.h)
-- ============================================================

pattern NO_SIDE, FRONT_SIDE, BACK_SIDE :: U32
pattern NO_SIDE = 0; pattern FRONT_SIDE = 1; pattern BACK_SIDE = 2

pattern LEFT_SIDE, RIGHT_SIDE, TOP_SIDE, BOTTOM_SIDE :: U32
pattern LEFT_SIDE = 3; pattern RIGHT_SIDE = 4
pattern TOP_SIDE  = 5; pattern BOTTOM_SIDE = 6

-- ============================================================
-- Sound flags (lldefs.h)
-- ============================================================

pattern LL_SOUND_FLAG_NONE, LL_SOUND_FLAG_LOOP :: U8
pattern LL_SOUND_FLAG_NONE = 0x00; pattern LL_SOUND_FLAG_LOOP = 0x01

pattern LL_SOUND_FLAG_SYNC_MASTER, LL_SOUND_FLAG_SYNC_SLAVE :: U8
pattern LL_SOUND_FLAG_SYNC_MASTER = 0x02; pattern LL_SOUND_FLAG_SYNC_SLAVE = 0x04

pattern LL_SOUND_FLAG_SYNC_PENDING, LL_SOUND_FLAG_QUEUE :: U8
pattern LL_SOUND_FLAG_SYNC_PENDING = 0x08; pattern LL_SOUND_FLAG_QUEUE = 0x10

pattern LL_SOUND_FLAG_STOP, LL_SOUND_FLAG_SYNC_MASK :: U8
pattern LL_SOUND_FLAG_STOP = 0x20; pattern LL_SOUND_FLAG_SYNC_MASK = 0x0E

-- ============================================================
-- Buffer sizes (lldefs.h)
-- ============================================================

pattern LL_MAX_PATH :: U32
pattern LL_MAX_PATH = 1024

pattern STD_STRING_BUF_SIZE, STD_STRING_STR_LEN, MAX_STRING, MAXADDRSTR :: U32
pattern STD_STRING_BUF_SIZE = 255; pattern STD_STRING_STR_LEN = 254
pattern MAX_STRING = 255; pattern MAXADDRSTR = 17

-- ============================================================
-- Region/agent dimensions (indra_constants.h)
-- ============================================================

pattern REGION_WIDTH_METERS :: F32
pattern REGION_WIDTH_METERS = 256.0

pattern REGION_WIDTH_UNITS :: S32
pattern REGION_WIDTH_UNITS = 256

pattern REGION_WIDTH_U32 :: U32
pattern REGION_WIDTH_U32 = 256

pattern REGION_HEIGHT_METERS :: F32
pattern REGION_HEIGHT_METERS = 4096.0

pattern DEFAULT_AGENT_DEPTH, DEFAULT_AGENT_WIDTH, DEFAULT_AGENT_HEIGHT :: F32
pattern DEFAULT_AGENT_DEPTH  = 0.45
pattern DEFAULT_AGENT_WIDTH  = 0.60
pattern DEFAULT_AGENT_HEIGHT = 1.9

pattern DEFAULT_WATER_HEIGHT, CHAT_NORMAL_RADIUS :: F32
pattern DEFAULT_WATER_HEIGHT = 20.0
pattern CHAT_NORMAL_RADIUS   = 20.0

-- ============================================================
-- Simulator access levels (indra_constants.h)
-- ============================================================

pattern SIM_ACCESS_MIN, SIM_ACCESS_PG, SIM_ACCESS_MATURE :: U8
pattern SIM_ACCESS_MIN = 0; pattern SIM_ACCESS_PG = 13; pattern SIM_ACCESS_MATURE = 21

pattern SIM_ACCESS_ADULT, SIM_ACCESS_DOWN, SIM_ACCESS_MAX :: U8
pattern SIM_ACCESS_ADULT = 42; pattern SIM_ACCESS_DOWN = 254; pattern SIM_ACCESS_MAX = 42

-- ============================================================
-- Keyboard modifier masks (indra_constants.h)
-- ============================================================

pattern MASK_NONE, MASK_CONTROL, MASK_ALT, MASK_SHIFT :: MASK
pattern MASK_NONE = 0x0000; pattern MASK_CONTROL = 0x0001
pattern MASK_ALT  = 0x0002; pattern MASK_SHIFT   = 0x0004

pattern MASK_NORMALKEYS, MASK_MAC_CONTROL, MASK_MODIFIERS :: MASK
pattern MASK_NORMALKEYS  = 0x0007
pattern MASK_MAC_CONTROL = 0x0008
pattern MASK_MODIFIERS   = 0x000F

-- ============================================================
-- Key constants (indra_constants.h)
-- ============================================================

pattern KEY_SPECIAL :: KEY
pattern KEY_SPECIAL = 0x80

pattern KEY_RETURN, KEY_LEFT, KEY_RIGHT, KEY_UP, KEY_DOWN :: KEY
pattern KEY_RETURN = 0x81; pattern KEY_LEFT = 0x82; pattern KEY_RIGHT = 0x83
pattern KEY_UP     = 0x84; pattern KEY_DOWN = 0x85

pattern KEY_ESCAPE, KEY_BACKSPACE, KEY_DELETE :: KEY
pattern KEY_ESCAPE = 0x86; pattern KEY_BACKSPACE = 0x87; pattern KEY_DELETE = 0x88

pattern KEY_SHIFT, KEY_CONTROL, KEY_ALT :: KEY
pattern KEY_SHIFT = 0x89; pattern KEY_CONTROL = 0x8A; pattern KEY_ALT = 0x8B

pattern KEY_HOME, KEY_END, KEY_PAGE_UP, KEY_PAGE_DOWN :: KEY
pattern KEY_HOME = 0x8C; pattern KEY_END = 0x8D
pattern KEY_PAGE_UP = 0x8E; pattern KEY_PAGE_DOWN = 0x8F

pattern KEY_HYPHEN, KEY_EQUALS, KEY_INSERT, KEY_CAPSLOCK :: KEY
pattern KEY_HYPHEN = 0x90; pattern KEY_EQUALS = 0x91
pattern KEY_INSERT = 0x92; pattern KEY_CAPSLOCK = 0x93

pattern KEY_TAB, KEY_ADD, KEY_SUBTRACT, KEY_MULTIPLY, KEY_DIVIDE :: KEY
pattern KEY_TAB = 0x94; pattern KEY_ADD = 0x95; pattern KEY_SUBTRACT = 0x96
pattern KEY_MULTIPLY = 0x97; pattern KEY_DIVIDE = 0x98

pattern KEY_CONTEXT_MENU :: KEY
pattern KEY_CONTEXT_MENU = 0x99

pattern KEY_F1, KEY_F2, KEY_F3, KEY_F4, KEY_F5, KEY_F6 :: KEY
pattern KEY_F1 = 0xA1; pattern KEY_F2 = 0xA2; pattern KEY_F3 = 0xA3
pattern KEY_F4 = 0xA4; pattern KEY_F5 = 0xA5; pattern KEY_F6 = 0xA6

pattern KEY_F7, KEY_F8, KEY_F9, KEY_F10, KEY_F11, KEY_F12 :: KEY
pattern KEY_F7 = 0xA7; pattern KEY_F8 = 0xA8; pattern KEY_F9 = 0xA9
pattern KEY_F10 = 0xAA; pattern KEY_F11 = 0xAB; pattern KEY_F12 = 0xAC

pattern KEY_NONE :: KEY
pattern KEY_NONE = 0xFF

pattern KEY_COUNT :: S32
pattern KEY_COUNT = 256

-- ============================================================
-- God levels (indra_constants.h)
-- ============================================================

pattern GOD_MAINTENANCE, GOD_FULL, GOD_LIAISON :: U8
pattern GOD_MAINTENANCE = 250; pattern GOD_FULL = 200; pattern GOD_LIAISON = 150

pattern GOD_CUSTOMER_SERVICE, GOD_LIKE, GOD_NOT :: U8
pattern GOD_CUSTOMER_SERVICE = 100; pattern GOD_LIKE = 1; pattern GOD_NOT = 0

-- ============================================================
-- Click actions (indra_constants.h)
-- ============================================================

pattern CLICK_ACTION_NONE, CLICK_ACTION_TOUCH :: U8
pattern CLICK_ACTION_NONE = 0; pattern CLICK_ACTION_TOUCH = 0

pattern CLICK_ACTION_SIT, CLICK_ACTION_BUY, CLICK_ACTION_PAY :: U8
pattern CLICK_ACTION_SIT = 1; pattern CLICK_ACTION_BUY = 2; pattern CLICK_ACTION_PAY = 3

pattern CLICK_ACTION_OPEN, CLICK_ACTION_PLAY, CLICK_ACTION_OPEN_MEDIA :: U8
pattern CLICK_ACTION_OPEN = 4; pattern CLICK_ACTION_PLAY = 5; pattern CLICK_ACTION_OPEN_MEDIA = 6

pattern CLICK_ACTION_ZOOM, CLICK_ACTION_DISABLED, CLICK_ACTION_IGNORE :: U8
pattern CLICK_ACTION_ZOOM = 7; pattern CLICK_ACTION_DISABLED = 8; pattern CLICK_ACTION_IGNORE = 9

-- ============================================================
-- Agent control indices (indra_constants.h)
-- ============================================================

pattern CONTROL_AT_POS_INDEX, CONTROL_AT_NEG_INDEX :: U32
pattern CONTROL_AT_POS_INDEX = 0; pattern CONTROL_AT_NEG_INDEX = 1

pattern CONTROL_LEFT_POS_INDEX, CONTROL_LEFT_NEG_INDEX :: U32
pattern CONTROL_LEFT_POS_INDEX = 2; pattern CONTROL_LEFT_NEG_INDEX = 3

pattern CONTROL_UP_POS_INDEX, CONTROL_UP_NEG_INDEX :: U32
pattern CONTROL_UP_POS_INDEX = 4; pattern CONTROL_UP_NEG_INDEX = 5

pattern CONTROL_FLY_INDEX, CONTROL_STOP_INDEX :: U32
pattern CONTROL_FLY_INDEX = 13; pattern CONTROL_STOP_INDEX = 14

pattern CONTROL_MOUSELOOK_INDEX, CONTROL_AWAY_INDEX :: U32
pattern CONTROL_MOUSELOOK_INDEX = 18; pattern CONTROL_AWAY_INDEX = 27

pattern TOTAL_CONTROLS :: U32
pattern TOTAL_CONTROLS = 32

-- Agent control bitmasks
pattern AGENT_CONTROL_AT_POS, AGENT_CONTROL_AT_NEG :: U32
pattern AGENT_CONTROL_AT_POS = 0x00000001; pattern AGENT_CONTROL_AT_NEG = 0x00000002

pattern AGENT_CONTROL_LEFT_POS, AGENT_CONTROL_LEFT_NEG :: U32
pattern AGENT_CONTROL_LEFT_POS = 0x00000004; pattern AGENT_CONTROL_LEFT_NEG = 0x00000008

pattern AGENT_CONTROL_UP_POS, AGENT_CONTROL_UP_NEG :: U32
pattern AGENT_CONTROL_UP_POS = 0x00000010; pattern AGENT_CONTROL_UP_NEG = 0x00000020

pattern AGENT_CONTROL_FLY, AGENT_CONTROL_STOP :: U32
pattern AGENT_CONTROL_FLY = 0x00002000; pattern AGENT_CONTROL_STOP = 0x00004000

pattern AGENT_CONTROL_MOUSELOOK, AGENT_CONTROL_AWAY :: U32
pattern AGENT_CONTROL_MOUSELOOK = 0x00040000; pattern AGENT_CONTROL_AWAY = 0x08000000

pattern AGENT_CONTROL_LBUTTON_DOWN, AGENT_CONTROL_LBUTTON_UP :: U32
pattern AGENT_CONTROL_LBUTTON_DOWN = 0x10000000; pattern AGENT_CONTROL_LBUTTON_UP = 0x20000000

-- ============================================================
-- Terrain brush types (indra_constants.h)
-- ============================================================

data ETerrainBrushType
  = E_LANDBRUSH_LEVEL
  | E_LANDBRUSH_RAISE
  | E_LANDBRUSH_LOWER
  | E_LANDBRUSH_SMOOTH
  | E_LANDBRUSH_NOISE
  | E_LANDBRUSH_REVERT
  | E_LANDBRUSH_INVALID
  deriving (Eq, Ord, Show, Enum, Bounded)

-- ============================================================
-- Mouse click types (indra_constants.h)
-- ============================================================

data EMouseClickType
  = CLICK_NONE_TYPE    -- ^ -1 in C++ but we use the enum ordinal
  | CLICK_LEFT_TYPE
  | CLICK_MIDDLE_TYPE
  | CLICK_RIGHT_TYPE
  | CLICK_BUTTON4_TYPE
  | CLICK_BUTTON5_TYPE
  | CLICK_DOUBLELEFT_TYPE
  deriving (Eq, Ord, Show, Enum, Bounded)

-- ============================================================
-- Utility functions (lldefs.h)
-- ============================================================

llclamp :: Ord a => a -> a -> a -> a
llclamp val minVal maxVal
  | val < minVal = minVal
  | val > maxVal = maxVal
  | otherwise    = val
{-# INLINE llclamp #-}

llclampf :: (Ord a, Num a) => a -> a
llclampf val = llclamp val 0 1
{-# INLINE llclampf #-}
