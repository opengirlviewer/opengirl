{-# LANGUAGE PatternSynonyms #-}
-- | All flag/constant headers from llmessage, consolidated.
-- Replaces: llregionflags.h, llteleportflags.h, llqueryflags.h,
-- lleventflags.h, llclassifiedflags.h, llloginflags.h, lldbstrings.h,
-- llextendedstatus.h, llinstantmessage.h, llfollowcamparams.h
module LLMessage.Flags
  ( -- * Region flags (llregionflags.h)
    pattern REGION_FLAGS_ALLOW_DAMAGE
  , pattern REGION_FLAGS_ALLOW_LANDMARK
  , pattern REGION_FLAGS_ALLOW_SET_HOME
  , pattern REGION_FLAGS_RESET_HOME_ON_TELEPORT
  , pattern REGION_FLAGS_SUN_FIXED
  , pattern REGION_FLAGS_ALLOW_ACCESS_OVERRIDE
  , pattern REGION_FLAGS_BLOCK_TERRAFORM
  , pattern REGION_FLAGS_BLOCK_LAND_RESELL
  , pattern REGION_FLAGS_SANDBOX
  , pattern REGION_FLAGS_ALLOW_ENVIRONMENT_OVERRIDE
  , pattern REGION_FLAGS_SKIP_COLLISIONS
  , pattern REGION_FLAGS_SKIP_SCRIPTS
  , pattern REGION_FLAGS_SKIP_PHYSICS
  , pattern REGION_FLAGS_EXTERNALLY_VISIBLE
  , pattern REGION_FLAGS_ALLOW_RETURN_ENCROACHING_OBJECT
  , pattern REGION_FLAGS_ALLOW_RETURN_ENCROACHING_ESTATE_OBJECT
  , pattern REGION_FLAGS_BLOCK_DWELL
  , pattern REGION_FLAGS_BLOCK_FLY
  , pattern REGION_FLAGS_ALLOW_DIRECT_TELEPORT
  , pattern REGION_FLAGS_ESTATE_SKIP_SCRIPTS
  , pattern REGION_FLAGS_RESTRICT_PUSHOBJECT
  , pattern REGION_FLAGS_DENY_ANONYMOUS
  , pattern REGION_FLAGS_ALLOW_PARCEL_CHANGES
  , pattern REGION_FLAGS_BLOCK_FLYOVER
  , pattern REGION_FLAGS_ALLOW_VOICE
  , pattern REGION_FLAGS_BLOCK_PARCEL_SEARCH
  , pattern REGION_FLAGS_DENY_AGEUNVERIFIED
  , pattern REGION_FLAGS_DENY_BOTS
  , pattern REGION_FLAGS_DEFAULT
  , pattern REGION_FLAGS_PRELUDE_SET
  , pattern REGION_FLAGS_PRELUDE_UNSET
  , pattern REGION_FLAGS_ESTATE_MASK
  , isFlagSet, isPrelude, setPreludeFlags, unsetPreludeFlags
  , pattern REGION_PROTOCOLS_AGENT_APPEARANCE_SERVICE
    -- * Estate constants
  , pattern ESTATE_ALL, pattern ESTATE_MAINLAND, pattern ESTATE_ORIENTATION
  , pattern ESTATE_INTERNAL, pattern ESTATE_SHOWCASE, pattern ESTATE_TEEN
  , pattern ESTATE_LAST_LINDEN
  , pattern ESTATE_ACCESS_ALLOWED_AGENTS, pattern ESTATE_ACCESS_ALLOWED_GROUPS
  , pattern ESTATE_ACCESS_BANNED_AGENTS, pattern ESTATE_ACCESS_MANAGERS
  , pattern ESTATE_ACCESS_MAX_ENTRIES_PER_PACKET
  , pattern ESTATE_ACCESS_SEND_TO_AGENT_ONLY, pattern ESTATE_ACCESS_ALL
  , pattern ESTATE_ACCESS_APPLY_TO_ALL_ESTATES
  , pattern ESTATE_ACCESS_APPLY_TO_MANAGED_ESTATES
  , pattern ESTATE_ACCESS_ALLOWED_AGENT_ADD, pattern ESTATE_ACCESS_ALLOWED_AGENT_REMOVE
  , pattern ESTATE_ACCESS_ALLOWED_GROUP_ADD, pattern ESTATE_ACCESS_ALLOWED_GROUP_REMOVE
  , pattern ESTATE_ACCESS_BANNED_AGENT_ADD, pattern ESTATE_ACCESS_BANNED_AGENT_REMOVE
  , pattern ESTATE_ACCESS_MANAGER_ADD, pattern ESTATE_ACCESS_MANAGER_REMOVE
  , pattern ESTATE_ACCESS_NO_REPLY, pattern ESTATE_ACCESS_FAILED_BAN_ESTATE_MANAGER
  , pattern ESTATE_MAX_MANAGERS, pattern ESTATE_MAX_ACCESS_IDS
  , pattern ESTATE_MAX_BANNED_IDS, pattern ESTATE_MAX_GROUP_IDS
  , pattern SWD_OTHERS_LAND_ONLY, pattern SWD_ALWAYS_RETURN_OBJECTS
  , pattern SWD_SCRIPTED_ONLY
  , pattern EXPERIENCE_KEY_TYPE_NONE, pattern EXPERIENCE_KEY_TYPE_BLOCKED
  , pattern EXPERIENCE_KEY_TYPE_ALLOWED, pattern EXPERIENCE_KEY_TYPE_TRUSTED
    -- * Teleport flags (llteleportflags.h)
  , pattern TELEPORT_FLAGS_DEFAULT
  , pattern TELEPORT_FLAGS_SET_HOME_TO_TARGET
  , pattern TELEPORT_FLAGS_SET_LAST_TO_TARGET
  , pattern TELEPORT_FLAGS_VIA_LURE
  , pattern TELEPORT_FLAGS_VIA_LANDMARK
  , pattern TELEPORT_FLAGS_VIA_LOCATION
  , pattern TELEPORT_FLAGS_VIA_HOME
  , pattern TELEPORT_FLAGS_VIA_TELEHUB
  , pattern TELEPORT_FLAGS_VIA_LOGIN
  , pattern TELEPORT_FLAGS_VIA_GODLIKE_LURE
  , pattern TELEPORT_FLAGS_GODLIKE
  , pattern TELEPORT_FLAGS_911
  , pattern TELEPORT_FLAGS_DISABLE_CANCEL
  , pattern TELEPORT_FLAGS_VIA_REGION_ID
  , pattern TELEPORT_FLAGS_IS_FLYING
  , pattern TELEPORT_FLAGS_SHOW_RESET_HOME
  , pattern TELEPORT_FLAGS_FORCE_REDIRECT
  , pattern TELEPORT_FLAGS_VIA_GLOBAL_COORDS
  , pattern TELEPORT_FLAGS_WITHIN_REGION
  , pattern TELEPORT_FLAGS_MASK_VIA
  , pattern LURE_FLAG_NORMAL_LURE, pattern LURE_FLAG_GODLIKE_LURE
  , pattern LURE_FLAG_GODLIKE_PURSUIT
    -- * Query flags (llqueryflags.h)
  , pattern DFQ_PEOPLE, pattern DFQ_ONLINE, pattern DFQ_EVENTS
  , pattern DFQ_GROUPS, pattern DFQ_DATE_EVENTS
  , pattern DFQ_AGENT_OWNED, pattern DFQ_FOR_SALE, pattern DFQ_GROUP_OWNED
  , pattern DFQ_DWELL_SORT, pattern DFQ_PG_SIMS_ONLY
  , pattern DFQ_PICTURES_ONLY, pattern DFQ_PG_EVENTS_ONLY
  , pattern DFQ_MATURE_SIMS_ONLY, pattern DFQ_SORT_ASC
  , pattern DFQ_PRICE_SORT, pattern DFQ_PER_METER_SORT
  , pattern DFQ_AREA_SORT, pattern DFQ_NAME_SORT
  , pattern DFQ_LIMIT_BY_PRICE, pattern DFQ_LIMIT_BY_AREA
  , pattern DFQ_FILTER_MATURE, pattern DFQ_PG_PARCELS_ONLY
  , pattern DFQ_INC_PG, pattern DFQ_INC_MATURE, pattern DFQ_INC_ADULT
  , pattern DFQ_INC_NEW_VIEWER, pattern DFQ_ADULT_SIMS_ONLY
  , pattern ST_AUCTION, pattern ST_NEWBIE, pattern ST_MAINLAND
  , pattern ST_ESTATE, pattern ST_ALL
    -- * Event flags (lleventflags.h)
  , pattern EVENT_FLAG_NONE, pattern EVENT_FLAG_MATURE, pattern EVENT_FLAG_ADULT
    -- * Classified flags (llclassifiedflags.h)
  , pattern CLASSIFIED_FLAG_NONE, pattern CLASSIFIED_FLAG_MATURE
  , pattern CLASSIFIED_FLAG_UPDATE_TIME, pattern CLASSIFIED_FLAG_AUTO_RENEW
  , pattern CLASSIFIED_QUERY_FILTER_MATURE
  , pattern CLASSIFIED_QUERY_INC_PG, pattern CLASSIFIED_QUERY_INC_MATURE
  , pattern CLASSIFIED_QUERY_INC_ADULT, pattern CLASSIFIED_QUERY_INC_NEW_VIEWER
  , pattern MAX_CLASSIFIEDS
    -- * Login flags (llloginflags.h)
  , pattern LOGIN_FLAG_FIRST_LOGIN, pattern LOGIN_FLAG_TRIAL
  , pattern LOGIN_FLAG_STIPEND_SINCE_LOGIN, pattern LOGIN_FLAG_ENABLED
  , pattern LOGIN_FLAG_PACIFIC_DAYLIGHT_TIME, pattern LOGIN_FLAG_GENDERED
  , pattern LOGIN_KICK_OK, pattern LOGIN_KICK_NO_AGENT
  , pattern LOGIN_KICK_SESSION_MISMATCH, pattern LOGIN_KICK_NO_SIMULATOR
    -- * Extended status (llextendedstatus.h)
  , LLExtStat(..)
    -- * Instant message (llinstantmessage.h)
  , EInstantMessage(..)
  , pattern IM_ONLINE, pattern IM_OFFLINE
  , pattern NO_TIMESTAMP
    -- * Follow-cam params (llfollowcamparams.h)
  , EFollowCamAttributes(..)
    -- * DB string lengths (lldbstrings.h)
  , pattern DB_INV_ITEM_NAME_STR_LEN, pattern DB_INV_ITEM_DESC_STR_LEN
  , pattern DB_GROUP_NAME_STR_LEN, pattern DB_GROUP_NAME_MIN_LEN
  , pattern DB_GROUP_CHARTER_STR_LEN, pattern DB_GROUP_TITLE_STR_LEN
  , pattern MAX_MSG_STR_LEN
  , pattern DB_IM_MSG_STR_LEN
  , pattern DB_GROUP_NOTICE_SUBJ_STR_LEN
  , pattern DB_FULL_NAME_STR_LEN, pattern DB_FIRST_NAME_STR_LEN
  , pattern DB_LAST_NAME_STR_LEN
  , pattern DB_SIM_NAME_STR_LEN, pattern DB_ESTATE_NAME_STR_LEN
  , pattern DB_PICK_NAME_LEN, pattern DB_PICK_DESC_LEN
  , pattern DB_USER_NOTE_LEN
  , pattern DB_PARCEL_NAME_LEN, pattern DB_PARCEL_DESC_LEN
  ) where

import Data.Word (Word8, Word32, Word64)
import Data.Int (Int32)
import Data.Bits ((.&.), (.|.), complement, shiftL)

-- ============================================================
-- Region flags (U64)
-- ============================================================

pattern REGION_FLAGS_ALLOW_DAMAGE :: Word64
pattern REGION_FLAGS_ALLOW_DAMAGE = 0x1

pattern REGION_FLAGS_ALLOW_LANDMARK :: Word64
pattern REGION_FLAGS_ALLOW_LANDMARK = 0x2

pattern REGION_FLAGS_ALLOW_SET_HOME :: Word64
pattern REGION_FLAGS_ALLOW_SET_HOME = 0x4

pattern REGION_FLAGS_RESET_HOME_ON_TELEPORT :: Word64
pattern REGION_FLAGS_RESET_HOME_ON_TELEPORT = 0x8

pattern REGION_FLAGS_SUN_FIXED :: Word64
pattern REGION_FLAGS_SUN_FIXED = 0x10

pattern REGION_FLAGS_ALLOW_ACCESS_OVERRIDE :: Word64
pattern REGION_FLAGS_ALLOW_ACCESS_OVERRIDE = 0x20

pattern REGION_FLAGS_BLOCK_TERRAFORM :: Word64
pattern REGION_FLAGS_BLOCK_TERRAFORM = 0x40

pattern REGION_FLAGS_BLOCK_LAND_RESELL :: Word64
pattern REGION_FLAGS_BLOCK_LAND_RESELL = 0x80

pattern REGION_FLAGS_SANDBOX :: Word64
pattern REGION_FLAGS_SANDBOX = 0x100

pattern REGION_FLAGS_ALLOW_ENVIRONMENT_OVERRIDE :: Word64
pattern REGION_FLAGS_ALLOW_ENVIRONMENT_OVERRIDE = 0x200

pattern REGION_FLAGS_SKIP_COLLISIONS :: Word64
pattern REGION_FLAGS_SKIP_COLLISIONS = 0x1000

pattern REGION_FLAGS_SKIP_SCRIPTS :: Word64
pattern REGION_FLAGS_SKIP_SCRIPTS = 0x2000

pattern REGION_FLAGS_SKIP_PHYSICS :: Word64
pattern REGION_FLAGS_SKIP_PHYSICS = 0x4000

pattern REGION_FLAGS_EXTERNALLY_VISIBLE :: Word64
pattern REGION_FLAGS_EXTERNALLY_VISIBLE = 0x8000

pattern REGION_FLAGS_ALLOW_RETURN_ENCROACHING_OBJECT :: Word64
pattern REGION_FLAGS_ALLOW_RETURN_ENCROACHING_OBJECT = 0x10000

pattern REGION_FLAGS_ALLOW_RETURN_ENCROACHING_ESTATE_OBJECT :: Word64
pattern REGION_FLAGS_ALLOW_RETURN_ENCROACHING_ESTATE_OBJECT = 0x20000

pattern REGION_FLAGS_BLOCK_DWELL :: Word64
pattern REGION_FLAGS_BLOCK_DWELL = 0x40000

pattern REGION_FLAGS_BLOCK_FLY :: Word64
pattern REGION_FLAGS_BLOCK_FLY = 0x80000

pattern REGION_FLAGS_ALLOW_DIRECT_TELEPORT :: Word64
pattern REGION_FLAGS_ALLOW_DIRECT_TELEPORT = 0x100000

pattern REGION_FLAGS_ESTATE_SKIP_SCRIPTS :: Word64
pattern REGION_FLAGS_ESTATE_SKIP_SCRIPTS = 0x200000

pattern REGION_FLAGS_RESTRICT_PUSHOBJECT :: Word64
pattern REGION_FLAGS_RESTRICT_PUSHOBJECT = 0x400000

pattern REGION_FLAGS_DENY_ANONYMOUS :: Word64
pattern REGION_FLAGS_DENY_ANONYMOUS = 0x800000

pattern REGION_FLAGS_ALLOW_PARCEL_CHANGES :: Word64
pattern REGION_FLAGS_ALLOW_PARCEL_CHANGES = 0x4000000

pattern REGION_FLAGS_BLOCK_FLYOVER :: Word64
pattern REGION_FLAGS_BLOCK_FLYOVER = 0x8000000

pattern REGION_FLAGS_ALLOW_VOICE :: Word64
pattern REGION_FLAGS_ALLOW_VOICE = 0x10000000

pattern REGION_FLAGS_BLOCK_PARCEL_SEARCH :: Word64
pattern REGION_FLAGS_BLOCK_PARCEL_SEARCH = 0x20000000

pattern REGION_FLAGS_DENY_AGEUNVERIFIED :: Word64
pattern REGION_FLAGS_DENY_AGEUNVERIFIED = 0x40000000

pattern REGION_FLAGS_DENY_BOTS :: Word64
pattern REGION_FLAGS_DENY_BOTS = 0x80000000

-- Composite flags
pattern REGION_FLAGS_DEFAULT :: Word64
pattern REGION_FLAGS_DEFAULT = 0x14000006
  -- ALLOW_LANDMARK | ALLOW_SET_HOME | ALLOW_PARCEL_CHANGES | ALLOW_VOICE

pattern REGION_FLAGS_PRELUDE_SET :: Word64
pattern REGION_FLAGS_PRELUDE_SET = 0x8  -- RESET_HOME_ON_TELEPORT

pattern REGION_FLAGS_PRELUDE_UNSET :: Word64
pattern REGION_FLAGS_PRELUDE_UNSET = 0x6  -- ALLOW_LANDMARK | ALLOW_SET_HOME

pattern REGION_FLAGS_ESTATE_MASK :: Word64
pattern REGION_FLAGS_ESTATE_MASK = 0x40808010
  -- EXTERNALLY_VISIBLE | SUN_FIXED | DENY_ANONYMOUS | DENY_AGEUNVERIFIED

-- | Check if a flag is set in a bitmask.
isFlagSet :: Word64 -> Word64 -> Bool
isFlagSet flags flag = (flags .&. flag) /= 0

-- | Check if region is a prelude.
isPrelude :: Word64 -> Bool
isPrelude flags =
  not (isFlagSet flags REGION_FLAGS_PRELUDE_UNSET) &&
  isFlagSet flags REGION_FLAGS_PRELUDE_SET

-- | Set prelude flags (also sets sun-fixed).
setPreludeFlags :: Word64 -> Word64
setPreludeFlags flags =
  (flags .&. complement REGION_FLAGS_PRELUDE_UNSET)
  .|. (REGION_FLAGS_PRELUDE_SET .|. REGION_FLAGS_SUN_FIXED)

-- | Unset prelude flags (also unsets sun-fixed).
unsetPreludeFlags :: Word64 -> Word64
unsetPreludeFlags flags =
  (flags .|. REGION_FLAGS_PRELUDE_UNSET)
  .&. complement (REGION_FLAGS_PRELUDE_SET .|. REGION_FLAGS_SUN_FIXED)

pattern REGION_PROTOCOLS_AGENT_APPEARANCE_SERVICE :: Word64
pattern REGION_PROTOCOLS_AGENT_APPEARANCE_SERVICE = 0x1

-- ============================================================
-- Estate constants (U32)
-- ============================================================

pattern ESTATE_ALL :: Word32
pattern ESTATE_ALL = 0

pattern ESTATE_MAINLAND :: Word32
pattern ESTATE_MAINLAND = 1

pattern ESTATE_ORIENTATION :: Word32
pattern ESTATE_ORIENTATION = 2

pattern ESTATE_INTERNAL :: Word32
pattern ESTATE_INTERNAL = 3

pattern ESTATE_SHOWCASE :: Word32
pattern ESTATE_SHOWCASE = 4

pattern ESTATE_TEEN :: Word32
pattern ESTATE_TEEN = 5

pattern ESTATE_LAST_LINDEN :: Word32
pattern ESTATE_LAST_LINDEN = 5

pattern ESTATE_ACCESS_ALLOWED_AGENTS :: Word32
pattern ESTATE_ACCESS_ALLOWED_AGENTS = 0x1

pattern ESTATE_ACCESS_ALLOWED_GROUPS :: Word32
pattern ESTATE_ACCESS_ALLOWED_GROUPS = 0x2

pattern ESTATE_ACCESS_BANNED_AGENTS :: Word32
pattern ESTATE_ACCESS_BANNED_AGENTS = 0x4

pattern ESTATE_ACCESS_MANAGERS :: Word32
pattern ESTATE_ACCESS_MANAGERS = 0x8

pattern ESTATE_ACCESS_MAX_ENTRIES_PER_PACKET :: Int32
pattern ESTATE_ACCESS_MAX_ENTRIES_PER_PACKET = 63

pattern ESTATE_ACCESS_SEND_TO_AGENT_ONLY :: Word32
pattern ESTATE_ACCESS_SEND_TO_AGENT_ONLY = 0x10

pattern ESTATE_ACCESS_ALL :: Word32
pattern ESTATE_ACCESS_ALL = 0xF

pattern ESTATE_ACCESS_APPLY_TO_ALL_ESTATES :: Word32
pattern ESTATE_ACCESS_APPLY_TO_ALL_ESTATES = 0x1

pattern ESTATE_ACCESS_APPLY_TO_MANAGED_ESTATES :: Word32
pattern ESTATE_ACCESS_APPLY_TO_MANAGED_ESTATES = 0x2

pattern ESTATE_ACCESS_ALLOWED_AGENT_ADD :: Word32
pattern ESTATE_ACCESS_ALLOWED_AGENT_ADD = 0x4

pattern ESTATE_ACCESS_ALLOWED_AGENT_REMOVE :: Word32
pattern ESTATE_ACCESS_ALLOWED_AGENT_REMOVE = 0x8

pattern ESTATE_ACCESS_ALLOWED_GROUP_ADD :: Word32
pattern ESTATE_ACCESS_ALLOWED_GROUP_ADD = 0x10

pattern ESTATE_ACCESS_ALLOWED_GROUP_REMOVE :: Word32
pattern ESTATE_ACCESS_ALLOWED_GROUP_REMOVE = 0x20

pattern ESTATE_ACCESS_BANNED_AGENT_ADD :: Word32
pattern ESTATE_ACCESS_BANNED_AGENT_ADD = 0x40

pattern ESTATE_ACCESS_BANNED_AGENT_REMOVE :: Word32
pattern ESTATE_ACCESS_BANNED_AGENT_REMOVE = 0x80

pattern ESTATE_ACCESS_MANAGER_ADD :: Word32
pattern ESTATE_ACCESS_MANAGER_ADD = 0x100

pattern ESTATE_ACCESS_MANAGER_REMOVE :: Word32
pattern ESTATE_ACCESS_MANAGER_REMOVE = 0x200

pattern ESTATE_ACCESS_NO_REPLY :: Word32
pattern ESTATE_ACCESS_NO_REPLY = 0x400

pattern ESTATE_ACCESS_FAILED_BAN_ESTATE_MANAGER :: Word32
pattern ESTATE_ACCESS_FAILED_BAN_ESTATE_MANAGER = 0x800

pattern ESTATE_MAX_MANAGERS :: Int32
pattern ESTATE_MAX_MANAGERS = 20

pattern ESTATE_MAX_ACCESS_IDS :: Int32
pattern ESTATE_MAX_ACCESS_IDS = 500

pattern ESTATE_MAX_BANNED_IDS :: Int32
pattern ESTATE_MAX_BANNED_IDS = 750

pattern ESTATE_MAX_GROUP_IDS :: Int32
pattern ESTATE_MAX_GROUP_IDS = 63

-- Sim-wide delete flags
pattern SWD_OTHERS_LAND_ONLY :: Word32
pattern SWD_OTHERS_LAND_ONLY = 0x1

pattern SWD_ALWAYS_RETURN_OBJECTS :: Word32
pattern SWD_ALWAYS_RETURN_OBJECTS = 0x2

pattern SWD_SCRIPTED_ONLY :: Word32
pattern SWD_SCRIPTED_ONLY = 0x4

-- Experience key types
pattern EXPERIENCE_KEY_TYPE_NONE :: Word32
pattern EXPERIENCE_KEY_TYPE_NONE = 0

pattern EXPERIENCE_KEY_TYPE_BLOCKED :: Word32
pattern EXPERIENCE_KEY_TYPE_BLOCKED = 1

pattern EXPERIENCE_KEY_TYPE_ALLOWED :: Word32
pattern EXPERIENCE_KEY_TYPE_ALLOWED = 2

pattern EXPERIENCE_KEY_TYPE_TRUSTED :: Word32
pattern EXPERIENCE_KEY_TYPE_TRUSTED = 3

-- ============================================================
-- Teleport flags (U32)
-- ============================================================

pattern TELEPORT_FLAGS_DEFAULT :: Word32
pattern TELEPORT_FLAGS_DEFAULT = 0

pattern TELEPORT_FLAGS_SET_HOME_TO_TARGET :: Word32
pattern TELEPORT_FLAGS_SET_HOME_TO_TARGET = 0x1

pattern TELEPORT_FLAGS_SET_LAST_TO_TARGET :: Word32
pattern TELEPORT_FLAGS_SET_LAST_TO_TARGET = 0x2

pattern TELEPORT_FLAGS_VIA_LURE :: Word32
pattern TELEPORT_FLAGS_VIA_LURE = 0x4

pattern TELEPORT_FLAGS_VIA_LANDMARK :: Word32
pattern TELEPORT_FLAGS_VIA_LANDMARK = 0x8

pattern TELEPORT_FLAGS_VIA_LOCATION :: Word32
pattern TELEPORT_FLAGS_VIA_LOCATION = 0x10

pattern TELEPORT_FLAGS_VIA_HOME :: Word32
pattern TELEPORT_FLAGS_VIA_HOME = 0x20

pattern TELEPORT_FLAGS_VIA_TELEHUB :: Word32
pattern TELEPORT_FLAGS_VIA_TELEHUB = 0x40

pattern TELEPORT_FLAGS_VIA_LOGIN :: Word32
pattern TELEPORT_FLAGS_VIA_LOGIN = 0x80

pattern TELEPORT_FLAGS_VIA_GODLIKE_LURE :: Word32
pattern TELEPORT_FLAGS_VIA_GODLIKE_LURE = 0x100

pattern TELEPORT_FLAGS_GODLIKE :: Word32
pattern TELEPORT_FLAGS_GODLIKE = 0x200

pattern TELEPORT_FLAGS_911 :: Word32
pattern TELEPORT_FLAGS_911 = 0x400

pattern TELEPORT_FLAGS_DISABLE_CANCEL :: Word32
pattern TELEPORT_FLAGS_DISABLE_CANCEL = 0x800

pattern TELEPORT_FLAGS_VIA_REGION_ID :: Word32
pattern TELEPORT_FLAGS_VIA_REGION_ID = 0x1000

pattern TELEPORT_FLAGS_IS_FLYING :: Word32
pattern TELEPORT_FLAGS_IS_FLYING = 0x2000

pattern TELEPORT_FLAGS_SHOW_RESET_HOME :: Word32
pattern TELEPORT_FLAGS_SHOW_RESET_HOME = 0x4000

pattern TELEPORT_FLAGS_FORCE_REDIRECT :: Word32
pattern TELEPORT_FLAGS_FORCE_REDIRECT = 0x8000

pattern TELEPORT_FLAGS_VIA_GLOBAL_COORDS :: Word32
pattern TELEPORT_FLAGS_VIA_GLOBAL_COORDS = 0x10000

pattern TELEPORT_FLAGS_WITHIN_REGION :: Word32
pattern TELEPORT_FLAGS_WITHIN_REGION = 0x20000

pattern TELEPORT_FLAGS_MASK_VIA :: Word32
pattern TELEPORT_FLAGS_MASK_VIA = 0x10FC
  -- VIA_LURE | VIA_LANDMARK | VIA_LOCATION | VIA_HOME | VIA_TELEHUB | VIA_LOGIN | VIA_REGION_ID

pattern LURE_FLAG_NORMAL_LURE :: Word32
pattern LURE_FLAG_NORMAL_LURE = 0x1

pattern LURE_FLAG_GODLIKE_LURE :: Word32
pattern LURE_FLAG_GODLIKE_LURE = 0x2

pattern LURE_FLAG_GODLIKE_PURSUIT :: Word32
pattern LURE_FLAG_GODLIKE_PURSUIT = 0x4

-- ============================================================
-- Query flags (U32)
-- ============================================================

pattern DFQ_PEOPLE :: Word32
pattern DFQ_PEOPLE = 0x1

pattern DFQ_ONLINE :: Word32
pattern DFQ_ONLINE = 0x2

pattern DFQ_EVENTS :: Word32
pattern DFQ_EVENTS = 0x8

pattern DFQ_GROUPS :: Word32
pattern DFQ_GROUPS = 0x10

pattern DFQ_DATE_EVENTS :: Word32
pattern DFQ_DATE_EVENTS = 0x20

pattern DFQ_AGENT_OWNED :: Word32
pattern DFQ_AGENT_OWNED = 0x40

pattern DFQ_FOR_SALE :: Word32
pattern DFQ_FOR_SALE = 0x80

pattern DFQ_GROUP_OWNED :: Word32
pattern DFQ_GROUP_OWNED = 0x100

pattern DFQ_DWELL_SORT :: Word32
pattern DFQ_DWELL_SORT = 0x400

pattern DFQ_PG_SIMS_ONLY :: Word32
pattern DFQ_PG_SIMS_ONLY = 0x800

pattern DFQ_PICTURES_ONLY :: Word32
pattern DFQ_PICTURES_ONLY = 0x1000

pattern DFQ_PG_EVENTS_ONLY :: Word32
pattern DFQ_PG_EVENTS_ONLY = 0x2000

pattern DFQ_MATURE_SIMS_ONLY :: Word32
pattern DFQ_MATURE_SIMS_ONLY = 0x4000

pattern DFQ_SORT_ASC :: Word32
pattern DFQ_SORT_ASC = 0x8000

pattern DFQ_PRICE_SORT :: Word32
pattern DFQ_PRICE_SORT = 0x10000

pattern DFQ_PER_METER_SORT :: Word32
pattern DFQ_PER_METER_SORT = 0x20000

pattern DFQ_AREA_SORT :: Word32
pattern DFQ_AREA_SORT = 0x40000

pattern DFQ_NAME_SORT :: Word32
pattern DFQ_NAME_SORT = 0x80000

pattern DFQ_LIMIT_BY_PRICE :: Word32
pattern DFQ_LIMIT_BY_PRICE = 0x100000

pattern DFQ_LIMIT_BY_AREA :: Word32
pattern DFQ_LIMIT_BY_AREA = 0x200000

pattern DFQ_FILTER_MATURE :: Word32
pattern DFQ_FILTER_MATURE = 0x400000

pattern DFQ_PG_PARCELS_ONLY :: Word32
pattern DFQ_PG_PARCELS_ONLY = 0x800000

pattern DFQ_INC_PG :: Word32
pattern DFQ_INC_PG = 0x1000000

pattern DFQ_INC_MATURE :: Word32
pattern DFQ_INC_MATURE = 0x2000000

pattern DFQ_INC_ADULT :: Word32
pattern DFQ_INC_ADULT = 0x4000000

pattern DFQ_INC_NEW_VIEWER :: Word32
pattern DFQ_INC_NEW_VIEWER = 0x7000000  -- INC_PG | INC_MATURE | INC_ADULT

pattern DFQ_ADULT_SIMS_ONLY :: Word32
pattern DFQ_ADULT_SIMS_ONLY = 0x8000000

-- Sell type flags
pattern ST_AUCTION :: Word32
pattern ST_AUCTION = 0x2

pattern ST_NEWBIE :: Word32
pattern ST_NEWBIE = 0x4

pattern ST_MAINLAND :: Word32
pattern ST_MAINLAND = 0x8

pattern ST_ESTATE :: Word32
pattern ST_ESTATE = 0x10

pattern ST_ALL :: Word32
pattern ST_ALL = 0xFFFFFFFF

-- ============================================================
-- Event flags (U32)
-- ============================================================

pattern EVENT_FLAG_NONE :: Word32
pattern EVENT_FLAG_NONE = 0

pattern EVENT_FLAG_MATURE :: Word32
pattern EVENT_FLAG_MATURE = 0x1

pattern EVENT_FLAG_ADULT :: Word32
pattern EVENT_FLAG_ADULT = 0x2

-- ============================================================
-- Classified flags (U8)
-- ============================================================

pattern CLASSIFIED_FLAG_NONE :: Word8
pattern CLASSIFIED_FLAG_NONE = 0x1

pattern CLASSIFIED_FLAG_MATURE :: Word8
pattern CLASSIFIED_FLAG_MATURE = 0x2

pattern CLASSIFIED_FLAG_UPDATE_TIME :: Word8
pattern CLASSIFIED_FLAG_UPDATE_TIME = 0x10

pattern CLASSIFIED_FLAG_AUTO_RENEW :: Word8
pattern CLASSIFIED_FLAG_AUTO_RENEW = 0x20

pattern CLASSIFIED_QUERY_FILTER_MATURE :: Word8
pattern CLASSIFIED_QUERY_FILTER_MATURE = 0x2

pattern CLASSIFIED_QUERY_INC_PG :: Word8
pattern CLASSIFIED_QUERY_INC_PG = 0x4

pattern CLASSIFIED_QUERY_INC_MATURE :: Word8
pattern CLASSIFIED_QUERY_INC_MATURE = 0x8

pattern CLASSIFIED_QUERY_INC_ADULT :: Word8
pattern CLASSIFIED_QUERY_INC_ADULT = 0x40

pattern CLASSIFIED_QUERY_INC_NEW_VIEWER :: Word8
pattern CLASSIFIED_QUERY_INC_NEW_VIEWER = 0x4C  -- INC_PG | INC_MATURE | INC_ADULT

pattern MAX_CLASSIFIEDS :: Int32
pattern MAX_CLASSIFIEDS = 100

-- ============================================================
-- Login flags (U32)
-- ============================================================

pattern LOGIN_FLAG_FIRST_LOGIN :: Word32
pattern LOGIN_FLAG_FIRST_LOGIN = 0x1

pattern LOGIN_FLAG_TRIAL :: Word32
pattern LOGIN_FLAG_TRIAL = 0x2

pattern LOGIN_FLAG_STIPEND_SINCE_LOGIN :: Word32
pattern LOGIN_FLAG_STIPEND_SINCE_LOGIN = 0x4

pattern LOGIN_FLAG_ENABLED :: Word32
pattern LOGIN_FLAG_ENABLED = 0x8

pattern LOGIN_FLAG_PACIFIC_DAYLIGHT_TIME :: Word32
pattern LOGIN_FLAG_PACIFIC_DAYLIGHT_TIME = 0x10

pattern LOGIN_FLAG_GENDERED :: Word32
pattern LOGIN_FLAG_GENDERED = 0x20

pattern LOGIN_KICK_OK :: Word32
pattern LOGIN_KICK_OK = 0x0

pattern LOGIN_KICK_NO_AGENT :: Word32
pattern LOGIN_KICK_NO_AGENT = 0x1

pattern LOGIN_KICK_SESSION_MISMATCH :: Word32
pattern LOGIN_KICK_SESSION_MISMATCH = 0x2

pattern LOGIN_KICK_NO_SIMULATOR :: Word32
pattern LOGIN_KICK_NO_SIMULATOR = 0x4

-- ============================================================
-- Extended status (llextendedstatus.h)
-- ============================================================

data LLExtStat
  = ExtStatNone
  | ExtStatNullUUID
  | ExtStatNoUpstream
  | ExtStatRequestDropped
  | ExtStatNonexistentFile
  | ExtStatBlockedFile
  | ExtStatCurlResult !Word32
  | ExtStatResResult !Word32
  | ExtStatCacheCached
  | ExtStatCacheCorrupt
  deriving (Show, Eq)

-- ============================================================
-- Instant message types (llinstantmessage.h)
-- ============================================================

data EInstantMessage
  = IM_NOTHING_SPECIAL          -- 0
  | IM_MESSAGEBOX               -- 1
  | IM_GROUP_INVITATION          -- 3
  | IM_INVENTORY_OFFERED         -- 4
  | IM_INVENTORY_ACCEPTED        -- 5
  | IM_INVENTORY_DECLINED        -- 6
  | IM_GROUP_VOTE                -- 7
  | IM_GROUP_MESSAGE_DEPRECATED  -- 8
  | IM_TASK_INVENTORY_OFFERED    -- 9
  | IM_TASK_INVENTORY_ACCEPTED   -- 10
  | IM_TASK_INVENTORY_DECLINED   -- 11
  | IM_NEW_USER_DEFAULT          -- 12
  | IM_SESSION_INVITE            -- 13
  | IM_SESSION_P2P_INVITE        -- 14
  | IM_SESSION_GROUP_START       -- 15
  | IM_SESSION_CONFERENCE_START  -- 16
  | IM_SESSION_SEND              -- 17
  | IM_SESSION_LEAVE             -- 18
  | IM_FROM_TASK                 -- 19
  | IM_DO_NOT_DISTURB_AUTO_RESPONSE -- 20
  | IM_CONSOLE_AND_CHAT_HISTORY  -- 21
  | IM_LURE_USER                 -- 22
  | IM_LURE_ACCEPTED             -- 23
  | IM_LURE_DECLINED             -- 24
  | IM_GODLIKE_LURE_USER         -- 25
  | IM_TELEPORT_REQUEST          -- 26
  | IM_GROUP_ELECTION_DEPRECATED -- 27
  | IM_GOTO_URL                  -- 28
  | IM_FROM_TASK_AS_ALERT        -- 31
  | IM_GROUP_NOTICE              -- 32
  | IM_GROUP_NOTICE_INVENTORY_ACCEPTED  -- 33
  | IM_GROUP_NOTICE_INVENTORY_DECLINED  -- 34
  | IM_GROUP_INVITATION_ACCEPT   -- 35
  | IM_GROUP_INVITATION_DECLINE  -- 36
  | IM_GROUP_NOTICE_REQUESTED    -- 37
  | IM_FRIENDSHIP_OFFERED        -- 38
  | IM_FRIENDSHIP_ACCEPTED       -- 39
  | IM_FRIENDSHIP_DECLINED_DEPRECATED   -- 40
  | IM_TYPING_START              -- 41
  | IM_TYPING_STOP               -- 42
  deriving (Show, Eq, Ord, Bounded)

pattern IM_ONLINE :: Word8
pattern IM_ONLINE = 0

pattern IM_OFFLINE :: Word8
pattern IM_OFFLINE = 1

pattern NO_TIMESTAMP :: Word32
pattern NO_TIMESTAMP = 0

-- ============================================================
-- Follow-cam params (llfollowcamparams.h)
-- ============================================================

data EFollowCamAttributes
  = FOLLOWCAM_PITCH
  | FOLLOWCAM_FOCUS_OFFSET
  | FOLLOWCAM_FOCUS_OFFSET_X
  | FOLLOWCAM_FOCUS_OFFSET_Y
  | FOLLOWCAM_FOCUS_OFFSET_Z
  | FOLLOWCAM_POSITION_LAG
  | FOLLOWCAM_FOCUS_LAG
  | FOLLOWCAM_DISTANCE
  | FOLLOWCAM_BEHINDNESS_ANGLE
  | FOLLOWCAM_BEHINDNESS_LAG
  | FOLLOWCAM_POSITION_THRESHOLD
  | FOLLOWCAM_FOCUS_THRESHOLD
  | FOLLOWCAM_ACTIVE
  | FOLLOWCAM_POSITION
  | FOLLOWCAM_POSITION_X
  | FOLLOWCAM_POSITION_Y
  | FOLLOWCAM_POSITION_Z
  | FOLLOWCAM_FOCUS
  | FOLLOWCAM_FOCUS_X
  | FOLLOWCAM_FOCUS_Y
  | FOLLOWCAM_FOCUS_Z
  | FOLLOWCAM_POSITION_LOCKED
  | FOLLOWCAM_FOCUS_LOCKED
  deriving (Show, Eq, Ord, Enum, Bounded)

-- ============================================================
-- DB string lengths (lldbstrings.h)
-- ============================================================

pattern DB_INV_ITEM_NAME_STR_LEN :: Int32
pattern DB_INV_ITEM_NAME_STR_LEN = 63

pattern DB_INV_ITEM_DESC_STR_LEN :: Int32
pattern DB_INV_ITEM_DESC_STR_LEN = 127

pattern DB_GROUP_NAME_STR_LEN :: Int32
pattern DB_GROUP_NAME_STR_LEN = 35

pattern DB_GROUP_NAME_MIN_LEN :: Int32
pattern DB_GROUP_NAME_MIN_LEN = 4

pattern DB_GROUP_CHARTER_STR_LEN :: Int32
pattern DB_GROUP_CHARTER_STR_LEN = 511

pattern DB_GROUP_TITLE_STR_LEN :: Int32
pattern DB_GROUP_TITLE_STR_LEN = 20

pattern MAX_MSG_STR_LEN :: Int32
pattern MAX_MSG_STR_LEN = 1023

pattern DB_IM_MSG_STR_LEN :: Int32
pattern DB_IM_MSG_STR_LEN = 1023

pattern DB_GROUP_NOTICE_SUBJ_STR_LEN :: Int32
pattern DB_GROUP_NOTICE_SUBJ_STR_LEN = 63

pattern DB_FULL_NAME_STR_LEN :: Int32
pattern DB_FULL_NAME_STR_LEN = 63

pattern DB_FIRST_NAME_STR_LEN :: Int32
pattern DB_FIRST_NAME_STR_LEN = 31

pattern DB_LAST_NAME_STR_LEN :: Int32
pattern DB_LAST_NAME_STR_LEN = 31

pattern DB_SIM_NAME_STR_LEN :: Int32
pattern DB_SIM_NAME_STR_LEN = 35

pattern DB_ESTATE_NAME_STR_LEN :: Int32
pattern DB_ESTATE_NAME_STR_LEN = 63

pattern DB_PICK_NAME_LEN :: Int32
pattern DB_PICK_NAME_LEN = 63

pattern DB_PICK_DESC_LEN :: Int32
pattern DB_PICK_DESC_LEN = 1023

pattern DB_USER_NOTE_LEN :: Int32
pattern DB_USER_NOTE_LEN = 1023

pattern DB_PARCEL_NAME_LEN :: Int32
pattern DB_PARCEL_NAME_LEN = 63

pattern DB_PARCEL_DESC_LEN :: Int32
pattern DB_PARCEL_DESC_LEN = 255
