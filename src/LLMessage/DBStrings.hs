{-# LANGUAGE PatternSynonyms #-}
-- | Database string length constants.
-- Replaces lldbstrings.h. Max lengths for DB fields.
module LLMessage.DBStrings
  ( -- * Inventory
    pattern DB_INV_ITEM_NAME_STR_LEN
  , pattern DB_INV_ITEM_NAME_BUF_SIZE
  , pattern DB_INV_ITEM_DESC_STR_LEN
  , pattern DB_INV_ITEM_DESC_BUF_SIZE
    -- * Groups
  , pattern DB_GROUP_NAME_STR_LEN
  , pattern DB_GROUP_NAME_BUF_SIZE
  , pattern DB_GROUP_NAME_MIN_LEN
  , pattern DB_GROUP_CHARTER_STR_LEN
  , pattern DB_GROUP_CHARTER_BUF_SIZE
  , pattern DB_GROUP_TITLE_STR_LEN
  , pattern DB_GROUP_TITLE_BUF_SIZE
    -- * Group notices
  , pattern DB_GROUP_NOTICE_SUBJ_STR_LEN
  , pattern DB_GROUP_NOTICE_MSG_STR_LEN
    -- * Messages
  , pattern MAX_MSG_STR_LEN
  , pattern MAX_MSG_BUF_SIZE
    -- * User names
  , pattern DB_FULL_NAME_STR_LEN
  , pattern DB_FULL_NAME_BUF_SIZE
  , pattern DB_FIRST_NAME_STR_LEN
  , pattern DB_FIRST_NAME_BUF_SIZE
  , pattern DB_LAST_NAME_STR_LEN
  , pattern DB_LAST_NAME_BUF_SIZE
    -- * Parcel/Place
  , pattern DB_PARCEL_NAME_LEN
  , pattern DB_PARCEL_NAME_SIZE
  , pattern DB_PARCEL_DESC_LEN
  , pattern DB_PARCEL_DESC_SIZE
  , pattern DB_PARCEL_MUSIC_URL_LEN
  , pattern DB_PARCEL_MEDIA_URL_LEN
    -- * Sim/Estate
  , pattern DB_SIM_NAME_STR_LEN
  , pattern DB_SIM_NAME_BUF_SIZE
  , pattern DB_ESTATE_NAME_STR_LEN
  , pattern DB_ESTATE_NAME_BUF_SIZE
    -- * User profile
  , pattern DB_USER_ABOUT_STR_LEN
  , pattern DB_USER_ABOUT_BUF_SIZE
  , pattern DB_USER_FL_ABOUT_STR_LEN
  , pattern DB_USER_FL_ABOUT_BUF_SIZE
    -- * Picks
  , pattern DB_PICK_NAME_LEN
  , pattern DB_PICK_NAME_SIZE
  , pattern DB_PICK_DESC_LEN
  , pattern DB_PICK_DESC_SIZE
    -- * Email
  , pattern DB_EMAIL_SUBJECT_STR_LEN
  , pattern DB_MOTD_STR_LEN
  ) where

import Data.Int (Int32)

-- Inventory
pattern DB_INV_ITEM_NAME_STR_LEN :: Int32
pattern DB_INV_ITEM_NAME_STR_LEN = 63

pattern DB_INV_ITEM_NAME_BUF_SIZE :: Int32
pattern DB_INV_ITEM_NAME_BUF_SIZE = 64

pattern DB_INV_ITEM_DESC_STR_LEN :: Int32
pattern DB_INV_ITEM_DESC_STR_LEN = 127

pattern DB_INV_ITEM_DESC_BUF_SIZE :: Int32
pattern DB_INV_ITEM_DESC_BUF_SIZE = 128

-- Groups
pattern DB_GROUP_NAME_STR_LEN :: Int32
pattern DB_GROUP_NAME_STR_LEN = 35

pattern DB_GROUP_NAME_BUF_SIZE :: Int32
pattern DB_GROUP_NAME_BUF_SIZE = 36

pattern DB_GROUP_NAME_MIN_LEN :: Int32
pattern DB_GROUP_NAME_MIN_LEN = 4

pattern DB_GROUP_CHARTER_STR_LEN :: Int32
pattern DB_GROUP_CHARTER_STR_LEN = 511

pattern DB_GROUP_CHARTER_BUF_SIZE :: Int32
pattern DB_GROUP_CHARTER_BUF_SIZE = 512

pattern DB_GROUP_TITLE_STR_LEN :: Int32
pattern DB_GROUP_TITLE_STR_LEN = 20

pattern DB_GROUP_TITLE_BUF_SIZE :: Int32
pattern DB_GROUP_TITLE_BUF_SIZE = 21

-- Group notices
pattern DB_GROUP_NOTICE_SUBJ_STR_LEN :: Int32
pattern DB_GROUP_NOTICE_SUBJ_STR_LEN = 63

pattern DB_GROUP_NOTICE_MSG_STR_LEN :: Int32
pattern DB_GROUP_NOTICE_MSG_STR_LEN = 960

-- Messages
pattern MAX_MSG_STR_LEN :: Int32
pattern MAX_MSG_STR_LEN = 1023

pattern MAX_MSG_BUF_SIZE :: Int32
pattern MAX_MSG_BUF_SIZE = 1024

-- User names
pattern DB_FULL_NAME_STR_LEN :: Int32
pattern DB_FULL_NAME_STR_LEN = 63

pattern DB_FULL_NAME_BUF_SIZE :: Int32
pattern DB_FULL_NAME_BUF_SIZE = 64

pattern DB_FIRST_NAME_STR_LEN :: Int32
pattern DB_FIRST_NAME_STR_LEN = 31

pattern DB_FIRST_NAME_BUF_SIZE :: Int32
pattern DB_FIRST_NAME_BUF_SIZE = 32

pattern DB_LAST_NAME_STR_LEN :: Int32
pattern DB_LAST_NAME_STR_LEN = 31

pattern DB_LAST_NAME_BUF_SIZE :: Int32
pattern DB_LAST_NAME_BUF_SIZE = 32

-- Parcel/Place
pattern DB_PARCEL_NAME_LEN :: Int32
pattern DB_PARCEL_NAME_LEN = 63

pattern DB_PARCEL_NAME_SIZE :: Int32
pattern DB_PARCEL_NAME_SIZE = 64

pattern DB_PARCEL_DESC_LEN :: Int32
pattern DB_PARCEL_DESC_LEN = 255

pattern DB_PARCEL_DESC_SIZE :: Int32
pattern DB_PARCEL_DESC_SIZE = 256

pattern DB_PARCEL_MUSIC_URL_LEN :: Int32
pattern DB_PARCEL_MUSIC_URL_LEN = 255

pattern DB_PARCEL_MEDIA_URL_LEN :: Int32
pattern DB_PARCEL_MEDIA_URL_LEN = 255

-- Sim/Estate
pattern DB_SIM_NAME_STR_LEN :: Int32
pattern DB_SIM_NAME_STR_LEN = 35

pattern DB_SIM_NAME_BUF_SIZE :: Int32
pattern DB_SIM_NAME_BUF_SIZE = 36

pattern DB_ESTATE_NAME_STR_LEN :: Int32
pattern DB_ESTATE_NAME_STR_LEN = 63

pattern DB_ESTATE_NAME_BUF_SIZE :: Int32
pattern DB_ESTATE_NAME_BUF_SIZE = 64

-- User profile
pattern DB_USER_ABOUT_STR_LEN :: Int32
pattern DB_USER_ABOUT_STR_LEN = 511

pattern DB_USER_ABOUT_BUF_SIZE :: Int32
pattern DB_USER_ABOUT_BUF_SIZE = 512

pattern DB_USER_FL_ABOUT_STR_LEN :: Int32
pattern DB_USER_FL_ABOUT_STR_LEN = 254

pattern DB_USER_FL_ABOUT_BUF_SIZE :: Int32
pattern DB_USER_FL_ABOUT_BUF_SIZE = 255

-- Picks
pattern DB_PICK_NAME_LEN :: Int32
pattern DB_PICK_NAME_LEN = 63

pattern DB_PICK_NAME_SIZE :: Int32
pattern DB_PICK_NAME_SIZE = 64

pattern DB_PICK_DESC_LEN :: Int32
pattern DB_PICK_DESC_LEN = 1023

pattern DB_PICK_DESC_SIZE :: Int32
pattern DB_PICK_DESC_SIZE = 1024

-- Email/MOTD
pattern DB_EMAIL_SUBJECT_STR_LEN :: Int32
pattern DB_EMAIL_SUBJECT_STR_LEN = 72

pattern DB_MOTD_STR_LEN :: Int32
pattern DB_MOTD_STR_LEN = 254
