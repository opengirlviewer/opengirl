-- | Script permission prompt (lane-ALPHA 2026-11-01, fix #2) — the PURE half.
--
-- A script's llRequestPermissions reaches us as ScriptQuestion (Low 188): TaskID, ItemID,
-- ObjectName, ObjectOwner and a Questions bitmask. The prompt used to name the bits from a
-- hand-written table that matched no published numbering: it showed PERMISSION_DEBIT
-- (take the user's L$) as "Animate", and Grant then granted DEBIT.
--
-- This module holds the ONE table of the public LSL PERMISSION_* constants (LSL wiki,
-- llRequestPermissions / llGetPermissions / run_time_permissions; REMAP_CONTROLS,
-- RELEASE_OWNERSHIP, CHANGE_JOINTS and CHANGE_PERMISSIONS are the old constants that no
-- longer do anything but still own a bit). Every prompt label is keyed by constant NAME,
-- never by a bit literal, and starts with the humanized name, so Viewer.Properties can pin
-- every label to its constant.
--
-- Replies (public protocol docs, wiki pages ScriptQuestion / ScriptAnswerYes /
-- run_time_permissions): ScriptQuestion is answered with ScriptAnswerYes (Low 132), whose
-- Questions field is "the permissions mask to set"; run_time_permissions gets "0 if the
-- user has refused to grant any permissions". So Grant sends the asked mask and Deny sends
-- ScriptAnswerYes with Questions = 0 ('scriptPermDenyAnswer').
--
-- Leaf module (bytestring only) so the test binary's link graph is unchanged. All exports
-- carry @{-# INLINE #-}@ per the CLAUDE.md extraction rule.
module Viewer.ScriptPermissions
  ( scriptPermConstants
  , permissionDebit
  , permissionTriggerAnimation
  , humanizePermName
  , scriptPermLabelText
  , scriptPermLabelTable
  , labelTableProblems
  , labelTableOk
  , scriptPermLabels
  , scriptPermDebitWarning
  , scriptPermListLines
  , scriptPermPromptBody
  , scriptPermBodySplit
  , scriptPermDenyAnswer
  , encodeScriptPermPayload
  , decodeScriptPermPayload
  , scriptPermAsksDebit
  ) where

import qualified Data.ByteString as BS
import Data.Bits ((.&.), (.|.), complement, shiftL, shiftR)
import Data.Char (toLower)
import Data.List (intercalate, isPrefixOf, isSuffixOf)
import Data.Word (Word32)
import Numeric (showHex)

-- | The public LSL PERMISSION_* constants: name -> bit. The one source of truth.
{-# INLINE scriptPermConstants #-}
scriptPermConstants :: [(String, Word32)]
scriptPermConstants =
  [ ("PERMISSION_DEBIT",                    0x2)
  , ("PERMISSION_TAKE_CONTROLS",            0x4)
  , ("PERMISSION_REMAP_CONTROLS",           0x8)
  , ("PERMISSION_TRIGGER_ANIMATION",        0x10)
  , ("PERMISSION_ATTACH",                   0x20)
  , ("PERMISSION_RELEASE_OWNERSHIP",        0x40)
  , ("PERMISSION_CHANGE_LINKS",             0x80)
  , ("PERMISSION_CHANGE_JOINTS",            0x100)
  , ("PERMISSION_CHANGE_PERMISSIONS",       0x200)
  , ("PERMISSION_TRACK_CAMERA",             0x400)
  , ("PERMISSION_CONTROL_CAMERA",           0x800)
  , ("PERMISSION_TELEPORT",                 0x1000)
  , ("PERMISSION_SILENT_ESTATE_MANAGEMENT", 0x4000)
  , ("PERMISSION_OVERRIDE_ANIMATIONS",      0x8000)
  , ("PERMISSION_RETURN_OBJECTS",           0x10000)
  , ("PERMISSION_PRIVILEGED_LAND_ACCESS",   0x80000)
  , ("PERMISSION_GAME_CONTROL",             0x100000)
  ]

-- | PERMISSION_DEBIT's bit, looked up by name (0 only if the table lost the name).
{-# INLINE permissionDebit #-}
permissionDebit :: Word32
permissionDebit = maybe 0 id (lookup "PERMISSION_DEBIT" scriptPermConstants)

-- | A Grant that included this bit lets the object animate us; it shows the status bar's "Get up".
{-# INLINE permissionTriggerAnimation #-}
permissionTriggerAnimation :: Word32
permissionTriggerAnimation = maybe 0 id (lookup "PERMISSION_TRIGGER_ANIMATION" scriptPermConstants)

-- | "PERMISSION_TRIGGER_ANIMATION" -> "trigger animation".
{-# INLINE humanizePermName #-}
humanizePermName :: String -> String
humanizePermName n = map (\c -> if c == '_' then ' ' else toLower c) bare
  where bare = if "PERMISSION_" `isPrefixOf` n then drop (length "PERMISSION_") n else n

-- | Prompt text per constant NAME. The old constants show their name alone.
-- DEBIT is first, so its line leads the list too.
{-# INLINE scriptPermLabelText #-}
scriptPermLabelText :: [(String, String)]
scriptPermLabelText =
  [ ("PERMISSION_DEBIT",                    "Debit: take Linden dollars (L$) from your account")
  , ("PERMISSION_TAKE_CONTROLS",            "Take controls: take your movement keys")
  , ("PERMISSION_REMAP_CONTROLS",           "Remap controls")
  , ("PERMISSION_TRIGGER_ANIMATION",        "Trigger animation: animate your avatar")
  , ("PERMISSION_ATTACH",                   "Attach: attach to / detach from your avatar")
  , ("PERMISSION_RELEASE_OWNERSHIP",        "Release ownership")
  , ("PERMISSION_CHANGE_LINKS",             "Change links: link / unlink its prims")
  , ("PERMISSION_CHANGE_JOINTS",            "Change joints")
  , ("PERMISSION_CHANGE_PERMISSIONS",       "Change permissions")
  , ("PERMISSION_TRACK_CAMERA",             "Track camera: read your camera position and rotation")
  , ("PERMISSION_CONTROL_CAMERA",           "Control camera: move your camera")
  , ("PERMISSION_TELEPORT",                 "Teleport: teleport you")
  , ("PERMISSION_SILENT_ESTATE_MANAGEMENT", "Silent estate management: change estate access lists without notice")
  , ("PERMISSION_OVERRIDE_ANIMATIONS",      "Override animations: replace your default animations")
  , ("PERMISSION_RETURN_OBJECTS",           "Return objects: return objects from land you own")
  , ("PERMISSION_PRIVILEGED_LAND_ACCESS",   "Privileged land access: sell parcels and other land functions")
  , ("PERMISSION_GAME_CONTROL",             "Game control: read your game controller input")
  ]

-- | bit -> label, joined through the constant NAME. A misspelt name drops its row,
-- which 'labelTableProblems' then reports as a missing constant.
{-# INLINE scriptPermLabelTable #-}
scriptPermLabelTable :: [(Word32, String)]
scriptPermLabelTable =
  [ (v, lbl) | (n, lbl) <- scriptPermLabelText, Just v <- [lookup n scriptPermConstants] ]

{-# INLINE hex0x #-}
hex0x :: Word32 -> String
hex0x v = "0x" ++ showHex v ""

-- | Every way a bit -> label table disagrees with 'scriptPermConstants':
-- a constant with no row or several rows, a label that does not start with its
-- constant's humanized name, a row on a bit no constant owns. Empty = the table is right.
{-# INLINE labelTableProblems #-}
labelTableProblems :: [(Word32, String)] -> [String]
labelTableProblems tbl =
     [ hex0x v ++ " " ++ n ++ ": " ++ show k ++ " rows (want 1)"
     | (n, v) <- scriptPermConstants
     , let k = length [ () | (b, _) <- tbl, b == v ], k /= 1 ]
  ++ [ hex0x v ++ " " ++ n ++ ": label " ++ show lbl ++ " does not start with " ++ show (humanizePermName n)
     | (n, v) <- scriptPermConstants, (b, lbl) <- tbl, b == v
     , not (humanizePermName n `isPrefixOf` map toLower lbl) ]
  ++ [ hex0x b ++ ": no PERMISSION_* constant owns this bit (label " ++ show lbl ++ ")"
     | (b, lbl) <- tbl, b `notElem` map snd scriptPermConstants ]

{-# INLINE labelTableOk #-}
labelTableOk :: [(Word32, String)] -> Bool
labelTableOk = null . labelTableProblems

-- | One label per set bit, in table order; a bit no constant owns is named by its value.
{-# INLINE scriptPermLabels #-}
scriptPermLabels :: Word32 -> [String]
scriptPermLabels mask =
     [ lbl | (v, lbl) <- scriptPermLabelTable, mask .&. v /= 0 ]
  ++ [ "Unknown permission " ++ hex0x b
     | i <- [0 .. 31 :: Int], let b = 1 `shiftL` i, rest .&. b /= 0 ]
  where
    known = foldr ((.|.) . snd) 0 scriptPermConstants
    rest  = mask .&. complement known

-- | The loud first line when a script asks for PERMISSION_DEBIT.
{-# INLINE scriptPermDebitWarning #-}
scriptPermDebitWarning :: String
scriptPermDebitWarning = "WARNING: This object wants to TAKE L$ FROM YOUR ACCOUNT."

-- | Does this mask let the script take L$?
{-# INLINE scriptPermAsksDebit #-}
scriptPermAsksDebit :: Word32 -> Bool
scriptPermAsksDebit mask = mask .&. permissionDebit /= 0

-- | The permission list part of the toast: one "- " line per asked bit.
{-# INLINE scriptPermListLines #-}
scriptPermListLines :: Word32 -> [String]
scriptPermListLines mask = case scriptPermLabels mask of
  [] -> ["(no permissions)"]
  ls -> map ("- " ++) ls

-- | The toast body: the DEBIT warning first (iff asked), then who asks, then one line per bit.
{-# INLINE scriptPermPromptBody #-}
scriptPermPromptBody :: String -> String -> Word32 -> String
scriptPermPromptBody objName ownerName mask = intercalate "\n" $
     [ scriptPermDebitWarning | mask .&. permissionDebit /= 0 ]
  ++ [ objName ++ " (" ++ ownerName ++ ") requests:" ]
  ++ scriptPermListLines mask

-- | Split a body made by 'scriptPermPromptBody' for this mask into (head, list): head = the DEBIT
-- warning (iff asked) + "<object> (<owner>) requests:", list = the "- " lines. The toast draws
-- head, then Grant / Deny / Dismiss, then the list (which may scroll), so the buttons are never
-- under a scrollbar and never before the warning. Split by the known list SUFFIX, so an object
-- name holding a newline or "requests:" cannot move the cut. Nothing = not this mask's body.
{-# INLINE scriptPermBodySplit #-}
scriptPermBodySplit :: Word32 -> String -> Maybe (String, String)
scriptPermBodySplit mask body
  | suffix `isSuffixOf` body = Just (take (length body - length suffix) body, listTxt)
  | otherwise = Nothing
  where
    listTxt = intercalate "\n" (scriptPermListLines mask)
    suffix  = '\n' : listTxt

-- | Deny = ScriptAnswerYes with Questions = 0 (no permission granted).
{-# INLINE scriptPermDenyAnswer #-}
scriptPermDenyAnswer :: Word32
scriptPermDenyAnswer = 0

-- | The toast payload: TaskID (16 raw bytes), ItemID (16), Questions (U32 LE).
{-# INLINE encodeScriptPermPayload #-}
encodeScriptPermPayload :: BS.ByteString -> BS.ByteString -> Word32 -> BS.ByteString
encodeScriptPermPayload task item q = BS.concat
  [ task, item
  , BS.pack [ fromIntegral (q `shiftR` s) | s <- [0, 8, 16, 24] ] ]

-- | Inverse of 'encodeScriptPermPayload'; Nothing on a payload shorter than 36 bytes.
{-# INLINE decodeScriptPermPayload #-}
decodeScriptPermPayload :: BS.ByteString -> Maybe (BS.ByteString, BS.ByteString, Word32)
decodeScriptPermPayload d
  | BS.length d < 36 = Nothing
  | otherwise = Just ( BS.take 16 d, BS.take 16 (BS.drop 16 d)
                     , foldr (.|.) 0 [ fromIntegral (BS.index d (32 + i)) `shiftL` (8 * i) | i <- [0 .. 3] ] )
