-- | Message prehash version and common prehashed string names.
-- Replaces message_prehash.h.
module LLMessage.MessagePrehash
  ( pattern PREHASH_VERSION_NUMBER
    -- * Common prehashed strings (a selection)
  , prehashX, prehashY, prehashZ
  , prehashAddFlags
  , prehashKillObject
  , prehashSerialNum
  , prehashAddCircuitCode
  , prehashUseCircuitCode
  , prehashTeleportStart
  , prehashVisualParam
  , prehashID
  , prehashChatFromViewer
  ) where

-- | Prehash version number (matches message_template.msg version).
pattern PREHASH_VERSION_NUMBER :: Float
pattern PREHASH_VERSION_NUMBER = 2.0

prehashX, prehashY, prehashZ :: String
prehashX = "X"
prehashY = "Y"
prehashZ = "Z"

prehashAddFlags :: String
prehashAddFlags = "AddFlags"

prehashKillObject :: String
prehashKillObject = "KillObject"

prehashSerialNum :: String
prehashSerialNum = "SerialNum"

prehashAddCircuitCode :: String
prehashAddCircuitCode = "AddCircuitCode"

prehashUseCircuitCode :: String
prehashUseCircuitCode = "UseCircuitCode"

prehashTeleportStart :: String
prehashTeleportStart = "TeleportStart"

prehashVisualParam :: String
prehashVisualParam = "VisualParam"

prehashID :: String
prehashID = "ID"

prehashChatFromViewer :: String
prehashChatFromViewer = "ChatFromViewer"
