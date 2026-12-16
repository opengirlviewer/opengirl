{-# LANGUAGE PatternSynonyms #-}
-- | Generic streaming message helpers.
-- Replaces llgenericstreamingmessage.h. Shared between viewer and simulator.
module LLMessage.GenericStreamingMessage
  ( StreamingMethod(..)
  , pattern METHOD_GLTF_MATERIAL_OVERRIDE
  , pattern METHOD_UNKNOWN
  , GenericStreamingMessage(..)
  , newGenericStreamingMessage
  ) where

import Data.Word (Word16)

-- | Streaming method identifier.
newtype StreamingMethod = StreamingMethod { unStreamingMethod :: Word16 }
  deriving (Show, Eq, Ord)

pattern METHOD_GLTF_MATERIAL_OVERRIDE :: StreamingMethod
pattern METHOD_GLTF_MATERIAL_OVERRIDE = StreamingMethod 0x4175

pattern METHOD_UNKNOWN :: StreamingMethod
pattern METHOD_UNKNOWN = StreamingMethod 0xFFFF

-- | A generic streaming message — method + payload data.
data GenericStreamingMessage = GenericStreamingMessage
  { gsmMethod :: !StreamingMethod
  , gsmData   :: !String
  } deriving (Show, Eq)

-- | Create a new generic streaming message.
newGenericStreamingMessage :: GenericStreamingMessage
newGenericStreamingMessage = GenericStreamingMessage
  { gsmMethod = METHOD_UNKNOWN
  , gsmData = ""
  }
