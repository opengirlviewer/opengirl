{-# LANGUAGE PatternSynonyms #-}
-- | LLCircuit replacement — circuit (connection) tracking for UDP messages.
-- Replaces llcircuit.h. Each simulator connection is a "circuit" identified
-- by a Host (IP:port) with sequence numbers, ack tracking, and reliability.
module LLMessage.Circuit
  ( -- * Types
    Circuit(..)
  , CircuitData(..)
  , CircuitCode
    -- * Construction
  , newCircuit
  , newCircuitData
    -- * Circuit map operations
  , circuitAdd
  , circuitRemove
  , circuitLookup
  , circuitGetAll
    -- * Sequence numbers
  , circuitNextSequence
    -- * Ack tracking
  , circuitAddPendingAck
  , circuitGetPendingAcks
  , circuitClearPendingAcks
  , circuitRecordAck
    -- * Constants
  , pattern LL_PACKET_ID_SIZE
  , pattern LL_ACK_FLAG
  , pattern LL_RELIABLE_FLAG
  , pattern LL_RESENT_FLAG
  , pattern LL_ZERO_CODE_FLAG
  , pattern LL_MAX_PACKET_ACKS
  ) where

import Data.IORef
import Data.Word (Word8, Word32)
import qualified Data.Map.Strict as Map

import LLMessage.Host (LLHost)

-- | Circuit code — unique identifier for a circuit (session).
type CircuitCode = Word32

-- | Packet header flag constants.
pattern LL_PACKET_ID_SIZE :: Int
pattern LL_PACKET_ID_SIZE = 6

pattern LL_ACK_FLAG :: Word8
pattern LL_ACK_FLAG = 0x10

pattern LL_RELIABLE_FLAG :: Word8
pattern LL_RELIABLE_FLAG = 0x40

pattern LL_RESENT_FLAG :: Word8
pattern LL_RESENT_FLAG = 0x20

pattern LL_ZERO_CODE_FLAG :: Word8
pattern LL_ZERO_CODE_FLAG = 0x80

pattern LL_MAX_PACKET_ACKS :: Int
pattern LL_MAX_PACKET_ACKS = 250

-- | Per-circuit data: sequence numbers, pending acks, state.
data CircuitData = CircuitData
  { cdHost           :: !LLHost
  , cdCircuitCode    :: !CircuitCode
  , cdNextSequence   :: !(IORef Word32)    -- ^ Next outgoing sequence number
  , cdPendingAcks    :: !(IORef [Word32])  -- ^ Acks we need to send
  , cdReceivedAcks   :: !(IORef [Word32])  -- ^ Acks we received (for our reliable packets)
  , cdIsAlive        :: !(IORef Bool)
  , cdIsBlocked      :: !(IORef Bool)
  , cdLastPacketIn   :: !(IORef Double)    -- ^ Timestamp of last received packet
  , cdLastPacketOut  :: !(IORef Double)    -- ^ Timestamp of last sent packet
  }

-- | Create new circuit data for a host.
newCircuitData :: LLHost -> CircuitCode -> IO CircuitData
newCircuitData host code = CircuitData host code
  <$> newIORef 0
  <*> newIORef []
  <*> newIORef []
  <*> newIORef True
  <*> newIORef False
  <*> newIORef 0
  <*> newIORef 0

-- | Circuit map — all active circuits.
newtype Circuit = Circuit (IORef (Map.Map LLHost CircuitData))

-- | Create an empty circuit map.
newCircuit :: IO Circuit
newCircuit = Circuit <$> newIORef Map.empty

-- | Add a circuit for a host.
circuitAdd :: Circuit -> LLHost -> CircuitCode -> IO CircuitData
circuitAdd (Circuit ref) host code = do
  cd <- newCircuitData host code
  modifyIORef' ref (Map.insert host cd)
  pure cd

-- | Remove a circuit.
circuitRemove :: Circuit -> LLHost -> IO ()
circuitRemove (Circuit ref) host =
  modifyIORef' ref (Map.delete host)

-- | Look up circuit data by host.
circuitLookup :: Circuit -> LLHost -> IO (Maybe CircuitData)
circuitLookup (Circuit ref) host =
  Map.lookup host <$> readIORef ref

-- | Get all active circuits.
circuitGetAll :: Circuit -> IO [CircuitData]
circuitGetAll (Circuit ref) =
  Map.elems <$> readIORef ref

-- | Get next sequence number for a circuit and increment.
circuitNextSequence :: CircuitData -> IO Word32
circuitNextSequence cd = do
  seq_ <- readIORef (cdNextSequence cd)
  writeIORef (cdNextSequence cd) (seq_ + 1)
  pure seq_

-- | Add an ack that needs to be sent to this circuit's host.
circuitAddPendingAck :: CircuitData -> Word32 -> IO ()
circuitAddPendingAck cd ack =
  modifyIORef' (cdPendingAcks cd) (ack :)

-- | Get and clear pending acks.
circuitGetPendingAcks :: CircuitData -> IO [Word32]
circuitGetPendingAcks cd = do
  acks <- readIORef (cdPendingAcks cd)
  writeIORef (cdPendingAcks cd) []
  pure acks

-- | Clear all pending acks.
circuitClearPendingAcks :: CircuitData -> IO ()
circuitClearPendingAcks cd = writeIORef (cdPendingAcks cd) []

-- | Record that our reliable packet was acked.
circuitRecordAck :: CircuitData -> Word32 -> IO ()
circuitRecordAck cd ack =
  modifyIORef' (cdReceivedAcks cd) (ack :)
