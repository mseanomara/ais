-- | Binary messages
--
-- Messages 6, 8, 25 and 26.
module AIS.Message.Binary where

import AIS.Bits
import AIS.Field.CommState
import AIS.Field.MMSI
import Data.Word
import Prettyprinter

-- | Application identifier
--
-- 16 bits.
data ApplicationId = ApplicationId
  { appDAC :: Word16 -- ^ Designated Area Code (DAC), 10 bits
  , appFI  :: Word8  -- ^ Function Identifier (FI), 6 bits
  }
  deriving (Eq, Ord, Show)

instance Pretty ApplicationId where
  pretty ApplicationId{..} = vsep
    [ "DAC:" <+> pretty appDAC
    , "FI: " <+> pretty appFI
    ]

-- | Application-specific binary data
data BinaryData = BinaryData
  { appId   :: ApplicationId
  , binData :: BitString
  }
  deriving (Eq, Ord, Show)

instance Pretty BinaryData where
  pretty BinaryData{..} = vsep
    [ "Application:" <+> align (pretty appId)
    , "Data:       " <+> pretty binData
    ]

-- | Binary payload that may or may not carry an application identifier
--
-- Messages 25 and 26 can omit it.
data BinaryPayload
  = Structured BinaryData
  | Unstructured BitString
  deriving (Eq, Ord, Show)

instance Pretty BinaryPayload where
  pretty = \case
    Structured d   -> pretty d
    Unstructured b -> "Unstructured:" <+> pretty b

-- | Binary message, addressed
--
-- Up to 936 bits after the header, application id included.
data AddressedBinary = AddressedBinary
  { sequenceNumber :: Word8   -- ^ 2 bits
  , destination    :: MMSI    -- ^ 30 bits
  , retransmit     :: Bool    -- ^ 1 bit
  , payload        :: BinaryData
  }
  deriving (Eq, Ord, Show)

instance Pretty AddressedBinary where
  pretty AddressedBinary{..} = vsep
    [ "Sequence:   " <+> pretty sequenceNumber
    , "Destination:" <+> pretty destination
    , "Retransmit: " <+> pretty retransmit
    , "Payload:    " <+> align (pretty payload)
    ]

-- | Binary message, broadcast
--
-- Up to 968 bits after the header, application id included.
newtype BroadcastBinary = BroadcastBinary
  { payload :: BinaryData
  }
  deriving (Eq, Ord, Show)

instance Pretty BroadcastBinary where
  pretty BroadcastBinary{..} = vsep
    [ "Payload:" <+> align (pretty payload)
    ]

-- | Single slot binary message
--
-- Up to 168 bits.
data SingleSlotBinary = SingleSlotBinary
  { destination :: Maybe MMSI
    -- ^ Present when the destination indicator is set
  , payload     :: BinaryPayload
  }
  deriving (Eq, Ord, Show)

instance Pretty SingleSlotBinary where
  pretty SingleSlotBinary{..} = vsep $ mconcat
    [ [ "Destination:" <+> pretty v | Just v <- [destination] ]
    , [ "Payload:    " <+> align (pretty payload)
      ]
    ]

-- | Multiple slot binary message with communication state
--
-- Up to 1064 bits.
data MultiSlotBinary = MultiSlotBinary
  { destination :: Maybe MMSI
    -- ^ Present when the destination indicator is set
  , payload     :: BinaryPayload
  , commState   :: CommState
  }
  deriving (Eq, Ord, Show)

instance Pretty MultiSlotBinary where
  pretty MultiSlotBinary{..} = vsep $ mconcat
    [ [ "Destination:" <+> pretty v | Just v <- [destination] ]
    , [ "Payload:    " <+> align (pretty payload)
      , "Comm State: " <+> align (pretty commState)
      ]
    ]

-- | Read a binary broadcast message
--
-- Message 8, after the common header.
getBroadcastBinary :: Get BroadcastBinary
getBroadcastBinary = skip 2 *> (BroadcastBinary <$> getBinaryData)

-- | Read an addressed binary message
--
-- Message 6, after the common header.
getAddressedBinary :: Get AddressedBinary
getAddressedBinary = do
  sequenceNum <- unsigned 2
  dest        <- getMMSI
  again       <- bool
  skip 1
  body        <- getBinaryData
  pure $ AddressedBinary
    { sequenceNumber = fromIntegral sequenceNum
    , destination    = dest
    , retransmit     = again
    , payload        = body
    }

-- | Read a single slot binary message
--
-- Message 25, after the common header.
getSingleSlotBinary :: Get SingleSlotBinary
getSingleSlotBinary = do
  (dest, body) <- getSlotPayload 0
  pure $ SingleSlotBinary
    { destination = dest
    , payload     = body
    }

-- | Read a multiple slot binary message
--
-- Message 26, after the common header.
-- The data runs up to the 20 bits of communication state at the end.
getMultiSlotBinary :: Get MultiSlotBinary
getMultiSlotBinary = do
  (dest, body) <- getSlotPayload 20
  cs           <- getCommStateSelected
  pure $ MultiSlotBinary
    { destination = dest
    , payload     = body
    , commState   = cs
    }

-- | Read the flags, the optional destination and the payload of Messages 25 and 26
--
-- Takes the number of bits at the end that do not belong to the payload.
getSlotPayload :: Int -> Get (Maybe MMSI, BinaryPayload)
getSlotPayload trailer = do
  addressed  <- bool
  structured <- bool
  dest       <- if addressed then Just <$> getMMSI <* skip 2 else pure Nothing
  body       <- if structured then Structured <$> getAppData trailer else Unstructured <$> getUntil trailer
  pure (dest, body)

-- | Read the application id and the data after it
--
-- Takes the number of bits at the end to leave unread.
getAppData :: Int -> Get BinaryData
getAppData trailer = do
  app  <- getApplicationId
  body <- getUntil trailer
  pure $ BinaryData
    { appId   = app
    , binData = body
    }

-- | Read the application id and everything after it
getBinaryData :: Get BinaryData
getBinaryData = getAppData 0

-- | Read the designated area code and function identifier
--
-- 16 bits.
getApplicationId :: Get ApplicationId
getApplicationId = do
  dac <- unsigned 10
  fi  <- unsigned 6
  pure $ ApplicationId
    { appDAC = fromIntegral dac
    , appFI  = fromIntegral fi
    }

-- | Read the bits that are left, except for a number at the end
getUntil :: Int -> Get BitString
getUntil trailer = remaining >>= \left -> bits $ max 0 $ left - trailer
