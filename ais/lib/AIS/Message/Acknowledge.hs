-- | Acknowledgements
--
-- Messages 7 and 13.
module AIS.Message.Acknowledge where

import AIS.Bits
import AIS.Field.MMSI
import Data.Word
import Prettyprinter

-- | Which type of 'Acknowledge' this is
data AckKind
  = BinaryAck -- ^ Message 7
  | SafetyAck -- ^ Message 13
  deriving (Eq, Ord, Show)

instance Pretty AckKind where
  pretty = \case
    BinaryAck -> "binary"
    SafetyAck -> "safety"

-- | One acknowledged message
--
-- 32 bits.
data Ack = Ack
  { destination    :: MMSI  -- ^ 30 bits
  , sequenceNumber :: Word8 -- ^ 2 bits
  }
  deriving (Eq, Ord, Show)

instance Pretty Ack where
  pretty Ack{..} = vsep
    [ "Destination:" <+> pretty destination
    , "Sequence:   " <+> pretty sequenceNumber
    ]

-- | Binary acknowledge or safety related acknowledge
--
-- 72 to 168 bits, one to four acknowledgements.
data Acknowledge = Acknowledge
  { kind :: AckKind
  , acks :: [Ack]
  }
  deriving (Eq, Ord, Show)

instance Pretty Acknowledge where
  pretty Acknowledge{..} = vsep
    [ "Kind:" <+> pretty kind
    , "Acks:" <+> align (vsep (map pretty acks))
    ]

-- | Read an acknowledgement
--
-- Messages 7 and 13, after the common header.
-- One to four acknowledgements follow the spare bits.
getAcknowledge :: AckKind -> Get Acknowledge
getAcknowledge k = do
  skip 2
  list_ <- getAcks
  pure $ Acknowledge
    { kind = k
    , acks = list_
    }

-- | Read acknowledgements until the message ends
--
-- Fewer than 32 bits left are padding.
getAcks :: Get [Ack]
getAcks = remaining >>= \left ->
  if left >= 32
    then (:) <$> getAck <*> getAcks
    else pure []

-- | Read one acknowledgement
--
-- 32 bits.
getAck :: Get Ack
getAck = do
  dest <- getMMSI
  num  <- unsigned 2
  pure $ Ack
    { destination    = dest
    , sequenceNumber = fromIntegral num
    }
