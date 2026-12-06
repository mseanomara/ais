-- | Safety related messages
--
-- Messages 12 and 14.
module AIS.Message.Safety where

import AIS.Bits
import AIS.Field.MMSI
import Data.Text (Text)
import Data.Word
import Prettyprinter

-- | Safety related message, addressed
--
-- Up to 936 bits of text, 6-bit characters.
data AddressedSafety = AddressedSafety
  { sequenceNumber :: Word8 -- ^ 2 bits
  , destination    :: MMSI  -- ^ 30 bits
  , retransmit     :: Bool  -- ^ 1 bit
  , text           :: Text
  }
  deriving (Eq, Ord, Show)

instance Pretty AddressedSafety where
  pretty AddressedSafety{..} = vsep
    [ "Sequence:   " <+> pretty sequenceNumber
    , "Destination:" <+> pretty destination
    , "Retransmit: " <+> pretty retransmit
    , "Text:       " <+> pretty text
    ]

-- | Safety related message, broadcast
--
-- Up to 968 bits of text, 6-bit characters.
newtype SafetyBroadcast = SafetyBroadcast
  { text :: Text
  }
  deriving (Eq, Ord, Show)

instance Pretty SafetyBroadcast where
  pretty SafetyBroadcast{..} = vsep
    [ "Text:" <+> pretty text
    ]

-- | Read an addressed safety related message
--
-- Message 12, after the common header.
getAddressedSafety :: Get AddressedSafety
getAddressedSafety = do
  sequenceNum <- unsigned 2
  dest        <- getMMSI
  again       <- bool
  skip 1
  message     <- getText
  pure $ AddressedSafety
    { sequenceNumber = fromIntegral sequenceNum
    , destination    = dest
    , retransmit     = again
    , text           = message
    }

-- | Read a safety related broadcast message
--
-- Message 14, after the common header.
getSafetyBroadcast :: Get SafetyBroadcast
getSafetyBroadcast = do
  skip 2
  message <- getText
  pure $ SafetyBroadcast
    { text = message
    }

-- | Read the text that is left
--
-- Whole six bit characters. Padding at the end reads as @\@@ and is dropped.
getText :: Get Text
getText = remaining >>= \left -> text6 $ left `div` 6
