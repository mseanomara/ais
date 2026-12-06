-- | The communication state of the TDMA schemes
module AIS.Field.CommState where

import AIS.Bits
import Data.Functor
import Data.Word
import Prettyprinter

-- | Communication state
--
-- 19 bits.
--
-- Whether it is SOTDMA or ITDMA depends on the message type and,
-- for Messages 9, 18, and 26, on the selector flag.
-- Because of the dynamic semantic meaning, the raw value is kept
-- and interpreted lazily by a later layer.
data CommState = CommState
  { commSelector :: Maybe Bool
    -- ^ Communication state selector flag where the message has one:
    -- 'False' = SOTDMA.
    -- 'True' = ITDMA.
    -- 'Nothing' when absent.

  , commRaw      :: Word32 -- ^ 19 bits
  }
  deriving (Eq, Ord, Show)

instance Pretty CommState where
  pretty CommState{..} = vsep $ mconcat
    [ [ "Selector:" <+> pretty v | Just v <- [commSelector] ]
    , [ "Raw:     " <+> pretty commRaw
      ]
    ]

-- | Read a communication state that has no selector flag
--
-- 19 bits.
getCommState :: Get CommState
getCommState =
  unsigned 19 <&> \raw -> CommState
    { commSelector = Nothing
    , commRaw      = fromIntegral raw
    }

-- | Read the communication state of a message with a selector flag
--
-- 20 bits: the first selects SOTDMA or ITDMA, the other 19 are the state.
getCommStateSelected :: Get CommState
getCommStateSelected = do
  selector <- bool
  raw      <- unsigned 19
  pure $ CommState
    { commSelector = Just selector
    , commRaw      = fromIntegral raw
    }
