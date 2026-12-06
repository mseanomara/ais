-- | Reference point dimensions
module AIS.Field.Dimensions where

import AIS.Bits
import Data.Word
import Prettyprinter

-- | Reference point dimensions
--
-- 30 bits.
-- All in metres.
-- Zero means unknown.
data Dimensions = Dimensions
  { dimToBow       :: Word16 -- ^ A, 0..511
  , dimToStern     :: Word16 -- ^ B, 0..511
  , dimToPort      :: Word8  -- ^ C, 0..63
  , dimToStarboard :: Word8  -- ^ D, 0..63
  }
  deriving (Eq, Ord, Show)

instance Pretty Dimensions where
  pretty Dimensions{..} = vsep
    [ "To Bow:      " <+> pretty dimToBow <+> "m"
    , "To Stern:    " <+> pretty dimToStern <+> "m"
    , "To Port:     " <+> pretty dimToPort <+> "m"
    , "To Starboard:" <+> pretty dimToStarboard <+> "m"
    ]

-- | Read the dimensions
--
-- 30 bits.
getDimensions :: Get Dimensions
getDimensions = do
  a <- unsigned 9
  b <- unsigned 9
  c <- unsigned 6
  d <- unsigned 6
  pure $ Dimensions
    { dimToBow       = fromIntegral a
    , dimToStern     = fromIntegral b
    , dimToPort      = fromIntegral c
    , dimToStarboard = fromIntegral d
    }
