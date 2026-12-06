-- | Maritime Mobile Service Identity
module AIS.Field.MMSI where

import AIS.Bits
import Data.Word
import Prettyprinter

-- | Maritime Mobile Service Identity
--
-- 30 bits.
newtype MMSI = MMSI {unMMSI :: Word32}
  deriving (Eq, Ord, Show)

instance Pretty MMSI where
  pretty x = pretty x.unMMSI

-- | Read an MMSI
--
-- 30 bits.
getMMSI :: Get MMSI
getMMSI = MMSI . fromIntegral <$> unsigned 30
