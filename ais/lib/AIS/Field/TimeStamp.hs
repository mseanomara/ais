-- | The time stamp field of position reports
module AIS.Field.TimeStamp where

import AIS.Bits
import Data.Functor
import Data.Word
import Prettyprinter

-- | Time stamp field
--
-- 6 bits.
data TimeStamp
  = TimeSecond Word8  -- ^ UTC seconds, 0..59
  | TimeNotAvailable  -- ^ 60 (default)
  | TimeManualInput   -- ^ 61
  | TimeDeadReckoning -- ^ 62
  | TimeInoperative   -- ^ 63
  deriving (Eq, Ord, Show)

instance Pretty TimeStamp where
  pretty = \case
    TimeSecond s      -> pretty s <+> "s"
    TimeNotAvailable  -> "not available"
    TimeManualInput   -> "manual input"
    TimeDeadReckoning -> "dead reckoning"
    TimeInoperative   -> "inoperative"

-- | Read a time stamp
--
-- 6 bits.
getTimeStamp :: Get TimeStamp
getTimeStamp =
  unsigned 6 <&> \case
    60 -> TimeNotAvailable
    61 -> TimeManualInput
    62 -> TimeDeadReckoning
    63 -> TimeInoperative
    s  -> TimeSecond $ fromIntegral s
