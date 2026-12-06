-- | Base station reports
--
-- Messages 4 and 11.
module AIS.Message.BaseStation where

import AIS.Bits
import AIS.Field.CommState
import AIS.Field.EPFD
import AIS.Field.LatLon
import Geo.LatLon
import Data.Word
import Prettyprinter

-- | UTC with each field optionally not available
data PartialUTC = PartialUTC
  { year   :: Maybe Word16 -- ^ 14 bits, 1..9999, 0 = n/a
  , month  :: Maybe Word8  -- ^ 4 bits, 1..12, 0 = n/a
  , day    :: Maybe Word8  -- ^ 5 bits, 1..31, 0 = n/a
  , hour   :: Maybe Word8  -- ^ 5 bits, 0..23, 24 = n/a
  , minute :: Maybe Word8  -- ^ 6 bits, 0..59, 60 = n/a
  , second :: Maybe Word8  -- ^ 6 bits, 0..59, 60 = n/a
  }
  deriving (Eq, Ord, Show)

instance Pretty PartialUTC where
  pretty PartialUTC{..} = vsep $ mconcat
    [ [ "Year:  " <+> pretty v | Just v <- [year] ]
    , [ "Month: " <+> pretty v | Just v <- [month] ]
    , [ "Day:   " <+> pretty v | Just v <- [day] ]
    , [ "Hour:  " <+> pretty v | Just v <- [hour] ]
    , [ "Minute:" <+> pretty v | Just v <- [minute] ]
    , [ "Second:" <+> pretty v | Just v <- [second] ]
    ]

-- | Base station report or UTC/date response
--
-- 168 bits.
data BaseStationReport = BaseStationReport
  { isUTCResponse      :: Bool
    -- ^ 'True' = Message 11, 'False' = Message 4
  , utc                :: PartialUTC
  , highAccuracy       :: Bool
  , position           :: Maybe LatLon
  , epfd               :: EPFDType
  , longRangeBroadcast :: Bool
    -- ^ Transmission control for AIS satellite broadcast, 1 bit
  , raim               :: Bool
  , commState          :: CommState
  }
  deriving (Eq, Ord, Show)

instance Pretty BaseStationReport where
  pretty BaseStationReport{..} = vsep $ mconcat
    [ [ "UTC Response:        " <+> pretty isUTCResponse
      , "UTC:                 " <+> align (pretty utc)
      , "High Accuracy:       " <+> pretty highAccuracy
      ]
    , [ "Position:            " <+> align (pretty v) | Just v <- [position] ]
    , [ "EPFD:                " <+> pretty epfd
      , "Long Range Broadcast:" <+> pretty longRangeBroadcast
      , "RAIM:                " <+> pretty raim
      , "Comm State:          " <+> align (pretty commState)
      ]
    ]

-- | Read a base station report
--
-- Messages 4 and 11, after the common header.
-- They have the same layout, and the flag says which of the two it is.
getBaseStationReport :: Bool -> Get BaseStationReport
getBaseStationReport response = do
  time     <- getPartialUTC
  accurate <- bool
  pos      <- getLatLon
  ep       <- getEPFD
  longRange <- bool
  skip 9
  raimFlag <- bool
  cs       <- getCommState
  pure $ BaseStationReport
    { isUTCResponse      = response
    , utc                = time
    , highAccuracy       = accurate
    , position           = pos
    , epfd               = ep
    , longRangeBroadcast = longRange
    , raim               = raimFlag
    , commState          = cs
    }

-- | Read the UTC date and time of a base station
--
-- 40 bits.
-- Each field has its own not-available value.
getPartialUTC :: Get PartialUTC
getPartialUTC = do
  yr  <- unsigned 14
  mo  <- unsigned 4
  dy  <- unsigned 5
  hr  <- unsigned 5
  mn  <- unsigned 6
  sc  <- unsigned 6
  pure $ PartialUTC
    { year   = valid 0 yr
    , month  = valid 0 mo
    , day    = valid 0 dy
    , hour   = valid 24 hr
    , minute = valid 60 mn
    , second = valid 60 sc
    }
 where
  valid :: Integral a => Word64 -> Word64 -> Maybe a
  valid na v
    | v == na   = Nothing
    | otherwise = Just $ fromIntegral v
