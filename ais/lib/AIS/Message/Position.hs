-- | Position reports
--
-- Messages 1, 2, 3 (Class A), 9 (SAR aircraft), 18 and 19 (Class B) and
-- 27 (long range).
module AIS.Message.Position where

import AIS.Bits
import AIS.Field.CommState
import AIS.Field.Dimensions
import AIS.Field.EPFD
import AIS.Field.LatLon
import Geo.LatLon
import AIS.Field.ShipType
import AIS.Field.TimeStamp
import AIS.Pretty
import Data.Functor
import Data.Text (Text)
import Data.Word
import Prettyprinter

-- | Navigational status
--
-- 4 bits.
data NavStatus
  = UnderWayUsingEngine       -- ^ 0
  | AtAnchor                  -- ^ 1
  | NotUnderCommand           -- ^ 2
  | RestrictedManoeuvrability -- ^ 3
  | ConstrainedByDraught      -- ^ 4
  | Moored                    -- ^ 5
  | Aground                   -- ^ 6
  | EngagedInFishing          -- ^ 7
  | UnderWaySailing           -- ^ 8
  | RegionalTowing Word8      -- ^ 11 or 12 (regional use)
  | AISSARTActive             -- ^ 14, AIS-SART / MOB-AIS / EPIRB-AIS
  | NavStatusUndefined        -- ^ 15 (default)
  | NavStatusReserved Word8   -- ^ 9, 10, 13
  deriving (Eq, Ord, Show)

instance Pretty NavStatus where
  pretty = \case
    UnderWayUsingEngine       -> "under way using engine"
    AtAnchor                  -> "at anchor"
    NotUnderCommand           -> "not under command"
    RestrictedManoeuvrability -> "restricted manoeuvrability"
    ConstrainedByDraught      -> "constrained by draught"
    Moored                    -> "moored"
    Aground                   -> "aground"
    EngagedInFishing          -> "engaged in fishing"
    UnderWaySailing           -> "under way sailing"
    RegionalTowing n          -> "regional use" <+> pretty n
    AISSARTActive             -> "AIS-SART active"
    NavStatusUndefined        -> "undefined"
    NavStatusReserved n       -> "reserved" <+> pretty n

-- | Rate of turn
--
-- 8 bits signed.
data RateOfTurn
  = Turning Double
    -- ^ Degrees per minute, positive = right.
    -- Derived from @ROT_AIS = 4.733 * sqrt(ROT_sensor)@,
    -- so range is about +/-708.
  | TurningRightFast -- ^ +127, more than 5 degrees per 30 s, no turn indicator
  | TurningLeftFast  -- ^ -127, more than 5 degrees per 30 s, no turn indicator
  deriving (Eq, Ord, Show)

instance Pretty RateOfTurn where
  pretty = \case
    Turning d        -> fixed 1 d <+> "°/min"
    TurningRightFast -> "right, over 5° per 30 s"
    TurningLeftFast  -> "left, over 5° per 30 s"

-- | Special manoeuvre indicator
--
-- 2 bits.
data ManoeuvreIndicator
  = ManoeuvreNotAvailable -- ^ 0 (default)
  | ManoeuvreNotEngaged   -- ^ 1
  | ManoeuvreEngaged      -- ^ 2
  | ManoeuvreReserved     -- ^ 3
  deriving (Eq, Ord, Show)

instance Pretty ManoeuvreIndicator where
  pretty = \case
    ManoeuvreNotAvailable -> "not available"
    ManoeuvreNotEngaged   -> "not engaged"
    ManoeuvreEngaged      -> "engaged"
    ManoeuvreReserved     -> "reserved"

-- | Altitude sensor type
--
-- 1 bit.
data AltitudeSensor
  = AltitudeGNSS      -- ^ 0
  | AltitudeBarometric -- ^ 1
  deriving (Eq, Ord, Show)

instance Pretty AltitudeSensor where
  pretty = \case
    AltitudeGNSS       -> "GNSS"
    AltitudeBarometric -> "barometric"

-- | Which type of 'ClassAPosition' this is
data PositionReportKind
  = ScheduledReport         -- ^ Message 1
  | AssignedScheduledReport -- ^ Message 2
  | InterrogationResponse   -- ^ Message 3
  deriving (Eq, Ord, Show)

instance Pretty PositionReportKind where
  pretty = \case
    ScheduledReport         -> "scheduled"
    AssignedScheduledReport -> "assigned, scheduled"
    InterrogationResponse   -> "interrogation response"

-- | Class A position report
--
-- 168 bits.
data ClassAPosition = ClassAPosition
  { kind          :: PositionReportKind
  , navStatus     :: NavStatus
  , rateOfTurn    :: Maybe RateOfTurn
    -- ^ -128 = 'Nothing'
  , sog           :: Maybe Double
    -- ^ knots, 10 bits, 0.1 kn steps, 102.2 = or more
  , highAccuracy  :: Bool
    -- ^ 'True' = <= 10m accuracy
  , position      :: Maybe LatLon
    -- ^ 'Nothing' if either is n/a
  , cog           :: Maybe Double
    -- ^ degrees, 12 bits, 0.1 steps
  , heading       :: Maybe Word16
    -- ^ degrees true, 9 bits, 511 = n/a
  , timestamp     :: TimeStamp
  , manoeuvre     :: ManoeuvreIndicator
  , transmitPower :: Bool
  , raim          :: Bool
  , commState     :: CommState
    -- ^ SOTDMA for 1 and 2, ITDMA for 3
  }
  deriving (Eq, Ord, Show)

instance Pretty ClassAPosition where
  pretty ClassAPosition{..} = vsep $ mconcat
    [ [ "Kind:          " <+> pretty kind
      , "Nav Status:    " <+> pretty navStatus
      ]
    , [ "Rate of Turn:  " <+> pretty v | Just v <- [rateOfTurn] ]
    , [ "SOG:           " <+> fixed 1 v <+> "kn" | Just v <- [sog] ]
    , [ "High Accuracy: " <+> pretty highAccuracy
      ]
    , [ "Position:      " <+> align (pretty v) | Just v <- [position] ]
    , [ "COG:           " <+> fixed 1 v <+> "°" | Just v <- [cog] ]
    , [ "Heading:       " <+> pretty v <+> "°" | Just v <- [heading] ]
    , [ "Timestamp:     " <+> pretty timestamp
      , "Manoeuvre:     " <+> pretty manoeuvre
      , "Transmit Power:" <+> pretty transmitPower
      , "RAIM:          " <+> pretty raim
      , "Comm State:    " <+> align (pretty commState)
      ]
    ]

-- | Standard SAR aircraft position report
--
-- 168 bits.
data SARAircraftPosition = SARAircraftPosition
  { altitude       :: Maybe Word16
    -- ^ metres, 12 bits, 4095 = n/a, 4094 = or more
  , sog            :: Maybe Word16
    -- ^ whole knots, 10 bits, 1023 = n/a, 1022 = or more
  , highAccuracy   :: Bool
  , position       :: Maybe LatLon
  , cog            :: Maybe Double
    -- ^ degrees, 12 bits, 0.1 steps
  , timestamp      :: TimeStamp
  , altitudeSensor :: AltitudeSensor
  , dteAvailable   :: Bool
    -- ^ The wire bit is inverted: 0 = available
  , assignedMode   :: Bool
  , raim           :: Bool
  , commState      :: CommState
    -- ^ Selector flag and 19 bits
  }
  deriving (Eq, Ord, Show)

instance Pretty SARAircraftPosition where
  pretty SARAircraftPosition{..} = vsep $ mconcat
    [ [ "Altitude:       " <+> pretty v <+> "m" | Just v <- [altitude] ]
    , [ "SOG:            " <+> pretty v <+> "kn" | Just v <- [sog] ]
    , [ "High Accuracy:  " <+> pretty highAccuracy
      ]
    , [ "Position:       " <+> align (pretty v) | Just v <- [position] ]
    , [ "COG:            " <+> fixed 1 v <+> "°" | Just v <- [cog] ]
    , [ "Timestamp:      " <+> pretty timestamp
      , "Altitude Sensor:" <+> pretty altitudeSensor
      , "DTE Available:  " <+> pretty dteAvailable
      , "Assigned Mode:  " <+> pretty assignedMode
      , "RAIM:           " <+> pretty raim
      , "Comm State:     " <+> align (pretty commState)
      ]
    ]

-- | Class B equipment flags
data ClassBFlags = ClassBFlags
  { carrierSense  :: Bool -- ^ 'False' = SOTDMA unit, 'True' = carrier sense unit
  , hasDisplay    :: Bool
  , hasDSC        :: Bool
  , wholeBand     :: Bool -- ^ Can use the whole marine band
  , acceptsMsg22  :: Bool
  , assignedMode  :: Bool -- ^ 'False' = autonomous, 'True' = assigned
  }
  deriving (Eq, Ord, Show)

instance Pretty ClassBFlags where
  pretty ClassBFlags{..} = vsep
    [ "Carrier Sense: " <+> pretty carrierSense
    , "Has Display:   " <+> pretty hasDisplay
    , "Has DSC:       " <+> pretty hasDSC
    , "Whole Band:    " <+> pretty wholeBand
    , "Accepts Msg 22:" <+> pretty acceptsMsg22
    , "Assigned Mode: " <+> pretty assignedMode
    ]

-- | Standard Class B equipment position report
--
-- 168 bits.
data ClassBPosition = ClassBPosition
  { sog           :: Maybe Double
    -- ^ knots, 10 bits, 0.1 kn steps, 102.2 = or more
  , highAccuracy  :: Bool
  , position      :: Maybe LatLon
  , cog           :: Maybe Double
    -- ^ degrees, 12 bits, 0.1 steps
  , heading       :: Maybe Word16
    -- ^ degrees true, 9 bits, 511 = n/a
  , timestamp     :: TimeStamp
  , transmitPower :: Bool
    -- ^ 'False' = high, 'True' = low, new in M.1371-6
  , flags         :: ClassBFlags
  , raim          :: Bool
  , commState     :: CommState
    -- ^ Selector flag and 19 bits
  }
  deriving (Eq, Ord, Show)

instance Pretty ClassBPosition where
  pretty ClassBPosition{..} = vsep $ mconcat
    [ [ "SOG:           " <+> fixed 1 v <+> "kn" | Just v <- [sog] ]
    , [ "High Accuracy: " <+> pretty highAccuracy
      ]
    , [ "Position:      " <+> align (pretty v) | Just v <- [position] ]
    , [ "COG:           " <+> fixed 1 v <+> "°" | Just v <- [cog] ]
    , [ "Heading:       " <+> pretty v <+> "°" | Just v <- [heading] ]
    , [ "Timestamp:     " <+> pretty timestamp
      , "Transmit Power:" <+> pretty transmitPower
      , "Flags:         " <+> align (pretty flags)
      , "RAIM:          " <+> pretty raim
      , "Comm State:    " <+> align (pretty commState)
      ]
    ]

-- | Extended Class B equipment position report
--
-- 312 bits, two slots.
-- Marked as no longer required in M.1371-6, but still seen on the air.
data ClassBExtended = ClassBExtended
  { sog          :: Maybe Double
  , highAccuracy :: Bool
  , position     :: Maybe LatLon
  , cog          :: Maybe Double
  , heading      :: Maybe Word16
  , timestamp    :: TimeStamp
  , name         :: Text
    -- ^ 120 bits, 20 six-bit characters
  , shipType     :: ShipType
  , dimensions   :: Dimensions
  , epfd         :: EPFDType
  , raim         :: Bool
  , dteAvailable :: Bool
    -- ^ The wire bit is inverted: 0 = available
  , assignedMode :: Bool
  }
  deriving (Eq, Ord, Show)

instance Pretty ClassBExtended where
  pretty ClassBExtended{..} = vsep $ mconcat
    [ [ "SOG:          " <+> fixed 1 v <+> "kn" | Just v <- [sog] ]
    , [ "High Accuracy:" <+> pretty highAccuracy
      ]
    , [ "Position:     " <+> align (pretty v) | Just v <- [position] ]
    , [ "COG:          " <+> fixed 1 v <+> "°" | Just v <- [cog] ]
    , [ "Heading:      " <+> pretty v <+> "°" | Just v <- [heading] ]
    , [ "Timestamp:    " <+> pretty timestamp
      , "Name:         " <+> pretty name
      , "Ship Type:    " <+> pretty shipType
      , "Dimensions:   " <+> align (pretty dimensions)
      , "EPFD:         " <+> pretty epfd
      , "RAIM:         " <+> pretty raim
      , "DTE Available:" <+> pretty dteAvailable
      , "Assigned Mode:" <+> pretty assignedMode
      ]
    ]

-- | Position report for long range applications
--
-- 96 bits.
data LongRangePosition = LongRangePosition
  { highAccuracy  :: Bool
  , raim          :: Bool
  , navStatus     :: NavStatus
  , position      :: Maybe LatLon
    -- ^ 18 + 17 bits, 1/10 minute resolution
  , sog           :: Maybe Word8
    -- ^ whole knots, 6 bits, 63 = n/a
  , cog           :: Maybe Word16
    -- ^ whole degrees, 9 bits, 511 = n/a
  , latencyOver5s :: Bool
    -- ^ 'False' = position is less than 5 s old
  }
  deriving (Eq, Ord, Show)

instance Pretty LongRangePosition where
  pretty LongRangePosition{..} = vsep $ mconcat
    [ [ "High Accuracy:   " <+> pretty highAccuracy
      , "RAIM:            " <+> pretty raim
      , "Nav Status:      " <+> pretty navStatus
      ]
    , [ "Position:        " <+> align (pretty v) | Just v <- [position] ]
    , [ "SOG:             " <+> pretty v <+> "kn" | Just v <- [sog] ]
    , [ "COG:             " <+> pretty v <+> "°" | Just v <- [cog] ]
    , [ "Latency Over 5 s:" <+> pretty latencyOver5s
      ]
    ]

getClassAPosition :: PositionReportKind -> Get ClassAPosition
getClassAPosition k = do
  nav      <- getNavStatus
  rot      <- getRateOfTurn
  speed    <- getSpeed
  accurate <- bool
  pos      <- getLatLon
  course   <- getCourse
  hdg      <- getHeading
  ts       <- getTimeStamp
  man      <- getManoeuvre
  skip 2
  power    <- bool
  raimFlag <- bool
  cs       <- getCommState
  pure $ ClassAPosition
    { kind          = k
    , navStatus     = nav
    , rateOfTurn    = rot
    , sog           = speed
    , highAccuracy  = accurate
    , position      = pos
    , cog           = course
    , heading       = hdg
    , timestamp     = ts
    , manoeuvre     = man
    , transmitPower = power
    , raim          = raimFlag
    , commState     = cs
    }

getNavStatus :: Get NavStatus
getNavStatus =
  unsigned 4 <&> \case
    0  -> UnderWayUsingEngine
    1  -> AtAnchor
    2  -> NotUnderCommand
    3  -> RestrictedManoeuvrability
    4  -> ConstrainedByDraught
    5  -> Moored
    6  -> Aground
    7  -> EngagedInFishing
    8  -> UnderWaySailing
    11 -> RegionalTowing 11
    12 -> RegionalTowing 12
    14 -> AISSARTActive
    15 -> NavStatusUndefined
    n  -> NavStatusReserved $ fromIntegral n

-- | Rate of turn, 8 bits signed
--
-- The wire value is @4.733 * sqrt(rate)@, so it is squared back here.
getRateOfTurn :: Get (Maybe RateOfTurn)
getRateOfTurn =
  signed 8 <&> \case
    -128 -> Nothing
    127  -> Just TurningRightFast
    -127 -> Just TurningLeftFast
    v    -> Just $ Turning $ signum d * square (abs d / 4.733)
     where
      d = fromIntegral @_ @Double v
      square x = x * x

-- | Speed over ground, 10 bits, 0.1 knot steps
getSpeed :: Get (Maybe Double)
getSpeed =
  unsigned 10 <&> \v ->
    if v == 1023 then Nothing else Just $ fromIntegral v / 10

-- | Course over ground, 12 bits, 0.1 degree steps
getCourse :: Get (Maybe Double)
getCourse =
  unsigned 12 <&> \v ->
    if v >= 3600 then Nothing else Just $ fromIntegral v / 10

-- | True heading, 9 bits
getHeading :: Get (Maybe Word16)
getHeading =
  unsigned 9 <&> \v ->
    if v > 359 then Nothing else Just $ fromIntegral v

getManoeuvre :: Get ManoeuvreIndicator
getManoeuvre =
  unsigned 2 <&> \case
    1 -> ManoeuvreNotEngaged
    2 -> ManoeuvreEngaged
    3 -> ManoeuvreReserved
    _ -> ManoeuvreNotAvailable

-- | Read a SAR aircraft position report
--
-- Message 9, after the common header.
getSARAircraftPosition :: Get SARAircraftPosition
getSARAircraftPosition = do
  alt      <- unsigned 12
  speed    <- unsigned 10
  accurate <- bool
  pos      <- getLatLon
  course   <- getCourse
  ts       <- getTimeStamp
  sensor   <- bool
  skip 7
  dte      <- bool
  skip 3
  assigned <- bool
  raimFlag <- bool
  cs       <- getCommStateSelected
  pure $ SARAircraftPosition
    { altitude       = if alt == 4095 then Nothing else Just $ fromIntegral alt
    , sog            = if speed == 1023 then Nothing else Just $ fromIntegral speed
    , highAccuracy   = accurate
    , position       = pos
    , cog            = course
    , timestamp      = ts
    , altitudeSensor = if sensor then AltitudeBarometric else AltitudeGNSS
    , dteAvailable   = not dte
    , assignedMode   = assigned
    , raim           = raimFlag
    , commState      = cs
    }

-- | Read a standard Class B position report
--
-- Message 18, after the common header.
getClassBPosition :: Get ClassBPosition
getClassBPosition = do
  skip 8
  speed    <- getSpeed
  accurate <- bool
  pos      <- getLatLon
  course   <- getCourse
  hdg      <- getHeading
  ts       <- getTimeStamp
  power    <- bool
  skip 1
  fl       <- getClassBFlags
  raimFlag <- bool
  cs       <- getCommStateSelected
  pure $ ClassBPosition
    { sog           = speed
    , highAccuracy  = accurate
    , position      = pos
    , cog           = course
    , heading       = hdg
    , timestamp     = ts
    , transmitPower = power
    , flags         = fl
    , raim          = raimFlag
    , commState     = cs
    }

-- | Read the Class B equipment flags
--
-- Message 18 bits 141 to 146: carrier sense unit, display, DSC, band, message 22, assigned mode.
getClassBFlags :: Get ClassBFlags
getClassBFlags = do
  carrier  <- bool
  display  <- bool
  dsc      <- bool
  band     <- bool
  msg22    <- bool
  assigned <- bool
  pure $ ClassBFlags
    { carrierSense = carrier
    , hasDisplay   = display
    , hasDSC       = dsc
    , wholeBand    = band
    , acceptsMsg22 = msg22
    , assignedMode = assigned
    }

-- | Read an extended Class B position report
--
-- Message 19, after the common header.
getClassBExtended :: Get ClassBExtended
getClassBExtended = do
  skip 8
  speed    <- getSpeed
  accurate <- bool
  pos      <- getLatLon
  course   <- getCourse
  hdg      <- getHeading
  ts       <- getTimeStamp
  skip 4
  nm       <- text6 20
  ship     <- getShipType
  dims     <- getDimensions
  ep       <- getEPFD
  raimFlag <- bool
  dte      <- bool
  assigned <- bool
  pure $ ClassBExtended
    { sog          = speed
    , highAccuracy = accurate
    , position     = pos
    , cog          = course
    , heading      = hdg
    , timestamp    = ts
    , name         = nm
    , shipType     = ship
    , dimensions   = dims
    , epfd         = ep
    , raim         = raimFlag
    , dteAvailable = not dte
    , assignedMode = assigned
    }

-- | Read a long range position report
--
-- Message 27, after the common header.
getLongRangePosition :: Get LongRangePosition
getLongRangePosition = do
  accurate <- bool
  raimFlag <- bool
  nav      <- getNavStatus
  pos      <- getLatLonLongRange
  speed    <- unsigned 6
  course   <- unsigned 9
  latent   <- bool
  pure $ LongRangePosition
    { highAccuracy  = accurate
    , raim          = raimFlag
    , navStatus     = nav
    , position      = pos
    , sog           = if speed == 63 then Nothing else Just $ fromIntegral speed
    , cog           = if course == 511 then Nothing else Just $ fromIntegral course
    , latencyOver5s = latent
    }
