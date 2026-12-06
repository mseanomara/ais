-- | Inquiries and commands of the data link
--
-- Messages 10, 15, 16, 20, 22 and 23.
module AIS.Message.Management where

import AIS.Bits
import AIS.Field.LatLon
import Geo.LatLon
import AIS.Field.MMSI
import AIS.Field.ShipType
import Data.Word
import Prettyprinter

-- | UTC and date inquiry
--
-- 72 bits.
newtype UTCInquiry = UTCInquiry
  { destination :: MMSI
  }
  deriving (Eq, Ord, Show)

instance Pretty UTCInquiry where
  pretty UTCInquiry{..} = vsep
    [ "Destination:" <+> pretty destination
    ]

-- | Request for a message type
data SlotRequest = SlotRequest
  { messageId  :: Word8
    -- ^ 6 bits
  , slotOffset :: Word16
    -- ^ 12 bits, 0 = no response slot requested
  }
  deriving (Eq, Ord, Show)

instance Pretty SlotRequest where
  pretty SlotRequest{..} = vsep
    [ "Message ID: " <+> pretty messageId
    , "Slot Offset:" <+> pretty slotOffset
    ]

-- | One interrogated station with its requested messages
data InterrogationTarget = InterrogationTarget
  { destination :: MMSI
  , requests    :: [SlotRequest]
    -- ^ One or two for the first target, one for the second.
  }
  deriving (Eq, Ord, Show)

instance Pretty InterrogationTarget where
  pretty InterrogationTarget{..} = vsep
    [ "Destination:" <+> pretty destination
    , "Requests:   " <+> align (vsep (map pretty requests))
    ]

-- | Interrogation
--
-- 88 to 160 bits.
data Interrogation = Interrogation
  { primary   :: InterrogationTarget
  , secondary :: Maybe InterrogationTarget
  }
  deriving (Eq, Ord, Show)

instance Pretty Interrogation where
  pretty Interrogation{..} = vsep $ mconcat
    [ [ "Primary:  " <+> align (pretty primary)
      ]
    , [ "Secondary:" <+> align (pretty v) | Just v <- [secondary] ]
    ]

-- | Reporting rate assignment for one station
data Assignment = Assignment
  { destination :: MMSI   -- ^ 30 bits
  , offset      :: Word16 -- ^ 12 bits
  , increment   :: Word16 -- ^ 10 bits
  }
  deriving (Eq, Ord, Show)

instance Pretty Assignment where
  pretty Assignment{..} = vsep
    [ "Destination:" <+> pretty destination
    , "Offset:     " <+> pretty offset
    , "Increment:  " <+> pretty increment
    ]

-- | Assigned mode command
--
-- 96 or 144 bits.
data AssignedMode = AssignedMode
  { assignmentA :: Assignment
  , assignmentB :: Maybe Assignment
  }
  deriving (Eq, Ord, Show)

instance Pretty AssignedMode where
  pretty AssignedMode{..} = vsep $ mconcat
    [ [ "Assignment A:" <+> align (pretty assignmentA)
      ]
    , [ "Assignment B:" <+> align (pretty v) | Just v <- [assignmentB] ]
    ]

-- | One FATDMA reservation block
data Reservation = Reservation
  { offset    :: Word16 -- ^ 12 bits
  , slots     :: Word8  -- ^ 4 bits
  , timeout   :: Word8  -- ^ 3 bits, minutes
  , increment :: Word16 -- ^ 11 bits
  }
  deriving (Eq, Ord, Show)

instance Pretty Reservation where
  pretty Reservation{..} = vsep
    [ "Offset:   " <+> pretty offset
    , "Slots:    " <+> pretty slots
    , "Timeout:  " <+> pretty timeout <+> "min"
    , "Increment:" <+> pretty increment
    ]

-- | Data link management message
--
-- 72 to 160 bits, one to four reservation blocks.
newtype DataLinkManagement = DataLinkManagement
  { reservations :: [Reservation]
  }
  deriving (Eq, Ord, Show)

instance Pretty DataLinkManagement where
  pretty DataLinkManagement{..} = vsep
    [ "Reservations:" <+> align (vsep (map pretty reservations))
    ]

-- | Whom a channel management command applies to
data ChannelTarget
  = Geographic
      { northEast :: LatLon -- ^ 18 + 17 bits, 1/10 minute resolution
      , southWest :: LatLon -- ^ 18 + 17 bits, 1/10 minute resolution
      }
  | AddressedTo MMSI MMSI -- ^ Two 30 bit destination ids
  deriving (Eq, Ord, Show)

instance Pretty ChannelTarget where
  pretty = \case
    Geographic {..} -> vsep
      [ "North East:  " <+> align (pretty northEast)
      , "South West:  " <+> align (pretty southWest)
      ]
    AddressedTo a b -> vsep
      [ "Addressed To:" <+> pretty a
      , "Addressed To:" <+> pretty b
      ]

-- | Channel management
--
-- 168 bits.
data ChannelManagement = ChannelManagement
  { channelA              :: Word16 -- ^ 12 bits, channel number
  , channelB              :: Word16 -- ^ 12 bits, channel number
  , txRxMode              :: Word8  -- ^ 4 bits
  , lowPower              :: Bool   -- ^ 'False' = high (default), 'True' = low
  , target                :: ChannelTarget
  , channelAHalfBandwidth :: Bool   -- ^ 'True' = 12.5 kHz
  , channelBHalfBandwidth :: Bool   -- ^ 'True' = 12.5 kHz
  , transitionalZoneSize  :: Word8  -- ^ 3 bits
  }
  deriving (Eq, Ord, Show)

instance Pretty ChannelManagement where
  pretty ChannelManagement{..} = vsep
    [ "Channel A:               " <+> pretty channelA
    , "Channel B:               " <+> pretty channelB
    , "TX/RX Mode:              " <+> pretty txRxMode
    , "Low Power:               " <+> pretty lowPower
    , "Target:                  " <+> align (pretty target)
    , "Channel A Half Bandwidth:" <+> pretty channelAHalfBandwidth
    , "Channel B Half Bandwidth:" <+> pretty channelBHalfBandwidth
    , "Transitional Zone Size:  " <+> pretty transitionalZoneSize
    ]

-- | Group assignment command
--
-- 160 bits.
data GroupAssignment = GroupAssignment
  { northEast         :: LatLon -- ^ 18 + 17 bits, 1/10 minute resolution
  , southWest         :: LatLon -- ^ 18 + 17 bits, 1/10 minute resolution
  , stationType       :: Word8  -- ^ 4 bits
  , shipType          :: ShipType
  , txRxMode          :: Word8  -- ^ 2 bits
  , reportingInterval :: Word8  -- ^ 4 bits
  , quietTime         :: Word8  -- ^ 4 bits, minutes
  }
  deriving (Eq, Ord, Show)

instance Pretty GroupAssignment where
  pretty GroupAssignment{..} = vsep
    [ "North East:        " <+> align (pretty northEast)
    , "South West:        " <+> align (pretty southWest)
    , "Station Type:      " <+> pretty stationType
    , "Ship Type:         " <+> pretty shipType
    , "TX/RX Mode:        " <+> pretty txRxMode
    , "Reporting Interval:" <+> pretty reportingInterval
    , "Quiet Time:        " <+> pretty quietTime <+> "min"
    ]

-- | Read a UTC and date inquiry
--
-- Message 10, after the common header.
getUTCInquiry :: Get UTCInquiry
getUTCInquiry = do
  skip 2
  dest <- getMMSI
  skip 2
  pure $ UTCInquiry
    { destination = dest
    }

-- | Read an interrogation
--
-- Message 15, after the common header.
-- The first station can be asked for one message or two.
-- A second station can follow, asked for one.
-- Fewer bits mean a shorter message.
getInterrogation :: Get Interrogation
getInterrogation = do
  skip 2
  first  <- getInterrogationTarget
  more   <- remaining
  second <- if more >= 30 + 18 then Just <$> getSecondTarget else pure Nothing
  pure $ Interrogation
    { primary   = first
    , secondary = second
    }
 where
  getSecondTarget = do
    dest <- getMMSI
    req  <- getSlotRequest
    pure $ InterrogationTarget
      { destination = dest
      , requests    = [req]
      }

-- | Read the first station of an interrogation
--
-- The destination and one request, and a second request if the message is
-- long enough to hold it.
getInterrogationTarget :: Get InterrogationTarget
getInterrogationTarget = do
  dest   <- getMMSI
  first  <- getSlotRequest
  left   <- remaining
  second <- if left >= 2 + 18 then skip 2 *> (pure <$> getSlotRequest) else pure []
  skipPadding
  pure $ InterrogationTarget
    { destination = dest
    , requests    = first : second
    }

-- | Skip up to two spare bits, if they are there
skipPadding :: Get ()
skipPadding = remaining >>= \left -> skip $ min 2 left

-- | Read a requested message and its slot offset
--
-- 18 bits.
getSlotRequest :: Get SlotRequest
getSlotRequest = do
  mid    <- unsigned 6
  offs   <- unsigned 12
  pure $ SlotRequest
    { messageId  = fromIntegral mid
    , slotOffset = fromIntegral offs
    }

-- | Read an assigned mode command
--
-- Message 16, after the common header.
-- A second assignment follows if the message is long enough to hold it.
getAssignedMode :: Get AssignedMode
getAssignedMode = do
  skip 2
  first  <- getAssignment
  left   <- remaining
  second <- if left >= 52 then Just <$> getAssignment else pure Nothing
  pure $ AssignedMode
    { assignmentA = first
    , assignmentB = second
    }

-- | Read a slot assignment for one station
--
-- 52 bits.
getAssignment :: Get Assignment
getAssignment = do
  dest <- getMMSI
  offs <- unsigned 12
  incr <- unsigned 10
  pure $ Assignment
    { destination = dest
    , offset      = fromIntegral offs
    , increment   = fromIntegral incr
    }

-- | Read a data link management message
--
-- Message 20, after the common header.
-- One to four reservations follow the spare bits.
getDataLinkManagement :: Get DataLinkManagement
getDataLinkManagement = do
  skip 2
  reserved <- getReservations
  pure $ DataLinkManagement
    { reservations = reserved
    }

-- | Read reservations until the message ends
--
-- Fewer than 30 bits left are padding.
getReservations :: Get [Reservation]
getReservations = remaining >>= \left ->
  if left >= 30
    then (:) <$> getReservation <*> getReservations
    else pure []

-- | Read one reservation
--
-- 30 bits.
getReservation :: Get Reservation
getReservation = do
  offs   <- unsigned 12
  count  <- unsigned 4
  out    <- unsigned 3
  incr   <- unsigned 11
  pure $ Reservation
    { offset    = fromIntegral offs
    , slots     = fromIntegral count
    , timeout   = fromIntegral out
    , increment = fromIntegral incr
    }

-- | Read a channel management message
--
-- Message 22, after the common header.
-- The addressed flag comes after the 70 bits that it decides the meaning of,
-- so it is read ahead of them.
getChannelManagement :: Get ChannelManagement
getChannelManagement = do
  skip 2
  chanA     <- unsigned 12
  chanB     <- unsigned 12
  mode      <- unsigned 4
  low       <- bool
  addressed <- peek $ skip 70 *> bool
  tgt       <- if addressed then getAddressedTarget else getGeographicTarget
  skip 1
  halfA     <- bool
  halfB     <- bool
  zone      <- unsigned 3
  pure $ ChannelManagement
    { channelA              = fromIntegral chanA
    , channelB              = fromIntegral chanB
    , txRxMode              = fromIntegral mode
    , lowPower              = low
    , target                = tgt
    , channelAHalfBandwidth = halfA
    , channelBHalfBandwidth = halfB
    , transitionalZoneSize  = fromIntegral zone
    }

-- | Read the two corners of the area a message is for
--
-- 70 bits.
getGeographicTarget :: Get ChannelTarget
getGeographicTarget = do
  ne <- getLatLonCoarse
  sw <- getLatLonCoarse
  pure $ Geographic
    { northEast = ne
    , southWest = sw
    }

-- | Read the two stations a message is for
--
-- 70 bits, each a destination and five spare bits.
getAddressedTarget :: Get ChannelTarget
getAddressedTarget = do
  a <- getMMSI
  skip 5
  b <- getMMSI
  skip 5
  pure $ AddressedTo a b

-- | Read a group assignment command
--
-- Message 23, after the common header.
getGroupAssignment :: Get GroupAssignment
getGroupAssignment = do
  skip 2
  ne       <- getLatLonCoarse
  sw       <- getLatLonCoarse
  station  <- unsigned 4
  ship     <- getShipType
  skip 22
  mode     <- unsigned 2
  interval <- unsigned 4
  quiet    <- unsigned 4
  pure $ GroupAssignment
    { northEast         = ne
    , southWest         = sw
    , stationType       = fromIntegral station
    , shipType          = ship
    , txRxMode          = fromIntegral mode
    , reportingInterval = fromIntegral interval
    , quietTime         = fromIntegral quiet
    }
