-- | One decoded AIS message, and the decoder for it
--
-- Every message id of M.1371-6 is decoded.
-- Ids that are not defined decode to 'BodyUnsupported'.
--
-- Re-exports every "AIS.Message" module.
module AIS.Message
  ( module AIS.Message
  , module AIS.Message.Acknowledge
  , module AIS.Message.ATON
  , module AIS.Message.BaseStation
  , module AIS.Message.Binary
  , module AIS.Message.DGNSS
  , module AIS.Message.Management
  , module AIS.Message.Position
  , module AIS.Message.Safety
  , module AIS.Message.Static
  ) where

import AIS.Bits
import AIS.Field.MMSI
import AIS.Message.Acknowledge
import AIS.Message.ATON
import AIS.Message.BaseStation
import AIS.Message.Binary
import AIS.Message.DGNSS
import AIS.Message.Management
import AIS.Message.Position
import AIS.Message.Safety
import AIS.Message.Static
import Data.ByteString (ByteString)
import Data.Functor
import Data.Word
import Prettyprinter

-- | One decoded AIS message
--
-- After crc check, de-stuffing, and fragment reassembly.
data AISMessage = AISMessage
  { msgRepeat :: Word8 -- ^ 2 bits
  , msgSource :: MMSI
  , msgBody   :: Body
  }
  deriving (Eq, Ord, Show)

instance Pretty AISMessage where
  pretty AISMessage{..} = vsep
    [ "Repeat:" <+> pretty msgRepeat
    , "Source:" <+> pretty msgSource
    , "Body:  " <+> align (pretty msgBody)
    ]

-- | Message payload
data Body
  = BodyClassAPosition ClassAPosition         -- ^ Messages 1, 2, 3
  | BodyBaseStation BaseStationReport         -- ^ Messages 4, 11
  | BodyShipStaticVoyage ShipStaticVoyage     -- ^ Message 5
  | BodyAddressedBinary AddressedBinary       -- ^ Message 6
  | BodyAcknowledge Acknowledge               -- ^ Messages 7, 13
  | BodyBroadcastBinary BroadcastBinary       -- ^ Message 8
  | BodySARAircraft SARAircraftPosition       -- ^ Message 9
  | BodyUTCInquiry UTCInquiry                 -- ^ Message 10
  | BodyAddressedSafety AddressedSafety       -- ^ Message 12
  | BodySafetyBroadcast SafetyBroadcast       -- ^ Message 14
  | BodyInterrogation Interrogation           -- ^ Message 15
  | BodyAssignedMode AssignedMode             -- ^ Message 16
  | BodyDGNSS DGNSSBroadcast                  -- ^ Message 17
  | BodyClassBPosition ClassBPosition         -- ^ Message 18
  | BodyClassBExtended ClassBExtended         -- ^ Message 19
  | BodyDataLinkManagement DataLinkManagement -- ^ Message 20
  | BodyATON ATONReport                       -- ^ Message 21
  | BodyChannelManagement ChannelManagement   -- ^ Message 22
  | BodyGroupAssignment GroupAssignment       -- ^ Message 23
  | BodyStaticData StaticDataReport           -- ^ Message 24
  | BodySingleSlotBinary SingleSlotBinary     -- ^ Message 25
  | BodyMultiSlotBinary MultiSlotBinary       -- ^ Message 26
  | BodyLongRange LongRangePosition           -- ^ Message 27
  | BodySingleSlotATON SingleSlotATON         -- ^ Message 28
  | BodyUnsupported Word8 BitString
    -- ^ A message id that has no body here.
    -- Carries the message id and the bits after the common header.
  deriving (Eq, Ord, Show)

instance Pretty Body where
  pretty = \case
    BodyClassAPosition r     -> pretty r
    BodyBaseStation r        -> pretty r
    BodyShipStaticVoyage r   -> pretty r
    BodyAddressedBinary r    -> pretty r
    BodyAcknowledge r        -> pretty r
    BodyBroadcastBinary r    -> pretty r
    BodySARAircraft r        -> pretty r
    BodyUTCInquiry r         -> pretty r
    BodyAddressedSafety r    -> pretty r
    BodySafetyBroadcast r    -> pretty r
    BodyInterrogation r      -> pretty r
    BodyAssignedMode r       -> pretty r
    BodyDGNSS r              -> pretty r
    BodyClassBPosition r     -> pretty r
    BodyClassBExtended r     -> pretty r
    BodyDataLinkManagement r -> pretty r
    BodyATON r               -> pretty r
    BodyChannelManagement r  -> pretty r
    BodyGroupAssignment r    -> pretty r
    BodyStaticData r         -> pretty r
    BodySingleSlotBinary r   -> pretty r
    BodyMultiSlotBinary r    -> pretty r
    BodyLongRange r          -> pretty r
    BodySingleSlotATON r     -> pretty r
    BodyUnsupported mid b -> "Unsupported type" <+> pretty mid <+> pretty b

-- | Decode one message
--
-- The input is the packet bits after CRC check and de-stuffing.
decode :: BitString -> Either DecodeError AISMessage
decode = runGet getMessage

-- | Decode the payload of an @!AIVDM@ sentence
--
-- Takes the payload field and the fill bit count that follows it.
decodeArmored :: ByteString -> Int -> Either DecodeError AISMessage
decodeArmored payload fillBits = fromArmored payload fillBits >>= decode

-- | The common header, then the body that its message id selects
getMessage :: Get AISMessage
getMessage = do
  typ <- fromIntegral @_ @Word8 <$> unsigned 6
  repeatIndicator <- unsigned 2 <&> fromIntegral
  source <- getMMSI
  body <- case typ of
    1  -> BodyClassAPosition <$> getClassAPosition ScheduledReport
    2  -> BodyClassAPosition <$> getClassAPosition AssignedScheduledReport
    3  -> BodyClassAPosition <$> getClassAPosition InterrogationResponse
    4  -> BodyBaseStation <$> getBaseStationReport False
    5  -> BodyShipStaticVoyage <$> getShipStaticVoyage
    6  -> BodyAddressedBinary <$> getAddressedBinary
    7  -> BodyAcknowledge <$> getAcknowledge BinaryAck
    8  -> BodyBroadcastBinary <$> getBroadcastBinary
    9  -> BodySARAircraft <$> getSARAircraftPosition
    10 -> BodyUTCInquiry <$> getUTCInquiry
    11 -> BodyBaseStation <$> getBaseStationReport True
    12 -> BodyAddressedSafety <$> getAddressedSafety
    13 -> BodyAcknowledge <$> getAcknowledge SafetyAck
    14 -> BodySafetyBroadcast <$> getSafetyBroadcast
    15 -> BodyInterrogation <$> getInterrogation
    16 -> BodyAssignedMode <$> getAssignedMode
    17 -> BodyDGNSS <$> getDGNSSBroadcast
    18 -> BodyClassBPosition <$> getClassBPosition
    19 -> BodyClassBExtended <$> getClassBExtended
    20 -> BodyDataLinkManagement <$> getDataLinkManagement
    21 -> BodyATON <$> getATONReport
    22 -> BodyChannelManagement <$> getChannelManagement
    23 -> BodyGroupAssignment <$> getGroupAssignment
    24 -> BodyStaticData <$> getStaticDataReport source
    25 -> BodySingleSlotBinary <$> getSingleSlotBinary
    26 -> BodyMultiSlotBinary <$> getMultiSlotBinary
    27 -> BodyLongRange <$> getLongRangePosition
    28 -> BodySingleSlotATON <$> getSingleSlotATON
    _  -> BodyUnsupported typ <$> rest
  pure $ AISMessage
    { msgRepeat = repeatIndicator
    , msgSource = source
    , msgBody   = body
    }
