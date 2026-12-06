-- | What kind of message a body is
--
-- A vessel keeps the latest message of each kind.
module AIS.Track.Kind
  ( Kind (..)
  , kindOf
  ) where

import AIS.Message
import Data.Word

-- | One for each way a message body can be, with the two parts of message 24
-- apart
data Kind
  = KindClassAPosition
  | KindBaseStation
  | KindShipStaticVoyage
  | KindAddressedBinary
  | KindAcknowledge
  | KindBroadcastBinary
  | KindSARAircraft
  | KindUTCInquiry
  | KindAddressedSafety
  | KindSafetyBroadcast
  | KindInterrogation
  | KindAssignedMode
  | KindDGNSS
  | KindClassBPosition
  | KindClassBExtended
  | KindDataLinkManagement
  | KindATON
  | KindChannelManagement
  | KindGroupAssignment
  | KindStaticPartA
  | KindStaticPartB
  | KindSingleSlotBinary
  | KindMultiSlotBinary
  | KindLongRange
  | KindSingleSlotATON
  | KindUnsupported Word8
  deriving (Eq, Ord, Show)

kindOf :: Body -> Kind
kindOf = \case
  BodyClassAPosition _     -> KindClassAPosition
  BodyBaseStation _        -> KindBaseStation
  BodyShipStaticVoyage _   -> KindShipStaticVoyage
  BodyAddressedBinary _    -> KindAddressedBinary
  BodyAcknowledge _        -> KindAcknowledge
  BodyBroadcastBinary _    -> KindBroadcastBinary
  BodySARAircraft _        -> KindSARAircraft
  BodyUTCInquiry _         -> KindUTCInquiry
  BodyAddressedSafety _    -> KindAddressedSafety
  BodySafetyBroadcast _    -> KindSafetyBroadcast
  BodyInterrogation _      -> KindInterrogation
  BodyAssignedMode _       -> KindAssignedMode
  BodyDGNSS _              -> KindDGNSS
  BodyClassBPosition _     -> KindClassBPosition
  BodyClassBExtended _     -> KindClassBExtended
  BodyDataLinkManagement _ -> KindDataLinkManagement
  BodyATON _               -> KindATON
  BodyChannelManagement _  -> KindChannelManagement
  BodyGroupAssignment _    -> KindGroupAssignment
  BodyStaticData r         -> case r of
    StaticPartA {} -> KindStaticPartA
    StaticPartB {} -> KindStaticPartB
  BodySingleSlotBinary _   -> KindSingleSlotBinary
  BodyMultiSlotBinary _    -> KindMultiSlotBinary
  BodyLongRange _          -> KindLongRange
  BodySingleSlotATON _     -> KindSingleSlotATON
  BodyUnsupported mid _    -> KindUnsupported mid
