-- | Ship and cargo type
module AIS.Field.ShipType
  ( ShipType (..)
  , Hazard (..)
  , Detail (..)
  , SpecialPurpose (..)
  , Support (..)
  , HighSpeed (..)
  , Passenger (..)
  , Cargo (..)
  , Tanker (..)
  , getShipType
  , decodeShipType
  ) where

import AIS.Bits
import Data.Maybe
import Data.Void
import Data.Word
import Prettyprinter

-- | Ship and cargo type, as in Table 51 of ITU-R M.1371-6
--
-- The number is two digits. The tens say the kind of ship. For the kinds that
-- can carry dangerous goods, the units say which category, if any, or say a
-- more particular kind of ship.
--
-- A number the table gives no meaning is kept, as a regional use (100 to 199)
-- or as reserved.
data ShipType
  = ShipUnspecified
    -- ^ 0, not available. In message 23 it means all types.
  | ShipSpecialPurpose SpecialPurpose -- ^ 1 to 9
  | ShipSupport Support               -- ^ 10 to 19
  | ShipWingInGround (Detail Void)    -- ^ 20 to 29
  | ShipFishing                       -- ^ 30
  | ShipTowing                        -- ^ 31
  | ShipLongTow                       -- ^ 32, the tow exceeds 200 m or 25 m wide
  | ShipDredger                       -- ^ 33
  | ShipDiving                        -- ^ 34
  | ShipWarship                       -- ^ 35, or naval auxiliary
  | ShipSailing                       -- ^ 36
  | ShipPleasureCraft                 -- ^ 37, pleasure motor craft
  | ShipTrawler                       -- ^ 38
  | ShipPatrol                        -- ^ 39
  | ShipHighSpeed (Detail HighSpeed)  -- ^ 40 to 49
  | ShipPilot                         -- ^ 50
  | ShipSearchAndRescue               -- ^ 51
  | ShipTug                           -- ^ 52
  | ShipPortTender                    -- ^ 53, port or fish tender
  | ShipAntiPollution                 -- ^ 54, or firefighting responder
  | ShipLawEnforcement                -- ^ 55
  | ShipLocal Word8                   -- ^ 56 and 57, spare for local vessels
  | ShipMedical                       -- ^ 58, medical transport
  | ShipNeutral                       -- ^ 59, a state not party to an armed conflict
  | ShipPassenger (Detail Passenger)  -- ^ 60 to 69
  | ShipCargo (Detail Cargo)          -- ^ 70 to 79
  | ShipTanker (Detail Tanker)        -- ^ 80 to 89
  | ShipOther (Detail Void)           -- ^ 90 to 99
  | ShipRegional Word8                -- ^ 100 to 199
  | ShipReserved Word8                -- ^ Any other
  deriving (Eq, Ord, Show)

-- | Which hazard or pollutant category a ship carries goods of
data Hazard
  = HazardX
  | HazardY
  | HazardZ
  | HazardOS
  deriving (Eq, Ord, Show)

-- | The units of a kind of ship that can carry dangerous goods
--
-- @a@ is the more particular kinds of ship there are of the kind.
data Detail a
  = AllOfType        -- ^ Units 0
  | Carrying Hazard  -- ^ Units 1 to 4
  | Particular a     -- ^ Units 5 to 8, where the table has them
  | NoAdditionalInfo -- ^ Units 9
  deriving (Eq, Ord, Show)

-- | Special purpose ships, 1 to 9 except 8
data SpecialPurpose
  = Research        -- ^ 1, science or research vessel
  | Training        -- ^ 2
  | Government      -- ^ 3, owned or operated by a government
  | IceBreaker      -- ^ 4
  | BuoyTender      -- ^ 5, aids to navigation tender
  | CableLayer      -- ^ 6
  | PipeLayer       -- ^ 7
  | SpecialPurposeNoInfo -- ^ 9
  deriving (Eq, Ord, Show)

-- | Support vessels, 11 to 19 except 15 and 16
data Support
  = FPSO               -- ^ 11, floating production, storage, offloading
  | FishFactory        -- ^ 12
  | FishFarmSupport    -- ^ 13
  | OffshoreSupport    -- ^ 14
  | Construction       -- ^ 17
  | CrewBoat           -- ^ 18
  | SupportNoInfo      -- ^ 19
  deriving (Eq, Ord, Show)

-- | High-speed craft, 45 and 46
data HighSpeed
  = HighSpeedPassengers -- ^ 45
  | HighSpeedRoRo       -- ^ 46, vehicle or rail
  deriving (Eq, Ord, Show)

-- | Passenger ships, 65 to 67
data Passenger
  = Cruise      -- ^ 65
  | Ferry       -- ^ 66
  | Excursion   -- ^ 67, harbour cruise boat, whale watcher and the like
  deriving (Eq, Ord, Show)

-- | Cargo ships, 75 to 78
data Cargo
  = BulkCarrier   -- ^ 75
  | ContainerShip -- ^ 76
  | RoRoCarrier   -- ^ 77, roll-on roll-off
  | LandingCraft  -- ^ 78
  deriving (Eq, Ord, Show)

-- | Tankers, 85 and 86
data Tanker
  = NonHazardous -- ^ 85, non-hazardous or non-pollutant
  | TugAndBarge  -- ^ 86, integrated or articulated tug and tank barge
  deriving (Eq, Ord, Show)

-- | Read a ship type
--
-- 8 bits.
getShipType :: Get ShipType
getShipType = decodeShipType . fromIntegral <$> unsigned 8

-- | The ship type of a number
--
-- Every number has one.
decodeShipType :: Word8 -> ShipType
decodeShipType n = fromMaybe unmeant $ case n `divMod` 10 of
  (0, 0) -> Just ShipUnspecified
  (0, u) -> ShipSpecialPurpose <$> specialPurpose u
  (1, u) -> ShipSupport <$> support u
  (2, u) -> ShipWingInGround <$> detail (const Nothing) u
  (3, u) -> craft u
  (4, u) -> ShipHighSpeed <$> detail highSpeed u
  (5, u) -> service u
  (6, u) -> ShipPassenger <$> detail passenger u
  (7, u) -> ShipCargo <$> detail cargo u
  (8, u) -> ShipTanker <$> detail tanker u
  (9, u) -> ShipOther <$> detail (const Nothing) u
  _      -> Nothing
 where
  unmeant
    | n >= 100 && n < 200 = ShipRegional n
    | otherwise           = ShipReserved n

-- | The units of a kind of ship that can carry dangerous goods
detail :: (Word8 -> Maybe a) -> Word8 -> Maybe (Detail a)
detail particular = \case
  0 -> Just AllOfType
  1 -> Just $ Carrying HazardX
  2 -> Just $ Carrying HazardY
  3 -> Just $ Carrying HazardZ
  4 -> Just $ Carrying HazardOS
  9 -> Just NoAdditionalInfo
  u -> Particular <$> particular u

specialPurpose :: Word8 -> Maybe SpecialPurpose
specialPurpose = \case
  1 -> Just Research
  2 -> Just Training
  3 -> Just Government
  4 -> Just IceBreaker
  5 -> Just BuoyTender
  6 -> Just CableLayer
  7 -> Just PipeLayer
  9 -> Just SpecialPurposeNoInfo
  _ -> Nothing

support :: Word8 -> Maybe Support
support = \case
  1 -> Just FPSO
  2 -> Just FishFactory
  3 -> Just FishFarmSupport
  4 -> Just OffshoreSupport
  7 -> Just Construction
  8 -> Just CrewBoat
  9 -> Just SupportNoInfo
  _ -> Nothing

-- | 30 to 39
craft :: Word8 -> Maybe ShipType
craft = \case
  0 -> Just ShipFishing
  1 -> Just ShipTowing
  2 -> Just ShipLongTow
  3 -> Just ShipDredger
  4 -> Just ShipDiving
  5 -> Just ShipWarship
  6 -> Just ShipSailing
  7 -> Just ShipPleasureCraft
  8 -> Just ShipTrawler
  9 -> Just ShipPatrol
  _ -> Nothing

-- | 50 to 59
service :: Word8 -> Maybe ShipType
service = \case
  0 -> Just ShipPilot
  1 -> Just ShipSearchAndRescue
  2 -> Just ShipTug
  3 -> Just ShipPortTender
  4 -> Just ShipAntiPollution
  5 -> Just ShipLawEnforcement
  u | u == 6 || u == 7 -> Just $ ShipLocal $ 50 + u
  8 -> Just ShipMedical
  9 -> Just ShipNeutral
  _ -> Nothing

highSpeed :: Word8 -> Maybe HighSpeed
highSpeed = \case
  5 -> Just HighSpeedPassengers
  6 -> Just HighSpeedRoRo
  _ -> Nothing

passenger :: Word8 -> Maybe Passenger
passenger = \case
  5 -> Just Cruise
  6 -> Just Ferry
  7 -> Just Excursion
  _ -> Nothing

cargo :: Word8 -> Maybe Cargo
cargo = \case
  5 -> Just BulkCarrier
  6 -> Just ContainerShip
  7 -> Just RoRoCarrier
  8 -> Just LandingCraft
  _ -> Nothing

tanker :: Word8 -> Maybe Tanker
tanker = \case
  5 -> Just NonHazardous
  6 -> Just TugAndBarge
  _ -> Nothing

--------------------------------------------------------------------------------
-- Pretty
--------------------------------------------------------------------------------

instance Pretty ShipType where
  pretty = \case
    ShipUnspecified      -> "Not specified"
    ShipSpecialPurpose x -> pretty x
    ShipSupport x        -> pretty x
    ShipWingInGround x   -> describe "Wing-in-ground" x
    ShipFishing          -> "Fishing"
    ShipTowing           -> "Towing"
    ShipLongTow          -> "Towing, long tow"
    ShipDredger          -> "Dredger"
    ShipDiving           -> "Diving"
    ShipWarship          -> "Warship"
    ShipSailing          -> "Sailing"
    ShipPleasureCraft    -> "Pleasure craft"
    ShipTrawler          -> "Trawler"
    ShipPatrol           -> "Patrol"
    ShipHighSpeed x      -> describe "High-speed craft" x
    ShipPilot            -> "Pilot"
    ShipSearchAndRescue  -> "Search and rescue"
    ShipTug              -> "Tug"
    ShipPortTender       -> "Port tender"
    ShipAntiPollution    -> "Anti-pollution"
    ShipLawEnforcement   -> "Law enforcement"
    ShipLocal n          -> "Local" <+> pretty n
    ShipMedical          -> "Medical transport"
    ShipNeutral          -> "Neutral state"
    ShipPassenger x      -> describe "Passenger" x
    ShipCargo x          -> describe "Cargo" x
    ShipTanker x         -> describe "Tanker" x
    ShipOther x          -> describe "Other" x
    ShipRegional n       -> "Regional" <+> pretty n
    ShipReserved n       -> "Reserved" <+> pretty n

-- | A kind of ship, and what is particular about it
describe :: Pretty a => Doc ann -> Detail a -> Doc ann
describe name = \case
  AllOfType        -> name
  NoAdditionalInfo -> name
  Carrying h       -> name <> "," <+> pretty h
  Particular x     -> name <> "," <+> pretty x

instance Pretty Hazard where
  pretty = \case
    HazardX  -> "hazard X"
    HazardY  -> "hazard Y"
    HazardZ  -> "hazard Z"
    HazardOS -> "hazard OS"

instance Pretty SpecialPurpose where
  pretty = \case
    Research             -> "Research vessel"
    Training             -> "Training vessel"
    Government           -> "Government vessel"
    IceBreaker           -> "Ice breaker"
    BuoyTender           -> "Buoy tender"
    CableLayer           -> "Cable layer"
    PipeLayer            -> "Pipe layer"
    SpecialPurposeNoInfo -> "Special purpose"

instance Pretty Support where
  pretty = \case
    FPSO            -> "FPSO"
    FishFactory     -> "Fish factory"
    FishFarmSupport -> "Fish farm support"
    OffshoreSupport -> "Offshore support"
    Construction    -> "Construction vessel"
    CrewBoat        -> "Crew boat"
    SupportNoInfo   -> "Support vessel"

instance Pretty HighSpeed where
  pretty = \case
    HighSpeedPassengers -> "passengers"
    HighSpeedRoRo       -> "ro-ro"

instance Pretty Passenger where
  pretty = \case
    Cruise    -> "cruise ship"
    Ferry     -> "ferry"
    Excursion -> "excursion"

instance Pretty Cargo where
  pretty = \case
    BulkCarrier   -> "bulk carrier"
    ContainerShip -> "container ship"
    RoRoCarrier   -> "ro-ro"
    LandingCraft  -> "landing craft"

instance Pretty Tanker where
  pretty = \case
    NonHazardous -> "non-hazardous"
    TugAndBarge  -> "tug and barge"
