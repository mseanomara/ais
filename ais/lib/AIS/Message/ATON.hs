-- | Aids to navigation
--
-- Messages 21 and 28.
module AIS.Message.ATON where

import AIS.Bits
import AIS.Field.Dimensions
import AIS.Field.EPFD
import AIS.Field.LatLon
import Geo.LatLon
import AIS.Field.TimeStamp
import Data.Functor
import Data.Text (Text)
import Data.Word
import Prettyprinter

-- | Restricted use
--
-- 2 bits.
data RestrictedUse
  = Unrestricted               -- ^ 0
  | FlagStateTerritorialWaters -- ^ 1
  | FlagStateEez               -- ^ 2
  | FlagStateDefined           -- ^ 3
  deriving (Eq, Ord, Show)

instance Pretty RestrictedUse where
  pretty = \case
    Unrestricted               -> "unrestricted"
    FlagStateTerritorialWaters -> "flag state, territorial waters"
    FlagStateEez               -> "flag state, EEZ"
    FlagStateDefined           -> "flag state, defined"

-- | AIS AtoN station type
--
-- 3 bits.
data ATONStationType
  = PhysicalFloating          -- ^ 0
  | PhysicalFixed             -- ^ 1
  | SyntheticPredicted        -- ^ 2
  | SyntheticMonitored        -- ^ 3
  | VirtualATON               -- ^ 4
  | MobileATON                -- ^ 5
  | ATONStationReserved Word8 -- ^ 6, 7
  deriving (Eq, Ord, Show)

instance Pretty ATONStationType where
  pretty = \case
    PhysicalFloating        -> "physical, floating"
    PhysicalFixed           -> "physical, fixed"
    SyntheticPredicted      -> "synthetic, predicted"
    SyntheticMonitored      -> "synthetic, monitored"
    VirtualATON             -> "virtual"
    MobileATON              -> "mobile"
    ATONStationReserved n   -> "reserved" <+> pretty n

-- | Type of aid to navigation
--
-- Variable number of bits.
-- Kept numeric.
-- 0 = not specified.
newtype ATONType = ATONType {unATONType :: Word8}
  deriving (Eq, Ord, Show)

instance Pretty ATONType where
  pretty x = pretty x.unATONType

-- | Aid-to-navigation report
--
-- 272 to 360 bits, two slots.
data ATONReport = ATONReport
  { atonType      :: ATONType
    -- ^ 5 bits
  , name          :: Text
    -- ^ 120 bits, 20 six-bit characters
  , nameExtension :: Text
    -- ^ 0 to 84 bits, up to 14 six-bit characters
  , highAccuracy  :: Bool
  , position      :: Maybe LatLon
  , dimensions    :: Dimensions
  , epfd          :: EPFDType
  , timestamp     :: TimeStamp
  , offPosition   :: Bool
    -- ^ Only meaningful when the time stamp is 0..59.
    -- For floating aids the aid has left its watch circle.
    -- For fixed aids the GNSS position is outside its zone.
  , status        :: Word8
    -- ^ 8 bits, defined by IALA R0126, default 0.
  , raim          :: Bool
  , virtual       :: Bool
    -- ^ 'True' = virtual AtoN, no physical aid exists
  , assignedMode  :: Bool
  }
  deriving (Eq, Ord, Show)

instance Pretty ATONReport where
  pretty ATONReport{..} = vsep $ mconcat
    [ [ "AtoN Type:    " <+> pretty atonType
      , "Name:         " <+> pretty (name <> nameExtension)
      , "High Accuracy:" <+> pretty highAccuracy
      ]
    , [ "Position:     " <+> align (pretty v) | Just v <- [position] ]
    , [ "Dimensions:   " <+> align (pretty dimensions)
      , "EPFD:         " <+> pretty epfd
      , "Timestamp:    " <+> pretty timestamp
      , "Off Position: " <+> pretty offPosition
      , "Status:       " <+> pretty status
      , "RAIM:         " <+> pretty raim
      , "Virtual:      " <+> pretty virtual
      , "Assigned Mode:" <+> pretty assignedMode
      ]
    ]

-- | Single slot AtoN report
--
-- 168 bits.
-- New in M.1371-6.
data SingleSlotATON = SingleSlotATON
  { timestamp          :: TimeStamp
  , position           :: Maybe LatLon
  , restrictedUse      :: RestrictedUse
  , stationType        :: ATONStationType
  , atonType           :: ATONType
    -- ^ 7 bits
  , mrn                :: Maybe Word32
    -- ^ IALA AtoN MRN, 17 bits, 0 = n/a
  , dimensionsType     :: Word8
    -- ^ 4 bits, selects how A and B are read
  , dimensionA         :: Word16 -- ^ 9 bits
  , dimensionB         :: Word16 -- ^ 11 bits
  , multipleDimensions :: Bool
    -- ^ Additional data flag
  , charted            :: Bool
  , onStationStatus    :: Word8
    -- ^ 4 bits
  , status             :: Word8
    -- ^ 8 bits, defined by IALA R0126, default 0.
  , authenticated      :: Bool
  }
  deriving (Eq, Ord, Show)

instance Pretty SingleSlotATON where
  pretty SingleSlotATON{..} = vsep $ mconcat
    [ [ "Timestamp:          " <+> pretty timestamp
      ]
    , [ "Position:           " <+> align (pretty v) | Just v <- [position] ]
    , [ "Restricted Use:     " <+> pretty restrictedUse
      , "Station Type:       " <+> pretty stationType
      , "AtoN Type:          " <+> pretty atonType
      ]
    , [ "MRN:                " <+> pretty v | Just v <- [mrn] ]
    , [ "Dimensions Type:    " <+> pretty dimensionsType
      , "Dimension A:        " <+> pretty dimensionA <+> "m"
      , "Dimension B:        " <+> pretty dimensionB <+> "m"
      , "Multiple Dimensions:" <+> pretty multipleDimensions
      , "Charted:            " <+> pretty charted
      , "On Station Status:  " <+> pretty onStationStatus
      , "Status:             " <+> pretty status
      , "Authenticated:      " <+> pretty authenticated
      ]
    ]

getATONReport :: Get ATONReport
getATONReport = do
  typ       <- unsigned 5
  nm        <- text6 20
  accurate  <- bool
  pos       <- getLatLon
  dims      <- getDimensions
  ep        <- getEPFD
  ts        <- getTimeStamp
  off       <- bool
  st        <- unsigned 8
  raimFlag  <- bool
  isVirtual <- bool
  assigned  <- bool
  skip 1
  -- The name extension takes whole 6-bit characters, followed by up to 6
  -- spare bits that pad the message to a byte boundary. The spare bits read
  -- as '@', which 'text6' strips, so reading every full character is safe.
  left      <- remaining
  ext       <- text6 $ min 14 $ left `div` 6
  pure $ ATONReport
    { atonType      = ATONType $ fromIntegral typ
    , name          = nm
    , nameExtension = ext
    , highAccuracy  = accurate
    , position      = pos
    , dimensions    = dims
    , epfd          = ep
    , timestamp     = ts
    , offPosition   = off
    , status        = fromIntegral st
    , raim          = raimFlag
    , virtual       = isVirtual
    , assignedMode  = assigned
    }

-- | Read a single slot AtoN report
--
-- Message 28, after the common header, new in M.1371-6.
getSingleSlotATON :: Get SingleSlotATON
getSingleSlotATON = do
  ts        <- getTimeStamp
  pos       <- getLatLon
  restrict  <- getRestrictedUse
  station   <- getATONStationType
  typ       <- unsigned 7
  mrnNum    <- unsigned 17
  dimType   <- unsigned 4
  dimA      <- unsigned 9
  dimB      <- unsigned 11
  additional <- bool
  isCharted <- bool
  onStation <- unsigned 4
  st        <- unsigned 8
  skip 1
  authentic <- bool
  pure $ SingleSlotATON
    { timestamp          = ts
    , position           = pos
    , restrictedUse      = restrict
    , stationType        = station
    , atonType           = ATONType $ fromIntegral typ
    , mrn                = if mrnNum == 0 then Nothing else Just $ fromIntegral mrnNum
    , dimensionsType     = fromIntegral dimType
    , dimensionA         = fromIntegral dimA
    , dimensionB         = fromIntegral dimB
    , multipleDimensions = additional
    , charted            = isCharted
    , onStationStatus    = fromIntegral onStation
    , status             = fromIntegral st
    , authenticated      = authentic
    }

-- | Read the restricted use of an AtoN, 2 bits
getRestrictedUse :: Get RestrictedUse
getRestrictedUse =
  unsigned 2 <&> \case
    1 -> FlagStateTerritorialWaters
    2 -> FlagStateEez
    3 -> FlagStateDefined
    _ -> Unrestricted

-- | Read the AtoN station type, 3 bits
getATONStationType :: Get ATONStationType
getATONStationType =
  unsigned 3 <&> \case
    0 -> PhysicalFloating
    1 -> PhysicalFixed
    2 -> SyntheticPredicted
    3 -> SyntheticMonitored
    4 -> VirtualATON
    5 -> MobileATON
    n -> ATONStationReserved $ fromIntegral n
