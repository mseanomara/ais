-- | Electronic position fixing devices
module AIS.Field.EPFD where

import AIS.Bits
import Data.Functor
import Data.Word
import Prettyprinter

-- | Electronic position fixing device
--
-- 4 bits.
data EPFDType
  = EPFDUndefined           -- ^ 0
  | EPFDGPS                 -- ^ 1
  | EPFDGLONASS             -- ^ 2
  | EPFDCombinedGNSS        -- ^ 3
  | EPFDLORAN               -- ^ 4
  | EPFDChayka              -- ^ 5
  | EPFDINS                 -- ^ 6
  | EPFDSurveyed            -- ^ 7, manual / surveyed
  | EPFDGalileo             -- ^ 8
  | EPFDBeidou              -- ^ 9
  | EPFDIntegratedPNT       -- ^ 12
  | EPFDInertialNav         -- ^ 13
  | EPFDTerrestrialRadioNav -- ^ 14
  | EPFDInternalGNSS        -- ^ 15
  | EPFDReserved Word8      -- ^ 10, 11
  deriving (Eq, Ord, Show)

instance Pretty EPFDType where
  pretty = \case
    EPFDUndefined           -> "undefined"
    EPFDGPS                 -> "GPS"
    EPFDGLONASS             -> "GLONASS"
    EPFDCombinedGNSS        -> "combined GPS/GLONASS"
    EPFDLORAN               -> "Loran-C"
    EPFDChayka              -> "Chayka"
    EPFDINS                 -> "integrated navigation system"
    EPFDSurveyed            -> "surveyed"
    EPFDGalileo             -> "Galileo"
    EPFDBeidou              -> "BeiDou"
    EPFDIntegratedPNT       -> "integrated PNT"
    EPFDInertialNav         -> "inertial navigation"
    EPFDTerrestrialRadioNav -> "terrestrial radio navigation"
    EPFDInternalGNSS        -> "internal GNSS"
    EPFDReserved n          -> "reserved" <+> pretty n

-- | Read the device type
--
-- 4 bits.
getEPFD :: Get EPFDType
getEPFD =
  unsigned 4 <&> \case
    0  -> EPFDUndefined
    1  -> EPFDGPS
    2  -> EPFDGLONASS
    3  -> EPFDCombinedGNSS
    4  -> EPFDLORAN
    5  -> EPFDChayka
    6  -> EPFDINS
    7  -> EPFDSurveyed
    8  -> EPFDGalileo
    9  -> EPFDBeidou
    12 -> EPFDIntegratedPNT
    13 -> EPFDInertialNav
    14 -> EPFDTerrestrialRadioNav
    15 -> EPFDInternalGNSS
    n  -> EPFDReserved $ fromIntegral n
