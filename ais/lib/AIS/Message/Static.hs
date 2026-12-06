-- | Static and voyage related data
--
-- Messages 5 and 24.
module AIS.Message.Static where

import AIS.Bits
import AIS.Field.Dimensions
import AIS.Field.EPFD
import AIS.Field.MMSI
import AIS.Field.ShipType
import AIS.Pretty
import Data.Text (Text)
import Data.Word
import Prettyprinter

-- | Estimated time of arrival
--
-- 20 bits.
data ETA = ETA
  { month  :: Maybe Word8 -- ^ 4 bits, 0 = n/a
  , day    :: Maybe Word8 -- ^ 5 bits, 0 = n/a
  , hour   :: Maybe Word8 -- ^ 5 bits, 24 = n/a
  , minute :: Maybe Word8 -- ^ 6 bits, 60 = n/a
  }
  deriving (Eq, Ord, Show)

instance Pretty ETA where
  pretty ETA{..} = vsep $ mconcat
    [ [ "Month: " <+> pretty v | Just v <- [month] ]
    , [ "Day:   " <+> pretty v | Just v <- [day] ]
    , [ "Hour:  " <+> pretty v | Just v <- [hour] ]
    , [ "Minute:" <+> pretty v | Just v <- [minute] ]
    ]

-- | Ship static and voyage related data
--
-- 424 bits, two slots.
data ShipStaticVoyage = ShipStaticVoyage
  { aisVersion   :: Word8
    -- ^ 2 bits
  , imo          :: Maybe Word32
    -- ^ 30 bits, 0 = n/a
  , callSign     :: Text
    -- ^ 42 bits, 7 six-bit characters
  , name         :: Text
    -- ^ 120 bits, 20 six-bit characters
  , shipType     :: ShipType
  , dimensions   :: Dimensions
  , epfd         :: EPFDType
  , eta          :: ETA
  , draught      :: Maybe Double
    -- ^ metres, 8 bits, 0.1 steps, 0 = n/a
  , destination  :: Text
    -- ^ 120 bits, 20 six-bit characters
  , dteAvailable :: Bool
    -- ^ The wire bit is inverted: 0 = available
  }
  deriving (Eq, Ord, Show)

instance Pretty ShipStaticVoyage where
  pretty ShipStaticVoyage{..} = vsep $ mconcat
    [ [ "AIS Version:  " <+> pretty aisVersion
      ]
    , [ "IMO:          " <+> pretty v | Just v <- [imo] ]
    , [ "Call Sign:    " <+> pretty callSign
      , "Name:         " <+> pretty name
      , "Ship Type:    " <+> pretty shipType
      , "Dimensions:   " <+> align (pretty dimensions)
      , "EPFD:         " <+> pretty epfd
      , "ETA:          " <+> align (pretty eta)
      ]
    , [ "Draught:      " <+> fixed 1 v <+> "m" | Just v <- [draught] ]
    , [ "Destination:  " <+> pretty destination
      , "DTE Available:" <+> pretty dteAvailable
      ]
    ]

-- | Vendor id
--
-- 42 bits.
data VendorId = VendorId
  { manufacturer :: Text   -- ^ 18 bits, 3 six-bit characters
  , model        :: Word8  -- ^ 4 bits
  , serial       :: Word32 -- ^ 20 bits
  }
  deriving (Eq, Ord, Show)

instance Pretty VendorId where
  pretty VendorId{..} = vsep
    [ "Manufacturer:" <+> pretty manufacturer
    , "Model:       " <+> pretty model
    , "Serial:      " <+> pretty serial
    ]

-- | Dimensions, or the mothership MMSI for auxiliary craft
--
-- 30 bits.
-- Auxiliary craft have an MMSI of the form 98xxxxxxx.
type DimsOrMothership = Either MMSI Dimensions

-- | Class B static data report
--
-- Part A carries the name, part B carries the rest.
-- 160 and 168 bits respectively.
data StaticDataReport
  = StaticPartA
      { name :: Text
        -- ^ 120 bits, 20 six-bit characters
      }
  | StaticPartB
      { shipType         :: ShipType
      , vendor           :: VendorId
      , callSign         :: Text
        -- ^ 42 bits, 7 six-bit characters
      , dimensions       :: DimsOrMothership
      , epfd             :: EPFDType
      , vdesCapabilities :: Word8
        -- ^ 2 bits, new in M.1371-6
      }
  deriving (Eq, Ord, Show)

instance Pretty StaticDataReport where
  pretty = \case
    StaticPartA {..} -> vsep
      [ "Part:      " <+> "A"
      , "Name:      " <+> pretty name
      ]
    StaticPartB {..} -> vsep
      [ "Part:      " <+> "B"
      , "Ship Type: " <+> pretty shipType
      , "Vendor:    " <+> align (pretty vendor)
      , "Call Sign: " <+> pretty callSign
      , case dimensions of
          Left mothership -> "Mothership:" <+> pretty mothership
          Right dims      -> "Dimensions:" <+> align (pretty dims)
      , "EPFD:      " <+> pretty epfd
      , "VDES:      " <+> pretty vdesCapabilities
      ]

-- | Read ship static and voyage data
--
-- Message 5, after the common header.
-- Some transmitters leave off the last bits, so the destination takes
-- whatever whole characters are left and the DTE flag is read only if present.
getShipStaticVoyage :: Get ShipStaticVoyage
getShipStaticVoyage = do
  version <- unsigned 2
  imoNum  <- unsigned 30
  sign    <- text6 7
  nm      <- text6 20
  ship    <- getShipType
  dims    <- getDimensions
  ep      <- getEPFD
  arrival <- getETA
  draft   <- unsigned 8
  left    <- remaining
  dest    <- text6 $ min 20 $ left `div` 6
  dte     <- if left > 120 then bool else pure True
  pure $ ShipStaticVoyage
    { aisVersion   = fromIntegral version
    , imo          = if imoNum == 0 then Nothing else Just $ fromIntegral imoNum
    , callSign     = sign
    , name         = nm
    , shipType     = ship
    , dimensions   = dims
    , epfd         = ep
    , eta          = arrival
    , draught      = if draft == 0 then Nothing else Just $ fromIntegral draft / 10
    , destination  = dest
    , dteAvailable = not dte
    }

-- | Read an estimated time of arrival
--
-- 20 bits, UTC, with no year.
getETA :: Get ETA
getETA = do
  mo <- unsigned 4
  dy <- unsigned 5
  hr <- unsigned 5
  mn <- unsigned 6
  pure $ ETA
    { month  = valid 0 mo
    , day    = valid 0 dy
    , hour   = valid 24 hr
    , minute = valid 60 mn
    }
 where
  valid :: Word64 -> Word64 -> Maybe Word8
  valid na v
    | v == na   = Nothing
    | otherwise = Just $ fromIntegral v

-- | Read a static data report
--
-- Message 24, after the common header.
-- The part number says which of the two parts follows.
-- The source decides how Part B reads its last 30 bits: an auxiliary craft
-- (MMSI 98XXXXXXX) gives the MMSI of its mothership there instead of
-- dimensions.
-- Older transmitters leave off the last 6 bits of Part B, so the position
-- fixing device and the VDES flags are read only if present.
getStaticDataReport :: MMSI -> Get StaticDataReport
getStaticDataReport source =
  unsigned 2 >>= \case
    0 -> StaticPartA <$> text6 20
    _ -> getStaticPartB source

-- | Read Part B of a static data report
getStaticPartB :: MMSI -> Get StaticDataReport
getStaticPartB source = do
  ship   <- getShipType
  vend   <- getVendorId
  sign   <- text6 7
  dims   <- if isAuxiliary source then Left <$> getMMSI else Right <$> getDimensions
  left   <- remaining
  ep     <- if left >= 4 then getEPFD else pure EPFDUndefined
  vdes   <- if left >= 6 then unsigned 2 else pure 0
  pure $ StaticPartB
    { shipType         = ship
    , vendor           = vend
    , callSign         = sign
    , dimensions       = dims
    , epfd             = ep
    , vdesCapabilities = fromIntegral vdes
    }

-- | Read the vendor id of Class B equipment
--
-- 42 bits.
getVendorId :: Get VendorId
getVendorId = do
  maker  <- text6 3
  model_ <- unsigned 4
  serial_ <- unsigned 20
  pure $ VendorId
    { manufacturer = maker
    , model        = fromIntegral model_
    , serial       = fromIntegral serial_
    }

-- | Whether an MMSI belongs to an auxiliary craft
--
-- Those start with 98.
isAuxiliary :: MMSI -> Bool
isAuxiliary (MMSI n) = n `div` 10000000 == 98
