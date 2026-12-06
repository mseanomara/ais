-- | A position on the earth
module Geo.LatLon
  ( LatLon (..)
  ) where

import Numeric
import Prettyprinter

-- | Position in decimal degrees
--
-- Longitude positive east, latitude positive north.
data LatLon = LatLon
  { latitude  :: Double
  , longitude :: Double
  }
  deriving (Eq, Ord, Show)

instance Pretty LatLon where
  pretty LatLon{..} = vsep
    [ "Latitude: " <+> degrees latitude <+> "°"
    , "Longitude:" <+> degrees longitude <+> "°"
    ]

-- | Degrees, to six decimals
degrees :: Double -> Doc ann
degrees x = pretty $ showFFloat (Just 6) x ""
