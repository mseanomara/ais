-- | A flat map of the neighbourhood of a position
module Geo.Plane
  ( Plane (..)
  , project
  , unproject
  ) where

import Geo.LatLon
import Geo.Earth

-- | Nautical miles east and north of a centre
data Plane = Plane
  { east  :: Double
  , north :: Double
  }
  deriving (Eq, Ord, Show)

-- | Where a position is, around a centre
--
-- Good for the few hundred miles that a receiver hears.
project :: LatLon -> LatLon -> Plane
project c p = Plane
  { east  = (p.longitude - c.longitude) * perDegree * cos (radians c.latitude)
  , north = (p.latitude - c.latitude) * perDegree
  }

-- | The position at a place on the plane, around a centre
unproject :: LatLon -> Plane -> LatLon
unproject c p = LatLon
  { latitude  = c.latitude + p.north / perDegree
  , longitude = c.longitude + p.east / (perDegree * cos (radians c.latitude))
  }
