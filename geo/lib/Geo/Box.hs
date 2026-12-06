-- | A box of latitude and longitude
module Geo.Box
  ( Box (..)
  , around
  ) where

import Geo.LatLon
import Geo.Plane

-- | Edges in degrees
data Box = Box
  { south :: Double
  , west  :: Double
  , north :: Double
  , east  :: Double
  }
  deriving (Eq, Ord, Show)

-- | The box that reaches as far each way from a centre as a plane position
around :: LatLon -> Plane -> Box
around c reach = Box
  { south = sw.latitude
  , west  = sw.longitude
  , north = ne.latitude
  , east  = ne.longitude
  }
 where
  sw = unproject c Plane {east = negate reach.east, north = negate reach.north}
  ne = unproject c reach
