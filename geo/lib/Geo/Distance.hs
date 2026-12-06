-- | How far and which way, between two positions
module Geo.Distance
  ( distance
  , bearing
  ) where

import Geo.LatLon
import Geo.Earth
import Data.Fixed

-- | Great circle distance, in nautical miles
distance :: LatLon -> LatLon -> Double
distance a b = 2 * radius * asin (sqrt $ min 1 h)
 where
  h = square (sin (dPhi / 2)) + cos phi1 * cos phi2 * square (sin (dLambda / 2))
  square x = x * x
  phi1 = radians a.latitude
  phi2 = radians b.latitude
  dPhi = phi2 - phi1
  dLambda = radians $ b.longitude - a.longitude

-- | Initial bearing from the first position to the second
--
-- Degrees true, from 0 up to but not including 360.
bearing :: LatLon -> LatLon -> Double
bearing a b = (theta * 180 / pi) `mod'` 360
 where
  phi1 = radians a.latitude
  phi2 = radians b.latitude
  dLambda = radians $ b.longitude - a.longitude
  theta = atan2
    (sin dLambda * cos phi2)
    (cos phi1 * sin phi2 - sin phi1 * cos phi2 * cos dLambda)
