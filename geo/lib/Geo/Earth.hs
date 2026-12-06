-- | The earth as a sphere
module Geo.Earth
  ( radius
  , perDegree
  , radians
  ) where

-- | Mean radius of the earth, in nautical miles
--
-- 6371 km, with 1.852 km to the nautical mile.
radius :: Double
radius = 6371 / 1.852

-- | Nautical miles along a meridian for each degree of latitude
perDegree :: Double
perDegree = radius * pi / 180

-- | An angle in degrees, in radians
radians :: Double -> Double
radians = (* (pi / 180))
