-- | Position fields
module AIS.Field.LatLon
  ( getLatLon
  , getLatLonCoarse
  , getLatLonLongRange
  ) where

import AIS.Bits
import Data.Int
import Geo.LatLon

-- | Raw units to the degree of a position with 1/10000 minute resolution
fine :: Int64
fine = 60 * 10000

-- | Raw units to the degree of a position with 1/10 minute resolution
coarse :: Int64
coarse = 60 * 10

-- | A position from a raw longitude and latitude, and the units to a degree
--
-- Anything that is not on the earth is 'Nothing'. That takes in the 181
-- degrees and 91 degrees that mean not available, and also what a faulty
-- transmitter might send, which would draw a vessel off the map.
onEarth :: Int64 -> Int64 -> Int64 -> Maybe LatLon
onEarth unit lon lat
  | abs lon <= 180 * unit && abs lat <= 90 * unit = Just LatLon
      { latitude  = fromIntegral lat / fromIntegral unit
      , longitude = fromIntegral lon / fromIntegral unit
      }
  | otherwise = Nothing

-- | Longitude (28 bits) then latitude (27 bits), 1/10000 minute
--
-- 'Nothing' if either is not available or not on the earth.
getLatLon :: Get (Maybe LatLon)
getLatLon = do
  lon <- signed 28
  lat <- signed 27
  pure $ onEarth fine lon lat

-- | Read a coarse position
--
-- 18 + 17 bits, 1/10 minute resolution.
-- Longitude comes first.
-- Used by the messages that give areas, where there is no not-available value.
getLatLonCoarse :: Get LatLon
getLatLonCoarse = do
  lon <- signed 18
  lat <- signed 17
  pure LatLon
    { latitude  = fromIntegral lat / fromIntegral coarse
    , longitude = fromIntegral lon / fromIntegral coarse
    }

-- | Read a long range position
--
-- 18 + 17 bits, 1/10 minute resolution.
-- 'Nothing' if either is not available or not on the earth.
getLatLonLongRange :: Get (Maybe LatLon)
getLatLonLongRange = do
  lon <- signed 18
  lat <- signed 17
  pure $ onEarth coarse lon lat
