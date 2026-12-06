-- | What part of the earth the map shows
module AIS.TUI.Map.View
  ( View (..)
  , Screen (..)
  , Direction (..)
  , fit
  , zoomIn
  , zoomOut
  , pan
  , bounds
  , toDot
  , toDots
  ) where

import Geo.LatLon
import Geo.Box
import Geo.Distance
import Geo.Plane
import Braille.Canvas

-- | A centre, and how far up the screen reaches from it
data View = View
  { centre :: LatLon
  , radius :: Double
    -- ^ Nautical miles from the centre to the top and bottom of the screen
  }
  deriving (Eq, Ord, Show)

-- | The characters across and down that the map has
data Screen = Screen
  { columns :: Int
  , rows    :: Int
  }
  deriving (Eq, Ord, Show)

data Direction
  = North
  | South
  | East
  | West
  deriving (Eq, Ord, Show)

-- | The nearest that a view can be, in nautical miles
nearest :: Double
nearest = 0.5

-- | The farthest that a view can be, in nautical miles
farthest :: Double
farthest = 1000

clamp :: Double -> Double
clamp = max nearest . min farthest

-- | A view that takes in some positions
--
-- It is centred on the station if there is one, and on the middle of the
-- positions if there is not. There is no view of nothing.
fit :: Maybe LatLon -> [LatLon] -> Maybe View
fit station ps = (\c -> View {centre = c, radius = radiusFor c}) <$> centre
 where
  centre = case (station, ps) of
    (Just s, _) -> Just s
    (_, [])     -> Nothing
    _           -> Just $ LatLon (mean (.latitude)) (mean (.longitude))
  mean f = sum (f <$> ps) / fromIntegral (length ps)
  radiusFor c = clamp $ max 2 $ 1.1 * maximum (0 : fmap (distance c) ps)

zoomIn :: View -> View
zoomIn v = View {centre = v.centre, radius = clamp $ v.radius / 1.5}

zoomOut :: View -> View
zoomOut v = View {centre = v.centre, radius = clamp $ v.radius * 1.5}

-- | Move a quarter of the way to the edge
pan :: Direction -> View -> View
pan d v = View {centre = unproject v.centre step, radius = v.radius}
 where
  r = v.radius / 4
  step = case d of
    North -> Plane {east = 0, north = r}
    South -> Plane {east = 0, north = negate r}
    East  -> Plane {east = r, north = 0}
    West  -> Plane {east = negate r, north = 0}

-- | Nautical miles for a dot
--
-- A dot is as wide as it is tall, as a character is half as wide as it is
-- tall and has two dots across and four down.
scale :: Screen -> View -> Double
scale s v = 2 * v.radius / fromIntegral (4 * s.rows)

-- | The box of the earth that a screen shows
bounds :: Screen -> View -> Box
bounds s v = around v.centre Plane
  { east  = v.radius * fromIntegral s.columns / fromIntegral (2 * s.rows)
  , north = v.radius
  }

-- | Where a position is on the canvas of a screen
toDot :: Screen -> View -> LatLon -> Dot
toDot s v p = Dot
  { x = round $ fromIntegral s.columns + plane.east / scale s v
  , y = round $ fromIntegral (2 * s.rows) - plane.north / scale s v
  }
 where
  plane = project v.centre p

-- | A distance in nautical miles, in dots
toDots :: Screen -> View -> Double -> Double
toDots s v nm = nm / scale s v
