-- | Coastlines, kept to be found by where they are
module Geo.Coast
  ( Segment (..)
  , Coast
  , fromLines
  , segmentsIn
  ) where

import Geo.LatLon
import Geo.Box
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set

-- | A straight piece of a line
data Segment = Segment
  { from :: LatLon
  , to   :: LatLon
  }
  deriving (Eq, Ord, Show)

-- | Segments, by the degree squares they touch
--
-- A world's coastline has hundreds of thousands of segments, and a screen
-- shows a few thousand of them.
newtype Coast = Coast (Map Cell [Segment])
  deriving (Eq, Show)

instance Semigroup Coast where
  Coast a <> Coast b = Coast $ Map.unionWith (<>) a b

instance Monoid Coast where
  mempty = Coast Map.empty

-- | A square degree, by the degrees south and west of its corner
type Cell = (Int, Int)

-- | Index lines, each a run of points
fromLines :: [[LatLon]] -> Coast
fromLines ls = Coast $ Map.fromListWith (<>)
  [ (c, [s])
  | l <- ls
  , s <- zipWith Segment l (drop 1 l)
  , c <- touched s
  ]

-- | The squares that the box around a segment reaches
touched :: Segment -> [Cell]
touched s =
  [ (y, x)
  | y <- reach latitudes s.from.latitude s.to.latitude
  , x <- reach longitudes s.from.longitude s.to.longitude
  ]

-- | The squares of the earth, by the whole degrees south and west of them
latitudes, longitudes :: (Int, Int)
latitudes  = (-90, 90)
longitudes = (-180, 180)

-- | The whole degrees from one number to another, in either order, that are on the earth
--
-- A box that goes past the poles does not make a list longer than the earth.
reach :: (Int, Int) -> Double -> Double -> [Int]
reach (low, high) a b = [floor $ onEarth $ min a b .. floor $ onEarth $ max a b]
 where
  onEarth = max (fromIntegral low) . min (fromIntegral high)

-- | The segments in the squares that a box reaches
--
-- Every segment that is in the box is found, and so are some near it.
segmentsIn :: Box -> Coast -> Set Segment
segmentsIn b (Coast m) = Set.fromList $ concat
  [ ss
  | y <- reach latitudes b.south b.north
  , x <- reach longitudes b.west b.east
  , Just ss <- [Map.lookup (y, x) m]
  ]
