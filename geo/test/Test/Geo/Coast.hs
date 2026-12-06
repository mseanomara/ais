module Test.Geo.Coast (tests) where

import Geo.LatLon
import Geo
import Data.Foldable
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests = testGroup "Coast"
  [ testCase "a run of points is a segment between each pair, and one point is none" $ do
      let shore = fromLines [[a, b, c], [d]]
      toList (segmentsIn everywhere shore) @?= [Segment a b, Segment b c]
  , testCase "a segment is found from any square it crosses" $ do
      -- From 0.5 E to 3.5 E along 0.5 N, so through four squares
      let shore = fromLines [[LatLon 0.5 0.5, LatLon 0.5 3.5]]
          middle = Box {south = 0.2, west = 2.2, north = 0.8, east = 2.8}
      length (segmentsIn middle shore) @?= 1
  , testCase "a segment far from a box is not found" $ do
      let shore = fromLines [[a, b]]
          elsewhere = Box {south = 20, west = 20, north = 21, east = 21}
      length (segmentsIn elsewhere shore) @?= 0
  , testCase "a box past the edge of the earth finds what is on it, and ends" $ do
      let shore = fromLines [[a, b]]
          beyond = Box {south = -1e300, west = -1e300, north = 1e300, east = 1 / 0}
      length (segmentsIn beyond shore) @?= 1
  ]
 where
  a = LatLon 33.1 (-118.1)
  b = LatLon 33.4 (-117.7)
  c = LatLon 33.8 (-117.9)
  d = LatLon 10 10
  everywhere = Box {south = -90, west = -180, north = 90, east = 180}
