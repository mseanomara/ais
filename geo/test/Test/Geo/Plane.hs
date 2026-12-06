module Test.Geo.Plane (tests) where

import Geo.LatLon
import Geo
import Test.Geo.Support
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests = testGroup "Plane"
  [ testCase "a position goes out and comes back" $ do
      let p = unproject harbour $ project harbour farOut
      assertWithin 1e-9 "latitude" farOut.latitude p.latitude
      assertWithin 1e-9 "longitude" farOut.longitude p.longitude
  , testCase "the plane agrees with the great circle within its range" $ do
      -- The base station off Catalina, about 28 nautical miles away
      let Plane {east = e, north = n} = project harbour farOut
      assertWithin 0.03 "distance" (distance harbour farOut) (sqrt $ e * e + n * n)
  ]
 where
  harbour = LatLon 33.607 (-117.930)
  farOut  = LatLon 33.37955 (-118.416427)
