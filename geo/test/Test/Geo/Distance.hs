module Test.Geo.Distance (tests) where

import Geo.LatLon
import Geo
import Test.Geo.Support
import Test.Tasty
import Test.Tasty.HUnit

-- | Land's End and John o' Groats, the worked example of the Movable Type
-- Scripts page on latitude and longitude: 968.9 km and an initial bearing of
-- 009 degrees 07 minutes 11 seconds
tests :: TestTree
tests = testGroup "Distance"
  [ testCase "distance is the published 968.9 km, in nautical miles" $
      assertWithin 0.05 "distance" (968.9 / 1.852) (distance landsEnd groats)
  , testCase "bearing is the published 9 degrees 7 minutes 11 seconds" $
      assertWithin 0.001 "bearing" (9 + 7 / 60 + 11 / 3600) (bearing landsEnd groats)
  , testCase "bearing is measured round to the west as well" $
      -- Due west is 270, not -90
      assertWithin 1e-9 "bearing" 270 (bearing (LatLon 0 0) (LatLon 0 (-1)))
  ]
 where
  landsEnd = LatLon (50 + 3 / 60 + 59 / 3600) (negate $ 5 + 42 / 60 + 53 / 3600)
  groats   = LatLon (58 + 38 / 60 + 38 / 3600) (negate $ 3 + 4 / 60 + 12 / 3600)
