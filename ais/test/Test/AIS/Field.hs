module Test.AIS.Field (tests) where

import Test.AIS.Field.LatLon qualified as LatLon
import Test.AIS.Field.ShipType qualified as ShipType
import Test.Tasty

tests :: TestTree
tests = testGroup "Field"
  [ LatLon.tests
  , ShipType.tests
  ]
