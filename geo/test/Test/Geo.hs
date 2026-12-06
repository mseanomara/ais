module Test.Geo (tests) where

import Test.Geo.Coast qualified as Coast
import Test.Geo.Distance qualified as Distance
import Test.Geo.Parse qualified as Parse
import Test.Geo.Plane qualified as Plane
import Test.Tasty

tests :: TestTree
tests = testGroup "Geo"
  [ Distance.tests
  , Plane.tests
  , Coast.tests
  , Parse.tests
  ]
