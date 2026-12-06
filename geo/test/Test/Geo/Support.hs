-- | Helpers shared by the tests
module Test.Geo.Support where

import Test.Tasty.HUnit

-- | Check that a number is within a tolerance of what is expected
assertWithin :: Double -> String -> Double -> Double -> Assertion
assertWithin tolerance label expected actual =
  assertBool (label <> ": expected " <> show expected <> ", got " <> show actual) $
    abs (expected - actual) < tolerance
