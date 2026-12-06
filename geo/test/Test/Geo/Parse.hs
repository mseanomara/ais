module Test.Geo.Parse (tests) where

import Geo.LatLon
import Geo
import Data.Either
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests = testGroup "Parse"
  [ testCase "decimal degrees, south and west negative" $
      parseLatLon "33.607,-117.93" @?= Right (LatLon 33.607 (-117.93))
  , testCase "whole degrees, and spaces around the comma" $
      parseLatLon "34 , -118" @?= Right (LatLon 34 (-118))
  , testCase "latitude past the pole is refused" $
      assertBool "accepted" $ isLeft $ parseLatLon "91,0"
  , testCase "longitude past the date line is refused" $
      assertBool "accepted" $ isLeft $ parseLatLon "0,181"
  , testCase "a latitude alone is refused" $
      assertBool "accepted" $ isLeft $ parseLatLon "33.6"
  , testCase "text after the longitude is refused" $
      assertBool "accepted" $ isLeft $ parseLatLon "33.6,-117.9 N"
  ]
