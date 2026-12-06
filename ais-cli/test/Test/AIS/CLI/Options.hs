module Test.AIS.CLI.Options (tests) where

import AIS.CLI.Options
import Geo.LatLon
import AIS.Source
import Options.Applicative
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests = testGroup "Options"
  [ testCase "a file and a UDP port together are refused, not one picked quietly" $
      parse ["--file", "capture.nmea", "--udp", "10110"] @?= Nothing
  , testCase "the place of the antenna and a shore go with the table and map" $
      parse ["--udp", "10110", "--tui", "--here", "33.607,-117.93", "--coast", "shore.geojson"]
        @?= Just Options
          { source = UDP 10110
          , mode   = Browse Browser
              { station = Just $ LatLon 33.607 (-117.93)
              , coast   = Just "shore.geojson"
              }
          }
  , testCase "a place without the table and map is refused, not ignored" $
      parse ["--udp", "10110", "--here", "33.607,-117.93"] @?= Nothing
  ]
 where
  parse = getParseResult . execParserPure defaultPrefs parserInfo
