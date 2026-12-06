module Test.AIS (tests) where

import Test.AIS.Bits qualified as Bits
import Test.AIS.Decode qualified as Decode
import Test.AIS.Field qualified as Field
import Test.AIS.Message qualified as Message
import Test.AIS.NMEA qualified as NMEA
import Test.AIS.Track qualified as Track
import Test.Tasty

tests :: TestTree
tests = testGroup "AIS"
  [ Bits.tests
  , NMEA.tests
  , Decode.tests
  , Field.tests
  , Message.tests
  , Track.tests
  ]
