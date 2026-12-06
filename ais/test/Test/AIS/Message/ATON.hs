module Test.AIS.Message.ATON (tests) where

import AIS.Field.Dimensions
import AIS.Field.EPFD
import AIS.Field.MMSI
import AIS.Message
import AIS.Test.Support
import Test.Tasty
import Test.Tasty.HUnit
import AIS.Test.Vectors qualified as V

tests :: TestTree
tests = testGroup "ATON"
  [ testGroup "Message 21 (real sentences)"
      [ testCase "reference point DFO2 (published: rs162 tests)" $ do
          m <- decodeVector V.dfo2
          m.msgRepeat @?= 0
          m.msgSource @?= MMSI 316021442
          r <- aton m
          r.atonType @?= ATONType 1
          r.name @?= "DFO2"
          r.nameExtension @?= ""
          r.highAccuracy @?= True
          assertPosition "position" (48.65457, -123.429155) r.position
          r.dimensions @?= Dimensions 0 0 0 0
          r.epfd @?= EPFDGPS
          r.offPosition @?= True
          r.raim @?= True
          r.virtual @?= False
          r.assignedMode @?= False
      , testCase "name extension (gpsd sample; name and latitude published: nmea-parser tests)" $ do
          m <- decodeVector V.greene
          r <- aton m
          -- 20 character name plus 11 character extension
          r.name @?= "CHINA ROSE MURPHY EX"
          r.nameExtension @?= "PRESS ALERT"
          -- cardinal mark north
          r.atonType @?= ATONType 20
          r.highAccuracy @?= False
          assertPosition "position" (47.9206183333, -122.69859167) r.position
      ]
  ]

aton :: AISMessage -> IO ATONReport
aton m = case m.msgBody of
  BodyATON r -> pure r
  b          -> assertFailure $ "expected BodyATON, got " <> show b
