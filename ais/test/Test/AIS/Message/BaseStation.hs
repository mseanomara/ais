module Test.AIS.Message.BaseStation (tests) where

import AIS.Field.CommState
import AIS.Field.EPFD
import AIS.Field.MMSI
import AIS.Message
import AIS.Test.Support
import Test.Tasty
import Test.Tasty.HUnit
import AIS.Test.Vectors qualified as V

tests :: TestTree
tests = testGroup "BaseStation"
  [ testGroup "Message 4 (captured, regression)"
      [ testCase "base station off Catalina" $ do
          m <- decodeVector V.capBase
          m.msgSource @?= MMSI 3669139
          r <- baseStation m
          r.isUTCResponse @?= False
          -- The date is wrong, 1024 weeks behind today, which is what a
          -- GPS receiver does when the week counter rolls over. The time of
          -- day is right: the capture was made at 02:38 UTC.
          r.utc @?= PartialUTC
            { year = Just 2007, month = Just 4, day = Just 23
            , hour = Just 2, minute = Just 38, second = Just 41
            }
          r.highAccuracy @?= True
          assertPosition "position" (33.37955, -118.416427) r.position
          r.epfd @?= EPFDInternalGNSS
          r.raim @?= True
          r.commState @?= CommState {commSelector = Nothing, commRaw = 2250}
      ]
  ]

baseStation :: AISMessage -> IO BaseStationReport
baseStation m = case m.msgBody of
  BodyBaseStation r -> pure r
  b                 -> assertFailure $ "expected BodyBaseStation, got " <> show b
