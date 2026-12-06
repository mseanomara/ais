module Test.AIS.Message.Position (tests) where

import AIS.Field.CommState
import AIS.Field.MMSI
import AIS.Field.TimeStamp
import AIS.Message
import AIS.Test.Support
import Test.Tasty
import Test.Tasty.HUnit
import AIS.Test.Vectors qualified as V

tests :: TestTree
tests = testGroup "Position"
  [ testGroup "Messages 1, 2, 3 (real sentences, regression)"
      -- Expected values are this decoder's own output. They were sanity checked
      -- (the MMSI country prefix matches the position) but are not published.
      [ testCase "message 1, moored (gpsd documentation example)" $ do
          m <- decodeVector V.gpsdDoc1
          m.msgRepeat @?= 0
          m.msgSource @?= MMSI 477553000
          r <- classA m
          r.kind @?= ScheduledReport
          r.navStatus @?= Moored
          r.sog @?= Just 0
          r.highAccuracy @?= False
          assertPosition "position" (47.58283333, -122.34583333) r.position
          r.cog @?= Just 51
          r.heading @?= Just 181
          r.timestamp @?= TimeSecond 15
          r.raim @?= False
      , testCase "message 1, rate of turn and heading not available (pyais README)" $ do
          m <- decodeVector V.pyais1
          m.msgSource @?= MMSI 367380120
          r <- classA m
          r.kind @?= ScheduledReport
          r.rateOfTurn @?= Nothing
          r.heading @?= Nothing
          r.sog @?= Just 0.1
          r.cog @?= Just 245.2
          r.timestamp @?= TimeSecond 59
          r.raim @?= True
          assertPosition "position" (37.80694833, -122.40433333) r.position
      , testCase "message 1, turning left fast (Schwehr sample)" $ do
          m <- decodeVector V.schwehr1
          m.msgSource @?= MMSI 371798000
          r <- classA m
          r.kind @?= ScheduledReport
          r.rateOfTurn @?= Just TurningLeftFast
          r.sog @?= Just 12.3
          r.cog @?= Just 224
          r.heading @?= Just 215
          r.highAccuracy @?= True
      , testCase "message 2, turning right fast" $ do
          m <- decodeVector V.sample2
          m.msgSource @?= MMSI 356302000
          r <- classA m
          r.kind @?= AssignedScheduledReport
          r.rateOfTurn @?= Just TurningRightFast
          r.sog @?= Just 13.9
          assertPosition "position" (40.39235833, -71.62614333) r.position
      , testCase "message 3, interrogation response" $ do
          m <- decodeVector V.schwehr3
          m.msgSource @?= MMSI 563808000
          r <- classA m
          r.kind @?= InterrogationResponse
          r.navStatus @?= Moored
          r.rateOfTurn @?= Just (Turning 0)
          assertPosition "position" (36.91, -76.32753333) r.position
          r.cog @?= Just 252
          r.heading @?= Just 352
      ]
  , testGroup "Message 18 (captured, regression)"
      -- Message 18 has no published sentence among the vectors.
      [ testCase "a carrier sense unit" $ do
          m <- decodeVector V.capClassB
          m.msgSource @?= MMSI 338550819
          r <- classB m
          r.sog @?= Just 0
          assertPosition "position" (33.620258, -117.928485) r.position
          r.cog @?= Just 268.4
          r.heading @?= Nothing
          r.timestamp @?= TimeSecond 24
          r.transmitPower @?= False
          r.flags @?= ClassBFlags
            { carrierSense = True
            , hasDisplay   = False
            , hasDSC       = True
            , wholeBand    = True
            , acceptsMsg22 = False
            , assignedMode = False
            }
          r.raim @?= True
          r.commState @?= CommState {commSelector = Just True, commRaw = 393222}
      ]
  ]

classB :: AISMessage -> IO ClassBPosition
classB m = case m.msgBody of
  BodyClassBPosition r -> pure r
  b                    -> assertFailure $ "expected BodyClassBPosition, got " <> show b

classA :: AISMessage -> IO ClassAPosition
classA m = case m.msgBody of
  BodyClassAPosition r -> pure r
  b                    -> assertFailure $ "expected BodyClassAPosition, got " <> show b
