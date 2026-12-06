module Test.AIS.Message.Static (tests) where

import AIS.Field.Dimensions
import AIS.Field.EPFD
import AIS.Field.MMSI
import AIS.Field.ShipType
import AIS.Message
import AIS.Test.Support
import Test.Tasty
import Test.Tasty.HUnit
import AIS.Test.Vectors qualified as V

tests :: TestTree
tests = testGroup "Static"
  [ testGroup "Message 5"
      [ testCase "real sentences (gpsd documentation, MT.MITCHELL)" $ do
          -- Published values: the gpsd documentation lists these for the sentence.
          m <- decodeVector V.mtMitchell
          m.msgSource @?= MMSI 369190000
          r <- voyage m
          r.imo @?= Just 6710932
          r.callSign @?= "WDA9674"
          r.name @?= "MT.MITCHELL"
          r.shipType @?= ShipOther NoAdditionalInfo
          r.dimensions @?= Dimensions 90 90 10 10
          r.epfd @?= EPFDGPS
          r.eta @?= ETA {month = Just 1, day = Just 2, hour = Just 8, minute = Just 0}
          r.draught @?= Just 6
          r.destination @?= "SEATTLE"
      , testCase "captured, regression: EL TIGRE" $ do
          m <- decodeVector V.capElTigre
          m.msgSource @?= MMSI 367678390
          r <- voyage m
          r.imo @?= Nothing
          r.callSign @?= "WDI2461"
          r.name @?= "EL TIGRE"
          r.dimensions @?= Dimensions 11 11 3 3
          r.eta @?= ETA {month = Just 8, day = Just 10, hour = Just 16, minute = Just 20}
          r.draught @?= Just 2
          -- The same vessel as the position reports in the capture
          r.destination @?= "NEWPORT BEACH CA"
      ]
  , testGroup "Message 24 (captured, regression)"
      -- No independent decoder was available. The names, call signs and
      -- dimensions are plausible for pleasure craft (ship type 37).
      [ testCase "part A" $ do
          m <- decodeVector V.capReelEnergyA
          m.msgSource @?= MMSI 338223624
          staticData m >>= (@?= StaticPartA {name = "REEL ENERGY"})
      , testCase "part B, without a call sign" $ do
          m <- decodeVector V.capReelEnergyB
          r <- staticData m
          case r of
            StaticPartB {..} -> do
              shipType @?= ShipPleasureCraft
              vendor @?= VendorId {manufacturer = "GAR", model = 3, serial = 299904}
              callSign @?= ""
              dimensions @?= Right (Dimensions 10 4 3 3)
              epfd @?= EPFDUndefined
              vdesCapabilities @?= 0
            other -> assertFailure $ "expected part B, got " <> show other
      , testCase "part B, with a call sign" $ do
          m <- decodeVector V.capAvontuurStatic
          r <- staticData m
          case r of
            StaticPartB {..} -> do
              vendor.manufacturer @?= "FEC"
              callSign @?= "WDM8761"
              dimensions @?= Right (Dimensions 6 21 3 3)
              epfd @?= EPFDInternalGNSS
            other -> assertFailure $ "expected part B, got " <> show other
      ]
  ]

voyage :: AISMessage -> IO ShipStaticVoyage
voyage m = case m.msgBody of
  BodyShipStaticVoyage r -> pure r
  b                      -> assertFailure $ "expected BodyShipStaticVoyage, got " <> show b

staticData :: AISMessage -> IO StaticDataReport
staticData m = case m.msgBody of
  BodyStaticData r -> pure r
  b                -> assertFailure $ "expected BodyStaticData, got " <> show b
