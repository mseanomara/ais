module Test.AIS.Message.Binary (tests) where

import AIS.Bits
import AIS.Field.MMSI
import AIS.Message
import AIS.Test.Support
import Test.Tasty
import Test.Tasty.HUnit
import AIS.Test.Vectors qualified as V

tests :: TestTree
tests = testGroup "Binary"
  [ testGroup "Message 6 (addressed binary)"
      [ testCase "real sentence (gpsd sample.aivdm, regression)" $ do
          m <- decodeVector V.sample6
          m.msgSource @?= MMSI 150834090
          r <- addressedBinary m
          r.sequenceNumber @?= 3
          r.destination @?= MMSI 313240222
          r.retransmit @?= False
          r.payload.appId @?= ApplicationId {appDAC = 669, appFI = 11}
          r.payload.binData.length @?= 48
      ]
  , testGroup "Message 8 (binary broadcast)"
      [ testCase "real sentence: DAC, FI and payload size (pyais docs, regression)" $ do
          m <- decodeVector V.pyais8
          m.msgSource @?= MMSI 366999712
          r <- broadcastBinary m
          r.payload.appId @?= ApplicationId {appDAC = 366, appFI = 56}
          -- 52 characters * 6 bits, minus 40 header bits, minus the 16 bit id
          r.payload.binData.length @?= 256
      ]
  ]

addressedBinary :: AISMessage -> IO AddressedBinary
addressedBinary m = case m.msgBody of
  BodyAddressedBinary r -> pure r
  b                     -> assertFailure $ "expected BodyAddressedBinary, got " <> show b

broadcastBinary :: AISMessage -> IO BroadcastBinary
broadcastBinary m = case m.msgBody of
  BodyBroadcastBinary r -> pure r
  b                     -> assertFailure $ "expected BodyBroadcastBinary, got " <> show b
