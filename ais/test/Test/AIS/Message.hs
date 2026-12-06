module Test.AIS.Message (tests) where

import AIS.Bits
import AIS.Message
import Test.AIS.Message.ATON qualified as ATON
import Test.AIS.Message.BaseStation qualified as BaseStation
import Test.AIS.Message.Binary qualified as Binary
import Test.AIS.Message.Position qualified as Position
import Test.AIS.Message.Static qualified as Static
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests = testGroup "Message"
  [ Position.tests
  , BaseStation.tests
  , Static.tests
  , Binary.tests
  , ATON.tests
  , headerTests
  ]

-- | What every message has, and what happens to the rest
headerTests :: TestTree
headerTests = testGroup "header, unsupported messages and errors"
  [ testCase "an id that is not defined is kept raw" $
      -- "M" is 29, then enough header bits for the repeat and the MMSI
      case decodeArmored "MB?n;be:" 0 of
        Right m -> case m.msgBody of
          BodyUnsupported 29 _ -> pure ()
          other                -> assertFailure $ "expected BodyUnsupported 29, got " <> show other
        Left e  -> assertFailure $ show e
  , testCase "truncated message 21 is Truncated" $
      -- First 10 characters of the DFO2 payload: 60 bits, the name needs 120.
      -- 38 header + 5 type + 2 whole name characters leaves 5 bits for the third.
      decodeArmored "E4eHJhPR37" 0 @?= Left (Truncated 6 5)
  ]
