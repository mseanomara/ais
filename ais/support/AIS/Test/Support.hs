-- | Helpers shared by the tests
module AIS.Test.Support where

import Geo.LatLon
import AIS.Message
import AIS.NMEA
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BS.Char8
import Numeric
import Test.Tasty.HUnit
import AIS.Test.Vectors

-- | Decode a vector, which must work
decodeVector :: Vector -> IO AISMessage
decodeVector v = either (assertFailure . show) pure $ decodeArmored v.armored v.fill

-- | Wrap a sentence body with the introducer and a correct checksum
sentence :: ByteString -> ByteString
sentence body = "!" <> body <> "*" <> BS.Char8.pack hex
 where
  hex = case showHex (checksum body) "" of
    [c] -> ['0', c]
    cs  -> cs

assertClose :: String -> Double -> Double -> Assertion
assertClose = assertWithin 1e-6

-- | Check that a number is within a tolerance of what is expected
assertWithin :: Double -> String -> Double -> Double -> Assertion
assertWithin tolerance label expected actual =
  assertBool (label <> ": expected " <> show expected <> ", got " <> show actual) $
    abs (expected - actual) < tolerance

-- | Check a position given as (latitude, longitude)
assertPosition :: String -> (Double, Double) -> Maybe LatLon -> Assertion
assertPosition label (lat, lon) = \case
  Nothing -> assertFailure $ label <> ": position not available"
  Just p  -> do
    assertClose (label <> " latitude") lat p.latitude
    assertClose (label <> " longitude") lon p.longitude

assertSyntax :: Show a => Either NMEAError a -> Assertion
assertSyntax = \case
  Left (Syntax _) -> pure ()
  other           -> assertFailure $ "expected Syntax, got " <> show other
