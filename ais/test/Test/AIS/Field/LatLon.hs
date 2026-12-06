module Test.AIS.Field.LatLon (tests) where

import AIS.Bits
import AIS.Field.LatLon
import AIS.Test.Support
import Data.Bits
import Data.ByteString qualified as BS
import Data.Word
import Geo.LatLon
import Test.Tasty
import Test.Tasty.HUnit

-- | These positions are made up, to reach edges that no vector in the tests
-- has: the fields are packed here from the degrees.
tests :: TestTree
tests = testGroup "LatLon"
  [ testCase "a position on the earth is read as degrees" $
      assertPosition "off Newport Beach" (33.607, -117.93) $ readFine 33.607 (-117.93)
  , testCase "the edges of the earth are on it" $ do
      assertPosition "north east" (90, 180) $ readFine 90 180
      assertPosition "south west" (-90, -180) $ readFine (-90) (-180)
  , testCase "181 degrees and 91 degrees are not available" $ do
      readFine 33 181 @?= Nothing
      readFine 91 (-117) @?= Nothing
  , testCase "what is past the edge of the earth is not a position" $ do
      readFine 95 (-117) @?= Nothing
      readFine 33 (-200) @?= Nothing
  , testCase "a long range position is checked the same way" $ do
      assertPosition "long range" (33.6, -117.9) $ readLongRange 33.6 (-117.9)
      readLongRange 95 (-117) @?= Nothing
  ]

-- | The position read from a field packed from the degrees
readFine :: Double -> Double -> Maybe LatLon
readFine lat lon = either (const Nothing) id $ runGet getLatLon $ pack 28 27 (units 600000 lon) (units 600000 lat)

readLongRange :: Double -> Double -> Maybe LatLon
readLongRange lat lon = either (const Nothing) id $ runGet getLatLonLongRange $ pack 18 17 (units 600 lon) (units 600 lat)

units :: Double -> Double -> Integer
units unit = round . (* unit)

-- | Two's complement fields of some widths, one after the other, in a bit string
pack :: Int -> Int -> Integer -> Integer -> BitString
pack w1 w2 a b = BitString (BS.pack $ bytes <$> [pad - 8, pad - 16 .. 0]) total
 where
  total = w1 + w2
  pad = 8 * ((total + 7) `div` 8)
  joined = (a .&. mask w1) `shiftL` w2 .|. (b .&. mask w2)
  mask w = bit w - 1
  bytes :: Int -> Word8
  bytes s = fromIntegral $ (joined `shiftL` (pad - total)) `shiftR` s .&. 0xFF
