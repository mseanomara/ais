module Test.AIS.Bits (tests) where

import AIS.Bits
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests = testGroup "Bits"
  [ testGroup "reading"
      [ testCase "unsigned reads across a byte boundary" $
          runGet ((,) <$> unsigned 4 <*> unsigned 8) (fromBytes "\xA5\x5A")
            @?= Right (0xA, 0x55)
      , testCase "unsigned reads a full 64 bit field" $
          runGet (unsigned 64) (fromBytes "\x01\x02\x03\x04\x05\x06\x07\x08")
            @?= Right 0x0102030405060708
      , testCase "signed sign extends" $ do
          runGet (signed 8) (fromBytes "\xFF") @?= Right (-1)
          runGet (signed 8) (fromBytes "\x80") @?= Right (-128)
          runGet (signed 8) (fromBytes "\x7F") @?= Right 127
          runGet (signed 4) (fromBytes "\x80") @?= Right (-8)
      , testCase "bool, skip and remaining" $
          runGet ((,,) <$> bool <*> (skip 3 *> remaining) <*> bool) (fromBytes "\x88")
            @?= Right (True, 4, True)
      , testCase "rest returns the unread bits" $
          runGet (skip 4 *> rest) (fromBytes "\xAB\xCD")
            @?= Right (BitString "\xBC\xD0" 12)
      , testCase "text6 decodes and strips padding" $ do
          -- A=1 B=2 @=0 space=32
          runGet (text6 4) (fromBytes "\x04\x20\x20") @?= Right "AB"
          -- A=1 zero=48
          runGet (text6 2) (fromBytes "\x07\x00") @?= Right "A0"
      , testCase "reading past the end is Truncated" $ do
          runGet (unsigned 8) (BitString "\xFF" 4) @?= Left (Truncated 8 4)
          runGet (unsigned 6) (fromBytes "") @?= Left (Truncated 6 0)
      ]
  , testGroup "fromArmored"
      [ testCase "packs 6-bit values" $ do
          -- 'w' is 63, '0' is 0
          fromArmored "w" 0 @?= Right (BitString "\xFC" 6)
          fromArmored "0w" 0 @?= Right (BitString "\x03\xF0" 12)
      , testCase "drops fill bits" $
          fromArmored "0" 2 @?= Right (BitString "\x00" 4)
      , testCase "rejects bad input" $ do
          fromArmored "1~" 0 @?= Left (InvalidArmor 126)
          fromArmored "1" (-1) @?= Left (InvalidFillBits (-1))
          fromArmored "1" 6 @?= Left (InvalidFillBits 6)
          fromArmored "" 1 @?= Left (InvalidFillBits 1)
      ]
  ]
