module Test.Braille.Canvas (tests) where

import Braille.Canvas
import Data.Maybe
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests = testGroup "Canvas"
  [ testCase "each of the eight dots of a character is its braille dot" $
      -- Dots 1, 2, 3, 7 go down the left and 4, 5, 6, 8 down the right, as in
      -- the Unicode block of braille patterns
      [ cell 0 0 $ dots [Dot x y] | (x, y) <- [(0, 0), (0, 1), (0, 2), (0, 3), (1, 0), (1, 1), (1, 2), (1, 3)] ]
        @?= (Just <$> ("\x2801\x2802\x2804\x2840\x2808\x2810\x2820\x2880" :: String))
  , testCase "dots of the same character share it" $
      cell 0 0 (dots [Dot 0 0, Dot 1 3]) @?= Just '\x2881'
  , testCase "a dot goes to the character that holds it" $ do
      cell 3 2 (dots [Dot 7 9]) @?= Just '\x2810'
      cell 0 0 (dots [Dot 7 9]) @?= Nothing
  , testCase "a flat line fills the top of the characters it crosses" $
      [ cell c 0 $ line (Dot 0 0) (Dot 5 0) | c <- [0 .. 3] ]
        @?= [Just '\x2809', Just '\x2809', Just '\x2809', Nothing]
  , testCase "a diagonal line goes through the dots between its ends" $
      [ cell c 0 $ line (Dot 0 0) (Dot 3 3) | c <- [0, 1] ]
        @?= [Just '\x2811', Just '\x2884']
  , testCase "a line is the same from either end" $
      line (Dot 0 0) (Dot 7 2) @?= line (Dot 7 2) (Dot 0 0)
  , testCase "a ring has dots at the top, bottom, left and right" $ do
      let c = ring (Dot 20 20) 10
      -- 10 dots away, in characters of two across and four down
      assertBool "top, bottom" $ all (isJust . ($ c)) [cell 10 2, cell 10 7]
      assertBool "left, right" $ all (isJust . ($ c)) [cell 5 5, cell 15 5]
      cell 10 5 c @?= Nothing
  ]
