module Test.Braille (tests) where

import Test.Braille.Canvas qualified as Canvas
import Test.Tasty

tests :: TestTree
tests = testGroup "Braille"
  [ Canvas.tests
  ]
