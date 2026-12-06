module Main (main) where

import Test.Braille qualified as Braille
import Test.Tasty

main :: IO ()
main = defaultMain Braille.tests
