module Main (main) where

import Test.Geo qualified as Geo
import Test.Tasty

main :: IO ()
main = defaultMain Geo.tests
