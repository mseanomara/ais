module Main (main) where

import Test.AIS qualified as AIS
import Test.Tasty

main :: IO ()
main = defaultMain AIS.tests
