module Main (main) where

import Test.AIS.CLI qualified as CLI
import Test.Tasty

main :: IO ()
main = defaultMain CLI.tests
