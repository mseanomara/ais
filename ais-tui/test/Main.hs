module Main (main) where

import Test.AIS.TUI qualified as TUI
import Test.Tasty

main :: IO ()
main = defaultMain TUI.tests
