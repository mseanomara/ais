module Test.AIS.CLI (tests) where

import Test.Tasty
import Test.AIS.CLI.Options qualified as Options

tests :: TestTree
tests = testGroup "CLI"
  [ Options.tests
  ]
