module Test.AIS.TUI (tests) where

import Test.AIS.TUI.Map qualified as Map
import Test.AIS.TUI.State qualified as State
import Test.AIS.TUI.Table qualified as Table
import Test.Tasty

tests :: TestTree
tests = testGroup "TUI"
  [ Map.tests
  , State.tests
  , Table.tests
  ]
