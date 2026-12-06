module Test.AIS.TUI.Map (tests) where

import Test.AIS.TUI.Map.Pane qualified as Pane
import Test.AIS.TUI.Map.Scene qualified as Scene
import Test.AIS.TUI.Map.View qualified as View
import Test.Tasty

tests :: TestTree
tests = testGroup "Map"
  [ View.tests
  , Scene.tests
  , Pane.tests
  ]
