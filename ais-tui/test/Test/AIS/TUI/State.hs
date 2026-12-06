module Test.AIS.TUI.State (tests) where

import Geo.LatLon
import AIS.Stream
import AIS.TUI.State
import AIS.TUI.Map
import Data.Time
import AIS.Test.Support
import Test.Tasty
import Test.Tasty.HUnit
import AIS.Test.Vectors qualified as V

tests :: TestTree
tests = testGroup "State"
  [ testCase "the first move starts from what the map was showing" $ do
      s <- heardOne
      shown s @?= Just View {centre = harbour, radius = 2}
      (shown $ handle (Commanded ZoomIn) s) @?= Just View {centre = harbour, radius = 2 / 1.5}
  , testCase "fitting takes the map back to what is heard" $ do
      s <- heardOne
      shown (handle (Commanded Fit) $ handle (Commanded $ Pan North) s) @?= shown s
  , testCase "with nothing to show there is nothing to move" $
      handle (Commanded ZoomIn) (initial Nothing mempty start) @?= initial Nothing mempty start
  ]
 where
  harbour = LatLon 33.607 (-117.930)
  start = UTCTime (fromGregorian 2026 12 6) 0
  heardOne = do
    m <- decodeVector V.capAvontuurPos1
    pure $ handle (Arrived start $ Decoded m) $ initial (Just harbour) mempty start
