module Test.AIS.TUI.Map.Pane (tests) where

import Geo.LatLon
import Geo
import AIS.Pretty
import AIS.TUI.Map
import AIS.Track.Craft
import Data.Text (Text)
import Data.Text qualified as Text
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests = testGroup "Pane"
  -- The picture is a regression, looked over by eye: the station is the + in
  -- the middle, the vessel is a nautical mile east of it and the shore is a
  -- straight line a nautical mile west. The rings are a nautical mile apart.
  [ testCase "the header says what the map shows" $
      take 1 drawn @?=
        [ "map 1 vessel with a position centre 33.607 N 117.930 W radius 2.5 nm rings every 1 nm"
        ]
  , testCase "a station, a vessel and a shore" $
      (take 5 . drop 1) drawn @?=
        [ "           ⠄ ⠐  ⠈ ⡇ ⠄2 nm ⠐  ⠄          "
        , "              ⠠  ⠂⡇ ⠄1 nm⠠              "
        , "          ⠄ ⠁     ⡇ + ● ECHO⠁ ⠄         "
        , "              ⠠ ⠁ ⡇ ⠄   ⠁⠠              "
        , "           ⠄⠈     ⡗  ⠐     ⠈ ⠄          "
        ]
  , testCase "vessels in one place are drawn as how many they are" $ do
      let row = drawnWith [together, together, together, apart] !! 3
      assertBool "the three say so, next to the station" $ "+3 vessels" `Text.isInfixOf` row
      assertBool ("the one on its own keeps its glyph and name: " <> show row) $ "● FAR" `Text.isInfixOf` row
      assertBool "the names of the three are left out" $ not $ "HIDDEN" `Text.isInfixOf` row
  , testCase "vessels a few characters apart are one crowd, not two" $ do
      let row = drawnWith [together, apart', together] !! 3
      assertBool ("one count for the three: " <> show row) $ "3 vessels" `Text.isInfixOf` row
  , testCase "a count is not covered by the station" $ do
      let row = drawnWith [at 0, at 0.1] !! 3
      assertBool ("the station stays, the count is beside it: " <> show row) $
        "+" `Text.isInfixOf` row && "2 vessels" `Text.isInfixOf` row
  ]
 where
  at east = together {position = unproject harbour Plane {east, north = 0}}
  apart' = together {position = unproject harbour Plane {east = 1.4, north = 0}}
  together = Mark {position = unproject harbour Plane {east = 0.6, north = 0}, craft = ClassA, label = "HIDDEN"}
  apart    = Mark {position = unproject harbour Plane {east = -3.5, north = 0}, craft = ClassB, label = "FAR"}
  harbour = LatLon 33.607 (-117.930)
  drawn = drawnWith [Mark {position = unproject harbour Plane {east = 1, north = 0}, craft = ClassB, label = "ECHO"}]
  drawnWith :: [Mark] -> [Text]
  drawnWith marks = toText <$> pane (Screen 40 7) (Just View {centre = harbour, radius = 2.5}) Scene
    { station = Just harbour
    , coast   = fromLines [[LatLon 33.5 (-117.95), LatLon 33.7 (-117.95)]]
    , marks
    }
