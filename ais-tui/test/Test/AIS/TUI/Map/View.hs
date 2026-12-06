module Test.AIS.TUI.Map.View (tests) where

import Geo.LatLon
import Geo
import Braille.Canvas
import AIS.TUI.Map
import AIS.Test.Support
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests = testGroup "View"
  [ testGroup "fit"
      [ testCase "with a station, it is the centre and the farthest vessel is inside" $
          fit (Just harbour) [catalina, harbour] @?= Just View
            { centre = harbour
            , radius = 1.1 * distance harbour catalina
            }
      , testCase "without a station, it is the middle of the vessels" $
          fmap (.centre) (fit Nothing [LatLon 33 (-118), LatLon 34 (-117)])
            @?= Just (LatLon 33.5 (-117.5))
      , testCase "with nothing to take in, there is no view" $
          fit Nothing [] @?= Nothing
      , testCase "a single vessel at the station still gets some room" $
          fmap (.radius) (fit (Just harbour) [harbour]) @?= Just 2
      ]
  , testGroup "zoom"
      [ testCase "zooming in stops at half a nautical mile" $
          (iterate zoomIn View {centre = harbour, radius = 40} !! 50).radius @?= 0.5
      , testCase "zooming out stops at a thousand" $
          (iterate zoomOut View {centre = harbour, radius = 40} !! 50).radius @?= 1000
      ]
  , testCase "panning north goes a quarter of the radius, due north" $ do
      let v = View {centre = harbour, radius = 40}
          moved = (pan North v).centre
      assertWithin 1e-3 "distance" 10 (distance harbour moved)
      assertWithin 1e-6 "bearing" 0 (bearing harbour moved)
  , testGroup "toDot"
      [ testCase "the centre is the middle of the canvas" $
          toDot screen view harbour @?= Dot {x = 100, y = 56}
      , testCase "the radius up from the centre is the top of the canvas" $
          (toDot screen view $ unproject harbour Plane {east = 0, north = view.radius}).y @?= 0
      ]
  ]
 where
  harbour  = LatLon 33.607 (-117.930)
  catalina = LatLon 33.37957 (-118.41642)
  screen   = Screen {columns = 100, rows = 28}
  view     = View {centre = harbour, radius = 40}
