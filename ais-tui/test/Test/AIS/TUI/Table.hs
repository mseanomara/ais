module Test.AIS.TUI.Table (tests) where

import Geo.LatLon
import AIS.Pretty
import AIS.TUI.Table
import AIS.Track qualified as Track
import Control.Monad
import Data.Time
import AIS.Test.Support
import Test.Tasty
import Test.Tasty.HUnit
import AIS.Test.Vectors (Vector)
import AIS.Test.Vectors qualified as V

tests :: TestTree
tests = testGroup "Table"
  -- The layout is a regression, looked over by eye: each cell starts under
  -- its heading, which is
  --
  --   NAME                  TYPE                      MMSI       LAT        LON         SOG kn  COG °  HDG ° AGE
  [ testCase "a vessel with a name, a position and a motion" $ do
      t <- heard [(0, V.capAvontuurA), (1, V.capAvontuurPos2)]
      rows t @?= ["AVONTUUR              Class B                   368246220  33.61174   -117.92709  0.0     203.9  43    30s"]
  , testCase "what is not known is a dash, and a ship type beats the sort of station" $ do
      -- REEL ENERGY has a name and a ship type from message 24, and no position
      t <- heard [(0, V.capReelEnergyA), (1, V.capReelEnergyB)]
      rows t @?= ["REEL ENERGY           Pleasure craft            338223624  -          -           -       -      -     30s"]
  , testCase "with a station, the distance and bearing from it follow the position" $ do
      -- The base station off Catalina, from the harbour. Worked out apart from
      -- this code, with the haversine formula: 27.92 nautical miles, 240.86 degrees
      t <- heard [(0, V.capBase)]
      toText (heading $ Just harbour) @?= "NAME                  TYPE                      MMSI       LAT        LON         DIST nm  BRG °  SOG kn  COG °  HDG ° AGE"
      rowsFrom (Just harbour) t @?= ["-                     Base station              3669139    33.37955   -118.41643  27.9     241    -       -      -     31s"]
  ]
 where
  rows = rowsFrom Nothing
  rowsFrom station t = toText . row station (at 31) <$> Track.summaries t
  harbour = LatLon 33.607 (-117.930)

at :: NominalDiffTime -> UTCTime
at s = addUTCTime s $ UTCTime (fromGregorian 2026 12 6) 0

heard :: [(NominalDiffTime, Vector)] -> IO Track.Track
heard = foldM step Track.empty
 where
  step t (s, v) = decodeVector v >>= \m -> pure $ Track.update (at s) m t
