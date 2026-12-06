module Test.AIS.TUI.Map.Scene (tests) where

import AIS.TUI.Map
import AIS.Track qualified as Track
import Control.Monad
import Data.Functor
import Data.Time
import AIS.Test.Support
import Test.Tasty
import Test.Tasty.HUnit
import AIS.Test.Vectors qualified as V

tests :: TestTree
tests = testGroup "Scene"
  [ testCase "a name comes before an MMSI, however long ago it was heard" $ do
      -- AVONTUUR is heard first, and the Class B unit with no name after it
      t <- foldM hear Track.empty
        [ (0, V.capAvontuurA)
        , (1, V.capAvontuurPos2)
        , (2, V.capClassB)
        ]
      (.label) <$> fromSummaries (Track.summaries t) @?= ["AVONTUUR", "338550819"]
  ]
 where
  hear t (s, v) = decodeVector v <&> \m -> Track.update (at s) m t
  at s = addUTCTime s $ UTCTime (fromGregorian 2026 12 6) 0
