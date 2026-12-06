module Test.AIS.Track (tests) where

import AIS.Field.MMSI
import AIS.Track (Track)
import AIS.Track qualified as Track
import Control.Monad
import Data.Functor
import Data.Time
import Test.AIS.Track.Name qualified as Name
import Test.AIS.Track.Summary qualified as Summary
import AIS.Test.Support
import Test.Tasty
import Test.Tasty.HUnit
import AIS.Test.Vectors (Vector)
import AIS.Test.Vectors qualified as V

tests :: TestTree
tests = testGroup "Track"
  [ Name.tests
  , Summary.tests
  , testGroup "update"
      [ testCase "a later message replaces the last of its kind" $ do
          t <- heard [(0, V.capAvontuurPos1), (1, V.capAvontuurPos2)]
          case Track.summaries t of
            [(_, s)] -> do
              fmap (.at) s.fix @?= Just (at 1)
              assertPosition "position" (33.611735, -117.927088) $ (.position) <$> s.fix
            other    -> assertFailure $ "expected one vessel, got " <> show other
      ]
  , testGroup "prune"
      [ testCase "vessels not heard for a while are forgotten" $ do
          t <- heard [(0, V.capReelEnergyA), (700, V.capAvontuurA)]
          fmap fst (Track.summaries $ Track.prune 600 (at 700) t) @?= [MMSI 368246220]
      , testCase "vessels heard within the limit are kept" $ do
          t <- heard [(0, V.capReelEnergyA), (600, V.capAvontuurA)]
          length (Track.summaries $ Track.prune 600 (at 600) t) @?= 2
      ]
  ]

-- | A time, a number of seconds into the day of the captures
at :: NominalDiffTime -> UTCTime
at s = addUTCTime s $ UTCTime (fromGregorian 2026 12 6) 0

-- | The track after hearing vectors, each at a number of seconds
heard :: [(NominalDiffTime, Vector)] -> IO Track
heard = foldM step Track.empty
 where
  step t (s, v) = decodeVector v <&> \m -> Track.update (at s) m t
