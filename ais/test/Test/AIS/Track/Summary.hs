module Test.AIS.Track.Summary (tests) where

import Geo.LatLon
import AIS.Message
import AIS.Track.Name
import AIS.Track.Summary
import AIS.Track.Vessel
import Control.Monad
import Data.List
import Data.Time
import AIS.Test.Support
import Test.Tasty
import Test.Tasty.HUnit
import AIS.Test.Vectors qualified as V

tests :: TestTree
tests = testGroup "Summary"
  [ testCase "a vessel is told from all its messages, in any order" $ do
      -- Name from part A, call sign from part B, position from message 18
      heard <- zip [at 0, at 1, at 2] <$> traverse body
        [V.capAvontuurStatic, V.capAvontuurPos1, V.capAvontuurA]
      forM_ (permutations heard) $ \order -> do
        s <- summarise <$> vessel order
        s.name @?= Name SourceName "AVONTUUR"
        s.lastSeen @?= at 2
        case s.fix of
          Nothing -> assertFailure "no fix"
          Just f  -> do
            f.at @?= at 1
            assertClose "latitude" 33.611763 f.position.latitude
            assertClose "longitude" (-117.927092) f.position.longitude
            f.sog @?= Just 0
            f.cog @?= Just 203.9
            f.heading @?= Just 43
  ]
 where
  body v = (.msgBody) <$> decodeVector v
  at s = addUTCTime s $ UTCTime (fromGregorian 2026 12 6) 0
  vessel order = case foldl' hear Nothing order of
    Nothing -> assertFailure "no messages"
    Just v  -> pure v
  hear acc (t, b) = Just $ maybe (single t b) (record t b) acc
