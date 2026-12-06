module Test.AIS.Track.Name (tests) where

import AIS.Message
import AIS.Track.Name
import AIS.Test.Support
import Test.Tasty
import Test.Tasty.HUnit
import AIS.Test.Vectors qualified as V

tests :: TestTree
tests = testGroup "Name"
  [ testCase "a name from a name message beats a call sign, whichever came first" $ do
      -- Both are from the same unit, AVONTUUR
      callSign <- nameOf . (.msgBody) <$> decodeVector V.capAvontuurStatic
      called <- nameOf . (.msgBody) <$> decodeVector V.capAvontuurA
      callSign @?= Name SourceCallSign "WDM8761"
      called @?= Name SourceName "AVONTUUR"
      callSign <> called @?= called
      called <> callSign @?= called
  , testCase "an empty call sign is no name" $
      -- Part B of REEL ENERGY has none
      (nameOf . (.msgBody) <$> decodeVector V.capReelEnergyB) >>= (@?= mempty)
  ]
