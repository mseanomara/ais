module Test.AIS.Decode (tests) where

import AIS
import Data.ByteString (ByteString)
import Data.List
import AIS.Test.Support
import Test.Tasty
import Test.Tasty.HUnit
import AIS.Test.Vectors qualified as V

tests :: TestTree
tests = testGroup "decodeLine"
  [ testCase "a single line decodes at once" $ do
      expected <- decodeVector V.schwehr1
      run [V.schwehr1Line] @?= [Right $ Just expected]
  , testCase "fragments are joined before decoding" $
      fmap (fmap (.msgSource)) <$> run V.dfo2.sentences
        @?= [Right Nothing, Right $ Just $ MMSI 316021442]
  , testCase "a sentence that is not valid is an NMEAFailure" $
      run ["!AIVDM,1,1,,A,15RTgt0PAso;90TKcjM8h6g208CQ,0*4B"]
        @?= [Left $ NMEAFailure $ BadChecksum 0x4B 0x4A]
  , testCase "a payload that does not decode is a DecodeFailure" $
      run [sentence "AIVDM,1,1,,A,E4eHJhPR37,0"] @?= [Left $ DecodeFailure $ Truncated 6 5]
  , testCase "a bad line does not disturb a message in progress" $ do
      dfo2 <- decodeVector V.dfo2
      case run [V.dfo2a, "garbage", V.dfo2b] of
        [Right Nothing, Left (NMEAFailure (Syntax _)), Right (Just m)] -> m @?= dfo2
        other -> assertFailure $ "unexpected results: " <> show other
  ]

-- | Feed lines in order, keeping the reassembler between them
run :: [ByteString] -> [Either LineError (Maybe AISMessage)]
run = snd . mapAccumL decodeLine emptyReassembler
