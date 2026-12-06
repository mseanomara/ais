module Test.AIS.NMEA (tests) where

import AIS.NMEA
import Data.ByteString (ByteString)
import Data.List
import AIS.Test.Support
import Test.Tasty
import Test.Tasty.HUnit
import AIS.Test.Vectors (Vector (..))
import AIS.Test.Vectors qualified as V

tests :: TestTree
tests = testGroup "NMEA"
  [ parseTests
  , errorTests
  , reassemblyTests
  ]

-- | Parse and feed lines in order, keeping the reassembler between them
run :: [ByteString] -> [Either NMEAError (Maybe Payload)]
run = snd . mapAccumL step emptyReassembler
 where
  step r line = case parseSentence line of
    Left e  -> (r, Left e)
    Right s -> feed s r

-- | The payload a vector's sentences should give
payloadOf :: Vector -> Payload
payloadOf v = Payload {armored = v.armored, fillBits = v.fill}

--------------------------------------------------------------------------------
-- parseSentence
--------------------------------------------------------------------------------

parseTests :: TestTree
parseTests = testGroup "parseSentence"
  [ testCase "single fragment sentence" $
      parseSentence "!AIVDM,1,1,,A,15RTgt0PAso;90TKcjM8h6g208CQ,0*4A" @?= Right Sentence
        { talker         = "AI"
        , own            = False
        , fragmentCount  = 1
        , fragmentNumber = 1
        , sequenceId     = Nothing
        , channel        = Just 'A'
        , payload        = Payload {armored = "15RTgt0PAso;90TKcjM8h6g208CQ", fillBits = 0}
        }
  , testCase "last fragment of a multi fragment message" $
      parseSentence "!AIVDM,2,2,7,B,@20,4*54" @?= Right Sentence
        { talker         = "AI"
        , own            = False
        , fragmentCount  = 2
        , fragmentNumber = 2
        , sequenceId     = Just 7
        , channel        = Just 'B'
        , payload        = Payload {armored = "@20", fillBits = 4}
        }
  , testCase "own ship report (VDO)" $ do
      s <- either (assertFailure . show) pure $ parseSentence $ V.own8Line
      s.own @?= True
      s.sequenceId @?= Just 4
      s.payload.fillBits @?= 2
  , testCase "surrounding whitespace and line break are ignored" $
      parseSentence ("  " <> V.schwehr1Line <> "\r\n")
        @?= parseSentence (V.schwehr1Line)
  , testCase "empty channel field" $
      fmap (.channel) (parseSentence $ sentence "AIVDM,1,1,,,15RTgt0PAso;90TKcjM8h6g208CQ,0")
        @?= Right Nothing
  ]

--------------------------------------------------------------------------------
-- Errors
--------------------------------------------------------------------------------

errorTests :: TestTree
errorTests = testGroup "parseSentence (errors)"
  [ testCase "wrong checksum" $
      -- 0x4A is the published checksum
      parseSentence "!AIVDM,1,1,,A,15RTgt0PAso;90TKcjM8h6g208CQ,0*4B"
        @?= Left (BadChecksum 0x4B 0x4A)
  , testCase "a line that lost its start in transit (captured)" $
      assertSyntax $ parseSentence V.capCorrupt
  , testCase "empty line" $
      assertSyntax $ parseSentence ""
  , testCase "no checksum" $
      assertSyntax $ parseSentence "!AIVDM,1,1,,A,15RTgt0PAso;90TKcjM8h6g208CQ,0"
  , testCase "checksum is not hex" $
      assertSyntax $ parseSentence "!AIVDM,1,1,,A,15RTgt0PAso;90TKcjM8h6g208CQ,0*ZZ"
  , testCase "checksum is one digit" $
      assertSyntax $ parseSentence "!AIVDM,1,1,,A,15RTgt0PAso;90TKcjM8h6g208CQ,0*4"
  , testCase "too few fields" $
      assertSyntax $ parseSentence $ sentence "AIVDM,1,1,,A,15RTgt0PAso;90TKcjM8h6g208CQ"
  , testCase "too many fields" $
      assertSyntax $ parseSentence $ sentence "AIVDM,1,1,,A,15RTgt0PAso;90TKcjM8h6g208CQ,0,0"
  , testCase "text after the checksum" $
      assertSyntax $ parseSentence $ V.schwehr1Line <> "x"
  , testCase "the message says where the problem is" $
      case parseSentence "!AIVDM,x,1,,B,abc,0*00" of
        Left (Syntax msg) -> assertBool msg $ "unexpected 'x'" `isInfixOf` msg
        other             -> assertFailure $ "expected Syntax, got " <> show other
  , testCase "not an AIS sentence" $
      parseSentence (sentence "GPGGA,1,1,,A,abc,0") @?= Left (NotAIS "GPGGA")
  , testCase "fragment number past the count" $
      parseSentence (sentence "AIVDM,2,3,7,B,abc,0") @?= Left (BadFragment 2 3)
  ]

--------------------------------------------------------------------------------
-- feed
--------------------------------------------------------------------------------

reassemblyTests :: TestTree
reassemblyTests = testGroup "feed"
  [ testCase "every real vector gives the payload it is written with" $
      -- Single fragments are complete at once. Fragments are joined, and the
      -- fill bits come from the last one.
      mapM_
        (\v -> (last $ run v.sentences) @?= Right (Just $ payloadOf v))
        V.real
  , testCase "interleaved messages are kept apart" $
      run (interleave V.dfo2.sentences V.greene.sentences)
        @?= [ Right Nothing
            , Right Nothing
            , Right $ Just $ payloadOf V.dfo2
            , Right $ Just $ payloadOf V.greene
            ]
  , testCase "same sequence id on the two channels is kept apart" $
      run
        [ sentence "AIVDM,2,1,3,A,abc,0"
        , sentence "AIVDM,2,1,3,B,def,0"
        , sentence "AIVDM,2,2,3,B,ghi,2"
        , sentence "AIVDM,2,2,3,A,jkl,4"
        ]
        @?= [ Right Nothing
            , Right Nothing
            , Right $ Just Payload {armored = "defghi", fillBits = 2}
            , Right $ Just Payload {armored = "abcjkl", fillBits = 4}
            ]
  , testCase "a last fragment on its own is out of order" $
      run [V.dfo2b] @?= [Left $ FragmentOutOfOrder 1 2]
  , testCase "a message with a missing fragment is dropped" $ do
      let first3 = sentence "AIVDM,3,1,7,B,abc,0"
          last3 = sentence "AIVDM,3,3,7,B,abc,0"
      run [first3, last3, last3]
        @?= [ Right Nothing
            , Left $ FragmentOutOfOrder 2 3
              -- the partial message is gone, so this one has no start
            , Left $ FragmentOutOfOrder 1 3
            ]
  , testCase "a new first fragment replaces an unfinished message" $
      run [V.dfo2a, V.dfo2a, V.dfo2b]
        @?= [Right Nothing, Right Nothing, Right $ Just $ payloadOf V.dfo2]
  , testCase "multi fragment sentence without a sequence id" $
      run [sentence "AIVDM,2,1,,B,abc,0"] @?= [Left MissingSequenceId]
  ]
 where
  interleave :: [a] -> [a] -> [a]
  interleave (x : xs) (y : ys) = x : y : interleave xs ys
  interleave xs ys             = xs <> ys
