-- | The NMEA 0183 layer around AIS: @!AIVDM@ and @!AIVDO@ sentences
--
-- A sentence looks like this:
--
-- > !AIVDM,2,1,7,B,<payload>,0*4A
module AIS.NMEA
  ( -- * Sentences
    Sentence (..)
  , Payload (..)
  , NMEAError (..)
  , parseSentence
  , checksum
    -- * Fragments
  , Reassembler
  , emptyReassembler
  , feed
  ) where

import Control.Monad
import Data.Bifunctor
import Data.Bits
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Char
import Data.Functor
import Data.List
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text.Encoding qualified as Text
import Data.Void ()
import Data.Word
import Numeric
import Prettyprinter (Pretty (..), (<+>))
import Text.Megaparsec
import Text.Megaparsec.Byte
import Text.Megaparsec.Byte.Lexer (decimal)

--------------------------------------------------------------------------------
-- Sentences
--------------------------------------------------------------------------------

-- | The armored payload of a message, and how many fill bits end it
data Payload = Payload
  { armored  :: ByteString
  , fillBits :: Int
  }
  deriving (Eq, Ord, Show)

-- | One parsed sentence, which carries one fragment of a message
data Sentence = Sentence
  { talker         :: ByteString
    -- ^ Two letters, e.g. @AI@ for a mobile station or @AB@ for a base station.
  , own            :: Bool
    -- ^ 'True' = @VDO@, a report from your own ship.
    -- 'False' = @VDM@, a report from another station.
  , fragmentCount  :: Int
  , fragmentNumber :: Int
    -- ^ 1 .. 'fragmentCount'
  , sequenceId     :: Maybe Int
    -- ^ Only multi-fragment messages need one.
  , channel        :: Maybe Char
    -- ^ Radio channel, normally @A@ or @B@.
  , payload        :: Payload
  }
  deriving (Eq, Ord, Show)

-- | Why a line could not be used
data NMEAError
  = Syntax String
    -- ^ The line is not a well formed sentence.
    -- Carries what went wrong, in one line, with the byte it went wrong at.
  | BadChecksum Word8 Word8
    -- ^ The checksum in the sentence, then the one computed from its contents.
  | NotAIS ByteString
    -- ^ A well formed sentence with another address, e.g. @!AIABK@.
  | BadFragment Int Int
    -- ^ Fragment count and fragment number do not make sense together.
  | MissingSequenceId
    -- ^ A multi-fragment sentence has no sequential message id.
  | FragmentOutOfOrder Int Int
    -- ^ Fragment number that was expected, then the one that arrived.
  deriving (Eq, Ord, Show)

instance ShowErrorComponent NMEAError where
  showErrorComponent = show

instance Pretty NMEAError where
  pretty = \case
    Syntax message          -> pretty message
    BadChecksum given actual -> "checksum is" <+> hex given <+> "but should be" <+> hex actual
    NotAIS address          -> "not an AIS sentence:" <+> pretty (Text.decodeUtf8Lenient address)
    BadFragment total number -> "fragment" <+> pretty number <+> "of" <+> pretty total
    MissingSequenceId       -> "a fragment without a sequential message id"
    FragmentOutOfOrder expected arrived -> "fragment" <+> pretty arrived <+> "came, but" <+> pretty expected <+> "was next"
   where
    hex w = pretty $ (if w < 16 then "0" else "") <> fmap toUpper (showHex w "")

-- | The NMEA checksum: the XOR of every byte between @!@ and @*@
checksum :: ByteString -> Word8
checksum = BS.foldl' xor 0

-- | Parse one line
--
-- Surrounding whitespace, including a trailing line break, is ignored.
parseSentence :: ByteString -> Either NMEAError Sentence
parseSentence = first toNMEAError . parse sentenceP "sentence"

toNMEAError :: ParseErrorBundle ByteString NMEAError -> NMEAError
toNMEAError bundle = case NonEmpty.head $ bundleErrors bundle of
  FancyError _ fancies
    | (e : _) <- [e | ErrorCustom e <- Set.toList fancies] -> e
  e -> Syntax $ "at byte " <> show (errorOffset e) <> ": " <> intercalate "; " (lines $ parseErrorTextPretty e)

--------------------------------------------------------------------------------
-- Parsers
--------------------------------------------------------------------------------

type Parser = Parsec NMEAError ByteString

-- | A sentence, then nothing but whitespace
--
-- The checksum is verified before anything else is judged.
sentenceP :: Parser Sentence
sentenceP = do
  space
  _ <- symbol '!'
  (content, s) <- match fieldsP
  _ <- symbol '*'
  given <- checksumP
  space
  eof
  let actual = checksum content
  when (given /= actual) $ customFailure $ BadChecksum given actual
  when (s.fragmentCount < 1 || s.fragmentNumber < 1 || s.fragmentNumber > s.fragmentCount) $
    customFailure $ BadFragment s.fragmentCount s.fragmentNumber
  pure s

-- | Everything between @!@ and @*@
fieldsP :: Parser Sentence
fieldsP = do
  (tk, isOwn) <- addressP <* comma
  total <- decimal <?> "fragment count"
  _ <- comma
  number <- decimal <?> "fragment number"
  _ <- comma
  sid <- optional decimal <?> "sequence id"
  _ <- comma
  chan <- optional (satisfy $ not . delimiter) <?> "channel"
  _ <- comma
  pay <- takeWhileP (Just "payload") $ not . delimiter
  _ <- comma
  fill <- decimal <?> "fill bits"
  pure Sentence
    { talker         = tk
    , own            = isOwn
    , fragmentCount  = total
    , fragmentNumber = number
    , sequenceId     = sid
    , channel        = chr . fromIntegral <$> chan
    , payload        = Payload {armored = pay, fillBits = fill}
    }

-- | Talker id and @VDM@ or @VDO@
--
-- Another address is consumed and reported as 'NotAIS', so that callers can
-- tell sentences they should skip from garbage.
addressP :: Parser (ByteString, Bool)
addressP = try ais <|> (takeWhile1P (Just "address") (not . delimiter) >>= customFailure . NotAIS)
 where
  ais = do
    tk <- count 2 upperChar
    isOwn <- (chunk "VDM" $> False) <|> (chunk "VDO" $> True)
    pure (BS.pack tk, isOwn)

-- | Two hex digits
checksumP :: Parser Word8
checksumP = foldl (\acc d -> acc * 16 + d) 0 <$> count 2 (digit <$> hexDigitChar) <?> "checksum"
 where
  digit :: Word8 -> Word8
  digit = fromIntegral . digitToInt . chr . fromIntegral

symbol :: Char -> Parser Word8
symbol = char . fromIntegral . ord

comma :: Parser Word8
comma = symbol ','

-- | Bytes that end a field
delimiter :: Word8 -> Bool
delimiter w = w == fromIntegral (ord ',') || w == fromIntegral (ord '*')

--------------------------------------------------------------------------------
-- Fragments
--------------------------------------------------------------------------------

-- | Fragments that are waiting for the rest of their message
--
-- Fragments of one message share a sequential message id and a channel, so
-- messages on the two channels can be interleaved.
newtype Reassembler = Reassembler (Map Key Partial)

-- | What the fragments of one message have in common
type Key = (Maybe Int, Maybe Char)

-- | A message that has some of its fragments
data Partial = Partial
  { total  :: Int
  , next   :: Int
    -- ^ Number of the fragment that must arrive next.
  , chunks :: [ByteString]
    -- ^ Payloads so far, most recent first.
  }

emptyReassembler :: Reassembler
emptyReassembler = Reassembler Map.empty

lookupPartial :: Key -> Reassembler -> Maybe Partial
lookupPartial k (Reassembler m) = Map.lookup k m

store :: Key -> Partial -> Reassembler -> Reassembler
store k p (Reassembler m) = Reassembler $ Map.insert k p m

discard :: Key -> Reassembler -> Reassembler
discard k (Reassembler m) = Reassembler $ Map.delete k m

keyOf :: Sentence -> Key
keyOf s = (s.sequenceId, s.channel)

-- | Add one sentence
--
-- Gives back the payload once its message is complete.
-- A single-fragment sentence is complete at once.
--
-- A fragment that does not follow on from the one before drops that message,
-- and an error is returned. Fragment 1 always starts a message afresh, so an
-- unfinished message with the same id and channel is silently replaced.
feed :: Sentence -> Reassembler -> (Reassembler, Either NMEAError (Maybe Payload))
feed s r
  | s.fragmentCount == 1    = (r, Right $ Just s.payload)
  | Nothing <- s.sequenceId = (r, Left MissingSequenceId)
  | s.fragmentNumber == 1   = (store (keyOf s) (begin s) r, Right Nothing)
  | otherwise               = case lookupPartial (keyOf s) r of
      Nothing -> reject 1 s r
      Just p
        | not $ follows p s -> reject p.next s r
        | isLast s          -> (discard (keyOf s) r, Right $ Just $ finish p s)
        | otherwise         -> (store (keyOf s) (extend p s) r, Right Nothing)

-- | Start a message with its first fragment
begin :: Sentence -> Partial
begin s = Partial
  { total  = s.fragmentCount
  , next   = 2
  , chunks = [s.payload.armored]
  }

-- | Does the fragment belong next in the message?
follows :: Partial -> Sentence -> Bool
follows p s = p.total == s.fragmentCount && p.next == s.fragmentNumber

isLast :: Sentence -> Bool
isLast s = s.fragmentNumber == s.fragmentCount

-- | Add a fragment that is not the last one
extend :: Partial -> Sentence -> Partial
extend p s = p {next = p.next + 1, chunks = s.payload.armored : p.chunks}

-- | Join the fragments, with the last one
--
-- The fill bits are those of the last fragment.
finish :: Partial -> Sentence -> Payload
finish p s = Payload
  { armored  = BS.concat $ reverse $ s.payload.armored : p.chunks
  , fillBits = s.payload.fillBits
  }

-- | Drop the message the fragment belongs to
--
-- Gives the number of the fragment that was expected.
reject :: Int -> Sentence -> Reassembler -> (Reassembler, Either NMEAError a)
reject expected s r = (discard (keyOf s) r, Left $ FragmentOutOfOrder expected s.fragmentNumber)
