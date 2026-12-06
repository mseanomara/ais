-- | Bit-level reading of 'BitString's, and NMEA 6-bit armor
module AIS.Bits
  ( DecodeError (..)
    -- * Bit strings
  , BitString (..)
  , fromBytes
  , fromArmored
    -- * Reading
  , Get
  , runGet
  , remaining
  , skip
  , peek
  , unsigned
  , signed
  , bool
  , bits
  , rest
  , text6
  ) where

import Control.Monad
import Data.Bits
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Char
import Data.Int
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word
import AIS.Pretty (counted)
import Prettyprinter (Pretty (..), (<+>))

-- | Why decoding failed
data DecodeError
  = Truncated Int Int
    -- ^ Wanted this many bits, only this many were left.
  | InvalidArmor Word8
    -- ^ A byte of a payload that is not a 6-bit armor character.
  | InvalidFillBits Int
    -- ^ A count of fill bits that is not 0 to 5, or that is more than there are bits.
  | InvalidWidth Int
    -- ^ A field that is narrower than nothing or wider than 64 bits.
  deriving (Eq, Ord, Show)

instance Pretty DecodeError where
  pretty = \case
    Truncated wanted left -> "wanted" <+> counted wanted "bit" <> ", only" <+> pretty left <+> "left"
    InvalidArmor c        -> "invalid armor byte" <+> pretty c
    InvalidFillBits n     -> "invalid fill bit count" <+> pretty n
    InvalidWidth n        -> "cannot read a field of" <+> counted n "bit"

--------------------------------------------------------------------------------
-- Bit strings
--------------------------------------------------------------------------------

-- | A bit string
--
-- MSB and left-aligned.
-- Only the first 'length' bits are meaningful, trailing bits are zero padding.
data BitString = BitString
  { bytes  :: ByteString
  , length :: Int
  }
  deriving (Eq, Ord, Show)

instance Pretty BitString where
  pretty b = "DATA[" <> pretty b.length <+> "bits]"

-- | Whole bytes as a bit string, MSB first
--
-- Use this for a packet after HDLC de-stuffing and CRC check, with the
-- bytes already bit-reversed to MSB-first order.
fromBytes :: ByteString -> BitString
fromBytes b = BitString b $ 8 * BS.length b

-- | De-armor the payload of an @!AIVDM@ sentence
--
-- Each character carries 6 bits.
-- The second argument is the number of fill bits at the end of the last
-- character, the field after the payload in the sentence.
fromArmored :: ByteString -> Int -> Either DecodeError BitString
fromArmored payload fill = do
  vals <- traverse sixbit $ BS.unpack payload
  let total = 6 * length vals - fill
  when (fill < 0 || fill > 5 || total < 0) $
    Left $ InvalidFillBits fill
  pure $ flip BitString total $ BS.pack $ pack8 $ bitsOf `concatMap` vals
 where
  sixbit :: Word8 -> Either DecodeError Word8
  sixbit c
    | c >= 48 && c <= 87  = Right $ c - 48
    | c >= 96 && c <= 119 = Right $ c - 56
    | otherwise           = Left $ InvalidArmor c

  bitsOf :: Word8 -> [Bool]
  bitsOf v = [testBit v i | i <- [5, 4 .. 0]]

  pack8 :: [Bool] -> [Word8]
  pack8 [] = []
  pack8 bs =
    sum ( zipWith
            (\b w -> if b then w else 0)
            padded
            [128, 64, 32, 16, 8, 4, 2, 1]
        )
      : pack8 t
   where
    (h, t) = splitAt 8 bs
    padded = h <> replicate (8 - length h) False

--------------------------------------------------------------------------------
-- Reading
--------------------------------------------------------------------------------

-- | A reader over a 'BitString'
--
-- Reads fields in order, MSB first, and fails when the data runs out.
newtype Get a = Get (BitString -> Int -> Either DecodeError (a, Int))

unGet :: Get a -> BitString -> Int -> Either DecodeError (a, Int)
unGet (Get g) = g

instance Functor Get where
  fmap f (Get g) =
    Get $ \bs off -> case g bs off of
      Left e          -> Left e
      Right (a, off') -> Right (f a, off')

instance Applicative Get where
  pure a = Get $ \_ off -> Right (a, off)
  Get f <*> Get g =
    Get $ \bs off -> case f bs off of
      Left e          -> Left e
      Right (h, off') -> case g bs off' of
        Left e           -> Left e
        Right (a, off'') -> Right (h a, off'')

instance Monad Get where
  Get g >>= k =
    Get $ \bs off -> case g bs off of
      Left e          -> Left e
      Right (a, off') -> unGet (k a) bs off'

-- | Run a reader from the start
--
-- Leftover bits are ignored.
runGet :: Get a -> BitString -> Either DecodeError a
runGet (Get g) bs = fst <$> g bs 0

-- | Number of bits in the string that can actually be read
available :: BitString -> Int
available (BitString b n) = min n $ 8 * BS.length b

need :: Int -> BitString -> Int -> Either DecodeError ()
need n bs off
  | n < 0                  = Left $ InvalidWidth n
  | off + n > available bs = Left $ Truncated n $ available bs - off
  | otherwise              = Right ()

-- | Bits not yet read
remaining :: Get Int
remaining = Get $ \bs off -> Right (max 0 $ available bs - off, off)

-- | Skip bits, e.g. spares
skip :: Int -> Get ()
skip n =
  Get $ \bs off -> do
    need n bs off
    pure ((), off + n)

-- | Run a reader without consuming what it reads
--
-- For fields that decide the layout of the bits before them.
peek :: Get a -> Get a
peek g =
  Get $ \bs off -> do
    (a, _) <- unGet g bs off
    pure (a, off)

-- | Read an unsigned field of up to 64 bits
unsigned :: Int -> Get Word64
unsigned n =
  Get $ \bs off -> do
    when (n > 64) $ Left $ InvalidWidth n
    need n bs off
    pure (extract bs off n, off + n)

-- | Read a two's complement field of up to 64 bits
signed :: Int -> Get Int64
signed n = extend <$> unsigned n
 where
  extend :: Word64 -> Int64
  extend v
    | n == 0            = 0
    | n >= 64           = fromIntegral v
    | testBit v (n - 1) = fromIntegral v - (1 `shiftL` n)
    | otherwise         = fromIntegral v

-- | Read a one bit flag
bool :: Get Bool
bool = (/= 0) <$> unsigned 1

-- | Read a number of bits as a 'BitString'
bits :: Int -> Get BitString
bits n =
  Get $ \bs off -> do
    need n bs off
    pure (slice bs off n, off + n)

-- | Everything that has not been read yet
rest :: Get BitString
rest = remaining >>= bits

-- | Read 6-bit ASCII characters
--
-- Takes a number of characters, not bits.
-- Trailing @\@@ padding and spaces are removed.
text6 :: Int -> Get Text
text6 n = Text.dropWhileEnd padding . Text.pack <$> replicateM n char
 where
  padding c = c == '@' || c == ' '

  char :: Get Char
  char = sixbit <$> unsigned 6

  sixbit :: Word64 -> Char
  sixbit v
    | v < 32    = chr $ 64 + fromIntegral v
    | otherwise = chr $ fromIntegral v

--------------------------------------------------------------------------------
-- Internals
--------------------------------------------------------------------------------

-- | Read @n@ bits at bit offset @off@, caller has checked the bounds
extract :: BitString -> Int -> Int -> Word64
extract (BitString b _) off n = go 0 off
 where
  end = off + n

  go :: Word64 -> Int -> Word64
  go !acc i
    | i >= end  = acc
    | otherwise = go (acc `shiftL` 1 .|. bitAt i) $ i + 1

  bitAt :: Int -> Word64
  bitAt i
    | testBit (BS.index b $ i `shiftR` 3) $ 7 - i .&. 7 = 1
    | otherwise                                         = 0

-- | Copy @n@ bits starting at bit offset @off@, caller has checked the bounds
slice :: BitString -> Int -> Int -> BitString
slice bs off n = flip BitString n $ BS.pack $ byteAt <$> [0 .. (n + 7) `div` 8 - 1]
 where
  byteAt :: Int -> Word8
  byteAt k = fromIntegral $ extract bs (off + 8 * k) w `shiftL` (8 - w)
   where
    w = min 8 $ n - 8 * k
