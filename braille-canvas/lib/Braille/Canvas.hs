-- | Dots on a grid, drawn with braille
--
-- Each character of the terminal is two dots across and four down.
module Braille.Canvas
  ( Dot (..)
  , Cell
  , Canvas
  , dots
  , line
  , ring
  , cell
  ) where

import Data.Bits
import Data.Char
import Data.List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Word

-- | A dot, counted from the top left
data Dot = Dot
  { x :: Int
  , y :: Int
  }
  deriving (Eq, Ord, Show)

-- | A character of the terminal, by column and row
type Cell = (Int, Int)

-- | The dots of each character, one bit for each
newtype Canvas = Canvas (Map Cell Word8)
  deriving (Eq, Show)

instance Semigroup Canvas where
  Canvas a <> Canvas b = Canvas $ Map.unionWith (.|.) a b

instance Monoid Canvas where
  mempty = Canvas Map.empty

-- | Some dots
dots :: [Dot] -> Canvas
dots ds = Canvas $ Map.fromListWith (.|.)
  [ ((d.x `div` 2, d.y `div` 4), dotBit (d.x `mod` 2) (d.y `mod` 4))
  | d <- ds
  ]

-- | The bit of a braille character that is a dot across and down it
--
-- The first six dots go down the left column and then the right, and the
-- seventh and eighth were added under them.
dotBit :: Int -> Int -> Word8
dotBit across down = case (across, down) of
  (0, 3) -> 0x40
  (1, 3) -> 0x80
  _      -> bit $ across * 3 + down

-- | A straight line of dots, with both ends in it
--
-- It is the same line whichever end it is drawn from.
line :: Dot -> Dot -> Canvas
line a b = dots $ unfoldr next $ Just (p, dx + dy)
 where
  (p, q) = (min a b, max a b)
  dx = abs $ q.x - p.x
  dy = negate $ abs $ q.y - p.y
  sx = signum $ q.x - p.x
  sy = if p.y < q.y then 1 else -1
  next = \case
    Nothing -> Nothing
    Just (d, err)
      | d == q    -> Just (d, Nothing)
      | otherwise -> Just (d, Just (d', err'))
     where
      stepX = 2 * err >= dy
      stepY = 2 * err <= dx
      err'  = err + (if stepX then dy else 0) + (if stepY then dx else 0)
      d'    = Dot
        { x = d.x + (if stepX then sx else 0)
        , y = d.y + (if stepY then sy else 0)
        }

-- | A circle of dots, a few dots apart
ring :: Dot -> Double -> Canvas
ring c r = dots
  [ Dot
      { x = c.x + round (r * sin angle)
      , y = c.y - round (r * cos angle)
      }
  | k <- [0 .. n - 1]
  , let angle = 2 * pi * fromIntegral k / fromIntegral n
  ]
 where
  n = max 1 $ ceiling @Double @Int $ 2 * pi * r / spacing
  spacing = 8

-- | The character at a column and a row, if any dot is in it
cell :: Int -> Int -> Canvas -> Maybe Char
cell col row (Canvas m) = braille <$> Map.lookup (col, row) m
 where
  braille bits = chr $ 0x2800 + fromIntegral bits
