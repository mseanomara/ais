-- | Helpers for the 'Pretty' instances
module AIS.Pretty where

import Data.Text (Text)
import Numeric
import Prettyprinter
import Prettyprinter.Render.Text

-- | A number with a fixed count of decimals
fixed :: Int -> Double -> Doc ann
fixed places x = pretty $ showFFloat (Just places) x ""

-- | A value, or a dash for one that is not there
optional :: (a -> Doc ann) -> Maybe a -> Doc ann
optional f = maybe "-" f

-- | A count, with the unit in the counted unless it is one
counted :: Int -> Doc ann -> Doc ann
counted n unit = pretty n <+> unit <> if n == 1 then mempty else "s"

-- | A line of cells, each padded to the width of its column
--
-- The last cell is not padded, so lines have no trailing spaces. A line with
-- more cells than there are widths is not padded past them.
columns :: [Int] -> [Doc ann] -> Doc ann
columns widths = hcat . zipWith ($) (fmap fill widths <> repeat id)

-- | Draw a document on one line, as the screen wants it
toText :: Doc ann -> Text
toText = renderStrict . layoutPretty defaultLayoutOptions
