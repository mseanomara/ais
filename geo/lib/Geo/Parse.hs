-- | Reading a position from text
module Geo.Parse
  ( parseLatLon
  ) where

import Geo.LatLon
import Control.Monad
import Data.Bifunctor
import Data.Void
import Text.Megaparsec
import Text.Megaparsec.Char
import Text.Megaparsec.Char.Lexer qualified as L

type Parser = Parsec Void String

-- | A position as latitude, a comma and longitude, in decimal degrees
--
-- North and east are positive: @33.607,-117.93@.
parseLatLon :: String -> Either String LatLon
parseLatLon = first errorBundlePretty . parse (latLon <* eof) "position"

latLon :: Parser LatLon
latLon = do
  lat <- degrees 90 <* hspace <* char ',' <* hspace
  lon <- degrees 180
  pure LatLon {latitude = lat, longitude = lon}

-- | A signed number of degrees that is no more than a limit
degrees :: Double -> Parser Double
degrees limit = do
  x <- L.signed hspace $ try L.float <|> fromInteger <$> L.decimal
  unless (abs x <= limit) $ fail $ show x <> " is more than " <> show limit <> " degrees"
  pure x
