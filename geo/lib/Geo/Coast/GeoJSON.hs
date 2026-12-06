-- | Coastlines from GeoJSON files
module Geo.Coast.GeoJSON
  ( readCoast
  ) where

import Geo.LatLon
import Geo.Coast
import Control.Exception
import Data.Aeson
import Data.Maybe
import Data.Text (Text)
import System.IO.Error

-- | Read the lines in a GeoJSON file
--
-- Lines are taken as they are and polygons by their outlines, so a file of
-- coastlines and a file of land both draw a shore. Points are left out.
-- Natural Earth's @ne_10m_coastline.geojson@ is one that works. A file that
-- is not there or not readable is a 'Left', as is one that is not GeoJSON.
readCoast :: FilePath -> IO (Either String Coast)
readCoast path = either (Left . ioeGetErrorString) (fmap coast) <$>
  try @IOException (eitherDecodeFileStrict path)
 where
  coast (Lines ls) = fromLines ls

-- | The lines in a GeoJSON object, each a run of points
newtype Lines = Lines [[LatLon]]
  deriving newtype (Semigroup, Monoid)

instance FromJSON Lines where
  parseJSON = withObject "GeoJSON object" $ \o -> do
    kind <- (.:) @Text o "type"
    case kind of
      "FeatureCollection"  -> mconcat <$> o .: "features"
      "Feature"            -> fromMaybe mempty <$> o .: "geometry"
      "GeometryCollection" -> mconcat <$> o .: "geometries"
      "LineString"         -> outlines . pure <$> o .: "coordinates"
      "MultiLineString"    -> outlines <$> o .: "coordinates"
      "Polygon"            -> outlines <$> o .: "coordinates"
      "MultiPolygon"       -> outlines . concat @[] <$> o .: "coordinates"
      _                    -> pure mempty

outlines :: [[Position]] -> Lines
outlines = Lines . fmap (fmap point)
 where
  point (Position p) = p

-- | Longitude, latitude and perhaps an altitude, in that order
newtype Position = Position LatLon

instance FromJSON Position where
  parseJSON v = parseJSON v >>= \case
    lon : lat : _ -> pure $ Position LatLon {latitude = lat, longitude = lon}
    _             -> fail "a position needs a longitude and a latitude"
