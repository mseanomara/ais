-- | The table of vessels, as documents
module AIS.TUI.Table
  ( summary
  , heading
  , row
  ) where

import Geo.LatLon
import AIS.Field.MMSI
import Geo.Distance
import AIS.Pretty
import AIS.Track
import Data.Time
import Prettyprinter

-- | How many vessels there are, and how many lines were not understood
summary :: Int -> Int -> Doc ann
summary vessels rejected = hsep
  [ "ais"
  , counted vessels "vessel"
  , counted rejected "line" <+> "rejected"
  , "m map"
  , "q quits"
  ]

-- | The names of the columns
--
-- With a station, the distance and the bearing from it come after the position.
-- Distances are in nautical miles, speeds in knots and directions in degrees
-- true, as the headings say.
heading :: Maybe LatLon -> Doc ann
heading station = cells station $
  ["NAME", "TYPE", "MMSI", "LAT", "LON"]
    <> foldMap (const ["DIST nm", "BRG °"]) station
    <> ["SOG kn", "COG °", "HDG °", "AGE"]

-- | A vessel, as a line of the table
row :: Maybe LatLon -> UTCTime -> (MMSI, Summary) -> Doc ann
row station now (m, v) = cells station $
  [ if v.name.source == SourceNone then "-" else pretty v.name.text
  , maybe (pretty v.craft) pretty v.shipType
  , pretty m
  , place (.latitude)
  , place (.longitude)
  ]
    <> foldMap (\s -> [away s, towards s]) station
    <>
  [ motion (.sog)
  , motion (.cog)
  , optional pretty $ v.fix >>= (.heading)
  , age $ diffUTCTime now v.lastSeen
  ]
 where
  place f = optional (fixed 5 . f . (.position)) v.fix
  motion f = optional (fixed 1) $ v.fix >>= f
  away s = optional (fixed 1 . distance s . (.position)) v.fix
  towards s = optional (pretty . whole . bearing s . (.position)) v.fix
  whole b = round @Double @Int b `mod` 360

-- | The cells of a line of the table
cells :: Maybe LatLon -> [Doc ann] -> Doc ann
cells station = columns $
  [22, 26, 11, 11, 12] <> foldMap (const [9, 7]) station <> [8, 7, 6]

-- | Time since, in the largest unit that is not zero
age :: NominalDiffTime -> Doc ann
age d
  | s < 60    = pretty s <> "s"
  | s < 3600  = pretty (s `div` 60) <> "m"
  | otherwise = pretty (s `div` 3600) <> "h"
 where
  s = max 0 $ floor @_ @Int d
