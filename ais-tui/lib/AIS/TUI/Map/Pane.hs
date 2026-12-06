-- | The map, as lines for the screen
module AIS.TUI.Map.Pane
  ( pane
  ) where

import Geo.LatLon
import Geo.Coast
import Geo.Distance
import Geo.Plane
import AIS.Pretty
import Braille.Canvas
import AIS.TUI.Map.Scene
import AIS.TUI.Map.View
import AIS.Track.Craft
import Control.Applicative
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe
import Data.Text (Text)
import Data.Text qualified as Text
import Prettyprinter hiding (line)

-- | A line that says what is shown, the map, and a line of what the marks mean
--
-- The map is as big as what is left of the screen. With no view there is
-- nothing to draw.
pane :: Screen -> Maybe View -> Scene -> [Doc ann]
pane s mv scene = case mv of
  Nothing -> ["map" <+> "waiting for a position to show", legend]
  Just v  -> header scene v : picture (Screen {columns = s.columns, rows = s.rows - 2}) v scene <> [legend]

-- | Where the map is, how big, and how many are on it
header :: Scene -> View -> Doc ann
header scene v = hsep $
  [ "map"
  , counted (length scene.marks) "vessel" <+> "with a position"
  , "centre" <+> place v.centre
  , "radius" <+> miles v.radius
  ] <> [ "rings every" <+> miles (ringStep v.radius) | Just _ <- [scene.station] ]

place :: LatLon -> Doc ann
place p = hsep
  [ fixed 3 (abs p.latitude), if p.latitude < 0 then "S" else "N"
  , fixed 3 (abs p.longitude), if p.longitude < 0 then "W" else "E"
  ]

-- | A distance, with no decimals when it is a whole number
miles :: Double -> Doc ann
miles r = (if abs (r - fromIntegral whole) < 1e-6 then pretty whole else fixed 1 r) <+> "nm"
 where
  whole = round @Double @Int r

-- | What the marks mean, and what the keys do
legend :: Doc ann
legend = concatWith (surround " · ") $
  [ pretty (glyph c) <+> pretty c | c <- [ClassA, ClassB, SARAircraft, ATON, BaseStation] ]
  <> [ "3 vessels together", "+ station", "+/- zoom", "arrows pan", "c fit", "m table", "q quits" ]

-- | The rows of the map
picture :: Screen -> View -> Scene -> [Doc ann]
picture s v scene = pretty . row <$> [0 .. s.rows - 1]
 where
  drawn = drawing s v scene
  over = overlay s v scene
  row r = [ fromMaybe ' ' $ Map.lookup (c, r) over <|> cell c r drawn | c <- [0 .. s.columns - 1] ]

-- | The shore and the rings around the station
drawing :: Screen -> View -> Scene -> Canvas
drawing s v scene = shore <> rings
 where
  shore = foldMap (\g -> line (toDot s v g.from) (toDot s v g.to)) $
    segmentsIn (bounds s v) scene.coast
  rings = foldMap (\(c, r) -> ring (toDot s v c) $ toDots s v r) $ ringsOf v scene.station

-- | The rings that can be seen, each as a centre and a radius
--
-- Out as far as the corners of the screen, however far from the station it is
-- looked at.
ringsOf :: View -> Maybe LatLon -> [(LatLon, Double)]
ringsOf v station = case station of
  Nothing -> []
  Just c  -> (,) c <$> radii c
 where
  step = ringStep v.radius
  radii c =
    [ fromIntegral k * step
    | k <- [max 1 (ceiling @Double @Int $ (away c - reach) / step) .. floor @Double @Int $ (away c + reach) / step]
    ]
  away c = distance c v.centre
  reach = 2.2 * v.radius

-- | The distance between rings, so that a few are on the screen
ringStep :: Double -> Double
ringStep r = maximum $ 0.1 : filter (<= r / 2.5) [0.2, 0.5, 1, 2, 5, 10, 20, 50, 100, 200, 500]

-- | The station, the vessels and the names, and what the rings are worth
--
-- Vessels close together, within a few characters, are drawn as how many they
-- are, and each of the others as what it is. A name that would cover anything
-- is left out. The first of a crowd is the best known, and it is where the
-- count is written, or beside it when the station is there. The count says
-- "vessels" so that it is not mistaken for anything else, unless there is no
-- room, when it is the number alone.
overlay :: Screen -> View -> Scene -> Map Cell Char
overlay s v scene = foldl' (put s) shown $ names <> ringNames
 where
  shown = foldl' (putFirst s) (Map.union station alone) crowds
  station = Map.fromList [ (cellOf c, '+') | Just c <- [scene.station] ]
  alone = Map.fromList [ (c, glyph m.craft) | (c, [m]) <- together ]
  crowds =
    [ [ ((c + i, r), t) | t <- [number <> " vessels ", number <> " "], i <- [0, 1, negate $ Text.length t] ]
    | ((c, r), ms@(_ : _ : _)) <- together
    , let number = toText $ pretty $ length ms
    ]
  names =
    [ ((c + 2, r), Text.take 14 m.label)
    | ((c, r), [m]) <- together
    , Map.notMember (c, r) station
    ]
  ringNames =
    [ ((c + 1, r), toText $ miles radius)
    | (centre, radius) <- ringsOf v scene.station
    , let (c, r) = cellOf $ unproject centre Plane {east = 0, north = radius}
    ]
  together = crowded $ (\m -> (cellOf m.position, m)) <$> scene.marks
  cellOf p = let d = toDot s v p in (d.x `div` 2, d.y `div` 4)

-- | Marks gathered by where they are, in the order of the first of each
--
-- A mark joins the first group that has a mark within a few characters of it,
-- so that a harbour is a crowd, not a row of small ones.
crowded :: [(Cell, Mark)] -> [(Cell, [Mark])]
crowded = foldl' join []
 where
  join groups (c, m) = case break (near c . fst) groups of
    (before, (c0, ms) : after) -> before <> [(c0, ms <> [m])] <> after
    (_, [])                    -> groups <> [(c, [m])]
  near (c, r) (c0, r0) = abs (c - c0) <= 4 && abs (r - r0) <= 1

-- | Write the first of some texts that has room, each at a cell
putFirst :: Screen -> Map Cell Char -> [(Cell, Text)] -> Map Cell Char
putFirst s m ts = case filter fits ts of
  t : _ -> put s m t
  []    -> m
 where
  fits t = put s m t /= m

-- | Write a text at a cell, unless any of it would not fit or would cover
-- something
put :: Screen -> Map Cell Char -> (Cell, Text) -> Map Cell Char
put s m ((c, r), t)
  | all free spans = Map.union m $ Map.fromList $ zip spans $ Text.unpack t
  | otherwise      = m
 where
  spans = [ (c + i, r) | i <- [0 .. Text.length t - 1] ]
  free p = inside s p && Map.notMember p m

inside :: Screen -> Cell -> Bool
inside s (c, r) = 0 <= c && c < s.columns && 0 <= r && r < s.rows

-- | What a vessel is drawn as
glyph :: Craft -> Char
glyph = \case
  Unknown     -> '?'
  ClassA      -> '▲'
  ClassB      -> '●'
  SARAircraft -> '✚'
  ATON        -> '◆'
  BaseStation -> '■'
