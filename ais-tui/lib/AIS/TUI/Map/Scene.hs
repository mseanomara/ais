-- | What the map draws
module AIS.TUI.Map.Scene
  ( Mark (..)
  , Scene (..)
  , fromSummaries
  ) where

import Geo.LatLon
import AIS.Field.MMSI
import Geo.Coast
import AIS.Pretty
import AIS.Track
import Data.List
import Data.Ord
import Data.Text (Text)
import Prettyprinter

-- | A vessel, or a station, at a place
data Mark = Mark
  { position :: LatLon
  , craft    :: Craft
  , label    :: Text
  }
  deriving (Eq, Show)

-- | Where the map is looked from, the shore and what is on the water
data Scene = Scene
  { station :: Maybe LatLon
  , coast   :: Coast
  , marks   :: [Mark]
  }
  deriving (Eq, Show)

-- | The vessels with a position, the best known first
--
-- Those with a name come before those with a call sign, and those with neither
-- last, each the most recently heard first. Where marks are crowded the first
-- ones are drawn, so a name is not hidden by an MMSI. A vessel with no name is
-- labelled with its MMSI.
fromSummaries :: [(MMSI, Summary)] -> [Mark]
fromSummaries vs =
  [ Mark {position = f.position, craft = v.craft, label = labelOf m v}
  | (m, v) <- sortBy (comparing $ \(_, v) -> (Down v.name.source, Down v.lastSeen)) vs
  , Just f <- [v.fix]
  ]

labelOf :: MMSI -> Summary -> Text
labelOf m v = case v.name.source of
  SourceNone -> toText $ pretty m
  _          -> v.name.text
