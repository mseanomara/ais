-- | The screen
module AIS.TUI.Draw
  ( draw
  ) where

import AIS.Pretty (toText)
import AIS.TUI.Map
import AIS.TUI.State
import AIS.TUI.Table
import AIS.Track
import Brick
import Data.List
import Data.Ord
import Lens.Micro ((^.))

-- | The table of vessels or the map, as asked
draw :: State -> [Widget ()]
draw s = pure $ case s.page of
  Table -> table s
  Map   -> chart s

-- | The vessels, the most recently heard first
table :: State -> Widget ()
table s = vBox $ fmap (txt . toText) $
  [ summary (length rows) s.rejected
  , mempty
  , heading s.station
  ] <> fmap (row s.station s.now) rows
 where
  rows = sortBy (flip $ comparing $ (.lastSeen) . snd) $ summaries s.track

-- | The map, as big as the screen lets it be
chart :: State -> Widget ()
chart s = Widget Greedy Greedy $ do
  c <- getContext
  let screen = Screen {columns = c ^. availWidthL, rows = c ^. availHeightL}
  render $ vBox $ fmap (txt . toText) $ pane screen (shown s) scene
 where
  scene = Scene
    { station = s.station
    , coast   = s.coast
    , marks   = fromSummaries $ summaries s.track
    }
