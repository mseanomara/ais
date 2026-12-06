-- | The vessels in range, from a source, as a table and as a map
module AIS.TUI
  ( tui
  , app
  , module AIS.TUI.Draw
  , module AIS.TUI.Map
  , module AIS.TUI.State
  , module AIS.TUI.Table
  ) where

import Geo.LatLon
import Geo.Coast
import AIS.Source
import AIS.Stream
import AIS.TUI.Draw
import AIS.TUI.Map
import AIS.TUI.State
import AIS.TUI.Table
import Brick
import Brick.BChan
import Control.Concurrent
import Control.Concurrent.Async
import Control.Monad
import Control.Monad.State (modify')
import Data.Time
import Graphics.Vty qualified as Vty

-- | Show the vessels heard from a source, until q is pressed
--
-- With the place of the antenna the table gives distances and bearings, and
-- the map has range rings. The source and the clock run together, against the
-- screen. Whichever ends first ends them all, and if the source fails, so does
-- this.
tui :: Source -> Maybe LatLon -> Coast -> IO ()
tui src station coast = do
  chan <- newBChan 1024
  start <- getCurrentTime
  either id id <$> race
    (concurrently_ (feed src chan) (ticks chan))
    (void $ customMainWithDefaultVty (Just chan) app $ initial station coast start)

-- | Send everything a source gives
feed :: Source -> BChan Event -> IO ()
feed src chan = foldStream src (\() o -> send chan $ \t -> Arrived t o) ()

-- | Send the time, once a second
ticks :: BChan Event -> IO ()
ticks chan = forever $ threadDelay 1000000 *> send chan Tick

-- | Send an event that is made at the time it is sent
send :: BChan Event -> (UTCTime -> Event) -> IO ()
send chan f = getCurrentTime >>= writeBChan chan . f

app :: App State Event ()
app = App
  { appDraw         = draw
  , appChooseCursor = neverShowCursor
  , appHandleEvent  = \case
      AppEvent e                                       -> modify' $ handle e
      VtyEvent (Vty.EvKey (Vty.KChar 'q') [])           -> halt
      VtyEvent (Vty.EvKey (Vty.KChar 'c') [Vty.MCtrl]) -> halt
      VtyEvent e | Just c <- command e                  -> modify' $ handle $ Commanded c
      _                                                 -> pure ()
  , appStartEvent   = pure ()
  , appAttrMap      = const $ attrMap Vty.defAttr []
  }

-- | What a key asks for, apart from quitting
command :: Vty.Event -> Maybe Command
command = \case
  Vty.EvKey (Vty.KChar 'm') [] -> Just Switch
  Vty.EvKey (Vty.KChar '+') [] -> Just ZoomIn
  Vty.EvKey (Vty.KChar '=') [] -> Just ZoomIn
  Vty.EvKey (Vty.KChar '-') [] -> Just ZoomOut
  Vty.EvKey (Vty.KChar 'c') [] -> Just Fit
  Vty.EvKey Vty.KUp []         -> Just $ Pan North
  Vty.EvKey Vty.KDown []       -> Just $ Pan South
  Vty.EvKey Vty.KRight []      -> Just $ Pan East
  Vty.EvKey Vty.KLeft []       -> Just $ Pan West
  _                            -> Nothing
