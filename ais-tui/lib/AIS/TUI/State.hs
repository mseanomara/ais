-- | What the screen shows, and what changes it
module AIS.TUI.State
  ( State (..)
  , Page (..)
  , Event (..)
  , Command (..)
  , initial
  , handle
  , shown
  , expiry
  ) where

import Geo.LatLon
import Geo.Coast
import AIS.Stream
import AIS.TUI.Map.View
import AIS.Track (Track)
import AIS.Track qualified as Track
import Control.Applicative
import Data.Time

-- | What the screen is drawn from
data State = State
  { track    :: Track
  , now      :: UTCTime
  , rejected :: Int
    -- ^ Lines that did not decode
  , station  :: Maybe LatLon
    -- ^ Where the antenna is, if it was said
  , coast    :: Coast
  , page     :: Page
  , view     :: Maybe View
    -- ^ Where the map was moved to, if it was, and otherwise what it fits
  }
  deriving (Eq, Show)

-- | What fills the screen
data Page
  = Table
  | Map
  deriving (Eq, Ord, Show)

-- | What happens from outside
data Event
  = Arrived UTCTime Outcome
  | Tick UTCTime
  | Commanded Command
  deriving (Eq, Show)

-- | What the person asks for
data Command
  = Switch
    -- ^ Between the table and the map
  | ZoomIn
  | ZoomOut
  | Pan Direction
  | Fit
    -- ^ Back to taking in what is heard
  deriving (Eq, Ord, Show)

-- | Nobody heard yet
initial :: Maybe LatLon -> Coast -> UTCTime -> State
initial station c t = State
  { track    = Track.empty
  , now      = t
  , rejected = 0
  , station  = station
  , coast    = c
  , page     = Table
  , view     = Nothing
  }

-- | How long a vessel stays on the screen without being heard
expiry :: NominalDiffTime
expiry = 600

-- | The view that the map has, if there is anything to show
shown :: State -> Maybe View
shown s = s.view <|> fit s.station [ f.position | (_, v) <- Track.summaries s.track, Just f <- [v.fix] ]

-- | Take in an event
--
-- A tick moves the clock and drops the vessels that have gone quiet. The
-- first time the map is moved, it moves from what it was showing.
handle :: Event -> State -> State
handle = \case
  Arrived t (Decoded m)    -> \s -> s {now = t, track = Track.update t m s.track}
  Arrived t (Rejected _ _) -> \s -> s {now = t, rejected = s.rejected + 1}
  Tick t                   -> \s -> s {now = t, track = Track.prune expiry t s.track}
  Commanded c              -> command c

command :: Command -> State -> State
command = \case
  Switch  -> \s -> s {page = case s.page of Table -> Map; Map -> Table}
  ZoomIn  -> move zoomIn
  ZoomOut -> move zoomOut
  Pan d   -> move $ pan d
  Fit     -> \s -> s {view = Nothing}
 where
  move f s = maybe s (\v -> s {view = Just $ f v}) $ shown s
