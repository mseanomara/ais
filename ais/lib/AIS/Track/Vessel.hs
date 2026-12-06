-- | The latest message of each kind from one vessel
module AIS.Track.Vessel
  ( Seen (..)
  , Vessel (..)
  , single
  , record
  ) where

import AIS.Message
import AIS.Track.Kind
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Time

-- | A message body, and when it arrived
data Seen = Seen
  { at   :: UTCTime
  , body :: Body
  }
  deriving (Eq, Ord, Show)

-- | A vessel with at least one message
data Vessel = Vessel
  { lastSeen :: UTCTime
  , latest   :: Map Kind Seen
  }
  deriving (Eq, Show)

-- | A vessel heard for the first time
single :: UTCTime -> Body -> Vessel
single t b = Vessel
  { lastSeen = t
  , latest   = Map.singleton (kindOf b) $ Seen t b
  }

-- | Hear a vessel again, which replaces its last message of that kind
record :: UTCTime -> Body -> Vessel -> Vessel
record t b v = Vessel
  { lastSeen = max v.lastSeen t
  , latest   = Map.insert (kindOf b) (Seen t b) v.latest
  }
