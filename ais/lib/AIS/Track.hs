-- | What is known about every vessel in range
--
-- The latest message of each kind is kept for each MMSI, and a name or a
-- position is taken from whichever of them has the best.
module AIS.Track
  ( Track
  , empty
  , update
  , prune
  , summaries
  , module AIS.Track.Craft
  , module AIS.Track.Kind
  , module AIS.Track.Name
  , module AIS.Track.Summary
  , module AIS.Track.Vessel
  ) where

import AIS.Field.MMSI
import AIS.Message
import AIS.Track.Craft
import AIS.Track.Kind
import AIS.Track.Name
import AIS.Track.Summary
import AIS.Track.Vessel
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Time

-- | The vessels heard, by MMSI
newtype Track = Track {vessels :: Map MMSI Vessel}
  deriving (Eq, Show)

-- | Nobody heard yet
empty :: Track
empty = Track Map.empty

-- | Take in a message that arrived at a time
update :: UTCTime -> AISMessage -> Track -> Track
update t m (Track vs) = Track $
  Map.alter (Just . maybe (single t m.msgBody) (record t m.msgBody)) m.msgSource vs

-- | Forget the vessels not heard from for a while
prune :: NominalDiffTime -> UTCTime -> Track -> Track
prune age now (Track vs) = Track $
  Map.filter (\v -> diffUTCTime now v.lastSeen <= age) vs

-- | Every vessel in a few fields, in order of MMSI
summaries :: Track -> [(MMSI, Summary)]
summaries (Track vs) = Map.toList $ summarise <$> vs
