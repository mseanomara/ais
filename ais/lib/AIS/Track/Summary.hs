-- | A vessel in a few fields
module AIS.Track.Summary
  ( Fix (..)
  , Summary (..)
  , summarise
  , fixOf
  , shipTypeOf
  ) where

import Geo.LatLon
import AIS.Field.ShipType
import AIS.Message
import AIS.Track.Craft
import AIS.Track.Name
import AIS.Track.Vessel
import Data.Functor
import Data.Semigroup
import Data.Time
import Data.Word

-- | Where a vessel was, and how it moved
--
-- The latest fix is the greatest, as the time comes first.
data Fix = Fix
  { at       :: UTCTime
  , position :: LatLon
  , sog      :: Maybe Double
  , cog      :: Maybe Double
  , heading  :: Maybe Word16
  }
  deriving (Eq, Ord, Show)

-- | What is known about a vessel
data Summary = Summary
  { name     :: Name
  , craft    :: Craft
  , shipType :: Maybe ShipType
    -- ^ From the latest message that has one that says something
  , fix      :: Maybe Fix
  , lastSeen :: UTCTime
  }
  deriving (Eq, Show)

-- | Boil the latest messages of a vessel down
--
-- Names and fixes each combine by taking the best, so what comes out does not
-- depend on which messages came first.
summarise :: Vessel -> Summary
summarise v = Summary
  { name     = n
  , craft    = c
  , shipType = snd . getMax <$> t
  , fix      = getMax <$> f
  , lastSeen = v.lastSeen
  }
 where
  (n, c, t, f) = foldMap part v.latest
  part s = (nameOf s.body, craftOf s.body, Max . (,) s.at <$> shipTypeOf s.body, Max <$> fixOf s)

-- | The position and motion in a message, when it has a position
fixOf :: Seen -> Maybe Fix
fixOf s = case s.body of
  BodyClassAPosition r -> r.position <&> \p -> fix p r.sog r.cog r.heading
  BodyClassBPosition r -> r.position <&> \p -> fix p r.sog r.cog r.heading
  BodyClassBExtended r -> r.position <&> \p -> fix p r.sog r.cog r.heading
  BodySARAircraft r    -> r.position <&> \p -> fix p (fromIntegral <$> r.sog) r.cog Nothing
  BodyLongRange r      -> r.position <&> \p -> fix p (fromIntegral <$> r.sog) (fromIntegral <$> r.cog) Nothing
  BodyBaseStation r    -> r.position <&> \p -> fix p Nothing Nothing Nothing
  BodyATON r           -> r.position <&> \p -> fix p Nothing Nothing Nothing
  _                    -> Nothing
 where
  fix = Fix s.at

-- | The ship type in a message, when it has one that says something
shipTypeOf :: Body -> Maybe ShipType
shipTypeOf = \case
  BodyShipStaticVoyage r -> told r.shipType
  BodyClassBExtended r   -> told r.shipType
  BodyStaticData r       -> case r of
    StaticPartB {shipType} -> told shipType
    StaticPartA {}         -> Nothing
  _                      -> Nothing
 where
  told = \case
    ShipUnspecified -> Nothing
    t               -> Just t
