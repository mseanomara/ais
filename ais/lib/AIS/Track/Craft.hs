-- | What sort of station a vessel is
module AIS.Track.Craft
  ( Craft (..)
  , craftOf
  ) where

import AIS.Message
import Prettyprinter

-- | What sort of station sent a message
--
-- A station sends the messages of its own sort, so the sort is known as soon as
-- one of them is heard. The same sort can be told from several messages, and
-- the greater is kept, for want of a better rule: the unknown is the least.
data Craft
  = Unknown
  | ClassA
  | ClassB
  | SARAircraft
  | ATON
  | BaseStation
  deriving (Eq, Ord, Show)

instance Semigroup Craft where
  (<>) = max

instance Monoid Craft where
  mempty = Unknown

instance Pretty Craft where
  pretty = \case
    Unknown     -> "-"
    ClassA      -> "Class A"
    ClassB      -> "Class B"
    SARAircraft -> "SAR aircraft"
    ATON        -> "AtoN"
    BaseStation -> "Base station"

-- | The sort of station that sends a message, when the message says
craftOf :: Body -> Craft
craftOf = \case
  BodyClassAPosition _   -> ClassA
  BodyShipStaticVoyage _ -> ClassA
  BodyClassBPosition _   -> ClassB
  BodyClassBExtended _   -> ClassB
  BodyStaticData _       -> ClassB
  BodySARAircraft _      -> SARAircraft
  BodyATON _             -> ATON
  BodySingleSlotATON _   -> ATON
  BodyBaseStation _      -> BaseStation
  _                      -> mempty
