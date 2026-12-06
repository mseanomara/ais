-- | What a vessel is called
module AIS.Track.Name
  ( NameSource (..)
  , Name (..)
  , nameOf
  ) where

import AIS.Message
import Data.Text (Text)
import Data.Text qualified as Text

-- | Where a name came from, worst first
--
-- A name from a name message beats a call sign, which beats nothing.
data NameSource
  = SourceNone
  | SourceCallSign
  | SourceName
  deriving (Eq, Ord, Show)

-- | A name, and what it is worth
--
-- The better source is the greater name, so combining names keeps the best
-- one whatever order the messages came in. Equal sources are told apart by the
-- text, only to keep the order total.
data Name = Name
  { source :: NameSource
  , text   :: Text
  }
  deriving (Eq, Ord, Show)

instance Semigroup Name where
  (<>) = max

instance Monoid Name where
  mempty = Name SourceNone ""

-- | The name a message body has to offer, which is often none
nameOf :: Body -> Name
nameOf = \case
  BodyShipStaticVoyage r -> named r.name <> callSigned r.callSign
  BodyClassBExtended r   -> named r.name
  BodyATON r             -> named r.name
  BodyStaticData r       -> case r of
    StaticPartA {name}     -> named name
    StaticPartB {callSign} -> callSigned callSign
  _                      -> mempty

-- | A name that is a name, unless it is empty
named :: Text -> Name
named = offer SourceName

-- | A call sign, unless it is empty
callSigned :: Text -> Name
callSigned = offer SourceCallSign

offer :: NameSource -> Text -> Name
offer s t
  | Text.null t = mempty
  | otherwise   = Name s t
