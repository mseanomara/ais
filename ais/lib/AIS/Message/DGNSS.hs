-- | Differential GNSS corrections
--
-- Message 17.
module AIS.Message.DGNSS where

import AIS.Bits
import AIS.Field.LatLon
import Geo.LatLon
import Prettyprinter

-- | DGNSS broadcast binary message
--
-- 80 to 816 bits.
data DGNSSBroadcast = DGNSSBroadcast
  { position       :: LatLon
    -- ^ 18 + 17 bits, 1/10 minute resolution
  , correctionData :: BitString
    -- ^ 0 to 736 bits
  }
  deriving (Eq, Ord, Show)

instance Pretty DGNSSBroadcast where
  pretty DGNSSBroadcast{..} = vsep
    [ "Position:       " <+> align (pretty position)
    , "Correction Data:" <+> pretty correctionData
    ]

-- | Read a DGNSS broadcast binary message
--
-- Message 17, after the common header.
getDGNSSBroadcast :: Get DGNSSBroadcast
getDGNSSBroadcast = do
  skip 2
  pos <- getLatLonCoarse
  skip 5
  body <- rest
  pure $ DGNSSBroadcast
    { position       = pos
    , correctionData = body
    }
