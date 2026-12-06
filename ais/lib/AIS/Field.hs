-- | The small fields messages are built from
--
-- Re-exports every "AIS.Field" module.
module AIS.Field
  ( module AIS.Field.CommState
  , module AIS.Field.Dimensions
  , module AIS.Field.EPFD
  , module AIS.Field.LatLon
  , module AIS.Field.MMSI
  , module AIS.Field.ShipType
  , module AIS.Field.TimeStamp
  ) where

import AIS.Field.CommState
import AIS.Field.Dimensions
import AIS.Field.EPFD
import AIS.Field.LatLon
import AIS.Field.MMSI
import AIS.Field.ShipType
import AIS.Field.TimeStamp
