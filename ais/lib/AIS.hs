-- | Decode AIS from a receiver
--
-- The pieces, from the bottom up:
--
--   * "AIS.Bits" reads fields out of bit strings.
--   * "AIS.NMEA" splits @!AIVDM@ sentences and joins their fragments.
--   * "AIS.Field" and "AIS.Message" give the messages their structure.
--   * "AIS.Decode" turns a line of NMEA into a message.
--   * "AIS.Source" and "AIS.Stream" read lines from stdin, a file or UDP and
--     give the messages and the errors as they come.
--   * "AIS.Track" keeps what is known about each vessel.
--
-- "AIS.Track" is not re-exported here: its names are meant to be used
-- qualified or on their own. The terminal interface and the command line are
-- in the @ais-tui@ and @ais-cli@ packages.
module AIS
  ( module AIS.Decode
  , module AIS.Field
  , module AIS.Message
  , module AIS.Source
  , module AIS.Stream
    -- * Positions
  , LatLon (..)
    -- * Errors
  , DecodeError (..)
  , NMEAError (..)
  ) where

import AIS.Bits
import AIS.Decode
import AIS.Field
import AIS.Message
import AIS.NMEA
import AIS.Source
import AIS.Stream
import Geo.LatLon
