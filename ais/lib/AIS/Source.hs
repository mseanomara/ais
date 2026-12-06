-- | Where the NMEA lines come from
module AIS.Source
  ( Source (..)
  , foldLines
  , module AIS.Source.Handle
  , module AIS.Source.UDP
  ) where

import AIS.Source.Handle
import AIS.Source.UDP
import Data.ByteString (ByteString)
import Network.Socket (PortNumber)

-- | A feed of NMEA lines
data Source
  = Stdin
  | File FilePath
  | UDP PortNumber
  deriving (Eq, Ord, Show)

-- | Fold over every line of a source, until it ends
--
-- A UDP source does not end.
foldLines :: Source -> (a -> ByteString -> IO a) -> a -> IO ()
foldLines = \case
  Stdin  -> foldStdin
  File p -> foldFile p
  UDP p  -> foldUDP p
