-- | Lines from datagrams
module AIS.Source.UDP
  ( foldUDP
  ) where

import Control.Exception
import Control.Monad
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BS.Char8
import Data.Function
import Network.Socket
import Network.Socket.ByteString qualified as Socket

-- | Fold over the lines of the datagrams sent to a local UDP port, without end
--
-- @rtl_ais@ sends to port 10110.
foldUDP :: PortNumber -> (a -> ByteString -> IO a) -> a -> IO ()
foldUDP port f z = withSocketsDo $ bracket (open port) close $ \sock ->
  flip fix z $ \again acc ->
    Socket.recv sock 2048 >>= foldM f acc . BS.Char8.lines >>= again

-- | A socket bound to a port on the loopback address
open :: PortNumber -> IO Socket
open port = socket AF_INET Datagram defaultProtocol >>= \sock ->
  sock <$ bind sock (SockAddrInet port $ tupleToHostAddress (127, 0, 0, 1))
