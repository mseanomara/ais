-- | The command line
--
-- Meant to sit at the end of a demodulator. It is all of the executable.
module AIS.CLI
  ( cli
  , module AIS.CLI.Options
  , module AIS.CLI.Report
  ) where

import AIS.CLI.Options
import AIS.CLI.Report
import Geo.Coast
import Geo.Coast.GeoJSON
import AIS.Source
import AIS.Stream
import AIS.TUI
import System.Exit
import System.IO

-- | Do what the options say
cli :: IO ()
cli = options >>= \o -> case o.mode of
  Print -> do
    hSetEncoding stdout utf8
    hSetEncoding stderr utf8
    hSetBuffering stdout LineBuffering
    foldStream o.source (const report) ()
  Browse b
    | o.source == Stdin -> die "--tui takes the terminal, so it needs --file or --udp"
    | otherwise         -> shore b.coast >>= tui o.source b.station

-- | The shore in a file, if there is one
--
-- A file that cannot be read is an error, as the map would just be empty.
shore :: Maybe FilePath -> IO Coast
shore = maybe (pure mempty) $ \path ->
  readCoast path >>= either (die . ((path <> ": ") <>)) pure
