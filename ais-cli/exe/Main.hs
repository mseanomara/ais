-- | Decode AIS from NMEA lines
--
-- > ais --udp 10110
-- > ais --file capture.nmea
-- > cat capture.nmea | ais
module Main (main) where

import AIS.CLI

main :: IO ()
main = cli
