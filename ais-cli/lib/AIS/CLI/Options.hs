-- | What the command line asks for
module AIS.CLI.Options
  ( Mode (..)
  , Browser (..)
  , Options (..)
  , options
  , parserInfo
  ) where

import Geo.LatLon
import Geo.Parse
import AIS.Source
import Control.Applicative
import Network.Socket (PortNumber)
import Options.Applicative
import Prettyprinter
import Prettyprinter.Util

-- | What to do with the messages
data Mode
  = Print
    -- ^ Print each message
  | Browse Browser
    -- ^ Show the vessels as a table and a map
  deriving (Eq, Ord, Show)

-- | What the table and the map can use
data Browser = Browser
  { station :: Maybe LatLon
    -- ^ Where the antenna is
  , coast   :: Maybe FilePath
    -- ^ A GeoJSON file of the shore
  }
  deriving (Eq, Ord, Show)

-- | Everything the command line asks for
data Options = Options
  { source :: Source
  , mode   :: Mode
  }
  deriving (Eq, Ord, Show)

-- | Read the options from the command line
options :: IO Options
options = execParser parserInfo

parserInfo :: ParserInfo Options
parserInfo = info (parser <**> helper) $ mconcat
  [ fullDesc
  , progDescDoc $ Just $ vsep
      [ "Decode AIS messages from NMEA sentences."
      , "Meant to sit at the end of a demodulator."
      ]
  , footerDoc $ Just $ vsep
      [ "Examples:"
      , indent 2 $ vsep
          [ "rtl_ais -n               receive, in one terminal"
          , "ais --udp 10110          decode that feed, in another"
          , "ais --file capture.nmea  decode a saved capture"
          , "ais --udp 10110 --tui    show the vessels in range"
          , "ais --udp 10110 --tui --here 33.607,-117.93 --coast ne_10m_coastline.geojson"
          , "                         the same, with distances, range rings and a shore"
          , "cat capture.nmea | ais   decode from stdin"
          ]
      , ""
      , reflow "Each decoded message is printed as a block. Lines that do not decode are reported on stderr and skipped."
      ]
  ]

parser :: Parser Options
parser = Options <$> source <*> mode

-- | Print by default, show the vessels when asked
mode :: Parser Mode
mode = browse <|> pure Print
 where
  browse = Browse <$ tui <*> (Browser <$> here <*> coast)

tui :: Parser ()
tui = flag' () $ mconcat
  [ long "tui"
  , short 't'
  , help "Show the vessels as a table and a map instead of printing messages (needs --file or --udp)"
  ]

here :: Parser (Maybe LatLon)
here = optional $ option (eitherReader parseLatLon) $ mconcat
  [ long "here"
  , metavar "LAT,LON"
  , help "Where the antenna is, in decimal degrees, as in 33.607,-117.93. Only with --tui"
  ]

coast :: Parser (Maybe FilePath)
coast = optional $ strOption $ mconcat
  [ long "coast"
  , metavar "FILE"
  , help "A GeoJSON file of coastlines to draw on the map, such as Natural Earth's ne_10m_coastline. Only with --tui"
  , action "file"
  ]

-- | Stdin by default, a file or a UDP port when asked
source :: Parser Source
source = asum
  [ File <$> file
  , UDP <$> udp
  , pure Stdin
  ]

file :: Parser FilePath
file = strOption $ mconcat
  [ long "file"
  , short 'f'
  , metavar "FILE"
  , help "Read sentences from FILE instead of stdin"
  , action "file"
  ]

udp :: Parser PortNumber
udp = option auto $ mconcat
  [ long "udp"
  , short 'u'
  , metavar "PORT"
  , help "Listen for sentences on UDP PORT (rtl_ais sends to 10110)"
  ]
