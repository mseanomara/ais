-- | Printing what came out of a source
module AIS.CLI.Report
  ( report
  ) where

import AIS.Stream
import Data.Text.Encoding qualified as Text
import Prettyprinter
import Prettyprinter.Render.Text
import System.IO

-- | Print a message on stdout, or the reason a line gave none on stderr
report :: Outcome -> IO ()
report = \case
  Decoded m        -> putDoc $ pretty m <> hardline <> hardline
  Rejected input e -> hPutDoc stderr $ "rejected" <+> pretty (Text.decodeUtf8Lenient input) <+> parens (pretty e) <> hardline
