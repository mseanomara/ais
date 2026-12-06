-- | Messages and errors, as a source gives them
module AIS.Stream
  ( Outcome (..)
  , nextOutcome
  , foldStream
  ) where

import AIS.Decode
import AIS.Message
import AIS.Source
import Data.ByteString (ByteString)

-- | What a line of a source came to
data Outcome
  = Decoded AISMessage
    -- ^ A complete message
  | Rejected ByteString LineError
    -- ^ The line, and why it gave no message
  deriving (Eq, Ord, Show)

-- | What one more line of a receiver comes to
--
-- A line that is only a part of a message gives no outcome yet.
nextOutcome :: Reassembler -> ByteString -> (Reassembler, Maybe Outcome)
nextOutcome r input = case decodeLine r input of
  (r', Left e)         -> (r', Just $ Rejected input e)
  (r', Right Nothing)  -> (r', Nothing)
  (r', Right (Just m)) -> (r', Just $ Decoded m)

-- | Fold over the outcomes of a source, until it ends
foldStream :: Source -> (a -> Outcome -> IO a) -> a -> IO ()
foldStream src f z = foldLines src step (emptyReassembler, z)
 where
  step (r, acc) input = case nextOutcome r input of
    (r', Nothing) -> pure (r', acc)
    (r', Just o)  -> (,) r' <$> f acc o
