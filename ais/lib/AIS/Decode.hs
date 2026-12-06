-- | From a line of NMEA to a message
module AIS.Decode
  ( LineError (..)
  , decodeLine
  , Reassembler
  , emptyReassembler
  ) where

import AIS.Bits
import AIS.Message
import AIS.NMEA
import Data.ByteString (ByteString)
import Prettyprinter (Pretty (..))

-- | Why a line did not give a message
data LineError
  = NMEAFailure NMEAError
  | DecodeFailure DecodeError
  deriving (Eq, Ord, Show)

instance Pretty LineError where
  pretty = \case
    NMEAFailure e   -> pretty e
    DecodeFailure e -> pretty e

-- | Take one line from a receiver
--
-- Gives 'Nothing' for a fragment that needs more fragments to complete its
-- message. Keep the returned 'Reassembler' and use it for the next line, also
-- after an error.
decodeLine
  :: Reassembler
  -> ByteString
  -> (Reassembler, Either LineError (Maybe AISMessage))
decodeLine r line = case parseSentence line of
  Left e  -> (r, Left $ NMEAFailure e)
  Right s -> case feed s r of
    (r', Left e)         -> (r', Left $ NMEAFailure e)
    (r', Right Nothing)  -> (r', Right Nothing)
    (r', Right (Just p)) -> (r', either (Left . DecodeFailure) (Right . Just) $ decodeArmored p.armored p.fillBits)
