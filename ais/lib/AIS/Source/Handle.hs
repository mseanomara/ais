-- | Lines from stdin or from a file
module AIS.Source.Handle
  ( foldStdin
  , foldFile
  , foldHandle
  ) where

import Control.Monad
import Data.ByteString (ByteString)
import Data.ByteString.Lazy.Char8 qualified as BS.Lazy.Char8
import System.IO

-- | Fold over the lines of stdin, as they arrive
foldStdin :: (a -> ByteString -> IO a) -> a -> IO ()
foldStdin = foldHandle stdin

-- | Fold over the lines of a file
foldFile :: FilePath -> (a -> ByteString -> IO a) -> a -> IO ()
foldFile path f z = withFile path ReadMode $ \h -> foldHandle h f z

-- | Fold over the lines of a handle, as they arrive
foldHandle :: Handle -> (a -> ByteString -> IO a) -> a -> IO ()
foldHandle h f z =
  BS.Lazy.Char8.hGetContents h >>=
    foldM_ f z . fmap BS.Lazy.Char8.toStrict . BS.Lazy.Char8.lines
