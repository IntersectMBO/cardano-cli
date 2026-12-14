module Main where

import Cardano.CLI.TopHandler (toplevelExceptionHandler)

import Data.ByteString qualified as BS
import System.IO (stdout)

main :: IO ()
main =
  toplevelExceptionHandler $
    -- A large byte write goes directly to the handle, leaving no buffered output
    -- for the exception handler's flush to write again.
    BS.hPut stdout (BS.replicate (1024 * 1024) 120)
