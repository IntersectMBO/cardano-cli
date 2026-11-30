{-# LANGUAGE TypeApplications #-}

module Test.Cli.Exception where

import Cardano.Api (FileError (..))

import Cardano.CLI.Compatible.Exception (CustomCliException, fromIOCli)

import Control.Exception qualified as Exception
import Data.List (isInfixOf)

import Test.Cardano.CLI.Util (watchdogProp)

import Hedgehog (Property, (===))
import Hedgehog qualified as H
import Hedgehog.Extras (propertyOnce)
import Hedgehog.Extras qualified as H

hprop_from_io_cli_success :: Property
hprop_from_io_cli_success = watchdogProp . propertyOnce $ do
  result <- H.evalIO $ fromIOCli @(FileError ()) (FileIOError "<stdout>") (pure (42 :: Int))
  result === 42

hprop_from_io_cli_io_exception :: Property
hprop_from_io_cli_io_exception = watchdogProp . propertyOnce $ do
  result <-
    H.evalIO . Exception.try @CustomCliException
      $ fromIOCli @(FileError ()) (FileIOError "<stdout>")
      $ ioError (userError "write failed")
  err <- case result of
    Left exception -> pure exception
    Right () -> H.failure
  let message = Exception.displayException err
  H.assertWith message ("<stdout>" `isInfixOf`)
  H.assertWith message ("write failed" `isInfixOf`)
  H.assertWith message ("fromIOCli, called at" `isInfixOf`)
  H.assertWith message ("Test.Cli.Exception" `isInfixOf`)

hprop_from_io_cli_other_exception :: Property
hprop_from_io_cli_other_exception = watchdogProp . propertyOnce $ do
  result <-
    H.evalIO . Exception.try @Exception.ErrorCall
      $ fromIOCli @(FileError ()) (FileIOError "<stdout>")
      $ Exception.throwIO (Exception.ErrorCall "unrelated failure")
  case result of
    Left err -> Exception.displayException err === "unrelated failure"
    Right () -> H.failure

hprop_from_io_cli_async_exception :: Property
hprop_from_io_cli_async_exception = watchdogProp . propertyOnce $ do
  result <-
    H.evalIO . Exception.try @Exception.AsyncException $
      fromIOCli @(FileError ())
        (FileIOError "<stdout>")
        (Exception.throwIO Exception.ThreadKilled :: IO ())
  result === Left Exception.ThreadKilled
