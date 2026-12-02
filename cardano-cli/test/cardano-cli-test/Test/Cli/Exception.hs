{-# LANGUAGE TypeApplications #-}

module Test.Cli.Exception where

import Cardano.Api (FileError (..))

import Cardano.CLI.Compatible.Exception
  ( CustomCliException
  , fromFileIOCli
  , fromIOCli
  , fromStderrIOCli
  , fromStdoutIOCli
  )

import Control.Exception qualified as Exception
import Control.Monad (forM_)
import Data.List (isInfixOf)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))

import Test.Cardano.CLI.Util (execCardanoCLI, execDetailCardanoCLI, watchdogProp)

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

hprop_from_io_cli_helpers_preserve_caller :: Property
hprop_from_io_cli_helpers_preserve_caller = watchdogProp . propertyOnce $ do
  let failure = ioError (userError "write failed")
      actions :: [(String, String, IO ())]
      actions =
        [ ("output.file", "fromFileIOCli", fromFileIOCli "output.file" failure)
        , ("<stdout>", "fromStdoutIOCli", fromStdoutIOCli failure)
        , ("<stderr>", "fromStderrIOCli", fromStderrIOCli failure)
        ]
  forM_ actions $ \(context, helper, action) -> do
    result <- H.evalIO $ Exception.try @CustomCliException action
    err <- case result of
      Left exception -> pure exception
      Right () -> H.failure
    let message = Exception.displayException err
    H.assertWith message (context `isInfixOf`)
    H.assertWith message ((helper <> ", called at") `isInfixOf`)
    H.assertWith message ("Test.Cli.Exception" `isInfixOf`)
    H.assertWith message (not . ("Cardano.CLI.Compatible.Exception" `isInfixOf`))

hprop_from_io_cli_missing_input :: Property
hprop_from_io_cli_missing_input = watchdogProp . propertyOnce . H.moduleWorkspace "tmp" $ \tempDir -> do
  let path = tempDir </> "missing.data"
  (exitCode, _, stderr) <-
    execDetailCardanoCLI ["hash", "anchor-data", "--file-binary", path]
  exitCode === ExitFailure 1
  H.assertWith stderr ("Command failed: hash anchor-data" `isInfixOf`)
  H.assertWith stderr (path `isInfixOf`)
  H.assertWith stderr ("readFileCli, called at" `isInfixOf`)

hprop_from_io_cli_missing_key :: Property
hprop_from_io_cli_missing_key = watchdogProp . propertyOnce . H.moduleWorkspace "tmp" $ \tempDir -> do
  let path = tempDir </> "missing.vkey"
  (exitCode, _, stderr) <-
    execDetailCardanoCLI ["address", "key-hash", "--payment-verification-key-file", path]
  exitCode === ExitFailure 1
  H.assertWith stderr ("Command failed: address key-hash" `isInfixOf`)
  H.assertWith stderr (path `isInfixOf`)
  H.assertWith stderr ("Cardano.CLI.Type.Key" `isInfixOf`)

hprop_from_io_cli_failed_output :: Property
hprop_from_io_cli_failed_output = watchdogProp . propertyOnce . H.moduleWorkspace "tmp" $ \tempDir -> do
  let path = tempDir </> "missing" </> "key.hash"
      vkey = tempDir </> "payment.vkey"
      skey = tempDir </> "payment.skey"
  H.noteM_ $
    execCardanoCLI
      [ "address"
      , "key-gen"
      , "--verification-key-file"
      , vkey
      , "--signing-key-file"
      , skey
      ]
  (exitCode, _, stderr) <-
    execDetailCardanoCLI
      [ "address"
      , "key-hash"
      , "--payment-verification-key-file"
      , vkey
      , "--out-file"
      , path
      ]
  exitCode === ExitFailure 1
  H.assertWith stderr ("Command failed: address key-hash" `isInfixOf`)
  H.assertWith stderr (path `isInfixOf`)
  H.assertWith stderr ("fromFileIOCli, called at" `isInfixOf`)

hprop_from_io_cli_failed_directory :: Property
hprop_from_io_cli_failed_directory = watchdogProp . propertyOnce . H.moduleWorkspace "tmp" $ \tempDir -> do
  let path = tempDir </> "genesis"
  H.evalIO $ writeFile path "already a file"
  (exitCode, _, stderr) <-
    execDetailCardanoCLI
      [ "conway"
      , "genesis"
      , "create"
      , "--testnet-magic"
      , "42"
      , "--genesis-dir"
      , path
      ]
  exitCode === ExitFailure 1
  H.assertWith stderr ("genesis create" `isInfixOf`)
  H.assertWith stderr ("Command failed:" `isInfixOf`)
  H.assertWith stderr (path `isInfixOf`)
  H.assertWith stderr ("createDirectoryIfMissingCli, called at" `isInfixOf`)
