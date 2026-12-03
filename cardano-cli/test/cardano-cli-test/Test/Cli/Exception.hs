{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeApplications #-}

module Test.Cli.Exception where

import Cardano.Api (ErrorAsException, File (..), FileError (..), writeSecrets)

import Cardano.CLI.Byron.Tx (readByronTx)
import Cardano.CLI.Compatible.Exception
  ( CIO
  , CustomCliException
  , IoeWrapper (..)
  , fromExceptTCli
  , fromStdoutIOCli
  , runIO
  )
import Cardano.CLI.Type.Key (VerificationKeyTextOrFile (..), readVerificationKeyTextOrFileAnyOf)

import RIO (RIO, runRIO)

import Control.Exception qualified as Exception
import Control.Monad (forM_)
import Control.Monad.Trans.Except (ExceptT (..))
import Data.ByteString.Char8 qualified as BS
import Data.List (isInfixOf)
import System.FilePath ((</>))

import Test.Cardano.CLI.Util (watchdogProp)

import Hedgehog (Property, (===))
import Hedgehog qualified as H
import Hedgehog.Extras (propertyOnce)
import Hedgehog.Extras qualified as H

hprop_run_io_success :: Property
hprop_run_io_success = watchdogProp . propertyOnce $ do
  result <- H.evalIO $ runRIO () $ runIO (pure (42 :: Int))
  result === 42

ioFailureCaller :: CIO () ()
ioFailureCaller = runIO $ ioError (userError "read failed")

hprop_run_io_io_exception :: Property
hprop_run_io_io_exception = watchdogProp . propertyOnce $ do
  result <- H.evalIO $ Exception.try @IoeWrapper $ runRIO () ioFailureCaller
  err@(IoeWrapper original) <- case result of
    Left exception -> pure exception
    Right () -> H.failure
  case Exception.fromException @Exception.IOException original of
    Just ioe -> Exception.displayException ioe === "user error (read failed)"
    Nothing -> H.failure
  let message = Exception.displayException err
  H.assertWith message ("runIO, called at" `isInfixOf`)
  H.assertWith message ("ioFailureCaller, called at" `isInfixOf`)
  H.assertWith message ("Test.Cli.Exception" `isInfixOf`)
  H.assertWith message (not . ("Cardano.CLI.Compatible.Exception" `isInfixOf`))

hprop_run_io_other_exception :: Property
hprop_run_io_other_exception = watchdogProp . propertyOnce $ do
  result <-
    H.evalIO . Exception.try @IoeWrapper . runRIO () . runIO $
      Exception.throwIO (Exception.ErrorCall "unrelated failure")
  case result of
    Left wrapper@(IoeWrapper original) -> do
      case Exception.fromException @Exception.ErrorCall original of
        Just err -> Exception.displayException err === "unrelated failure"
        Nothing -> H.failure
      H.assertWith (Exception.displayException wrapper) ("runIO, called at" `isInfixOf`)
    Right () -> H.failure

hprop_run_io_preserves_api_stack :: Property
hprop_run_io_preserves_api_stack = watchdogProp . propertyOnce . H.moduleWorkspace "tmp" $ \tempDir -> do
  result <-
    H.evalIO . Exception.try @IoeWrapper . runRIO () . runIO $
      writeSecrets (tempDir </> "missing") "test" "key" id [BS.pack "test data"]
  case result of
    Left wrapper@(IoeWrapper original) -> do
      case Exception.fromException @ErrorAsException original of
        Just _ -> pure ()
        Nothing -> H.failure
      let message = Exception.displayException wrapper
      H.assertWith message ("writeSecretsImpl, called at" `isInfixOf`)
      H.assertWith message ("throwErrorM, called at" `isInfixOf`)
      H.assertWith message ("runIO, called at" `isInfixOf`)
    Right () -> H.failure

hprop_run_io_async_exception :: Property
hprop_run_io_async_exception = watchdogProp . propertyOnce $ do
  result <-
    H.evalIO . Exception.try @Exception.AsyncException . runRIO () . runIO $
      (Exception.throwIO Exception.ThreadKilled :: IO ())
  result === Left Exception.ThreadKilled

hprop_run_io_helpers_preserve_caller :: Property
hprop_run_io_helpers_preserve_caller = watchdogProp . propertyOnce $ do
  let failure = ioError (userError "write failed")
      actions :: [(String, RIO () ())]
      actions =
        [ ("fromStdoutIOCli", fromStdoutIOCli failure)
        , ("fromExceptTCli", fromExceptTCli (ExceptT failure :: ExceptT (FileError ()) IO ()))
        ]
  forM_ actions $ \(helper, action) -> do
    result <- H.evalIO $ Exception.try @IoeWrapper $ runRIO () action
    err <- case result of
      Left exception -> pure exception
      Right () -> H.failure
    let message = Exception.displayException err
    H.assertWith message ("write failed" `isInfixOf`)
    H.assertWith message ((helper <> ", called at") `isInfixOf`)
    H.assertWith message ("Test.Cli.Exception" `isInfixOf`)
    H.assertWith message (not . ("Cardano.CLI.Compatible.Exception" `isInfixOf`))

hprop_run_io_typed_error :: Property
hprop_run_io_typed_error = watchdogProp . propertyOnce $ do
  result <-
    H.evalIO . Exception.try @CustomCliException . runRIO () . fromExceptTCli
      $ ExceptT
      $ pure
      $ Left (FileDoesNotExistError "missing.file" :: FileError ())
  case result of
    Left err -> do
      H.assertWith (Exception.displayException err) ("missing.file" `isInfixOf`)
      H.assertWith (Exception.displayException err) ("fromExceptTCli, called at" `isInfixOf`)
    Right () -> H.failure

hprop_run_io_missing_key_includes_call_stack :: Property
hprop_run_io_missing_key_includes_call_stack = watchdogProp . propertyOnce . H.moduleWorkspace "tmp" $ \tempDir -> do
  let path = tempDir </> "missing.vkey"
  result <-
    H.evalIO
      $ Exception.try @CustomCliException
      $ runRIO ()
      $ readVerificationKeyTextOrFileAnyOf (VktofVerificationKeyFile $ File path)
  case result of
    Left err -> do
      let message = Exception.displayException err
      H.assertWith message (path `isInfixOf`)
      H.assertWith message ("readVerificationKeyTextOrFileAnyOf, called at" `isInfixOf`)
    _ -> H.failure

hprop_run_io_missing_byron_tx_includes_call_stack :: Property
hprop_run_io_missing_byron_tx_includes_call_stack = watchdogProp . propertyOnce . H.moduleWorkspace "tmp" $ \tempDir -> do
  let path = tempDir </> "missing.tx"
  result <- H.evalIO $ Exception.try @CustomCliException $ runRIO () $ readByronTx (File path)
  case result of
    Left err -> do
      let message = Exception.displayException err
      H.assertWith message (path `isInfixOf`)
      H.assertWith message ("readByronTx, called at" `isInfixOf`)
    _ -> H.failure
