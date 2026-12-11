{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeApplications #-}

module Test.Cli.Exception where

import Cardano.Api (ErrorAsException, File (..), FileError (..), throwErrorM, writeSecrets)

import Cardano.CLI.Byron.Tx (readByronTx)
import Cardano.CLI.Compatible.Exception
  ( CIO
  , CustomCliException
  , ExceptionWithCallStack (..)
  , fromExceptTCli
  , fromStdoutIOCli
  , runIO
  )
import Cardano.CLI.Type.Key
  ( VerificationKeyTextOrFile (..)
  , readVerificationKeyTextOrFileAnyOf
  )

import RIO (RIO, runRIO)

import Control.Exception qualified as Exception
import Control.Monad (forM_)
import Control.Monad.Trans.Except (ExceptT (..))
import Data.ByteString.Char8 qualified as BS
import Data.List (isInfixOf)
import GHC.Stack (HasCallStack)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO qualified as IO
import System.Info qualified as Info
import System.Process qualified as Process

import Test.Cardano.CLI.Util (execCardanoCLI, execDetailCardanoCLI, watchdogProp)

import Hedgehog (Property, (===))
import Hedgehog qualified as H
import Hedgehog.Extras (propertyOnce)
import Hedgehog.Extras qualified as H

hprop_run_io_success :: Property
hprop_run_io_success = watchdogProp . propertyOnce $ do
  result <- H.evalIO $ runRIO () $ runIO (pure (42 :: Int))
  result === 42

ioFailureCaller :: CIO () ()
ioFailureCaller = runIO (ioError (userError "read failed"))

hprop_run_io_io_exception :: Property
hprop_run_io_io_exception = watchdogProp . propertyOnce $ do
  result <- H.evalIO $ Exception.try @ExceptionWithCallStack $ runRIO () ioFailureCaller
  err@(ExceptionWithCallStack original) <- case result of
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
    H.evalIO . Exception.try @ExceptionWithCallStack . runRIO () . runIO $
      Exception.throwIO (Exception.ErrorCall "unrelated failure")
  case result of
    Left wrapper@(ExceptionWithCallStack original) -> do
      case Exception.fromException @Exception.ErrorCall original of
        Just err -> Exception.displayException err === "unrelated failure"
        Nothing -> H.failure
      H.assertWith (Exception.displayException wrapper) ("runIO, called at" `isInfixOf`)
    Right () -> H.failure

hprop_run_io_preserves_api_stack :: Property
hprop_run_io_preserves_api_stack = watchdogProp . propertyOnce $ do
  result <- H.evalIO $ Exception.try @ExceptionWithCallStack $ runRIO () $ runIO apiFailureCaller
  case result of
    Left wrapper@(ExceptionWithCallStack original) -> do
      H.annotate $ Exception.displayException wrapper
      case Exception.fromException @ErrorAsException original of
        Just _ -> pure ()
        Nothing -> H.failure
      let message = Exception.displayException wrapper
      H.assertWith message ("apiFailureCaller, called at" `isInfixOf`)
      H.assertWith message ("throwErrorM, called at" `isInfixOf`)
    Right () -> H.failure

apiFailureCaller :: HasCallStack => IO ()
apiFailureCaller = throwErrorM (FileDoesNotExistError "missing.file" :: FileError ())

hprop_run_io_write_secrets_exception :: Property
hprop_run_io_write_secrets_exception = watchdogProp . propertyOnce . H.moduleWorkspace "tmp" $ \tempDir -> do
  result <-
    H.evalIO . Exception.try @ExceptionWithCallStack . runRIO () . runIO $
      writeSecrets (tempDir </> "missing") "test" "key" id [BS.pack "test data"]
  case result of
    Left wrapper@(ExceptionWithCallStack original) -> do
      let message = Exception.displayException wrapper
      H.annotate message
      if Info.os == "mingw32"
        then case Exception.fromException @Exception.IOException original of
          Just _ -> H.assertWith message ("missing" `isInfixOf`)
          Nothing -> H.failure
        else do
          case Exception.fromException @ErrorAsException original of
            Just _ -> pure ()
            Nothing -> H.failure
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
    result <- H.evalIO $ Exception.try @ExceptionWithCallStack $ runRIO () action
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

hprop_run_io_broken_stdout :: Property
hprop_run_io_broken_stdout = watchdogProp . propertyOnce $ do
  if Info.os == "mingw32"
    then H.success
    else do
      cli <- H.binFlex "cardano-cli" "CARDANO_CLI"
      forM_
        [ ["version"]
        , ["help"]
        , ["key", "generate-mnemonic", "--size", "12"]
        , ["hash", "anchor-data", "--text", "hello"]
        ]
        $ \args -> do
          H.note_ (unwords args)
          (exitCode, stderr) <- H.evalIO $
            Exception.bracket Process.createPipe closePipe $ \(reader, writer) -> do
              -- Close the reader before starting the command so the first write fails.
              IO.hClose reader
              runWithStdout cli args writer
          exitCode === ExitSuccess
          stderr === ""
 where
  closePipe (reader, writer) = IO.hClose reader `Exception.finally` IO.hClose writer

hprop_run_io_full_stdout :: Property
hprop_run_io_full_stdout = watchdogProp . propertyOnce $ do
  if Info.os /= "linux"
    then H.success
    else do
      cli <- H.binFlex "cardano-cli" "CARDANO_CLI"
      (exitCode, stderr) <-
        H.evalIO
          $ IO.withFile "/dev/full" IO.WriteMode
          $ runWithStdout cli ["version"]
      exitCode === ExitFailure 1
      H.assertWith stderr ("Command failed:" `isInfixOf`)
      H.assertWith stderr ("<stdout>" `isInfixOf`)
      H.assertWith stderr ("runDisplayVersion, called at" `isInfixOf`)
      H.assertWith stderr ("runClientCommand, called at" `isInfixOf`)

hprop_run_io_full_buffered_stdout :: Property
hprop_run_io_full_buffered_stdout = watchdogProp . propertyOnce $ do
  if Info.os /= "linux"
    then H.success
    else do
      cli <- H.binFlex "cardano-cli" "CARDANO_CLI"
      -- This command uses writeTextOutput and leaves a small hash without a newline buffered.
      (exitCode, stderr) <-
        H.evalIO
          $ IO.withFile "/dev/full" IO.WriteMode
          $ runWithStdout cli ["hash", "anchor-data", "--text", "hello"]
      exitCode === ExitFailure 1
      H.assertWith stderr ("Command failed: hash anchor-data" `isInfixOf`)
      H.assertWith stderr ("<stdout>" `isInfixOf`)
      H.assertWith stderr ("CallStack (from HasCallStack)" `isInfixOf`)

hprop_run_io_large_broken_stdout :: Property
hprop_run_io_large_broken_stdout = watchdogProp . propertyOnce $ do
  if Info.os == "mingw32"
    then H.success
    else do
      writer <- H.binFlex "cardano-cli-test-stdout" "CARDANO_CLI_TEST_STDOUT"
      (exitCode, stderr) <- H.evalIO $
        Exception.bracket Process.createPipe closePipe $ \(reader, output) -> do
          IO.hClose reader
          runWithStdout writer [] output
      exitCode === ExitSuccess
      stderr === ""
 where
  closePipe (reader, writer) = IO.hClose reader `Exception.finally` IO.hClose writer

runWithStdout :: FilePath -> [String] -> IO.Handle -> IO (ExitCode, String)
runWithStdout cli args output =
  Process.withCreateProcess
    (Process.proc cli args)
      { Process.std_in = Process.NoStream
      , Process.std_out = Process.UseHandle output
      , Process.std_err = Process.CreatePipe
      }
    $ \_ _ mStderr process -> case mStderr of
      Nothing -> fail "Expected a pipe for the command's stderr"
      Just stderr -> do
        message <- BS.hGetContents stderr
        exitCode <- Process.waitForProcess process
        pure (exitCode, BS.unpack message)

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

hprop_run_io_missing_input :: Property
hprop_run_io_missing_input = watchdogProp . propertyOnce . H.moduleWorkspace "tmp" $ \tempDir -> do
  let path = tempDir </> "missing.data"
  (exitCode, _, stderr) <-
    execDetailCardanoCLI ["hash", "anchor-data", "--file-binary", path]
  exitCode === ExitFailure 1
  H.assertWith stderr ("Command failed: hash anchor-data" `isInfixOf`)
  H.assertWith stderr (path `isInfixOf`)
  H.assertWith stderr ("readFileCli, called at" `isInfixOf`)

hprop_run_io_missing_key :: Property
hprop_run_io_missing_key = watchdogProp . propertyOnce . H.moduleWorkspace "tmp" $ \tempDir -> do
  let path = tempDir </> "missing.vkey"
  (exitCode, _, stderr) <-
    execDetailCardanoCLI ["address", "key-hash", "--payment-verification-key-file", path]
  exitCode === ExitFailure 1
  H.assertWith stderr ("Command failed: address key-hash" `isInfixOf`)
  H.assertWith stderr (path `isInfixOf`)
  H.assertWith stderr ("runAddressKeyHashCmd, called at" `isInfixOf`)

hprop_run_io_failed_output :: Property
hprop_run_io_failed_output = watchdogProp . propertyOnce . H.moduleWorkspace "tmp" $ \tempDir -> do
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
  H.assertWith stderr ("fromEitherIOCli, called at" `isInfixOf`)

hprop_run_io_failed_directory :: Property
hprop_run_io_failed_directory = watchdogProp . propertyOnce . H.moduleWorkspace "tmp" $ \tempDir -> do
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
