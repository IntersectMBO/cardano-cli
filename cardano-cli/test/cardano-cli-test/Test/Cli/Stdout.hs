-- | Tests of writing output files to standard output, with the paths
-- @\/dev\/stdout@ and @-@, in particular tests of
-- https://github.com/IntersectMBO/cardano-cli/issues/1500
module Test.Cli.Stdout where

import Control.Monad (forM_, void)
import Control.Monad.Catch (MonadCatch)
import Control.Monad.IO.Class (MonadIO)
import Data.List (isPrefixOf)
import Data.Monoid (Last (..))
import GHC.Stack (HasCallStack)
import GHC.Stack qualified as GHC
import System.Exit (ExitCode (..))
import System.FilePath ((</>))

import Test.Cardano.CLI.Aeson (assertEqualModuloDesc)
import Test.Cardano.CLI.Util

import Hedgehog (MonadTest, Property, (===))
import Hedgehog.Extras qualified as H
import Hedgehog.Extras.Stock.OS (isWin32)

-- | Execute me with:
-- @cabal test cardano-cli-test --test-options '-p "/stdout key gen bls/"'@
hprop_stdout_key_gen_bls :: Property
hprop_stdout_key_gen_bls =
  watchdogProp . propertyOnce . H.moduleWorkspace "tmp" $
    signingKeyToStdout ["dijkstra", "node", "key-gen-BLS"]

-- | Execute me with:
-- @cabal test cardano-cli-test --test-options '-p "/stdout key gen kes/"'@
hprop_stdout_key_gen_kes :: Property
hprop_stdout_key_gen_kes =
  watchdogProp . propertyOnce . H.moduleWorkspace "tmp" $
    signingKeyToStdout ["latest", "node", "key-gen-KES"]

-- | Execute me with:
-- @cabal test cardano-cli-test --test-options '-p "/stdout key gen vrf/"'@
hprop_stdout_key_gen_vrf :: Property
hprop_stdout_key_gen_vrf =
  watchdogProp . propertyOnce . H.moduleWorkspace "tmp" $
    signingKeyToStdout ["latest", "node", "key-gen-VRF"]

-- | Execute me with:
-- @cabal test cardano-cli-test --test-options '-p "/stdout key gen bls bech32/"'@
hprop_stdout_key_gen_bls_bech32 :: Property
hprop_stdout_key_gen_bls_bech32 =
  watchdogProp . propertyOnce . H.moduleWorkspace "tmp" $ \tempDir ->
    forM_ stdoutPaths $ \stdoutPath -> do
      verificationKeyFile <- noteTempFile tempDir "gen.vkey"
      signingKeyFile <- noteTempFile tempDir "gen.skey"

      signingKey <-
        execWritingToStdout
          tempDir
          [ "dijkstra"
          , "node"
          , "key-gen-BLS"
          , "--key-output-format"
          , "bech32"
          , "--verification-key-file"
          , verificationKeyFile
          , "--signing-key-file"
          , stdoutPath
          ]

      H.assertWith signingKey ("bls_sk1" `isPrefixOf`)

      -- The signing key read back from standard output is a valid one.
      H.writeFile signingKeyFile signingKey
      void $
        execCardanoCLI
          [ "dijkstra"
          , "key"
          , "verification-key"
          , "--signing-key-file"
          , signingKeyFile
          , "--verification-key-file"
          , tempDir </> "vkey.out"
          ]

-- | Execute me with:
-- @cabal test cardano-cli-test --test-options '-p "/stdout verification key/"'@
hprop_stdout_verification_key :: Property
hprop_stdout_verification_key =
  watchdogProp . propertyOnce . H.moduleWorkspace "tmp" $ \tempDir ->
    forM_ stdoutPaths $ \stdoutPath -> do
      verificationKeyFile <- noteTempFile tempDir "gen.vkey"
      signingKeyFile <- noteTempFile tempDir "gen.skey"
      verificationKeyFileOut <- noteTempFile tempDir "vkey.out"

      void $
        execCardanoCLI
          [ "dijkstra"
          , "node"
          , "key-gen-BLS"
          , "--verification-key-file"
          , verificationKeyFile
          , "--signing-key-file"
          , signingKeyFile
          ]

      verificationKey <-
        execWritingToStdout
          tempDir
          [ "dijkstra"
          , "key"
          , "verification-key"
          , "--signing-key-file"
          , signingKeyFile
          , "--verification-key-file"
          , stdoutPath
          ]

      H.writeFile verificationKeyFileOut verificationKey
      assertEqualModuloDesc verificationKeyFile verificationKeyFileOut

-- | Execute me with:
-- @cabal test cardano-cli-test --test-options '-p "/stdout out file/"'@
hprop_stdout_out_file :: Property
hprop_stdout_out_file =
  watchdogProp . propertyOnce . H.moduleWorkspace "tmp" $ \tempDir ->
    forM_ stdoutPaths $ \stdoutPath -> do
      verificationKeyFile <- noteTempFile tempDir "gen.vkey"
      signingKeyFile <- noteTempFile tempDir "gen.skey"
      hashFile <- noteTempFile tempDir "hash"

      void $
        execCardanoCLI
          [ "latest"
          , "address"
          , "key-gen"
          , "--verification-key-file"
          , verificationKeyFile
          , "--signing-key-file"
          , signingKeyFile
          ]

      void $
        execCardanoCLI
          [ "latest"
          , "address"
          , "key-hash"
          , "--payment-verification-key-file"
          , verificationKeyFile
          , "--out-file"
          , hashFile
          ]

      hash <-
        execWritingToStdout
          tempDir
          [ "latest"
          , "address"
          , "key-hash"
          , "--payment-verification-key-file"
          , verificationKeyFile
          , "--out-file"
          , stdoutPath
          ]

      expected <- H.readFile hashFile
      hash === expected

      addressFile <- noteTempFile tempDir "address"

      void $
        execCardanoCLI
          [ "latest"
          , "address"
          , "build"
          , "--payment-verification-key-file"
          , verificationKeyFile
          , "--mainnet"
          , "--out-file"
          , addressFile
          ]

      address <-
        execWritingToStdout
          tempDir
          [ "latest"
          , "address"
          , "build"
          , "--payment-verification-key-file"
          , verificationKeyFile
          , "--mainnet"
          , "--out-file"
          , stdoutPath
          ]

      expectedAddress <- H.readFile addressFile
      address === expectedAddress

      stakeVerificationKeyFile <- noteTempFile tempDir "stake.vkey"
      stakeSigningKeyFile <- noteTempFile tempDir "stake.skey"
      stakeAddressFile <- noteTempFile tempDir "stake.address"

      void $
        execCardanoCLI
          [ "latest"
          , "stake-address"
          , "key-gen"
          , "--verification-key-file"
          , stakeVerificationKeyFile
          , "--signing-key-file"
          , stakeSigningKeyFile
          ]

      void $
        execCardanoCLI
          [ "latest"
          , "stake-address"
          , "build"
          , "--stake-verification-key-file"
          , stakeVerificationKeyFile
          , "--mainnet"
          , "--out-file"
          , stakeAddressFile
          ]

      stakeAddress <-
        execWritingToStdout
          tempDir
          [ "latest"
          , "stake-address"
          , "build"
          , "--stake-verification-key-file"
          , stakeVerificationKeyFile
          , "--mainnet"
          , "--out-file"
          , stdoutPath
          ]

      expectedStakeAddress <- H.readFile stakeAddressFile
      stakeAddress === expectedStakeAddress

-- | Generate a key pair, with the signing key written to standard output, and
-- check that it is the signing key of the verification key written to the
-- file.
signingKeyToStdout
  :: ()
  => (HasCallStack, MonadCatch m, MonadIO m, MonadTest m)
  => [String]
  -- ^ The command to generate the keys
  -> FilePath
  -- ^ The temporary directory, i.e. where the test is allowed to generate files
  -> m ()
signingKeyToStdout cmd tempDir = GHC.withFrozenCallStack $
  forM_ stdoutPaths $ \stdoutPath -> do
    verificationKeyFile <- noteTempFile tempDir "gen.vkey"
    signingKeyFile <- noteTempFile tempDir "gen.skey"
    verificationKeyFileOut <- noteTempFile tempDir "vkey.out"

    signingKey <-
      execWritingToStdout tempDir $
        cmd
          ++ [ "--verification-key-file"
             , verificationKeyFile
             , "--signing-key-file"
             , stdoutPath
             ]

    H.writeFile signingKeyFile signingKey
    void $
      execCardanoCLI
        [ "latest"
        , "key"
        , "verification-key"
        , "--signing-key-file"
        , signingKeyFile
        , "--verification-key-file"
        , verificationKeyFileOut
        ]

    assertEqualModuloDesc verificationKeyFile verificationKeyFileOut

-- | The paths that mean standard output. Windows has no @\/dev\/stdout@.
stdoutPaths :: [FilePath]
stdoutPaths = ["/dev/stdout" | not isWin32] ++ ["-"]

-- | Run cardano-cli from the temporary directory, expecting it to succeed, and
-- return its standard output. A file named @-@ must not be left behind.
execWritingToStdout
  :: ()
  => (HasCallStack, MonadCatch m, MonadIO m, MonadTest m)
  => FilePath
  -- ^ The temporary directory, used as the working directory
  -> [String]
  -- ^ Arguments to the CLI command
  -> m String
  -- ^ Captured stdout
execWritingToStdout tempDir args = GHC.withFrozenCallStack $ do
  (exitCode, stdout, stderr) <-
    execDetailConfigCardanoCLI H.defaultExecConfig{H.execConfigCwd = Last (Just tempDir)} args
  H.note_ stderr
  exitCode === ExitSuccess
  H.assertFileMissing (tempDir </> "-")
  pure stdout
