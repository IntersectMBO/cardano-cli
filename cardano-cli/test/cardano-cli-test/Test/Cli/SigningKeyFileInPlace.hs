{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Tests of @--signing-key-file-in-place@, which writes a signing key into
-- the file itself instead of replacing the file.
module Test.Cli.SigningKeyFileInPlace where

import Cardano.Api
  ( BlsKey
  , File (..)
  , HasTextEnvelope
  , KesKey
  , SerialiseAsBech32
  , VerificationKey
  , VrfKey
  , checkVrfFilePermissions
  , readFileTextEnvelope
  , runExceptT
  , serialiseToBech32
  )

import Control.Monad (forM_, unless, void)
import Control.Monad.Catch (MonadCatch)
import Control.Monad.IO.Class (MonadIO)
import Data.Text qualified as Text
import GHC.Stack (HasCallStack)
import GHC.Stack qualified as GHC
import System.Directory qualified as IO
import System.PosixCompat.Files (createLink)

import Test.Cardano.CLI.Aeson (assertEqualModuloDesc)
import Test.Cardano.CLI.Util

import Hedgehog (MonadTest, Property, evalIO, (===))
import Hedgehog.Extras qualified as H
import Hedgehog.Extras.Stock.OS (isWin32)

-- | Execute me with:
-- @cabal test cardano-cli-test --test-options '-p "/signing key file in place key gen kes/"'@
hprop_signing_key_file_in_place_key_gen_kes :: Property
hprop_signing_key_file_in_place_key_gen_kes =
  watchdogProp . propertyOnce . H.moduleWorkspace "tmp" $ \tempDir -> do
    (verificationKeyFile, verificationKeyFileOut) <-
      signingKeyInPlace ["latest", "node", "key-gen-KES"] tempDir
    assertEqualModuloDesc verificationKeyFile verificationKeyFileOut

-- | Execute me with:
-- @cabal test cardano-cli-test --test-options '-p "/signing key file in place key gen kes bech32/"'@
hprop_signing_key_file_in_place_key_gen_kes_bech32 :: Property
hprop_signing_key_file_in_place_key_gen_kes_bech32 =
  watchdogProp . propertyOnce . H.moduleWorkspace "tmp" $ \tempDir -> do
    (verificationKeyFile, verificationKeyFileOut) <-
      signingKeyInPlace ["latest", "node", "key-gen-KES", "--key-output-bech32"] tempDir
    assertEqualBech32VerificationKey @KesKey verificationKeyFile verificationKeyFileOut

-- | Execute me with:
-- @cabal test cardano-cli-test --test-options '-p "/signing key file in place key gen vrf/"'@
hprop_signing_key_file_in_place_key_gen_vrf :: Property
hprop_signing_key_file_in_place_key_gen_vrf =
  watchdogProp . propertyOnce . H.moduleWorkspace "tmp" $ \tempDir -> do
    (verificationKeyFile, verificationKeyFileOut) <-
      signingKeyInPlace ["latest", "node", "key-gen-VRF"] tempDir
    assertEqualModuloDesc verificationKeyFile verificationKeyFileOut

-- | Execute me with:
-- @cabal test cardano-cli-test --test-options '-p "/signing key file in place key gen vrf bech32/"'@
hprop_signing_key_file_in_place_key_gen_vrf_bech32 :: Property
hprop_signing_key_file_in_place_key_gen_vrf_bech32 =
  watchdogProp . propertyOnce . H.moduleWorkspace "tmp" $ \tempDir -> do
    (verificationKeyFile, verificationKeyFileOut) <-
      signingKeyInPlace ["latest", "node", "key-gen-VRF", "--key-output-bech32"] tempDir
    assertEqualBech32VerificationKey @VrfKey verificationKeyFile verificationKeyFileOut

-- | Execute me with:
-- @cabal test cardano-cli-test --test-options '-p "/signing key file in place key gen bls/"'@
hprop_signing_key_file_in_place_key_gen_bls :: Property
hprop_signing_key_file_in_place_key_gen_bls =
  watchdogProp . propertyOnce . H.moduleWorkspace "tmp" $ \tempDir -> do
    (verificationKeyFile, verificationKeyFileOut) <-
      signingKeyInPlace ["dijkstra", "node", "key-gen-BLS"] tempDir
    assertEqualModuloDesc verificationKeyFile verificationKeyFileOut

-- | Execute me with:
-- @cabal test cardano-cli-test --test-options '-p "/signing key file in place key gen bls bech32/"'@
hprop_signing_key_file_in_place_key_gen_bls_bech32 :: Property
hprop_signing_key_file_in_place_key_gen_bls_bech32 =
  watchdogProp . propertyOnce . H.moduleWorkspace "tmp" $ \tempDir -> do
    (verificationKeyFile, verificationKeyFileOut) <-
      signingKeyInPlace ["dijkstra", "node", "key-gen-BLS", "--key-output-bech32"] tempDir
    assertEqualBech32VerificationKey @BlsKey verificationKeyFile verificationKeyFileOut

-- | Execute me with:
-- @cabal test cardano-cli-test --test-options '-p "/signing key file replaced key gen kes/"'@
hprop_signing_key_file_replaced_key_gen_kes :: Property
hprop_signing_key_file_replaced_key_gen_kes =
  watchdogProp . propertyOnce . H.moduleWorkspace "tmp" $
    signingKeyFileReplaced ["latest", "node", "key-gen-KES"]

-- | Execute me with:
-- @cabal test cardano-cli-test --test-options '-p "/signing key file replaced key gen kes bech32/"'@
hprop_signing_key_file_replaced_key_gen_kes_bech32 :: Property
hprop_signing_key_file_replaced_key_gen_kes_bech32 =
  watchdogProp . propertyOnce . H.moduleWorkspace "tmp" $
    signingKeyFileReplaced ["latest", "node", "key-gen-KES", "--key-output-bech32"]

-- | Execute me with:
-- @cabal test cardano-cli-test --test-options '-p "/signing key file replaced key gen vrf bech32/"'@
hprop_signing_key_file_replaced_key_gen_vrf_bech32 :: Property
hprop_signing_key_file_replaced_key_gen_vrf_bech32 =
  watchdogProp . propertyOnce . H.moduleWorkspace "tmp" $
    signingKeyFileReplaced ["latest", "node", "key-gen-VRF", "--key-output-bech32"]

-- | Execute me with:
-- @cabal test cardano-cli-test --test-options '-p "/signing key file owner only key gen kes/"'@
hprop_signing_key_file_owner_only_key_gen_kes :: Property
hprop_signing_key_file_owner_only_key_gen_kes =
  watchdogProp . propertyOnce . H.moduleWorkspace "tmp" $
    newSigningKeyFileIsOwnerOnly ["latest", "node", "key-gen-KES"]

-- | Execute me with:
-- @cabal test cardano-cli-test --test-options '-p "/signing key file owner only key gen kes bech32/"'@
hprop_signing_key_file_owner_only_key_gen_kes_bech32 :: Property
hprop_signing_key_file_owner_only_key_gen_kes_bech32 =
  watchdogProp . propertyOnce . H.moduleWorkspace "tmp" $
    newSigningKeyFileIsOwnerOnly ["latest", "node", "key-gen-KES", "--key-output-bech32"]

-- | Execute me with:
-- @cabal test cardano-cli-test --test-options '-p "/signing key file owner only key gen vrf/"'@
hprop_signing_key_file_owner_only_key_gen_vrf :: Property
hprop_signing_key_file_owner_only_key_gen_vrf =
  watchdogProp . propertyOnce . H.moduleWorkspace "tmp" $
    newSigningKeyFileIsOwnerOnly ["latest", "node", "key-gen-VRF"]

-- | Execute me with:
-- @cabal test cardano-cli-test --test-options '-p "/signing key file owner only key gen vrf bech32/"'@
hprop_signing_key_file_owner_only_key_gen_vrf_bech32 :: Property
hprop_signing_key_file_owner_only_key_gen_vrf_bech32 =
  watchdogProp . propertyOnce . H.moduleWorkspace "tmp" $
    newSigningKeyFileIsOwnerOnly ["latest", "node", "key-gen-VRF", "--key-output-bech32"]

-- | Execute me with:
-- @cabal test cardano-cli-test --test-options '-p "/signing key file owner only key gen bls/"'@
hprop_signing_key_file_owner_only_key_gen_bls :: Property
hprop_signing_key_file_owner_only_key_gen_bls =
  watchdogProp . propertyOnce . H.moduleWorkspace "tmp" $
    newSigningKeyFileIsOwnerOnly ["dijkstra", "node", "key-gen-BLS"]

-- | Execute me with:
-- @cabal test cardano-cli-test --test-options '-p "/signing key file owner only key gen bls bech32/"'@
hprop_signing_key_file_owner_only_key_gen_bls_bech32 :: Property
hprop_signing_key_file_owner_only_key_gen_bls_bech32 =
  watchdogProp . propertyOnce . H.moduleWorkspace "tmp" $
    newSigningKeyFileIsOwnerOnly ["dijkstra", "node", "key-gen-BLS", "--key-output-bech32"]

-- | Generate a key pair with the signing key given with
-- @--signing-key-file-in-place@, over an existing file that its owner can
-- execute, that has a hard link, and that is longer than a key. Check that the
-- file kept that permission and its hard link, so it was written in place, and
-- that it holds a signing key and nothing else. Return the generated
-- verification key file, and the verification key file made from the signing
-- key.
signingKeyInPlace
  :: ()
  => (HasCallStack, MonadCatch m, MonadIO m, MonadTest m)
  => [String]
  -- ^ The command to generate the keys
  -> FilePath
  -- ^ The temporary directory, i.e. where the test is allowed to generate files
  -> m (FilePath, FilePath)
signingKeyInPlace cmd tempDir = GHC.withFrozenCallStack $ do
  verificationKeyFile <- noteTempFile tempDir "gen.vkey"
  signingKeyFile <- noteTempFile tempDir "gen.skey"
  signingKeyLink <- noteTempFile tempDir "gen.skey.link"
  verificationKeyFileOut <- noteTempFile tempDir "vkey.out"

  H.writeFile signingKeyFile $ replicate 10000 'x'
  makeOwnerExecutable signingKeyFile
  evalIO $ createLink signingKeyFile signingKeyLink

  void . execCardanoCLI $
    cmd
      ++ [ "--verification-key-file"
         , verificationKeyFile
         , "--signing-key-file-in-place"
         , signingKeyFile
         ]

  -- Windows has no executable permission to keep.
  unless isWin32 $ do
    permissions <- filePermissions signingKeyFile
    H.assertWith permissions IO.executable

  -- The hard link names the same file, so it holds the new key too.
  signingKey <- H.readFile signingKeyFile
  linkedSigningKey <- H.readFile signingKeyLink
  linkedSigningKey === signingKey

  -- Reading the signing key fails if anything is left of the old contents.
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

  pure (verificationKeyFile, verificationKeyFileOut)

-- | Check that the first file holds, in bech32, the verification key that the
-- second file holds in a text envelope.
assertEqualBech32VerificationKey
  :: forall keyrole m
   . (HasCallStack, MonadIO m, MonadTest m)
  => HasTextEnvelope (VerificationKey keyrole)
  => SerialiseAsBech32 (VerificationKey keyrole)
  => FilePath
  -- ^ The verification key file in bech32
  -> FilePath
  -- ^ The verification key file in a text envelope
  -> m ()
assertEqualBech32VerificationKey bech32File textEnvelopeFile = GHC.withFrozenCallStack $ do
  verificationKey <-
    H.leftFailM . evalIO $
      readFileTextEnvelope @(VerificationKey keyrole) (File textEnvelopeFile)
  bech32 <- H.readFile bech32File
  bech32 === Text.unpack (serialiseToBech32 verificationKey)

-- | Generate a key pair with the signing key given with @--signing-key-file@,
-- over an existing file that its owner can execute. Check that the file lost
-- that permission: the file is replaced, so it does not keep its permissions.
signingKeyFileReplaced
  :: ()
  => (HasCallStack, MonadCatch m, MonadIO m, MonadTest m)
  => [String]
  -- ^ The command to generate the keys
  -> FilePath
  -- ^ The temporary directory, i.e. where the test is allowed to generate files
  -> m ()
signingKeyFileReplaced cmd tempDir = GHC.withFrozenCallStack $
  unless isWin32 $ do
    verificationKeyFile <- noteTempFile tempDir "gen.vkey"
    signingKeyFile <- noteTempFile tempDir "gen.skey"

    H.writeFile signingKeyFile "old contents"
    makeOwnerExecutable signingKeyFile

    void . execCardanoCLI $
      cmd
        ++ [ "--verification-key-file"
           , verificationKeyFile
           , "--signing-key-file"
           , signingKeyFile
           ]

    permissions <- filePermissions signingKeyFile
    H.assertWith permissions (not . IO.executable)

-- | Generate a key pair twice, into new files: once with the signing key
-- given with @--signing-key-file@, and once with @--signing-key-file-in-place@.
-- Check that, either way, only the owner of the new signing key file can
-- access it. This is the check the node makes on VRF signing keys.
newSigningKeyFileIsOwnerOnly
  :: ()
  => (HasCallStack, MonadCatch m, MonadIO m, MonadTest m)
  => [String]
  -- ^ The command to generate the keys
  -> FilePath
  -- ^ The temporary directory, i.e. where the test is allowed to generate files
  -> m ()
newSigningKeyFileIsOwnerOnly cmd tempDir = GHC.withFrozenCallStack $
  forM_ ["signing-key-file", "signing-key-file-in-place"] $ \flag -> do
    verificationKeyFile <- noteTempFile tempDir $ flag <> ".vkey"
    signingKeyFile <- noteTempFile tempDir $ flag <> ".skey"

    void . execCardanoCLI $
      cmd
        ++ [ "--verification-key-file"
           , verificationKeyFile
           , "--" <> flag
           , signingKeyFile
           ]

    -- Windows has no group and other permissions to check.
    unless isWin32
      $ H.leftFailM . evalIO . runExceptT
      $ checkVrfFilePermissions (File signingKeyFile)

-- | Let the owner of the file execute it.
makeOwnerExecutable :: (HasCallStack, MonadIO m, MonadTest m) => FilePath -> m ()
makeOwnerExecutable file = GHC.withFrozenCallStack . evalIO $ do
  permissions <- IO.getPermissions file
  IO.setPermissions file $ IO.setOwnerExecutable True permissions

-- | The permissions that the owner of the file has on it.
filePermissions :: (HasCallStack, MonadIO m, MonadTest m) => FilePath -> m IO.Permissions
filePermissions file =
  GHC.withFrozenCallStack . evalIO $ IO.getPermissions file
