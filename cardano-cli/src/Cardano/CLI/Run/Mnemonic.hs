{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RankNTypes #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

module Cardano.CLI.Run.Mnemonic (generateMnemonic, extendedSigningKeyFromMnemonicImpl) where

import Cardano.Api
  ( AsType
      ( AsCommitteeColdExtendedKey
      , AsCommitteeHotExtendedKey
      , AsDRepExtendedKey
      , AsPaymentExtendedKey
      , AsStakeExtendedKey
      )
  , File
  , FileDirection (Out)
  , HasTextEnvelope
  , Key (SigningKey)
  , MnemonicSize (..)
  , MnemonicToSigningKeyError
  , MonadIO (..)
  , SerialiseAsBech32
  , findMnemonicWordsWithPrefix
  , firstExceptT
  , readTextFile
  , serialiseToBech32
  , signingKeyFromMnemonic
  , signingKeyFromMnemonicWithPaymentKeyIndex
  , textEnvelopeToJSON
  , writeLazyByteStringFile
  , writeTextFile
  )
import Cardano.Api qualified as Api

import Cardano.CLI.Compatible.Exception
import Cardano.CLI.EraIndependent.Key.Command qualified as Cmd
import Cardano.CLI.Type.Common
  ( FormatBech32 (FormatBech32)
  , FormatTextEnvelope (FormatTextEnvelope)
  , SigningKeyFile
  )
import Cardano.CLI.Type.Error.KeyCmdError
  ( KeyCmdError
      ( KeyCmdMnemonicError
      , KeyCmdReadMnemonicFileError
      , KeyCmdWriteFileError
      , KeyCmdWrongNumOfMnemonics
      )
  )
import Cardano.Prelude (isSpace)

import Control.Monad (when)
import Data.Bifunctor (Bifunctor (..))
import Data.Function ((&))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word32)
import System.Console.Haskeline
  ( Completion
  , InputT
  , Settings (..)
  , completeWord'
  , defaultBehavior
  , defaultPrefs
  , getInputLineWithInitial
  , runInputTBehaviorWithPrefs
  , simpleCompletion
  )
import System.Console.Haskeline.Completion (CompletionFunc)
import System.IO qualified as IO
import Vary (Vary)
import Vary qualified

-- | Generate a mnemonic and write it to a file or stdout.
generateMnemonic
  :: MnemonicSize
  -- ^ The number of words in the mnemonic.
  -> Maybe (File () Out)
  -- ^ The file to write the mnemonic to. If 'Nothing', write to stdout.
  -> CIO e ()
generateMnemonic mnemonicWords mnemonicOutputFormat = do
  mnemonic <- fromExceptTCli $ firstExceptT KeyCmdMnemonicError $ Api.generateMnemonic mnemonicWords
  let expectedNumOfMnemonicWords = mnemonicSizeToInt mnemonicWords
      obtainedNumOfMnemonicWords = length mnemonic
  when (obtainedNumOfMnemonicWords /= expectedNumOfMnemonicWords)
    $ throwCliError
    $ KeyCmdWrongNumOfMnemonics expectedNumOfMnemonicWords obtainedNumOfMnemonicWords
  case mnemonicOutputFormat of
    Just outFile ->
      fromEitherIOCli . fmap (first KeyCmdWriteFileError) $
        writeTextFile outFile (T.unwords mnemonic)
    Nothing ->
      fromStdoutIOCli
        $ putStrLn
        $ T.unpack (T.unwords mnemonic)
 where
  mnemonicSizeToInt :: MnemonicSize -> Int
  mnemonicSizeToInt MS12 = 12
  mnemonicSizeToInt MS15 = 15
  mnemonicSizeToInt MS18 = 18
  mnemonicSizeToInt MS21 = 21
  mnemonicSizeToInt MS24 = 24

-- | Derive an extended signing key from a mnemonic and write it to a file.
extendedSigningKeyFromMnemonicImpl
  :: Vary [FormatBech32, FormatTextEnvelope]
  -- ^ The format in which to write the signing key.
  -> Cmd.ExtendedSigningType
  -- ^ The type of the extended signing key to derive with an optional payment key index.
  -> Word32
  -- ^ The account index.
  -> Cmd.MnemonicSource
  -- ^ The source of the mnemonic (either file or stdin).
  -> SigningKeyFile Out
  -- ^ The file to write the signing key to.
  -> CIO e ()
extendedSigningKeyFromMnemonicImpl keyOutputFormat derivedExtendedSigningKeyType derivationAccountNo mnemonicSource signingKeyFileOut =
  do
    let writeKeyToFile
          :: (HasTextEnvelope (SigningKey a), SerialiseAsBech32 (SigningKey a))
          => SigningKey a -> CIO e ()
        writeKeyToFile = writeSigningKeyFile keyOutputFormat signingKeyFileOut

        wrapException :: Either MnemonicToSigningKeyError a -> CIO e a
        wrapException = fromEitherCli . first KeyCmdMnemonicError

    mnemonicWords <- readMnemonic mnemonicSource

    case derivedExtendedSigningKeyType of
      Cmd.ExtendedSigningPaymentKey paymentKeyNo ->
        writeKeyToFile
          =<< wrapException
            ( signingKeyFromMnemonicWithPaymentKeyIndex
                AsPaymentExtendedKey
                mnemonicWords
                derivationAccountNo
                paymentKeyNo
            )
      Cmd.ExtendedSigningStakeKey paymentKeyNo ->
        writeKeyToFile
          =<< wrapException
            ( signingKeyFromMnemonicWithPaymentKeyIndex
                AsStakeExtendedKey
                mnemonicWords
                derivationAccountNo
                paymentKeyNo
            )
      Cmd.ExtendedSigningDRepKey ->
        writeKeyToFile
          =<< wrapException (signingKeyFromMnemonic AsDRepExtendedKey mnemonicWords derivationAccountNo)
      Cmd.ExtendedSigningCCColdKey ->
        writeKeyToFile
          =<< wrapException
            (signingKeyFromMnemonic AsCommitteeColdExtendedKey mnemonicWords derivationAccountNo)
      Cmd.ExtendedSigningCCHotKey ->
        writeKeyToFile
          =<< wrapException
            (signingKeyFromMnemonic AsCommitteeHotExtendedKey mnemonicWords derivationAccountNo)
 where
  writeSigningKeyFile
    :: (HasTextEnvelope (SigningKey a), SerialiseAsBech32 (SigningKey a))
    => Vary [FormatBech32, FormatTextEnvelope]
    -> SigningKeyFile Out
    -> SigningKey a
    -> CIO e ()
  writeSigningKeyFile fmt sKeyPath skey =
    fromEitherIOCli . fmap (first KeyCmdWriteFileError) $
      fmt
        & ( id
              . Vary.on
                ( \FormatBech32 ->
                    writeTextFile sKeyPath $
                      serialiseToBech32 skey
                )
              . Vary.on
                ( \FormatTextEnvelope ->
                    writeLazyByteStringFile sKeyPath $
                      textEnvelopeToJSON Nothing skey
                )
              $ Vary.exhaustiveCase
          )

  readMnemonic :: Cmd.MnemonicSource -> CIO e [Text]
  readMnemonic (Cmd.MnemonicFromFile filePath) = do
    fileText <- fromEitherIOCli $ first KeyCmdReadMnemonicFileError <$> readTextFile filePath
    return $ map T.pack $ words $ T.unpack fileText
  readMnemonic Cmd.MnemonicFromInteractivePrompt = do
    fromStdoutIOCli
      $ putStrLn
      $ unlines
        [ ""
        , "Please enter your mnemonic sentence."
        , ""
        , " - It should consist of either: 12, 15, 18, 21, or 24 words."
        , " - To terminate, press enter on an empty line."
        , " - To abort you can press CTRL+C."
        , ""
        , "(If your terminal supports it, you can use the TAB key for word completion.)"
        , ""
        ]
    runIO $ runInputTBehaviorWithPrefs defaultBehavior defaultPrefs settings (inputT ("", "") [])
   where
    settings :: Monad m => Settings m
    settings =
      Settings
        { complete = completionFunc
        , historyFile = Nothing
        , autoAddHistory = False
        }

    completionFunc :: Monad m => CompletionFunc m
    completionFunc = completeWord' Nothing isSpace completeMnemonicWord

    completeMnemonicWord :: Monad m => String -> m [Completion]
    completeMnemonicWord prefix = return $ map (simpleCompletion . T.unpack . fst) $ findMnemonicWordsWithPrefix (T.pack prefix)

    inputT :: (String, String) -> [Text] -> InputT IO [Text]
    inputT prefill mnemonic = do
      minput <- getInputLineWithInitial (show (length mnemonic + 1) <> ". ") prefill
      case minput of
        Nothing -> return $ reverse mnemonic
        Just "" -> return $ reverse mnemonic
        Just input ->
          let newWords = map (T.toLower . T.pack) $ filter (not . null) $ words input
           in case span isValidMnemonicWord newWords of
                (allWords, []) -> inputT ("", "") (reverse allWords ++ mnemonic)
                (validWords, invalidWord : notValidatedWords) -> do
                  liftIO . (>> IO.hFlush IO.stdout)
                    $ putStrLn
                    $ "The word \"" <> T.unpack invalidWord <> "\" is not in the memonic dictionary"
                  let textBeforeCursor = unwords (map T.unpack validWords <> [T.unpack invalidWord])
                      textAfterCursor =
                        if null notValidatedWords
                          then ""
                          else ' ' : unwords (map T.unpack notValidatedWords)
                  inputT (textBeforeCursor, textAfterCursor) mnemonic

    isValidMnemonicWord :: Text -> Bool
    isValidMnemonicWord word = word `elem` map fst (findMnemonicWordsWithPrefix word)
