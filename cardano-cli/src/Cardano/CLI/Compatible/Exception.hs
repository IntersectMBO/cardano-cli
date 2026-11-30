{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE StandaloneDeriving #-}

module Cardano.CLI.Compatible.Exception
  ( CIO
  , CustomCliException (..)
  , fromEitherCIOCli
  , fromMaybeCli
  , throwCliError
  , fromEitherCli
  , fromEitherIOCli
  , fromIOCli
  , fromExceptTCli
  )
where

import Cardano.Api

import RIO

import Control.Exception qualified as Exception
import GHC.Stack

-- | Type alias that enforces the presence of a call stack.
type CIO e a = HasCallStack => RIO e a

-- | Custom exception type for CLI commands. Any custom errors created
-- in `cardano-cl` should be wrapped in this exception type.
data CustomCliException where
  CustomCliException
    :: (HasCallStack, Show err, Typeable err, Error err)
    => err -> CustomCliException

deriving instance Show CustomCliException

instance Exception CustomCliException where
  displayException (CustomCliException e) =
    unlines
      [ show (prettyError e)
      , prettyCallStack callStack
      ]

-- | Wrapper function which allows throwing of types of instance `Error`, attaching call stack
-- from the call site
throwCliError
  :: forall e m a
   . (HasCallStack, Show e, Typeable e, Error e, MonadIO m)
  => e
  -> m a
throwCliError = withFrozenCallStack $ throwIO . CustomCliException

fromEitherCli
  :: forall e m a
   . (HasCallStack, MonadIO m, Show e, Typeable e, Error e)
  => Either e a
  -> m a
fromEitherCli = withFrozenCallStack $ \case
  Left e -> throwCliError e
  Right a -> return a

fromEitherIOCli
  :: forall e m a
   . (HasCallStack, MonadIO m, Show e, Typeable e, Error e)
  => IO (Either e a)
  -> m a
fromEitherIOCli action = withFrozenCallStack $ liftIO action >>= fromEitherCli

-- | Run an IO action, converting IO exceptions into CLI errors with the caller's
-- context. Other exceptions, including asynchronous exceptions, propagate unchanged.
fromIOCli
  :: forall err m a
   . (HasCallStack, MonadIO m, Show err, Typeable err, Error err)
  => (Exception.IOException -> err)
  -> IO a
  -> m a
fromIOCli toError action = withFrozenCallStack $ do
  result <- liftIO $ Exception.try action
  either (throwCliError . toError) pure result

fromExceptTCli
  :: forall e m a
   . (HasCallStack, MonadIO m, Show e, Typeable e, Error e)
  => ExceptT e IO a
  -> m a
fromExceptTCli = withFrozenCallStack $ fromEitherIOCli . runExceptT

fromEitherCIOCli
  :: (Show err, Typeable err, Error err) => CIO e (Either err a) -> CIO e a
fromEitherCIOCli n = withFrozenCallStack $ do
  r <- n
  case r of
    Left err -> throwCliError err
    Right a -> return a

fromMaybeCli
  :: (Show err, Typeable err, Error err) => err -> Maybe a -> CIO e a
fromMaybeCli err n = withFrozenCallStack $ do
  case n of
    Nothing -> throwCliError err
    Just a -> return a
