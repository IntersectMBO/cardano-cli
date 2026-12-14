{-# LANGUAGE CPP #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedStrings #-}

#if !defined(mingw32_HOST_OS)
#define UNIX
#endif

import           Cardano.CLI.Environment (getEnvCli)
import           Cardano.CLI.Option (opts, pref)
import           Cardano.CLI.Run (runClientCommand)
import           Cardano.Api
import           Cardano.CLI.Compatible.Exception
import           Cardano.CLI.Command
import           Cardano.CLI.Compatible.Command
import           Cardano.CLI.Render
import           Cardano.CLI.EraBased.Command
import           Cardano.CLI.EraIndependent.Address.Command
import           Cardano.CLI.EraIndependent.Hash.Command (renderHashCmds)
import           Cardano.CLI.EraIndependent.Key.Command (renderKeyCmds)
import           Cardano.CLI.EraIndependent.Node.Command (renderNodeCmds)
import           Cardano.CLI.EraBased.Query.Command (renderQueryCmds)
import           Cardano.CLI.Legacy.Command (renderLegacyCommand)
import           Cardano.CLI.EraIndependent.Cip.Command (renderCipFormatCmds)
import           Cardano.CLI.TopHandler
import qualified Cardano.Crypto.Init as Crypto

import qualified GHC.IO.Encoding as GHC
import qualified Options.Applicative as Opt
import           RIO

#ifdef UNIX
import           Cardano.CLI.OS.Posix (setFileCreationMask, groupModes, otherModes, unionFileModes)
#endif

import           System.Console.Terminal.Size (Window(..), size)
import           System.IO.Error (ioeGetHandle, isResourceVanishedError)
import           System.IO (hPutStrLn) 


main :: IO ()
main = toplevelExceptionHandler $ do
  Crypto.cryptoInit

  envCli <- getEnvCli

  GHC.mkTextEncoding "UTF-8" >>= GHC.setLocaleEncoding
#ifdef UNIX
  _ <- setFileCreationMask (otherModes `unionFileModes` groupModes)
#endif

  mWin <- size

  let termWidth = maybe 80 width mWin
      dynamicPrefs = pref { Opt.prefColumns = termWidth }

  co <- Opt.customExecParser dynamicPrefs (opts envCli)

  let commandText = case co of
        AnyEraCommand anyEraCommand -> renderAnyEraCommand anyEraCommand
        AddressCommand addrCmds -> renderAddressCmds addrCmds
        ByronCommand{} -> ""
        CompatibleCommands anyCompatCmd -> renderAnyCompatibleCommand anyCompatCmd
        HashCmds hashCmds -> renderHashCmds hashCmds
        KeyCommands keyCmds -> renderKeyCmds keyCmds
        NodeCommands nodeCmds -> renderNodeCmds nodeCmds
        QueryCommands queryCmds -> renderQueryCmds queryCmds
        LegacyCmds legacyCmds -> renderLegacyCommand legacyCmds
        CipFormatCmds cipFmtCmds -> renderCipFormatCmds cipFmtCmds
        CliPingCommand{} -> ""
        CliDebugCmds{} -> ""
        Help{} -> ""
        DisplayVersion -> ""

      reportCommandError :: Exception exception => exception -> IO ()
      reportCommandError exception = do
        hPutStrLn stderr $ docToString $ renderAnyCmdError commandText prettyException exception
        exitWith $ ExitFailure 1

      handleIOError :: ExceptionWithCallStack -> IO ()
      handleIOError wrapper@(ExceptionWithCallStack exception)
        -- Check whether the wrapped exception is an IOException.
        | Just ioe <- fromException exception
        -- Broken pipes belong to the ResourceVanished error category.
        , isResourceVanishedError ioe
        -- Only unwrap failures on stdout, so GHC can handle a closed pipe quietly.
        , ioeGetHandle ioe == Just stdout = throwIO ioe
        -- exitWith throws an ExitCode exception; preserve the requested exit status.
        | Just exitCode <- fromException exception = exitWith exitCode
        -- Report any other exception with the command and captured call stack.
        | otherwise = reportCommandError wrapper

  -- After the command succeeds, flush any output it left buffered. The pure ()
  -- action writes nothing, but fromStdoutIOCli still flushes stdout afterwards.
  -- Keep this flush inside the error handlers so write failures report the
  -- command and exit with an error, rather than being lost during shutdown.
  -- The existing handler still lets closed stdout pipes terminate quietly.
  runRIO co (runClientCommand co >> fromStdoutIOCli (pure ())) `catches`
    [ Handler (reportCommandError :: CustomCliException -> IO ())
    , Handler handleIOError
    ]
