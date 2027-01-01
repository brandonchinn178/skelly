{-# LANGUAGE DataKinds #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

module Main where

import Control.Exception (SomeException)
import Control.Monad (when)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Skelly.CLI.Command
import Skelly.CLI.CommandAdd
import Skelly.CLI.CommandBase
import Skelly.CLI.CommandBuild
import Skelly.CLI.CommandClean
import Skelly.CLI.CommandLock
import Skelly.CLI.CommandRun
import Skelly.CLI.CommandTest
import Skelly.Core.Error (pattern Exc)
import Skelly.Core.Logging qualified as Logging
import Skelly.Core.Service (loadServiceIO)
import Skelly.Core.Utils.Term qualified as Term
import System.Exit (ExitCode, exitFailure)
import System.IO qualified as IO
import UnliftIO.Exception (catchAny, displayException)

commandMain :: CommandSpec '[]
commandMain =
  CommandGroupSpec
    { cmdName = "skelly"
    , cmdDesc = ""
    , cmdChildren =
        [ commandAdd
        , commandBuild
        , commandClean
        , commandLock
        , commandRun
        , commandTest
        ]
    , cmdExtraOptions = parseBaseOptions
    }

main :: IO ()
main = do
  ParsedCommand{cmdAction, cmdParsedOptions} <- parseCommand commandMain

  Logging.Service logOptions <- loadServiceIO cmdParsedOptions
  Logging.init logOptions

  service <- loadServiceIO cmdParsedOptions
  cmdAction service `catchAny` \e -> do
    when (shouldShowError e) $ do
      Text.hPutStrLn IO.stderr $
        "\n" <> Term.red (Text.pack (displayException e))

    exitFailure

shouldShowError :: SomeException -> Bool
shouldShowError = \case
  Exc (_ :: ExitCode) -> False
  _ -> True
