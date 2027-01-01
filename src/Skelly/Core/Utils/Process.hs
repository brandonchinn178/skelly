{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE NoFieldSelectors #-}

module Skelly.Core.Utils.Process (
  Process,
  new,
  setCwd,
  withExitCode,
  withStdout,
  withStderr,
  onStdoutLines,
  onStderrLines,
  run,
) where

import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import System.Exit (ExitCode (..))
import System.IO (Handle)
import System.IO qualified as IO
import System.Process hiding (proc)
import System.Process qualified as Process
import UnliftIO.Async (withAsync)
import UnliftIO.Exception (Exception (..), throwIO)

data Process a = Process
  { cp :: CreateProcess
  , callback :: Maybe Handle -> Maybe Handle -> Maybe Handle -> ProcessHandle -> IO a
  , check :: Maybe Handle -> Maybe Handle -> ExitCode -> IO ()
  }

data ProcessFailure = ProcessFailure
  { cmd :: FilePath
  , args :: [String]
  , exitCode :: Int
  , stdout :: Maybe Text
  , stderr :: Maybe Text
  }
  deriving (Show)
instance Exception ProcessFailure where
  displayException ProcessFailure{..} =
    Text.unpack . Text.concat $
      [ "Command: " <> Text.show (cmd : args) <> "\n"
      , showOutput "stdout" stdout
      , showOutput "stderr" stderr
      , "\n"
      , "Above process failed with exit code " <> Text.show exitCode
      ]
   where
    showOutput label = \case
      Nothing -> ""
      Just out -> "\n=== " <> label <> " ===\n" <> out <> "\n"

new :: FilePath -> [String] -> Process ()
new cmd args =
  Process
    { cp =
        (Process.proc cmd args)
          { delegate_ctlc = True
          }
    , callback = \_ _ _ _ -> pure ()
    , check = \outH errH -> \case
        ExitSuccess -> pure ()
        ExitFailure exitCode -> do
          stdout <- traverse Text.hGetContents outH
          stderr <- traverse Text.hGetContents errH
          throwIO ProcessFailure{..}
    }

setCwd :: FilePath -> Process a -> Process a
setCwd cwd proc = proc{cp = proc.cp{cwd = Just cwd}}

withExitCode :: Process a -> Process (a, ExitCode)
withExitCode proc =
  proc
    { callback = \inH outH errH ph -> do
        a <- proc.callback inH outH errH ph
        code <- waitForProcess ph
        pure (a, code)
    , check = \_ _ _ -> pure ()
    }

withStdout :: Process a -> Process (a, Text)
withStdout proc =
  proc
    { cp = proc.cp{std_out = CreatePipe}
    , callback = \inH outH errH ph -> do
        a <- proc.callback inH outH errH ph
        Just stdout <- traverse Text.hGetContents outH
        pure (a, stdout)
    }

withStderr :: Process a -> Process (a, Text)
withStderr proc =
  proc
    { cp = proc.cp{std_err = CreatePipe}
    , callback = \inH outH errH ph -> do
        a <- proc.callback inH outH errH ph
        Just stderr <- traverse Text.hGetContents errH
        pure (a, stderr)
    }

onStdoutLines :: (Text -> IO ()) -> Process a -> Process a
onStdoutLines f proc =
  proc
    { cp = proc.cp{std_out = CreatePipe}
    , callback = \inH outH errH ph -> do
        withStream outH f $ do
          proc.callback inH outH errH ph
    }

onStderrLines :: (Text -> IO ()) -> Process a -> Process a
onStderrLines f proc =
  proc
    { cp = proc.cp{std_err = CreatePipe}
    , callback = \inH outH errH ph -> do
        withStream errH f $ do
          proc.callback inH outH errH ph
    }

run :: Process a -> IO a
run proc =
  withCreateProcess proc.cp $ \inH outH errH ph -> do
    a <- proc.callback inH outH errH ph
    code <- waitForProcess ph
    proc.check outH errH code
    pure a

withStream :: Maybe Handle -> (Text -> IO ()) -> IO a -> IO a
withStream mHandle f m =
  case mHandle of
    Just h -> withAsync (streamFrom h) $ \_ -> m
    Nothing -> m
 where
  streamFrom h = do
    eof <- IO.hIsEOF h
    if eof
      then pure ()
      else do
        Text.hGetLine h >>= f
        streamFrom h
