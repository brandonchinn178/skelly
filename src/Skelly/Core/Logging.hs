{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE NoFieldSelectors #-}

module Skelly.Core.Logging (
  init,
  Options (..),
  LogLevel (..),

  -- * Logger
  Logger (..),
  getLogger,

  -- * Service
  Service (..),

  -- * Loggers
  log,
  debug,
  info,
  warn,
  error,
  traceDebug,
  traceInfo,
  traceWarn,
  traceError,
) where

import Control.Monad (when)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Data.Time (UTCTime, getCurrentTime)
import Data.Time qualified as Time
import GHC.Stack qualified as Stack
import Skelly.Core.Service (Has, IsService (..), getOpts)
import Skelly.Core.Utils.Default (DefaultOptions (..))
import Skelly.Core.Utils.Term qualified as Term
import System.IO qualified as IO
import System.IO.Unsafe (unsafePerformIO)
import Prelude hiding (error, init, log)

data Options = Options
  { level :: LogLevel
  , verbose :: Bool
  , color :: Bool
  }

instance DefaultOptions Options where
  defaultOpts =
    Options
      { level = LevelWarn
      , verbose = True
      , color = True
      }

newtype Service = Service Options
instance (Has Options opts) => IsService opts Service where
  initService = Service <$> getOpts

globalOptionsRef :: IORef Options
globalOptionsRef = unsafePerformIO $ newIORef defaultOpts
{-# OPAQUE globalOptionsRef #-}

-- | Initialize logging for the process.
--
-- Must only be called once.
init :: Options -> IO ()
init opts = do
  -- TODO: determine if we should use color (e.g. TERM, NO_COLOR)
  writeIORef globalOptionsRef opts

data Logger = Logger
  { options :: Options
  , run :: LogRecord -> IO ()
  }

new :: Options -> Logger
new options =
  Logger
    { options
    , run = \record -> do
        when (record.level >= options.level) $ do
          Text.hPutStrLn IO.stderr $ renderRecord options record
    }

getLogger :: IO Logger
getLogger = new <$> readIORef globalOptionsRef

data LogLevel
  = LevelDebug
  | LevelInfo
  | LevelWarn
  | LevelError
  deriving (Show, Eq, Ord)

addColor :: LogLevel -> Text -> Text
addColor = \case
  LevelDebug -> Term.gray
  LevelInfo -> Term.blue
  LevelWarn -> Term.yellow
  LevelError -> Term.red

renderLevel :: LogLevel -> Text
renderLevel = \case
  LevelDebug -> "DEBUG"
  LevelInfo -> "INFO"
  LevelWarn -> "WARN"
  LevelError -> "ERROR"

data LogRecord = LogRecord
  { time :: UTCTime
  , level :: LogLevel
  , invokerLoc :: Stack.SrcLoc
  , message :: Text
  }

renderRecord :: Options -> LogRecord -> Text
renderRecord opts record =
  (if opts.color then addColor record.level else id) $
    if opts.verbose
      then verboseLog
      else minimalLog
 where
  time = Text.pack $ Time.formatTime Time.defaultTimeLocale "%Y-%m-%dT%H:%M:%S%3QZ" record.time
  loc =
    let Stack.SrcLoc{..} = record.invokerLoc
     in Text.intercalate ":" $
          [ Text.pack srcLocModule
          , Text.show srcLocStartLine
          , Text.show srcLocStartCol
          ]

  verboseLog =
    Text.unwords
      [ "[" <> time <> "]"
      , "[" <> loc <> "]"
      , "[" <> renderLevel record.level <> "]"
      , record.message
      ]

  minimalLog =
    Text.unwords
      [ renderLevel record.level
      , "-"
      , record.message
      ]

log :: (Stack.HasCallStack) => LogLevel -> Text -> IO ()
log level message = do
  logger <- getLogger
  time <- getCurrentTime
  let invokerLoc =
        case Stack.getCallStack Stack.callStack of
          (_, loc) : _ -> loc
          [] -> unknownLoc
  logger.run LogRecord{..}
 where
  unknownLoc =
    Stack.SrcLoc
      { srcLocPackage = "<unknown>"
      , srcLocModule = "<unknown>"
      , srcLocFile = "<unknown>"
      , srcLocStartLine = -1
      , srcLocStartCol = -1
      , srcLocEndLine = -1
      , srcLocEndCol = -1
      }

debug :: (Stack.HasCallStack) => Text -> IO ()
debug msg = Stack.withFrozenCallStack $ log LevelDebug msg

info :: (Stack.HasCallStack) => Text -> IO ()
info msg = Stack.withFrozenCallStack $ log LevelInfo msg

warn :: (Stack.HasCallStack) => Text -> IO ()
warn msg = Stack.withFrozenCallStack $ log LevelWarn msg

error :: (Stack.HasCallStack) => Text -> IO ()
error msg = Stack.withFrozenCallStack $ log LevelError msg

trace :: (Stack.HasCallStack) => LogLevel -> Text -> a -> a
trace level message a = unsafePerformIO $ log level message >> pure a

traceDebug :: (Stack.HasCallStack) => Text -> a -> a
traceDebug msg a = Stack.withFrozenCallStack $ trace LevelDebug msg a

traceInfo :: (Stack.HasCallStack) => Text -> a -> a
traceInfo msg a = Stack.withFrozenCallStack $ trace LevelInfo msg a

traceWarn :: (Stack.HasCallStack) => Text -> a -> a
traceWarn msg a = Stack.withFrozenCallStack $ trace LevelWarn msg a

traceError :: (Stack.HasCallStack) => Text -> a -> a
traceError msg a = Stack.withFrozenCallStack $ trace LevelError msg a
