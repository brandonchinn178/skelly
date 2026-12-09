{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoFieldSelectors #-}

{-| Logging within Skelly.

This module does _not_ follow the Service pattern because logging is so
fundamental to observability, and one should not need to pass Logging.Service
all the way through anywhere needing to log.
-}
module Skelly.Core.Logging (
  -- * Initialization
  Options (..),
  LogLevel (..),
  init,
  new,

  -- * Logging
  log,
  debug,
  info,
  warn,
  error,
  trace,
  trace',
  traceDebug,
  traceInfo,
  traceWarn,
  traceError,

  -- * Customization
  logger,
  addContext,
) where

import Control.Monad (when)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text.IO qualified as Text
import GHC.Records (HasField (..))
import Skelly.Core.Error (internalError)
import System.IO.Unsafe (unsafePerformIO)
import Prelude hiding (error, init, log)
import qualified System.IO as IO

data LogLevel
  = LevelDebug
  | LevelInfo
  | LevelWarn
  | LevelError
  deriving (Show, Eq, Ord)

displayLevel :: LogLevel -> Text
displayLevel = \case
  LevelDebug -> "DEBUG"
  LevelInfo -> "INFO"
  LevelWarn -> "WARN"
  LevelError -> "ERROR"

data Options = Options
  { logLevel :: LogLevel
  }

data Logger = Logger
  { options :: Options
  , doLog :: Options -> LogLevel -> Text -> IO ()
  }

globalLoggerRef :: IORef Logger
globalLoggerRef = unsafePerformIO $ newIORef unset
 where
  unset = internalError "Logger was used before it was initialized"
{-# OPAQUE globalLoggerRef #-}

init :: Options -> IO ()
init = writeIORef globalLoggerRef . new

new :: Options -> Logger
new options =
  Logger
    { options
    , doLog = \opts level msg ->
        when (level >= opts.logLevel) $ do
          Text.hPutStrLn IO.stderr $ "[" <> displayLevel level <> "] " <> msg
    }

-- | The global logger; must not be used before @init@ is called.
--
-- Should not typically be used directly; use the log functions like @debug@
-- directly. Only use it when deriving new Loggers.
logger :: Logger
logger = unsafePerformIO $ readIORef globalLoggerRef
{-# OPAQUE logger #-}

{----- Logging -----}

log :: LogLevel -> Text -> IO ()
log = logger.log

debug :: Text -> IO ()
debug = logger.debug

info :: Text -> IO ()
info = logger.info

warn :: Text -> IO ()
warn = logger.warn

error :: Text -> IO ()
error = logger.error

trace :: LogLevel -> Text -> a -> a
trace = trace' logger

trace' :: Logger -> LogLevel -> Text -> a -> a
trace' lgr level msg a = unsafePerformIO $ do
  lgr.log level msg
  pure a

traceDebug :: Text -> a -> a
traceDebug = trace LevelInfo

traceInfo :: Text -> a -> a
traceInfo = trace LevelInfo

traceWarn :: Text -> a -> a
traceWarn = trace LevelInfo

traceError :: Text -> a -> a
traceError = trace LevelInfo

{----- Customization -----}

instance HasField "logLevel" Logger LogLevel where
  getField = (.options.logLevel)

instance HasField "log" Logger (LogLevel -> Text -> IO ()) where
  getField lgr = lgr.doLog lgr.options
instance HasField "debug" Logger (Text -> IO ()) where
  getField lgr = lgr.log LevelDebug
instance HasField "info" Logger (Text -> IO ()) where
  getField lgr = lgr.log LevelInfo
instance HasField "warn" Logger (Text -> IO ()) where
  getField lgr = lgr.log LevelWarn
instance HasField "error" Logger (Text -> IO ()) where
  getField lgr = lgr.log LevelError

addContext :: Text -> Logger -> Logger
addContext label lgr = lgr{doLog = \opts lvl msg -> lgr.doLog opts lvl $ "[" <> label <> "] " <> msg}
