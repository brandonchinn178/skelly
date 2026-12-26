module Skelly.Core.Output (
  OutputFunc,

  -- * Service
  Service (..),
  noop,
  stdout,
) where

import Data.Text (Text)
import Data.Text.IO qualified as Text
import Skelly.Core.Service (IsService (..))

type OutputFunc = Text -> IO ()

newtype Service = Service OutputFunc

instance IsService opts Service where
  initService = pure stdout

noop :: Service
noop = Service (\_ -> pure ())

stdout :: Service
stdout = Service Text.putStrLn
