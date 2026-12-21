{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE NoFieldSelectors #-}

module Skelly.Core.ProjectConfig (
  -- * Types
  ProjectConfig (..),
  PackageFlags,
  DependencyOverrides,

  -- * Methods
  load,
) where

import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Text qualified as Text
import KDL qualified
import Skelly.Core.Error (SkellyError (..))
import Skelly.Core.Logging qualified as Logging
import Skelly.Core.Types.PackageId (PackageName)
import Skelly.Core.Types.Version (VersionRange)
import Skelly.Core.Utils.Config (findConfig)
import Skelly.Core.Utils.KDL qualified as KDL
import UnliftIO.Exception (throwIO)

-- TODO: add a Service that loads + caches the workspace config?

-- | The `skelly` section in `hsproject.kdl`.
data ProjectConfig = ProjectConfig
  { packageFlags :: PackageFlags
  , dependencyOverrides :: DependencyOverrides
  }

type PackageFlags = Map PackageName [(Text, Bool)]
type DependencyOverrides = Map PackageName (Map PackageName VersionRange)

load :: Logging.Service -> IO ProjectConfig
load loggingService = findConfig loggingService "hsproject.kdl" >>= loadFromFile

loadFromFile :: FilePath -> IO ProjectConfig
loadFromFile configPath =
  KDL.decodeFileWith decoder configPath
    >>= either (throwIO . InvalidConfig configPath . KDL.renderDecodeError) pure

decoder :: KDL.DocumentDecoder ProjectConfig
decoder = KDL.document . KDL.nodeWith "skelly" . KDL.children $ do
  (packageFlags, dependencyOverrides) <-
    KDL.nodeWith "build" . KDL.children $ do
      packageFlags <-
        KDL.nodeWith "flags" . KDL.children $
          KDL.remainingUniqueNodesWith decodeFlag
      dependencyOverrides <-
        KDL.nodeWith "dependency-overrides" . KDL.children $
          KDL.remainingUniqueNodesWith decodeDependencyOverride
      pure (packageFlags, dependencyOverrides)
  pure ProjectConfig{..}

decodeFlag :: KDL.NodeDecoder [(Text, Bool)]
decodeFlag = KDL.many . KDL.argWith $ parseFlag <$> KDL.text
 where
  parseFlag flag =
    case Text.uncons flag of
      Just ('-', flag') -> (flag', False)
      _ -> (flag, True)

decodeDependencyOverride :: KDL.NodeDecoder (Map Text VersionRange)
decodeDependencyOverride = KDL.children $ KDL.remainingUniqueNodesWith KDL.arg
