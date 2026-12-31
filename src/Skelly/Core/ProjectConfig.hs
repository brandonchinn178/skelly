{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE NoFieldSelectors #-}

module Skelly.Core.ProjectConfig (
  -- * Types
  ProjectConfig (..),
  PackageFlags,
  DependencyOverrides,

  -- * Methods
  load,

  -- * Service
  Service (..),
) where

import Control.Monad.IO.Class (liftIO)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Text qualified as Text
import KDL qualified
import Skelly.Core.Error (SkellyError (..))
import Skelly.Core.Service (IsService (..))
import Skelly.Core.Types.PackageId (PackageName)
import Skelly.Core.Types.Version (VersionRange)
import Skelly.Core.Utils.Config (findConfig)
import Skelly.Core.Utils.KDL qualified as KDL
import System.FilePath (takeDirectory)
import System.IO.Unsafe (unsafeInterleaveIO)
import UnliftIO.Exception (throwIO)

-- TODO: add a Service that loads + caches the workspace config?

-- | The `skelly` section in `hsproject.kdl`.
data ProjectConfig = ProjectConfig
  { rootDir :: FilePath
  , packageFlags :: PackageFlags
  , dependencyOverrides :: DependencyOverrides
  }

type PackageFlags = Map PackageName [(Text, Bool)]
type DependencyOverrides = Map PackageName (Map PackageName VersionRange)

load :: IO ProjectConfig
load = findConfig "hsproject.kdl" >>= loadFromFile

loadFromFile :: FilePath -> IO ProjectConfig
loadFromFile configPath =
  KDL.decodeFileWith (decoder rootDir) configPath
    >>= either (throwIO . InvalidConfig configPath . KDL.renderDecodeError) pure
 where
  rootDir = takeDirectory configPath

decoder :: FilePath -> KDL.DocumentDecoder ProjectConfig
decoder rootDir = KDL.document $ decoder' <* KDL.remainingNodes @KDL.Node
 where
  decoder' = do
    KDL.nodeWith "skelly" . KDL.children $ do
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

{----- Service -----}

newtype Service = Service ProjectConfig

instance IsService opts Service where
  initService = do
    config <- liftIO . unsafeInterleaveIO $ load
    pure (Service config)
