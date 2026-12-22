{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE NoFieldSelectors #-}

module Skelly.Core.PackageConfig (
  -- * PackageConfig
  PackageConfig (..),
  -- LibraryInfo (..),
  -- BinaryInfo (..),
  -- SharedInfo (..),

  -- ** Methods
  load,
  modify,

  -- * Service
  Service (..),
) where

import Control.Monad.IO.Class (liftIO)
import Data.Map.Strict (Map)
import Data.Text.IO qualified as Text
import KDL qualified
import Skelly.Core.Error (SkellyError (..))
import Skelly.Core.Logging qualified as Logging
import Skelly.Core.Service (IsService (..), loadService)
import Skelly.Core.Types.PackageId (PackageName)
import Skelly.Core.Types.Version (Version, VersionRange)
import Skelly.Core.Utils.Config (findConfig)
import Skelly.Core.Utils.KDL qualified as KDL
import System.FilePath (takeDirectory)
import System.IO.Unsafe (unsafeInterleaveIO)
import UnliftIO.Exception (throwIO)

-- | The `hspackage.kdl` file.
data PackageConfig = PackageConfig
  { rootDir :: FilePath
  , name :: PackageName
  , version :: Version
  , toolchainGHC :: VersionRange
  , dependencies :: DependencyMap
  -- , libraries :: Map PackageName LibraryInfo
  -- , binaries :: Map PackageName BinaryInfo
  }

type DependencyMap = Map PackageName VersionRange

-- -- TODO: add ghc options
-- -- TODO: add default extensions
-- data SharedInfo = SharedInfo
--   { sourceDirs :: [FilePath]
--   , dependencies :: DependencyMap
--   }
--   deriving (Show)
--
-- data LibraryInfo = LibraryInfo
--   { sharedInfo :: SharedInfo
--   }
--   deriving (Show)
--
-- data BinaryInfo = BinaryInfo
--   { sharedInfo :: SharedInfo
--   , mainFile :: FilePath
--   }
--   deriving (Show)

-- instance HasField "allDependencies" PackageConfig DependencyMap where
--   getField config =
--     Map.unionsWith VersionRangeAnd . concat $
--       [ [dependencies | LibraryInfo{sharedInfo = SharedInfo{dependencies}} <- Map.elems $ config.packageLibraries]
--       , [dependencies | BinaryInfo{sharedInfo = SharedInfo{dependencies}} <- Map.elems $ config.packageBinaries]
--       ]

{----- Load a PackageConfig -----}

load :: Logging.Service -> IO PackageConfig
load loggingService = findPackageConfig loggingService >>= loadFromFile

findPackageConfig :: Logging.Service -> IO FilePath
findPackageConfig loggingService = findConfig loggingService "hspackage.kdl"

loadFromFile :: FilePath -> IO PackageConfig
loadFromFile path =
  KDL.decodeFileWith (decoder rootDir) path
    >>= either (throwIO . InvalidConfig path . KDL.renderDecodeError) pure
 where
  rootDir = takeDirectory path

decoder :: FilePath -> KDL.DocumentDecoder PackageConfig
decoder rootDir = KDL.document $ do
  name <- KDL.argAt "name"
  version <- KDL.argAt "version"
  toolchainGHC <- KDL.nodeWith "toolchain" . KDL.children $ KDL.argAt "ghc"
  dependencies <- KDL.nodeWith "dependencies" . KDL.children $ KDL.remainingUniqueNodesWith KDL.arg
  -- libraries <- decodeLibraries packageDependencies
  -- binaries <- decodeBinaries packageDependencies
  pure PackageConfig{..}

-- -- TODO: parse from [[skelly.lib]]
-- -- TODO: get deps in [skelly.lib.dependencies] if present
-- -- TODO: default name: same name as package
-- -- TODO: error if duplicate names
-- decodeLibraries :: DependencyMap -> KDL.NodeListDecoder (Map PackageName LibraryInfo)
-- decodeLibraries deps =
--   pure . Map.singleton "skelly" $
--     LibraryInfo
--       { sharedInfo =
--           SharedInfo
--             { sourceDirs = ["src"]
--             , dependencies = deps
--             }
--       }
--
-- -- TODO: parse from [[skelly.bin]]
-- -- TODO: default name: same name as package
-- -- TODO: default mainFile:
-- --         if one bin => src/Main.hs
-- --         if directory exists => src/bin/<name>/Main.hs
-- --         otherwise => src/bin/<name>.hs
-- -- TODO: default sourceDirs:
-- --         if directory exists => [src/bin/<name>/]
-- --         otherwise => []
-- -- TODO: error if duplicate names
-- decodeBinaries :: DependencyMap -> KDL.NodeListDecoder (Map PackageName BinaryInfo)
-- decodeBinaries deps =
--   pure . Map.singleton "skelly" $
--     BinaryInfo
--       { sharedInfo =
--           SharedInfo
--             { sourceDirs = []
--             , dependencies = deps
--             }
--       , mainFile = "src/Main.hs"
--       }

{----- Modify a config -----}

modify :: Logging.Service -> (KDL.Document -> KDL.Document) -> IO ()
modify loggingService f = do
  fp <- findPackageConfig loggingService
  doc <- KDL.parseFile fp >>= either (throwIO . InvalidConfig fp) pure
  let doc' = f doc
  Text.writeFile fp $ KDL.render doc'

{----- Service -----}

newtype Service = Service PackageConfig

instance (IsService opts Logging.Service) => IsService opts Service where
  initService = do
    loggingService <- loadService
    config <- liftIO . unsafeInterleaveIO $ load loggingService
    pure (Service config)
