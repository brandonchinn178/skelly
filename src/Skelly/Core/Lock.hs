{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}

module Skelly.Core.Lock (
  -- * Service
  Service (..),

  -- * Methods
  run,
  Options (..),
  Result (..),
) where

import Crypto.Hash qualified as Crypto
import Data.ByteString qualified as ByteString
import Data.Map (Map)
import Data.Map qualified as Map
import Skelly.Core.CompilerEnv (CompilerEnv)
import Skelly.Core.CompilerEnv qualified as CompilerEnv
import Skelly.Core.Error (SkellyError (..))
import Skelly.Core.Lock.LockFile (
  LockFile,
  LockFilePackageInfo,
 )
import Skelly.Core.Lock.LockFile qualified as LockFile
import Skelly.Core.Logging qualified as Logging
import Skelly.Core.PackageConfig (PackageConfig)
import Skelly.Core.PackageConfig qualified as PackageConfig
import Skelly.Core.ProjectConfig (ProjectConfig)
import Skelly.Core.ProjectConfig qualified as ProjectConfig
import Skelly.Core.Service (IsService (..), loadService)
import Skelly.Core.Solver qualified as Solver
import Skelly.Core.Types.PackageId (PackageId (..), PackageName)
import Skelly.Core.Types.Version (VersionRange (VersionRangeAnd))
import UnliftIO.Directory (doesFileExist)
import UnliftIO.Exception (fromEither)

data Service = Service
  { loggingService :: Logging.Service
  , projectConfig :: ProjectConfig
  , packageConfig :: PackageConfig
  , compilerEnv :: CompilerEnv
  , solveDeps :: Map PackageName VersionRange -> IO [Solver.SolvedPackage]
  }

instance
  ( IsService opts Logging.Service
  , IsService opts Solver.Service
  ) =>
  IsService opts Service
  where
  initService = do
    loggingService <- loadService
    ProjectConfig.Service projectConfig <- loadService
    PackageConfig.Service packageConfig <- loadService
    CompilerEnv.Service compilerEnv <- loadService

    solverService <- loadService
    let solveDeps = Solver.run solverService solverEnv
        solverEnv =
          Solver.Env
            { compilerEnv = compilerEnv
            , packageFlags = projectConfig.packageFlags
            , dependencyOverrides = projectConfig.dependencyOverrides
            }

    pure Service{..}

{----- Options -----}

-- TODO: add command to update a single package version in the lock file (e.g. a transitive dep with a security vulnerability)
data Options = Options
  deriving (Show)

{----- Run -----}

run :: Service -> Options -> IO Result
run service _ = do
  packages <- fromEither $ Map.fromList <$> mapM toPackageInfo [service.packageConfig] -- TODO: load all configs in workspace
  let doUpdate = updateLockFile service packages

  path <- LockFile.getPath
  lockExists <- doesFileExist path
  if not lockExists
    then do
      file <- doUpdate
      pure LockFileNew{path, file}
    else do
      old <- LockFile.read path
      if old.packages /= packages
        then do
          new <- doUpdate
          pure LockFileOutdated{path, old, new}
        else do
          pure LockFileUpToDate{path, file = old}

data Result
  = LockFileOutdated
      { path :: FilePath
      , old :: LockFile
      , new :: LockFile
      }
  | LockFileNew
      { path :: FilePath
      , file :: LockFile
      }
  | LockFileUpToDate
      { path :: FilePath
      , file :: LockFile
      }

toPackageInfo :: PackageConfig -> Either SkellyError (PackageName, LockFilePackageInfo)
toPackageInfo config = do
  let name = config.name
  let deps = config.dependencies
  pure (name, LockFile.LockFilePackageInfo{..})

-- TODO: use lock file as preferential
updateLockFile ::
  Service ->
  Map PackageName LockFilePackageInfo ->
  IO LockFile
updateLockFile service packages = do
  deps <- service.solveDeps $ mergeDeps (Map.elems packages)
  let dependencies =
        [ (solvedPkg.id.name, info)
        | solvedPkg <- deps
        , let info =
                LockFile.LockFileDepInfo
                  { version = solvedPkg.id.version
                  , integrity = Crypto.hash ByteString.empty -- TODO: get checksum of all files
                  , deps = solvedPkg.deps
                  }
        ]

  pure
    LockFile.LockFile
      { ghcVersion = service.compilerEnv.ghcVersion
      , packages
      , dependencies = Map.fromList dependencies
      }
 where
  mergeDeps =
    Map.unionsWith VersionRangeAnd
      . map (\LockFile.LockFilePackageInfo{deps} -> deps)
