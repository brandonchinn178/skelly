{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}

module Skelly.Core.Build (
  -- * Service
  Service (..),

  -- * Methods
  run,
  Options (..),
  allOptionTargets,
  Targets (..),
) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Skelly.Core.Build.Deps (DepInfo (..), downloadDeps)
import Skelly.Core.Build.Setup (ExeSrcPaths (..), SrcPaths (..), setupSrcDir)
import Skelly.Core.CompilerEnv (CompilerEnv)
import Skelly.Core.CompilerEnv qualified as CompilerEnv
import Skelly.Core.Lock qualified as Lock
import Skelly.Core.Lock.LockFile qualified as LockFile
import Skelly.Core.Logging qualified as Logging
import Skelly.Core.PackageConfig (PackageConfig)
import Skelly.Core.PackageConfig qualified as PackageConfig
import Skelly.Core.PackageIndex qualified as PackageIndex
import Skelly.Core.Paths qualified as Paths
import Skelly.Core.ProjectConfig (ProjectConfig)
import Skelly.Core.ProjectConfig qualified as ProjectConfig
import Skelly.Core.Service (IsService (..), loadService)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>))
import System.Process qualified as Process
import UnliftIO.Async (concurrently, pooledForConcurrently_)
import UnliftIO.Directory (createDirectoryIfMissing)
import UnliftIO.Temporary (withSystemTempDirectory)

data Service = Service
  { loggingService :: Logging.Service
  , pkgIndexService :: PackageIndex.Service
  , packageConfig :: PackageConfig
  , projectConfig :: ProjectConfig
  , compilerEnv :: CompilerEnv
  , checkLockFile :: IO Lock.Result
  }

instance
  ( IsService opts Logging.Service
  , IsService opts PackageIndex.Service
  ) =>
  IsService opts Service
  where
  initService = do
    loggingService <- loadService
    pkgIndexService <- loadService
    PackageConfig.Service packageConfig <- loadService
    ProjectConfig.Service projectConfig <- loadService
    CompilerEnv.Service compilerEnv <- loadService
    lockService <- loadService
    pure
      Service
        { loggingService
        , pkgIndexService
        , packageConfig
        , projectConfig
        , compilerEnv
        , checkLockFile = Lock.run lockService Lock.Options
        }

{----- Options -----}

data Options = Options
  { libTargets :: Targets
  , binTargets :: Targets
  , testTargets :: Targets
  }
  deriving (Show)

allOptionTargets :: Options -> [Targets]
allOptionTargets Options{..} =
  [ libTargets
  , binTargets
  , testTargets
  ]

{----- Targets -----}

-- TODO: support globs?
type Target = Text

data Targets
  = AllTargets
  | Targets [Target]
  deriving (Show, Eq)

{----- Run -----}

run :: Service -> Options -> IO ()
run service _ = do
  -- TODO: check for Hackage updates
  lockFile <-
    service.checkLockFile >>= \case
      Lock.LockFileUpToDate{file} -> pure file
      Lock.LockFileNew{path, file} -> do
        loggingService.info $ "Lock file missing. Generated at: " <> Text.pack path
        LockFile.write path file
        pure file
      Lock.LockFileOutdated{old} -> do
        loggingService.warn "Lock file outdated. Rerun `skelly lock` to regenerate. Using stale lock file..."
        pure old

  let distSrcDir = distDir </> "src"
  createDirectoryIfMissing True distSrcDir

  (depInfos, srcPaths) <-
    concurrently
      (downloadDeps service.pkgIndexService lockFile.allDeps)
      (setupSrcDir distSrcDir service.packageConfig)

  let includeArgs =
        concat
          [ ["-i" <> dir | dir <- concatMap (.srcDirs) depInfos]
          , ["-I" <> dir | dir <- concatMap (.includeDirs) depInfos]
          , ["-i" <> distSrcDir]
          ]

  -- batch build all targets
  --
  -- TODO: Implement --libs/--bins/--tests. The GHC command should only specify
  --       the modules for the specified targets. e.g. if only --bins is
  --       specified, the lib files should referenced with -i, but only Main.hs
  --       should be explicitly built
  ghcBuild service . concat $
    [ includeArgs
    , concat $ Map.elems srcPaths.libs
    , concatMap (.moduleFiles) $ Map.elems srcPaths.bins
    , concatMap (.moduleFiles) $ Map.elems srcPaths.tests
    ]

  -- build binaries
  createDirectoryIfMissing True $ distDir </> "bin"
  pooledForConcurrently_ (Map.toList srcPaths.bins) $ \(binName, binPaths) -> do
    ghcBuild service . concat $
      [ includeArgs
      , [binPaths.mainFile]
      , ["-o", distDir </> "bin" </> Text.unpack binName]
      ]

  -- TODO: build tests
  pure ()
 where
  Service{loggingService} = service

  distDir =
    Paths.packageDistDir
      service.projectConfig.rootDir
      service.compilerEnv.ghcVersion

{----- GHC -----}

-- TODO: log what modules are being built
ghcBuild :: Service -> [String] -> IO ()
ghcBuild service args' = withSystemTempDirectory "skelly-ghc" $ \tmpdir -> do
  loggingService.debug $ "Running ghc: " <> (Text.pack . show) args

  let argFile = tmpdir </> "ghc-args"
  writeFile argFile (unlines args)

  let ghcProc =
        (Process.proc service.compilerEnv.ghcPath ["@" <> argFile])
          { Process.delegate_ctlc = True
          , Process.cwd = Just service.projectConfig.rootDir
          }
  Process.withCreateProcess ghcProc $ \_ _ _ h ->
    Process.waitForProcess h >>= \case
      ExitSuccess -> pure ()
      code@(ExitFailure _) -> exitWith code
 where
  Service{loggingService} = service

  args =
    -- TODO: allow specifying ghc options on command line
    -- TODO: -j
    -- TODO: -O2 for release mode
    -- TODO: -Wall
    -- TODO: -Werror for only local
    concat
      [ case loggingService.logLevel of
          Logging.LevelDebug -> ["-v1"]
          Logging.LevelInfo -> ["-v1"]
          Logging.LevelWarn -> ["-v1"]
          Logging.LevelError -> ["-v0"]
      , args'
      ]
