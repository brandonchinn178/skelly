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
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Data.Version qualified as Version
import Skelly.Core.Build.Deps (DepInfo (..), downloadDeps)
import Skelly.Core.Build.Setup (ExeSrcPaths (..), SrcPaths (..), setupSrcDir)
import Skelly.Core.CompilerEnv (CompilerEnv)
import Skelly.Core.CompilerEnv qualified as CompilerEnv
import Skelly.Core.Lock qualified as Lock
import Skelly.Core.Lock.LockFile qualified as LockFile
import Skelly.Core.Logging qualified as Logging
import Skelly.Core.Output qualified as Output
import Skelly.Core.PackageConfig (PackageConfig)
import Skelly.Core.PackageConfig qualified as PackageConfig
import Skelly.Core.PackageIndex qualified as PackageIndex
import Skelly.Core.Paths qualified as Paths
import Skelly.Core.ProjectConfig (ProjectConfig)
import Skelly.Core.ProjectConfig qualified as ProjectConfig
import Skelly.Core.Service (IsService (..), loadService)
import Skelly.Core.Types.PackageId (PackageId (..))
import Skelly.Core.Types.Version (renderVersion)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (takeDirectory, (</>))
import System.Process qualified as Process
import UnliftIO.Async (pooledForConcurrentlyN_)
import UnliftIO.Async qualified as Async
import UnliftIO.Directory (createDirectoryIfMissing)
import UnliftIO.Temporary (withSystemTempDirectory)

data Service = Service
  { pkgIndex :: PackageIndex.Service
  , output :: Output.OutputFunc
  , packageConfig :: PackageConfig
  , projectConfig :: ProjectConfig
  , compilerEnv :: CompilerEnv
  , checkLockFile :: IO Lock.Result
  }

instance
  (IsService opts PackageIndex.Service) =>
  IsService opts Service
  where
  initService = do
    pkgIndex <- loadService
    Output.Service output <- loadService
    PackageConfig.Service packageConfig <- loadService
    ProjectConfig.Service projectConfig <- loadService
    CompilerEnv.Service compilerEnv <- loadService
    lockService <- loadService
    let checkLockFile = Lock.run lockService Lock.Options
    pure Service{..}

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
        Logging.info $ "Lock file missing. Generated at: " <> Text.pack path
        LockFile.write path file
        pure file
      Lock.LockFileOutdated{old} -> do
        Logging.warn "Lock file outdated. Rerun `skelly lock` to regenerate. Using stale lock file..."
        pure old

  let distSrcDir = distDir </> "src"
  createDirectoryIfMissing True distSrcDir

  let installedDeps = Set.fromList service.compilerEnv.ghcPkgListIds
  let newDeps = Set.toList $ Set.fromList lockFile.allDeps Set.\\ installedDeps

  (depInfos, srcPaths, cppMacrosFile) <-
    Async.runConc $
      pure (,,)
        <*> Async.conc (downloadDeps service newDeps)
        <*> Async.conc (setupSrcDir distSrcDir service.packageConfig)
        <*> Async.conc (setupMacros distDir lockFile.allDeps)

  let includeArgs =
        concat
          [ ["-i" <> dir | dir <- concatMap (.srcDirs) depInfos]
          , ["-I" <> dir | dir <- concatMap (.includeDirs) depInfos]
          , ["-i" <> distSrcDir]
          , ["-hide-all-packages"]
          , ["-package=" <> Text.unpack pkgId.name | pkgId <- Set.toList installedDeps]
          , ["-fno-version-macros"]
          , ["-optP-include", "-optP" <> cppMacrosFile]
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
  pooledForConcurrentlyN_ 10 (Map.toList srcPaths.bins) $ \(binName, binPaths) -> do
    ghcBuild service . concat $
      [ includeArgs
      , [binPaths.mainFile]
      , ["-o", distDir </> "bin" </> Text.unpack binName]
      ]

  -- TODO: build tests
  pure ()
 where
  distDir =
    Paths.packageDistDir
      service.projectConfig.rootDir
      service.compilerEnv.ghcVersion

{----- Macros -----}

setupMacros :: FilePath -> [PackageId] -> IO FilePath
setupMacros distDir packageIds = do
  createDirectoryIfMissing True (takeDirectory dest)
  Text.writeFile dest macros
  pure dest
 where
  dest = distDir </> "gen" </> "cpp_macros.h"
  macros =
    Text.concat
      [ Text.concat
          [ defMacro ("VERSION_" <> pkgName) "" $
              Text.show (renderVersion pkgId.version)
          , defMacro
              ("MIN_VERSION_" <> pkgName)
              "(major1,major2,minor)"
              ("(" <> expr <> ")")
          ]
      | pkgId <- packageIds
      , let pkgName = Text.replace "-" "_" pkgId.name
      , let (major1, major2, minor) =
              case Version.versionBranch pkgId.version <> repeat 0 of
                a : b : c : _ -> (a, b, c)
                _ -> error "Got finite list after calling `repeat`"
      , let expr =
              opS "major1" "<" major1
                `orS` (opS "major1" "==" major1 `andS` opS "major2" "<" major2)
                `orS` (opS "major1" "==" major1 `andS` opS "major2" "==" major2 `andS` opS "minor" "<=" minor)
      ]

  defMacro name args body =
    Text.unlines
      [ "#ifndef " <> name
      , "#define " <> name <> args <> " " <> body
      , "#endif"
      ]
  orS a b = a <> " || " <> b
  andS a b = a <> " && " <> b
  opS l op r = "(" <> l <> ") " <> op <> " " <> Text.show r

{----- GHC -----}

-- TODO: log what modules are being built
ghcBuild :: Service -> [String] -> IO ()
ghcBuild service args0 = withSystemTempDirectory "skelly-ghc" $ \tmpdir -> do
  args <- loadArgs
  Logging.debug $ "Running ghc: " <> (Text.pack . show) args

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
  loadArgs = do
    logger <- Logging.getLogger
    -- TODO: allow specifying ghc options on command line
    -- TODO: -j
    -- TODO: -O2 for release mode
    -- TODO: -Wall
    -- TODO: -Werror for only local
    pure . concat $
      [ case logger.options.level of
          Logging.LevelDebug -> ["-v1"]
          Logging.LevelInfo -> ["-v1"]
          Logging.LevelWarn -> ["-v1"]
          Logging.LevelError -> ["-v0"]
      , args0
      ]
