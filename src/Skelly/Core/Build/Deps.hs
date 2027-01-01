{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE NoFieldSelectors #-}

module Skelly.Core.Build.Deps (
  DepInfo (..),
  downloadDeps,
) where

import Control.Monad (forM_, unless, (>=>))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import GHC.Records (HasField)
import Skelly.Core.Logging qualified as Logging
import Skelly.Core.Output qualified as Output
import Skelly.Core.PackageIndex qualified as PackageIndex
import Skelly.Core.Paths qualified as Paths
import Skelly.Core.Types.PackageId (PackageId)
import Skelly.Core.Types.PackageId qualified as PackageId
import Skelly.Core.Utils.Cabal qualified as Cabal
import Skelly.Core.Utils.ModuleName qualified as ModuleName
import Skelly.Core.Utils.Path (catchDNE)
import Skelly.Core.Utils.Process qualified as Process
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, findExecutable, renameDirectory)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import UnliftIO.Async (pooledForConcurrentlyN, pooledForConcurrentlyN_)
import UnliftIO.Exception (Exception (..), throwIO)
import UnliftIO.Temporary (withSystemTempDirectory)

data DepInfo = DepInfo
  { srcDirs :: [FilePath]
  , includeDirs :: [FilePath]
  }

downloadDeps ::
  ( HasField "pkgIndex" service PackageIndex.Service
  , HasField "output" service Output.OutputFunc
  ) =>
  service ->
  [PackageId] ->
  IO [DepInfo]
downloadDeps service pkgIds = do
  PackageIndex.withPackageIndex service.pkgIndex $ \index ->
    PackageIndex.withIndexCursor index $ \cursor ->
      pooledForConcurrentlyN 10 pkgIds $ \pkgId -> do
        pkgInfo <- PackageIndex.getPackageInfo cursor [] pkgId
        let preprocessOpts =
              PreprocessOptions
                { defaultExtensions = pkgInfo.defaultExtensions
                }

        -- TODO: include hash of package id + PreprocessOptions (e.g. CPP options)
        let pkgIdStr = Text.unpack $ PackageId.toText pkgId
        let dest = Paths.skellyCacheDir </> "packages" </> pkgIdStr
        let depInfo =
              DepInfo
                { srcDirs = map (dest </>) pkgInfo.srcDirs
                , includeDirs = map (dest </>) pkgInfo.includeDirs
                }

        exists <- doesDirectoryExist dest
        unless exists $ do
          withSystemTempDirectory ("downloadDeps-" <> pkgIdStr) $ \tmpdir -> do
            -- TODO: concurrent-output
            service.output $ "Downloading: " <> PackageId.toText pkgId
            PackageIndex.downloadPackage index pkgId tmpdir
            let tmpPkgDir = tmpdir </> pkgIdStr
            let tmpSrcDirs = map (tmpPkgDir </>) pkgInfo.srcDirs

            -- Run custom setup steps
            case pkgInfo.buildType of
              Cabal.Configure -> runConfigure pkgId tmpPkgDir
              _ -> pure ()

            -- Pre-process files
            Logging.info $ "Pre-processing files for " <> PackageId.toText pkgId
            pooledForConcurrentlyN_ 10 pkgInfo.modules $ \modl -> do
              mPath <- ModuleName.findIn tmpSrcDirs modl
              forM_ mPath $ \path ->
                Text.readFile path
                  >>= preprocessFile preprocessOpts
                  >>= Text.writeFile path

            -- Move to dest only after success
            createDirectoryIfMissing True (takeDirectory dest)
            renameDirectory tmpPkgDir dest
            Logging.info $ PackageId.toText pkgId <> " successfully initialized"

        pure depInfo

{----- runConfigure -----}

runConfigure :: PackageId -> FilePath -> IO ()
runConfigure pkgId dir = do
  Logging.info $ "Running configure step for " <> PackageId.toText pkgId
  sh <-
    findExecutable "sh"
      >>= maybe (throwIO $ ConfigureError pkgId "Could not find sh executable") pure

  (((), stderr), code) <-
    Process.run
      . Process.withExitCode
      . Process.withStderr
      . Process.onStdoutLines (Logging.debug . toLogLine)
      . Process.setCwd dir
      $ Process.new sh ["./configure"]
  mapM_ (logErr code . toLogLine) (Text.lines stderr)
  case code of
    ExitSuccess -> pure ()
    ExitFailure _ -> throwIO $ ConfigureError pkgId "Configure script failed. See logs for details."

  catchDNE (Cabal.parseHookedBuildInfo (dir </> pkgNameStr <> ".buildinfo")) >>= \case
    Just info -> Cabal.mergeHookedBuildInfo pkgId (dir </> pkgNameStr <> ".cabal") info
    Nothing -> pure ()
 where
  pkgNameStr = Text.unpack pkgId.name
  toLogLine line = "[configure:" <> PackageId.toText pkgId <> "] " <> line
  logErr = \case
    ExitSuccess -> Logging.debug
    ExitFailure _ -> Logging.error

data ConfigureError = ConfigureError PackageId Text
  deriving (Show)
instance Exception ConfigureError where
  displayException (ConfigureError pkgId msg) =
    Text.unpack . Text.unlines $
      [ "Error when running the Configure build for: " <> PackageId.toText pkgId
      , msg
      ]

{----- preprocessFile -----}

data PreprocessOptions = PreprocessOptions
  { defaultExtensions :: [Text]
  }

preprocessFile :: PreprocessOptions -> Text -> IO Text
preprocessFile opts =
  addHeader
    >=> resolveCpp
 where
  addHeader src
    | null opts.defaultExtensions = pure src
    | otherwise =
        pure $
          let pragma = "{-# LANGUAGE " <> Text.intercalate "," opts.defaultExtensions <> " #-}"
           in pragma <> "\n" <> src

  -- TODO: run cpphs with cpp-options from .cabal file
  resolveCpp = pure
