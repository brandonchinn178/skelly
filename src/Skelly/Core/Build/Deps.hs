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
import Skelly.Core.Output qualified as Output
import Skelly.Core.PackageIndex qualified as PackageIndex
import Skelly.Core.Paths qualified as Paths
import Skelly.Core.Types.PackageId (PackageId)
import Skelly.Core.Types.PackageId qualified as PackageId
import Skelly.Core.Utils.ModuleName qualified as ModuleName
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, renameDirectory)
import System.FilePath (takeDirectory, (</>))
import UnliftIO.Async (pooledForConcurrently, pooledForConcurrently_)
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
      -- TODO: don't download built-in packages like base, text, etc. use already precompiled versions
      -- download package files
      pooledForConcurrently pkgIds $ \pkgId -> do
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

            let tmpSrcDirs = map ((tmpdir </> pkgIdStr) </>) pkgInfo.srcDirs

            -- preprocess files
            pooledForConcurrently_ pkgInfo.modules $ \modl -> do
              mPath <- ModuleName.findIn tmpSrcDirs modl
              forM_ mPath $ \path ->
                Text.readFile path
                  >>= preprocessFile preprocessOpts
                  >>= Text.writeFile path

            -- Move to dest only after success
            createDirectoryIfMissing True (takeDirectory dest)
            renameDirectory (tmpdir </> pkgIdStr) dest

        pure depInfo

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
