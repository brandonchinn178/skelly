{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE NoFieldSelectors #-}

module Skelly.Core.Build.Setup (
  SrcPaths (..),
  ExeSrcPaths (..),
  setupSrcDir,
) where

import Control.Monad (forM)
import Data.List (isPrefixOf)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Skelly.Core.PackageConfig (PackageConfig (..))
import Skelly.Core.Utils.Default (DefaultOptions (defaultOpts))
import Skelly.Core.Utils.Path (catchDNE, listDirectoryRecur)
import System.Directory (
  copyFile,
  createDirectoryIfMissing,
  doesFileExist,
  listDirectory,
 )
import System.FilePath (takeBaseName, takeDirectory, takeExtensions, (</>))

data SrcPaths = SrcPaths
  { libs :: Map Text [FilePath]
  , bins :: Map Text ExeSrcPaths
  , tests :: Map Text ExeSrcPaths
  }

data ExeSrcPaths = ExeSrcPaths
  { moduleFiles :: [FilePath]
  -- ^ Path to the source files for the component
  , mainFile :: FilePath
  -- ^ Path to the source file of the executable
  }

setupSrcDir :: FilePath -> PackageConfig -> IO SrcPaths
setupSrcDir destDir pkgConfig = do
  libs <- setupLibs destDir pkgConfig
  bins <- setupBins destDir pkgConfig
  tests <- pure mempty -- TODO
  pure SrcPaths{..}

setupLibs :: FilePath -> PackageConfig -> IO (Map Text [FilePath])
setupLibs destDir pkgConfig = do
  srcFiles <- concat <$> mapM getSrcs srcDirs

  destFiles <-
    forM srcFiles $ \(srcDir, path) -> do
      -- TODO: desugar _.hs files
      let dest = destDir </> path
      createDirectoryIfMissing True (takeDirectory dest)
      copyFile
        (pkgConfig.rootDir </> srcDir </> path)
        dest
      pure dest

  -- TODO: support sublibraries
  pure $ Map.singleton pkgConfig.name destFiles
 where
  srcDirs = ["src"] -- TODO: from PackageConfig
  getSrcs srcDir = do
    files <- listDirectoryRecur defaultOpts $ pkgConfig.rootDir </> srcDir
    pure . map (srcDir,) . filter isSrc $ files
  isSrc fp = takeExtensions fp == ".hs" && not (isAutoBin fp)
  isAutoBin fp = fp == "Main.hs" || "bin/" `isPrefixOf` fp

setupBins :: FilePath -> PackageConfig -> IO (Map Text ExeSrcPaths)
setupBins destDir pkgConfig = do
  binSrcs <- unionsM [autoDiscoveredBins, configuredBins]

  flip Map.traverseWithKey binSrcs $ \binName binPath -> do
    let modName = "Main_" <> binName
    let moduleFile = destDir </> Text.unpack (modName <> ".hs")
    let mainFile = destDir </> Text.unpack (binName <> ".hs")

    Text.readFile (pkgConfig.rootDir </> binPath)
      >>= processModule modName
      >>= Text.writeFile moduleFile

    Text.writeFile mainFile . Text.unlines $
      [ "{-# OPTIONS_GHC -w #-}"
      , "import qualified " <> modName
      , "main = " <> modName <> ".main"
      ]

    pure
      ExeSrcPaths
        { moduleFiles = [moduleFile]
        , mainFile
        }
 where
  srcDirs = ["src"] -- TODO: from PackageConfig
  autoDiscoveredBins =
    fmap Map.unions . forM srcDirs $ \srcDir -> do
      unionsM
        [ autoDiscoveredMain srcDir
        , autoDiscoveredBinDir srcDir
        ]
  autoDiscoveredMain srcDir = do
    let path = srcDir </> "Main.hs"
    exists <- doesFileExist path
    pure $ if exists then Map.singleton pkgConfig.name path else Map.empty
  autoDiscoveredBinDir srcDir = do
    let dir = srcDir </> "bin"
    files <- fmap (fromMaybe []) . catchDNE $ listDirectory dir
    pure . Map.fromList $
      [ (Text.pack $ takeBaseName f, f)
      | f <- files
      , takeExtensions f == ".hs"
      ]

  -- TODO: load bins with explicit main-module from PackageConfig
  configuredBins = pure mempty

  -- TODO: support main modules without explicit "module Main"
  processModule modName = pure . Text.replace "module Main" ("module " <> modName)

  unionsM = fmap Map.unions . sequence
