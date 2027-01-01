{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE NoFieldSelectors #-}

module Skelly.Core.CompilerEnv (
  CompilerEnv (..),
  load,

  -- * Service
  Service (..),
) where

import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Records (HasField (..))
import Skelly.Core.Service (IsService (..))
import Skelly.Core.Types.PackageId (PackageId (..), PackageName)
import Skelly.Core.Types.PackageId qualified as PackageId
import Skelly.Core.Types.Version (Version, makeVersion, parseVersion, renderVersion)
import Skelly.Core.Utils.Process qualified as Process
import System.Directory (canonicalizePath, doesFileExist, findExecutables)
import System.FilePath (takeDirectory, (</>))
import System.IO.Unsafe (unsafeInterleaveIO)
import UnliftIO.Exception (Exception (..), throwIO, tryAny)

data CompilerEnv = CompilerEnv
  { ghcPath :: FilePath
  , ghcVersion :: Version
  , ghcPkgPath :: FilePath
  , ghcPkgList :: Map PackageName Version
  , pseudoPackages :: Set PackageName
  }

instance HasField "ghcPkgListIds" CompilerEnv [PackageId] where
  getField compilerEnv =
    map (\(name, version) -> PackageId{..}) $
      Map.toList compilerEnv.ghcPkgList

-- | Load the environment for the given version of GHC.
load :: Version -> IO CompilerEnv
load ghcVersion = do
  ghcPath <- findGhc
  ghcPkgPath <- findGhcPkg ghcPath
  ghcPkgList <- loadGhcPkgList ghcPkgPath
  pure
    CompilerEnv
      { ghcPath
      , ghcVersion
      , ghcPkgPath
      , ghcPkgList
      , pseudoPackages
      }
 where
  findGhc = do
    exes <-
      fmap concat . mapM findExecutables $
        [ "ghc-" <> (Text.unpack . renderVersion) ghcVersion
        , "ghc"
        ]

    let isMatch exe =
          readLines exe ["--version"] >>= \case
            [line] -> do
              let versionStr = Text.takeWhileEnd (/= ' ') line
              pure $ parseVersion versionStr == Just ghcVersion
            _ -> do
              pure False

    findM isMatch exes >>= \case
      Just exe -> canonicalizePath exe
      Nothing -> throwIO $ ExecutableNotFound ("ghc-" <> renderVersion ghcVersion)

  findGhcPkg ghc = do
    let ghcPkg = takeDirectory ghc </> "ghc-pkg"
    ghcPkgExists <- doesFileExist ghcPkg
    unless ghcPkgExists $ throwIO $ ExecutableNotFound (Text.pack ghcPkg)
    pure ghcPkg

  loadGhcPkgList ghcPkg = do
    pkgs <- map Text.strip . drop 1 <$> readLines ghcPkg ["list"]
    pure . Map.fromList $
      [ (pkgId.name, pkgId.version)
      | Just pkgId <- map PackageId.parse pkgs
      ]

  -- Packages shipped with ghc-pkg but aren't on Hackage
  pseudoPackages =
    Set.fromList . concat $
      [ ["rts"]
      , if ghcVersion >= makeVersion [9, 4] then ["system-cxx-std-lib"] else []
      ]

  readLines cmd args =
    tryAny (Process.run . Process.withStdout $ Process.new cmd args) >>= \case
      Left _ -> pure []
      Right ((), s) -> pure $ Text.lines s

  findM f = \case
    [] -> pure Nothing
    x : xs -> do
      cond <- f x
      if cond
        then pure $ Just x
        else findM f xs

data ExecutableNotFound = ExecutableNotFound Text
  deriving (Show)

instance Exception ExecutableNotFound where
  displayException (ExecutableNotFound name) =
    "Could not find executable: " <> Text.unpack name

{----- Service -----}

newtype Service = Service CompilerEnv

instance IsService opts Service where
  initService = do
    env <- liftIO . unsafeInterleaveIO $ load ghcVersion
    pure (Service env)
   where
    -- TODO: get from environment, validate against toolchain range in hspackage.kdl
    ghcVersion = makeVersion [9, 12, 4]
