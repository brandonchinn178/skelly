{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}

module Skelly.CLI.CommandAdd (commandAdd) where

import Data.Set qualified as Set
import Data.Text qualified as Text
import KDL qualified
import Options.Applicative qualified as Opt
import Skelly.CLI.Command
import Skelly.CLI.CommandBase
import Skelly.Core.CompilerEnv qualified as CompilerEnv
import Skelly.Core.Error (SkellyError (..))
import Skelly.Core.Logging qualified as Logging
import Skelly.Core.PackageConfig qualified as PackageConfig
import Skelly.Core.PackageIndex qualified as PackageIndex
import Skelly.Core.Service (IsService (..), loadService)
import Skelly.Core.Solver qualified as Solver
import Skelly.Core.Types.PackageId (PackageName)
import Skelly.Core.Types.Version (
  Version,
  VersionOp (..),
  VersionRange (..),
  parseVersionRange,
  renderVersionRange,
 )
import Skelly.Core.Utils.KDL qualified as KDL
import UnliftIO.Exception (throwIO)

commandAdd :: CommandSpec '[BaseOptions]
commandAdd =
  CommandSpec
    { cmdName = "add"
    , cmdDesc = "Add dependencies to hspackage.kdl"
    , cmdImpl = run
    , cmdOptions =
        pure Options
          <*> depsParser
    }
 where
  depsParser =
    Opt.many . Opt.argument parseDepArg . mconcat $
      [ Opt.metavar "DEP"
      , Opt.help "A dependency, optionally in the form of 'name@versionRange'"
      ]

  parseDepArg = do
    arg <- Opt.str
    case Text.splitOn "@" arg of
      [name] -> pure (name, Nothing)
      [name, rangeStr] ->
        case parseVersionRange rangeStr of
          Just range -> pure (name, Just range)
          Nothing -> Opt.readerError $ Text.unpack $ "Range specified with invalid format: " <> rangeStr
      _ -> Opt.readerError $ Text.unpack $ "Dependency specified with invalid format: " <> arg

instance
  ( IsService opts Logging.Service
  , IsService opts PackageIndex.Service
  ) =>
  IsService opts Service
  where
  initService = do
    loggingService <- loadService
    packageIndexService <- loadService
    CompilerEnv.Service compilerEnv <- loadService
    pure
      Service
        { loggingService
        , modifyRawConfig = PackageConfig.modify loggingService
        , getPreferredVersion = \pkgName ->
            PackageIndex.withCursor packageIndexService $ \cursor -> do
              PackageIndex.PackageVersionInfo{..} <- PackageIndex.getPackageVersionInfo cursor pkgName
              case Solver.pickVersion compilerEnv pkgName (Solver.toVersionSet preferredVersionRange) availableVersions of
                Just v -> pure v
                Nothing -> throwIO $ NoValidVersions pkgName (Set.toList availableVersions) preferredVersionRange
        }

{----- Execution -----}

data Service = Service
  { loggingService :: Logging.Service
  , modifyRawConfig :: (KDL.Document -> KDL.Document) -> IO ()
  , getPreferredVersion :: PackageName -> IO Version
  }

-- TODO: specify which lib/bin/test to add dep to
data Options = Options
  { dependencies :: [(PackageName, Maybe VersionRange)]
  }
  deriving (Show)

run :: Service -> Options -> IO ()
run service opts = do
  deps <- mapM resolveRange opts.dependencies
  service.modifyRawConfig $ \doc -> foldl' addDependency doc deps
 where
  Service{loggingService} = service

  -- If a range isn't specified, default to "^X.Y.Z", where "X.Y.Z" is the
  -- most recent version on Hackage currently.
  resolveRange (dep, mRange) = do
    range <-
      case mRange of
        Just range -> pure range
        -- TODO: ensure version is compatible with other bounds
        -- TODO: if package already in deps, update the version
        Nothing -> VersionWithOp VERSION_PVP_MAJOR <$> service.getPreferredVersion dep
    loggingService.debug $
      "Adding dependency: " <> dep <> " => " <> renderVersionRange range
    pure (dep, range)

addDependency :: KDL.Document -> (PackageName, VersionRange) -> KDL.Document
addDependency doc (name, versionRange) =
  doc.modifyNodesMatching
    ("package" KDL.> "dependencies" KDL.> KDL.element name)
    $ \node ->
      node
        { KDL.entries =
            [ KDL.Entry
                { name = Nothing
                , value =
                    KDL.Value
                      { ann = Nothing
                      , data_ = KDL.String $ renderVersionRange versionRange
                      , ext = KDL.def
                      }
                , ext = KDL.def
                }
            ]
        }
