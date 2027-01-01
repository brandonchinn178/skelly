{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE NoFieldSelectors #-}

module Skelly.Core.Utils.Cabal (
  parsePreferredVersions,

  -- * Package info
  PackageInfo (..),
  FlagAssignment,
  BuildType (..),
  parseCabalFile,

  -- * .buildinfo files
  HookedBuildInfo,
  parseHookedBuildInfo,
  mergeHookedBuildInfo,

  -- * Package names
  Cabal.PackageIdentifier (..),
  Cabal.mkPackageName,
  fromPackageName,
  toPackageName,
  toPackageIdentifier,

  -- * Versions
  fromCabalVersion,
  toCabalVersion,
) where

import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as Lazy (ByteString)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe, maybeToList)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Version qualified as Version
import Distribution.Client.IndexUtils qualified as Cabal
import Distribution.Compiler qualified as Cabal
import Distribution.ModuleName qualified as Cabal
import Distribution.PackageDescription qualified as Cabal
import Distribution.PackageDescription.Configuration qualified as Cabal
import Distribution.PackageDescription.Parsec qualified as Cabal
import Distribution.PackageDescription.PrettyPrint qualified as Cabal
import Distribution.Parsec.Error qualified as Cabal
import Distribution.Pretty qualified as Cabal
import Distribution.System qualified as Cabal
import Distribution.Types.BuildType (BuildType (..))
import Distribution.Types.ComponentRequestedSpec qualified as Cabal
import Distribution.Types.Version qualified as Cabal
import Distribution.Types.VersionRange qualified as Cabal
import Distribution.Utils.Path qualified as Cabal
import Skelly.Core.Logging qualified as Logging
import Skelly.Core.Types.PackageId (PackageId (..))
import Skelly.Core.Types.PackageId qualified as PackageId
import Skelly.Core.Types.Version (
  Version,
  VersionOp (..),
  VersionRange (..),
  makeVersion,
 )
import Skelly.Core.Utils.ModuleName (ModuleName (..))
import System.FilePath (takeFileName)
import UnliftIO.Exception (Exception (..), fromEitherM, throwIO)

-- | Get the preferred versions for the given package
-- in the given 'preferred-versions' file.
parsePreferredVersions :: Text -> Lazy.ByteString -> Maybe VersionRange
parsePreferredVersions package =
  listToMaybe
    . mapMaybe go
    . Cabal.parsePreferredVersionsWarnings
 where
  go = \case
    Right (Cabal.Dependency pkg range _)
      | Cabal.unPackageName pkg == Text.unpack package ->
          Just $ fromCabalVersionRange range
    _ -> Nothing

{----- PackageInfo -----}

data PackageInfo = PackageInfo
  { srcDirs :: [FilePath]
  , includeDirs :: [FilePath]
  , modules :: [ModuleName]
  , dependencies :: Map Text VersionRange
  , buildType :: BuildType
  , defaultExtensions :: [Text]
  }
  deriving (Show)

type FlagAssignment = [(Text, Bool)]

parseCabalFile :: FlagAssignment -> PackageId -> ByteString -> Either BadCabalFile PackageInfo
parseCabalFile flags packageId input = do
  pd <- parseCabalFile' packageId input
  pkg <-
    case resolveConditions pd of
      Right (pkg, _) -> pure pkg
      Left _ ->
        -- TODO
        error $ "Could not resolve conditions: " ++ show pd
  let lib = fromMaybe Cabal.emptyLibrary (Cabal.library pkg)

  pure
    PackageInfo
      { srcDirs = map Cabal.getSymbolicPath lib.libBuildInfo.hsSourceDirs
      , includeDirs = map Cabal.getSymbolicPath lib.libBuildInfo.includeDirs
      , modules = map fromCabalModuleName lib.exposedModules
      , dependencies =
          Map.fromList
            [ (fromPackageName name, fromCabalVersionRange range)
            | Cabal.Dependency name range _ <- lib.libBuildInfo.targetBuildDepends
            ]
      , buildType = Cabal.buildType pkg
      , defaultExtensions =
          concat
            [ map (Text.pack . Cabal.prettyShow) lib.libBuildInfo.defaultExtensions
            , map (Text.pack . Cabal.prettyShow) $ maybeToList lib.libBuildInfo.defaultLanguage
            ]
      }
 where
  resolveConditions =
    Cabal.finalizePD
      flagAssignment
      Cabal.ComponentRequestedSpec
        { testsRequested = False
        , benchmarksRequested = False
        }
      (const True)
      platform
      compilerInfo
      []

  flagAssignment =
    Cabal.mkFlagAssignment
      [ (Cabal.mkFlagName (Text.unpack flag), enabled)
      | (flag, enabled) <- flags
      ]

  -- TODO: find all ConfVars in GenericPackageDescription, find all OS/Arch mentioned, return PackageInfo for each OS/Arch
  platform = Cabal.buildPlatform

  -- TODO: get actual GHC version from CompilerEnv
  compilerInfo =
    Cabal.CompilerInfo
      { compilerInfoId = Cabal.CompilerId Cabal.GHC (Cabal.mkVersion [9, 12, 4])
      , compilerInfoAbiTag = Cabal.NoAbiTag
      , compilerInfoCompat = Nothing
      , compilerInfoLanguages = Nothing
      , compilerInfoExtensions = Nothing
      }

parseCabalFile' :: PackageId -> ByteString -> Either BadCabalFile Cabal.GenericPackageDescription
parseCabalFile' pkgId input = do
  let (_warnings, result) = Cabal.runParseResult $ Cabal.parseGenericPackageDescription input
  first toError result
 where
  toError (_cabalVersion, errors) =
    BadCabalFile pkgId $
      Text.unlines . map renderPError . NonEmpty.toList $
        errors
  renderPError = Text.pack . Cabal.showPError (Text.unpack $ PackageId.toText pkgId)

data BadCabalFile = BadCabalFile PackageId Text
  deriving (Show)
instance Exception BadCabalFile where
  displayException (BadCabalFile pkgId msg) =
    Text.unpack . Text.unlines $
      [ "Could not parse cabal file for " <> PackageId.toText pkgId <> ":"
      , msg
      ]

{----- .buildinfo -----}

newtype HookedBuildInfo = HookedBuildInfo Cabal.HookedBuildInfo

parseHookedBuildInfo :: FilePath -> IO HookedBuildInfo
parseHookedBuildInfo fp = do
  input <- ByteString.readFile fp
  let (_warnings, result) = Cabal.runParseResult $ Cabal.parseHookedBuildInfo input
  case result of
    Left e -> do
      Logging.debug $ "Parse error for " <> Text.pack fp <> ": " <> Text.show e
      throwIO $ BadHookedBuildInfoFile fp (Text.decodeUtf8 input)
    Right info -> pure $ HookedBuildInfo info

mergeHookedBuildInfo :: PackageId -> FilePath -> HookedBuildInfo -> IO ()
mergeHookedBuildInfo pkgId cabalFile (HookedBuildInfo info) = do
  pd <- fromEitherM $ parseCabalFile' pkgId <$> ByteString.readFile cabalFile
  let pd' = splice info pd
  writeFile cabalFile (Cabal.showGenericPackageDescription pd')
 where
  splice (mLibInfo, exeInfos) pd =
    pd
      { Cabal.condLibrary = maybe id (\lib -> onRoot (addLibInfo lib)) mLibInfo <$> pd.condLibrary
      , Cabal.condExecutables =
          [ (exeName, maybe id (\bi -> onRoot (addExeInfo bi)) mExeInfo tree)
          | (exeName, tree) <- pd.condExecutables
          , let mExeInfo = lookup exeName exeInfos
          ]
      }
  onRoot f tree = tree{Cabal.condTreeData = f tree.condTreeData}
  addLibInfo i lib = lib{Cabal.libBuildInfo = lib.libBuildInfo <> i}
  addExeInfo i exe = exe{Cabal.buildInfo = exe.buildInfo <> i}

data BadHookedBuildInfoFile = BadHookedBuildInfoFile FilePath Text
  deriving (Show)
instance Exception BadHookedBuildInfoFile where
  displayException (BadHookedBuildInfoFile fp contents) =
    unlines
      [ "Could not parse " <> takeFileName fp <> ":"
      , Text.unpack contents
      ]

{----- Versions -----}

fromCabalVersion :: Cabal.Version -> Version
fromCabalVersion = makeVersion . Cabal.versionNumbers

toCabalVersion :: Version -> Cabal.Version
toCabalVersion = Cabal.mkVersion . Version.versionBranch

fromCabalVersionRange :: Cabal.VersionRange -> VersionRange
fromCabalVersionRange =
  Cabal.foldVersionRange
    AnyVersion
    (VersionWithOp VERSION_EQ . fromCabalVersion)
    (VersionWithOp VERSION_GT . fromCabalVersion)
    (VersionWithOp VERSION_LT . fromCabalVersion)
    VersionRangeOr
    VersionRangeAnd

{----- Names -----}

fromPackageName :: Cabal.PackageName -> Text
fromPackageName = Text.pack . Cabal.unPackageName

toPackageName :: Text -> Cabal.PackageName
toPackageName = Cabal.mkPackageName . Text.unpack

toPackageIdentifier :: PackageId -> Cabal.PackageIdentifier
toPackageIdentifier package =
  Cabal.PackageIdentifier
    { Cabal.pkgName = toPackageName package.name
    , Cabal.pkgVersion = toCabalVersion package.version
    }

fromCabalModuleName :: Cabal.ModuleName -> ModuleName
fromCabalModuleName = UnsafeModuleName . Text.intercalate "." . map Text.pack . Cabal.components
