{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Skelly.Core.Error (
  SkellyError (..),
  SomeHackageError (..),
  renderSkellyError,

  -- * Internal errors
  SkellyInternalError (..),
  internalError,
) where

import Control.Exception (Exception (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Skelly.Core.Types.PackageId (
  PackageId,
  PackageName,
 )
import Skelly.Core.Types.PackageId qualified as PackageId
import Skelly.Core.Types.Version (
  Version,
  VersionRange,
  renderVersion,
  renderVersionRange,
 )
import UnliftIO.Exception (impureThrow)

data SkellyError
  = NoConfig FilePath [FilePath]
  | InvalidConfig FilePath Text
  | ExecutableNotFound Text
  | SomeHackageError SomeHackageError
  | UnknownPackage PackageName
  | PackageIdNotFound PackageId
  | NoValidVersions PackageName [Version] VersionRange
  | BadCabalFile PackageId Text
  | DependencyResolutionFailure Text
  | UnsatisfiableVersionRange PackageName VersionRange
  | InvalidLockFile Text
  deriving (Show, Eq)

instance Exception SkellyError where
  displayException = Text.unpack . renderSkellyError

data SomeHackageError = forall e. (Exception e) => MkSomeHackageError e

instance Show SomeHackageError where
  show (MkSomeHackageError e) = show e
instance Eq SomeHackageError where
  -- hacky, but good enough
  MkSomeHackageError e1 == MkSomeHackageError e2 = show e1 == show e2

renderSkellyError :: SkellyError -> Text
renderSkellyError = \case
  NoConfig configName locs ->
    Text.unlines $
      ("Could not find " <> Text.pack configName <> " in any of the following locations:")
        : ["  - " <> Text.pack loc | loc <- locs]
  InvalidConfig fp msg ->
    Text.unlines
      [ "Invalid config: " <> Text.pack fp
      , msg
      ]
  ExecutableNotFound exe ->
    "Could not find executable: " <> exe
  SomeHackageError (MkSomeHackageError e) ->
    "Got a Hackage error: " <> Text.pack (displayException e)
  UnknownPackage package ->
    "Unknown package: " <> package
  PackageIdNotFound packageId ->
    "Package not found: " <> PackageId.toText packageId
  NoValidVersions package availableVersions versionRange ->
    Text.unlines
      [ "Package " <> package <> " has no versions in the range " <> renderVersionRange versionRange <> ":"
      , "Available versions: " <> Text.intercalate ", " (map renderVersion availableVersions)
      ]
  BadCabalFile packageId msg ->
    Text.unlines
      [ "Could not parse cabal file for " <> PackageId.toText packageId <> ":"
      , msg
      ]
  DependencyResolutionFailure msg -> "Failed to resolve dependencies:\n" <> msg
  UnsatisfiableVersionRange package range ->
    "Unsatisfiable version range for package " <> package <> ": " <> renderVersionRange range
  InvalidLockFile msg ->
    Text.unlines
      [ "Failed to parse lock file: " <> msg
      , ""
      , "Invalid lock file. Either revert it to a known good state or delete it to generate afresh."
      ]

data SkellyInternalError = SkellyInternalError Text
  deriving (Show)

instance Exception SkellyInternalError where
  displayException (SkellyInternalError msg) =
    Text.unpack . Text.unlines $
      [ Text.replicate 80 "*"
      , "An internal error occurred. Please report this at https://github.com/brandonchinn178/skeletest."
      , msg
      ]

internalError :: Text -> a
internalError = impureThrow . SkellyInternalError
