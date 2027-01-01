{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}

module Skelly.Core.PackageIndex.Interface (
  -- * Service
  Service (..),
  PackageIndex (..),
  PackageIndexCursor (..),
  PackageInfo (..),
  PackageVersionInfo (..),

  -- * Methods
  withCursor,
  getPackageVersionInfo,
  getPackageInfo,
) where

import Data.Set (Set)
import Data.Text qualified as Text
import Skelly.Core.Types.PackageId (PackageId, PackageName)
import Skelly.Core.Types.PackageId qualified as PackageId
import Skelly.Core.Types.Version (Version, VersionRange)
import Skelly.Core.Utils.Cabal (FlagAssignment, PackageInfo (..))
import UnliftIO.Exception (Exception (..), throwIO)

data Service = Service
  { withPackageIndex :: forall a. (PackageIndex -> IO a) -> IO a
  }

data PackageIndex = PackageIndex
  { withIndexCursor :: forall a. (PackageIndexCursor -> IO a) -> IO a
  , updateMetadata :: IO ()
  , downloadPackage :: PackageId -> FilePath -> IO ()
  -- ^ Download the given package to the given directory
  --
  -- e.g. The following call creates the following directory tree:
  --
  -- >>> downloadPackageTo service (PackageId "foo" "0.0.0") "/tmp/packages/"
  --
  -- @
  -- /tmp/packages/
  -- `-- foo-0.0.0.tar.gz
  -- `-- foo-0.0.0/
  --     `-- foo.cabal
  --     `-- Foo.hs
  -- @
  }

data PackageIndexCursor = PackageIndexCursor
  { lookupPackageVersionInfo :: PackageName -> IO (Maybe PackageVersionInfo)
  , lookupPackageInfo :: FlagAssignment -> PackageId -> IO (Maybe PackageInfo)
  }

data PackageVersionInfo = PackageVersionInfo
  { availableVersions :: Set Version
  , preferredVersionRange :: VersionRange
  }

withCursor :: Service -> (PackageIndexCursor -> IO a) -> IO a
withCursor service f = withPackageIndex service $ \index -> withIndexCursor index f

getPackageVersionInfo :: PackageIndexCursor -> PackageName -> IO PackageVersionInfo
getPackageVersionInfo PackageIndexCursor{..} package =
  lookupPackageVersionInfo package >>= maybe (throwIO $ UnknownPackage package) pure

getPackageInfo :: PackageIndexCursor -> FlagAssignment -> PackageId -> IO PackageInfo
getPackageInfo PackageIndexCursor{..} flags packageId =
  lookupPackageInfo flags packageId >>= maybe (throwIO $ PackageIdNotFound packageId) pure

data UnknownPackage = UnknownPackage PackageName
  deriving (Show)
instance Exception UnknownPackage where
  displayException (UnknownPackage name) = "Unknown package: " <> Text.unpack name

data PackageIdNotFound = PackageIdNotFound PackageId
  deriving (Show)
instance Exception PackageIdNotFound where
  displayException (PackageIdNotFound packageId) =
    Text.unpack $
      "Package not found: " <> PackageId.toText packageId
