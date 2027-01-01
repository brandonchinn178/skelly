{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE NoFieldSelectors #-}

module Skelly.Core.Lock.LockFile (
  LockFile (..),
  LockFilePackageInfo (..),
  LockFileDepInfo (..),
  getPath,
  read,
  write,

  -- * Low-level API
  decode,
  encode,
) where

import Control.Monad (guard, (>=>))
import Crypto.Hash (Digest, SHA256)
import Crypto.Hash qualified as Crypto
import Data.Aeson ((.:))
import Data.Aeson qualified as Aeson
import Data.Bifunctor (first)
import Data.ByteString.Base16 qualified as Base16
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Text.IO qualified as Text
import Data.Text.Lazy qualified as TextL
import Data.Text.Lazy.Encoding qualified as TextL
import GHC.Records (HasField (..))
import Skelly.Core.Paths qualified as Paths
import Skelly.Core.Types.PackageId (PackageId (..), PackageName)
import Skelly.Core.Types.Version (Version, VersionRange)
import System.FilePath ((</>))
import UnliftIO.Directory (getCurrentDirectory)
import UnliftIO.Exception (Exception (..), throwIO)
import Prelude hiding (read)

data LockFile = LockFile
  { ghcVersion :: Version
  , packages :: Map PackageName LockFilePackageInfo
  -- ^ The packages in the workspace and their dependencies
  , dependencies :: Map PackageName LockFileDepInfo
  -- ^ The resolved information of all transitive dependencies
  }
  deriving (Show, Eq)

data LockFilePackageInfo = LockFilePackageInfo
  { deps :: Map PackageName VersionRange
  }
  deriving (Show, Eq)

data LockFileDepInfo = LockFileDepInfo
  { version :: Version
  , integrity :: Digest SHA256
  , deps :: Map PackageName VersionRange
  }
  deriving (Show, Eq)

data LockFileVersion
  = LOCK_FILE_VERSION_0
  deriving (Show, Eq, Enum, Bounded)

instance Aeson.FromJSON LockFileVersion where
  parseJSON v = do
    x <- Aeson.parseJSON v
    guard $ 0 <= x && x <= fromEnum (maxBound :: LockFileVersion)
    pure $ toEnum x

instance Aeson.ToJSON LockFileVersion where
  toJSON = Aeson.toJSON . fromEnum

instance Aeson.FromJSON LockFile where
  parseJSON = Aeson.withObject "LockFile" $ \o -> do
    o .: "version" >>= \case
      LOCK_FILE_VERSION_0 -> do
        ghcVersion <- o .: "ghc-version"
        packages <- o .: "packages"
        dependencies <- o .: "dependencies"
        pure LockFile{..}

instance Aeson.FromJSON LockFilePackageInfo where
  parseJSON = Aeson.withObject "LockFilePackageInfo" $ \o -> do
    deps <- o .: "dependencies"
    pure LockFilePackageInfo{..}

instance Aeson.FromJSON LockFileDepInfo where
  parseJSON = Aeson.withObject "LockFileDepInfo" $ \o -> do
    version <- o .: "version"
    integrityRaw <- o .: "integrity"
    integrity <-
      maybe (fail $ "Failed to parse integrity: " <> show integrityRaw) pure $
        decodeDigest integrityRaw
    deps <- o .: "dependencies"
    pure LockFileDepInfo{..}

instance HasField "allDeps" LockFile [PackageId] where
  getField lockFile =
    [ PackageId{name = dep, version = info.version}
    | (dep, info) <- Map.toList lockFile.dependencies
    ]

getPath :: IO FilePath
getPath = do
  -- TODO: get directory of hsproject.kdl
  projectDir <- getCurrentDirectory
  pure $ projectDir </> Paths.skellyLockFile

data InvalidLockFile = InvalidLockFile FilePath Text
  deriving (Show)
instance Exception InvalidLockFile where
  displayException (InvalidLockFile fp msg) =
    unlines
      [ "Failed to parse lock file at: " <> fp
      , Text.unpack msg
      , ""
      , "Invalid lock file. Either revert it to a known good state or delete it to generate afresh."
      ]

read :: FilePath -> IO LockFile
read fp = do
  lockFileContent <- Text.readFile fp
  either (throwIO . InvalidLockFile fp) pure $ decode lockFileContent

write :: FilePath -> LockFile -> IO ()
write fp lockFile = Text.writeFile fp $ encode lockFile <> "\n"

-- TODO: resolve merge conflicts
decode :: Text -> Either Text LockFile
decode = first Text.pack . Aeson.eitherDecode . TextL.encodeUtf8 . TextL.fromStrict

-- | Encode lock file as a JSON string.
--
-- Manually rendering it ourselves to ensure we have control over the formatting
-- (Aeson doesn't guarantee ordering of keys)
encode :: LockFile -> Text
encode LockFile{..} =
  render 0 $
    JsonObject
      [ ("version", encodeJson LOCK_FILE_VERSION_0)
      , ("ghc-version", encodeJson ghcVersion)
      , ("packages", encodeMap encodeLockFilePackageInfo packages)
      , ("dependencies", encodeMap encodeLockFileDepInfo dependencies)
      ]
 where
  encodeJson :: (Aeson.ToJSON a) => a -> Json
  encodeJson = JsonRaw . TextL.toStrict . TextL.decodeUtf8 . Aeson.encode

  encodeMap encodeVal m = JsonObject [(k, encodeVal v) | (k, v) <- Map.toAscList m]
  encodeLockFilePackageInfo LockFilePackageInfo{..} =
    JsonObject
      [ ("dependencies", encodeMap encodeJson deps)
      ]
  encodeLockFileDepInfo LockFileDepInfo{..} =
    JsonObject
      [ ("version", encodeJson version)
      , ("integrity", encodeJson $ encodeDigest integrity)
      , ("dependencies", encodeMap encodeJson deps)
      ]

  indent lvl = Text.replicate (lvl * 4) " "
  render lvl = \case
    JsonObject kvs ->
      Text.concat
        [ "{"
        , Text.intercalate "," $
            [ "\n" <> indent (lvl + 1) <> "\"" <> k <> "\": " <> render (lvl + 1) v
            | (k, v) <- kvs
            ]
        , "\n" <> indent lvl <> "}"
        ]
    JsonRaw s -> s

data Json = JsonObject [(Text, Json)] | JsonRaw Text

{----- Serializing Digest -----}

encodeDigest :: Digest SHA256 -> Text
encodeDigest digest = "sha256=" <> (Text.pack . show) digest

decodeDigest :: Text -> Maybe (Digest SHA256)
decodeDigest = Text.stripPrefix "sha256=" >=> decodeBase16 >=> Crypto.digestFromByteString
 where
  decodeBase16 = eitherToMaybe . Base16.decode . Text.encodeUtf8
  eitherToMaybe = either (const Nothing) Just
