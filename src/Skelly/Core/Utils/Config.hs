{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}

module Skelly.Core.Utils.Config (
  findConfig,
  loadFromFile,
  InvalidConfig (..),
  MissingConfig (..),
) where

import Data.Text (Text)
import Data.Text qualified as Text
import KDL qualified
import Skelly.Core.Logging qualified as Logging
import System.FilePath (takeDirectory, (</>))
import UnliftIO.Directory (doesFileExist, getCurrentDirectory)
import UnliftIO.Exception (Exception (..), throwIO)

data InvalidConfig = InvalidConfig FilePath Text
  deriving (Show)
instance Exception InvalidConfig where
  displayException (InvalidConfig fp msg) =
    unlines
      [ "Invalid config: " <> fp
      , Text.unpack msg
      ]

data MissingConfig = MissingConfig FilePath [FilePath]
  deriving (Show)
instance Exception MissingConfig where
  displayException (MissingConfig name locs) =
    unlines $
      ("Could not find " <> name <> " in any of the following locations:")
        : ["  - " <> loc | loc <- locs]

findConfig :: FilePath -> IO FilePath
findConfig configName = do
  paths <- getConfigPaths <$> getCurrentDirectory
  findM doesFileExist paths >>= \case
    Nothing -> throwIO $ MissingConfig configName paths
    Just fp -> do
      Logging.debug . Text.pack $ "Found " <> configName <> " at: " <> fp
      pure fp
 where
  getConfigPaths dir =
    let parent = takeDirectory dir
        parents = if parent == dir then [] else getConfigPaths parent
     in (dir </> configName) : parents

  findM f = \case
    [] -> pure Nothing
    x : xs -> do
      res <- f x
      if res then pure (Just x) else findM f xs

loadFromFile :: (FilePath -> KDL.DocumentDecoder a) -> FilePath -> IO a
loadFromFile decoder path =
  KDL.decodeFileWith (decoder rootDir) path
    >>= either (throwIO . InvalidConfig path . KDL.renderDecodeError) pure
 where
  rootDir = takeDirectory path
