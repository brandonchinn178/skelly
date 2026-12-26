{-# LANGUAGE OverloadedStrings #-}

module Skelly.Core.Utils.ModuleName (
  ModuleName (..),
  parseFromText,
  parseFromComponents,
  parseFromPath,
  toText,
  toPath,
  mainModule,
  findIn,
) where

import Control.Monad (guard)
import Data.Char (isDigit, isLower, isUpper)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Records (HasField (..))
import Skelly.Core.Utils.Path (catchDNE)
import System.Directory (doesFileExist, listDirectory)
import System.FilePath (
  addExtension,
  replaceFileName,
  splitDirectories,
  splitExtensions,
  takeBaseName,
  takeDirectory,
  (</>),
 )

newtype ModuleName = UnsafeModuleName Text
  deriving (Show, Eq, Ord)

instance HasField "components" ModuleName [Text] where
  getField (UnsafeModuleName name) = Text.splitOn "." name

parseFromText :: Text -> Maybe ModuleName
parseFromText name = do
  mapM_ parseModuleComponent $ Text.splitOn "." name
  Just $ UnsafeModuleName name

parseFromComponents :: [Text] -> Maybe ModuleName
parseFromComponents components = do
  mapM_ parseModuleComponent components
  pure $ UnsafeModuleName $ Text.intercalate "." components

parseFromPath :: FilePath -> Maybe ModuleName
parseFromPath path = do
  let (stem, exts) = splitExtensions path
  guard $ exts == ".hs"
  parseFromComponents . map Text.pack . splitDirectories $ stem

parseModuleComponent :: Text -> Maybe Text
parseModuleComponent s = do
  (c, cs) <- Text.uncons s
  guard $ isUpper c
  guard $ Text.all (\x -> any ($ x) [isLower, isUpper, isDigit, (== '\'')]) cs
  pure s

toText :: ModuleName -> Text
toText (UnsafeModuleName name) = name

toPath :: ModuleName -> FilePath
toPath (UnsafeModuleName name) =
  (`addExtension` "hs") $
    Text.unpack (Text.replace "." "/" name)

mainModule :: ModuleName
mainModule = UnsafeModuleName "Main"

findIn :: [FilePath] -> ModuleName -> IO (Maybe FilePath)
findIn srcDirs modName = firstJustM findIn' srcDirs
 where
  findIn' srcDir = do
    let modPath = srcDir </> toPath modName
    firstJustM ($ modPath) [findHs, findAnyExt]
  findHs modPath = do
    exists <- doesFileExist modPath
    if exists then pure (Just modPath) else pure Nothing
  findAnyExt modPath = do
    entries <- fmap (fromMaybe []) . catchDNE $ listDirectory (takeDirectory modPath)
    files <- filterM doesFileExist entries
    pure . listToMaybe $
      [ replaceFileName modPath f
      | f <- files
      , takeBaseName f == takeBaseName modPath
      ]

  firstJustM :: (a -> IO (Maybe b)) -> [a] -> IO (Maybe b)
  firstJustM f = \case
    [] -> pure Nothing
    x : xs -> f x >>= maybe (firstJustM f xs) (pure . Just)

  filterM f = \case
    [] -> pure []
    x : xs -> do
      p <- f x
      (if p then (x :) else id) <$> filterM f xs
