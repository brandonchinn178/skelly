{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE NoFieldSelectors #-}

module Skelly.Core.Utils.Path (
  -- * catchDNE
  catchDNE,

  -- * listDirectoryRecur
  listDirectoryRecur,
  ListDirectoryRecurOptions (..),
) where

import Control.Monad (guard)
import Skelly.Core.Utils.Default (DefaultOptions (..))
import System.Directory (
  doesDirectoryExist,
  listDirectory,
  pathIsSymbolicLink,
 )
import System.FilePath ((</>))
import System.IO.Error (isDoesNotExistError)
import UnliftIO.Exception (catchJust)

{----- catchDNE -----}

catchDNE :: IO a -> IO (Maybe a)
catchDNE m = (Just <$> m) `catchDNE'` (\_ -> pure Nothing)
 where
  catchDNE' = catchJust $ \e -> guard (isDoesNotExistError e) >> Just e

{----- listDirectoryRecur -----}

data ListDirectoryRecurOptions = ListDirectoryRecurOptions
  { followSymlinks :: Bool
  , excludeDirs :: [FilePath]
  }

instance DefaultOptions ListDirectoryRecurOptions where
  defaultOpts =
    ListDirectoryRecurOptions
      { followSymlinks = False
      , excludeDirs = []
      }

listDirectoryRecur :: ListDirectoryRecurOptions -> FilePath -> IO [FilePath]
listDirectoryRecur opts = go
 where
  go dir = do
    entries <- listDirectory dir
    flip concatMapM entries $ \entryName -> do
      let entryPath = dir </> entryName
      shouldRecurse <-
        doesDirectoryExist entryPath
          <&&> (pure opts.followSymlinks <||> (not <$> pathIsSymbolicLink entryPath))
          <&&> pure (entryName `notElem` opts.excludeDirs)
      if shouldRecurse
        then map (entryName </>) <$> go entryPath
        else pure [entryName]

  concatMapM :: (Monad m) => (a -> m [b]) -> [a] -> m [b]
  concatMapM f = fmap concat . mapM f

  (<&&>) :: (Monad m) => m Bool -> m Bool -> m Bool
  m1 <&&> m2 = do
    b <- m1
    if b then m2 else pure False

  (<||>) :: (Monad m) => m Bool -> m Bool -> m Bool
  m1 <||> m2 = do
    b <- m1
    if b then pure True else m2
