{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns #-}

module Skelly.Core.Error (
  -- * Internal errors
  SkellyInternalError (..),
  internalError,

  -- * Exc helper
  pattern Exc,
) where

import Control.Exception (Exception (..), SomeException)
import Data.Text (Text)
import Data.Text qualified as Text
import UnliftIO.Exception (impureThrow)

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

pattern Exc :: (Exception e) => e -> SomeException
pattern Exc e <- (fromException -> Just e)
  where
    Exc e = toException e
