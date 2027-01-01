{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Skelly.Core.Error (
  -- * Internal errors
  SkellyInternalError (..),
  internalError,
) where

import Control.Exception (Exception (..))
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
