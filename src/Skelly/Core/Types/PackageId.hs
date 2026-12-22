{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE NoFieldSelectors #-}

module Skelly.Core.Types.PackageId (
  PackageName,
  PackageId (..),
  parse,
  toText,
) where

import Data.Text (Text)
import Data.Text qualified as Text
import Skelly.Core.Types.Version (Version, parseVersion, renderVersion)

type PackageName = Text

data PackageId = PackageId
  { name :: PackageName
  , version :: Version
  }
  deriving (Show, Eq, Ord)

parse :: Text -> Maybe PackageId
parse s = do
  let (pre, versionStr) = Text.breakOnEnd "-" s
  let name = Text.dropEnd 1 pre
  version <- parseVersion versionStr
  pure PackageId{..}

toText :: PackageId -> Text
toText PackageId{..} =
  Text.intercalate "-" $
    [ name
    , renderVersion version
    ]
