{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Skelly.Core.Types.Version (
  -- * Version
  Version,
  makeVersion,
  parseVersion,
  renderVersion,

  -- * VersionRange
  VersionRange (..),
  VersionOp (..),
  parseVersionRange,
  renderVersionRange,
) where

import Control.Monad.Combinators.Expr qualified as Combinators
import Data.Aeson qualified as Aeson
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Version (Version, makeVersion)
import Data.Version qualified as Version
import KDL qualified
import Text.ParserCombinators.ReadP (ReadP, readP_to_S, (+++))
import Text.ParserCombinators.ReadP qualified as ReadP

runReadP :: ReadP a -> Text -> Maybe a
runReadP m = listToMaybe . mapMaybe getFullMatch . readP_to_S m . Text.unpack
 where
  getFullMatch = \case
    (a, "") -> Just a
    _ -> Nothing

parseVersion :: Text -> Maybe Version
parseVersion = runReadP Version.parseVersion

renderVersion :: Version -> Text
renderVersion = Text.pack . Version.showVersion

instance KDL.DecodeValue Version where
  valueDecoder = KDL.withDecoder KDL.text $ \s ->
    maybe (KDL.failM $ "Invalid version: " <> s) pure $
      parseVersion s

data VersionRange
  = AnyVersion
  | VersionWithOp VersionOp Version
  | VersionRangeAnd VersionRange VersionRange
  | VersionRangeOr VersionRange VersionRange
  deriving (Show, Eq)

instance Aeson.ToJSON VersionRange where
  toJSON = Aeson.toJSON . renderVersionRange
instance Aeson.FromJSON VersionRange where
  parseJSON = Aeson.withText "VersionRange" $ \s ->
    maybe (fail "Invalid VersionRange") pure $
      parseVersionRange s
instance KDL.DecodeValue VersionRange where
  valueDecoder = KDL.withDecoder KDL.text $ \s ->
    maybe (KDL.failM $ "Invalid version range: " <> s) pure $
      parseVersionRange s

data VersionOp
  = -- | @< 1.2.3@, matches any version prior to the given version
    VERSION_LT
  | -- | @<= 1.2.3@, matches any version prior to or equal to the given version
    VERSION_LTE
  | -- | @!= 1.2.3@, matches any version exception the version specified
    VERSION_NEQ
  | -- | @1.2.3@, matches only the exact version specified
    VERSION_EQ
  | -- | @> 1.2.3@, matches any version after the given version
    VERSION_GT
  | -- | @>= 1.2.3@, matches any version after or equal to the given version
    VERSION_GTE
  | -- | @^1.2.3@, matches any version in with the same major version, according to PVP
    VERSION_PVP_MAJOR
  deriving (Show, Eq)

parseVersionRange :: Text -> Maybe VersionRange
parseVersionRange = runReadP (parseAny +++ parseRange)
 where
  parseRange =
    Combinators.makeExprParser
      ( ReadP.choice
          [ ReadP.between (token "(") (token ")") parseRange
          , parseVersionWithOp
          ]
      )
      [
        [ Combinators.InfixL (VersionRangeAnd <$ token "&&")
        , Combinators.InfixL (VersionRangeOr <$ token "||")
        ]
      ]

  parseAny = AnyVersion <$ ReadP.string "*"

  parseVersionWithOp = do
    op <-
      ReadP.choice
        [ VERSION_LT <$ token "<"
        , VERSION_LTE <$ token "<="
        , VERSION_NEQ <$ token "!="
        , VERSION_EQ <$ token "="
        , pure VERSION_EQ
        , VERSION_GT <$ token ">"
        , VERSION_GTE <$ token ">="
        , VERSION_PVP_MAJOR <$ token "^"
        ]
    version <- Version.parseVersion <* ReadP.skipSpaces
    pure $ VersionWithOp op version

  token s = ReadP.string s <* ReadP.skipSpaces

renderVersionRange :: VersionRange -> Text
renderVersionRange = go False . simplifyVersionRange
 where
  go needsParens = \case
    AnyVersion -> "*"
    VersionWithOp op version -> renderVersionOp op <> renderVersion version
    VersionRangeAnd l r -> parens needsParens $ Text.unwords [go True l, "&&", go True r]
    VersionRangeOr l r -> parens needsParens $ Text.unwords [go True l, "||", go True r]

  parens needsParens =
    if needsParens
      then \s -> "(" <> s <> ")"
      else id

  renderVersionOp = \case
    VERSION_LT -> "< "
    VERSION_LTE -> "<= "
    VERSION_NEQ -> "!= "
    VERSION_EQ -> "= "
    VERSION_GT -> "> "
    VERSION_GTE -> ">= "
    VERSION_PVP_MAJOR -> "^"

simplifyVersionRange :: VersionRange -> VersionRange
simplifyVersionRange = go
 where
  go = \case
    VersionRangeOr (VersionWithOp op1 v) (VersionWithOp op2 v')
      | v == v'
      , Just op' <- mergeOrOps op1 op2 ->
          VersionWithOp op' v
    VersionRangeOr l r -> VersionRangeOr (go l) (go r)
    VersionRangeAnd l r -> VersionRangeAnd (go l) (go r)
    r -> r

  mergeOrOps = \cases
    VERSION_LT VERSION_EQ -> Just VERSION_LTE
    VERSION_EQ VERSION_LT -> Just VERSION_LTE
    VERSION_GT VERSION_EQ -> Just VERSION_GTE
    VERSION_EQ VERSION_GT -> Just VERSION_GTE
    _ _ -> Nothing
