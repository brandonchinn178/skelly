{-# LANGUAGE OverloadedStrings #-}

import Control.Monad (forM_)
import Data.Text (Text)
import Data.Text qualified as Text

spec :: Spec
spec = do
  describe "VersionRange" $ do
    describe "parse and render" $ do
      let same s = (s, s)
      let (-->) a b = (a, b)

      forM_
        [ same "= 1.0"
        , "1.0" --> "= 1.0"
        , "> 1 && < 2 || > 3" --> "(> 1 && < 2) || > 3"
        , "(>= 0.3 && < 0.4)" --> ">= 0.3 && < 0.4"
        , same "(>= 0.3 && < 0.4) || (>= 0.4.1.0 && < 0.7)"
        ]
        $ \(input, expected) -> do
          it (show input <> " => " <> show expected) $ do
            renderVersionRange (toRange input) `shouldBe` expected

    prop "parseVersionRange . renderVersionRange === Just" $ do
      (parseVersionRange . renderVersionRange) P.=== Just `shouldSatisfy` P.isoWith genVersionRange

    describe "invalid parses" $ do
      forM_
        [ "1 &&"
        ]
        $ \input -> do
          it (show input) $ do
            parseVersionRange input `shouldBe` Nothing

toVer :: Text -> Version
toVer s =
  case parseVersion s of
    Just v -> v
    Nothing -> error $ "Invalid version: " <> Text.unpack s

toRange :: Text -> VersionRange
toRange s =
  case parseVersionRange s of
    Just r -> r
    Nothing -> error $ "Invalid range: " <> Text.unpack s

genVersionRange :: Gen VersionRange
genVersionRange = Gen.choice [pure AnyVersion, go]
 where
  go =
    Gen.recursive
      Gen.choice
      [ VersionWithOp <$> genVersionOp <*> genVersion
      ]
      [ Gen.subterm2 go go VersionRangeAnd
      , Gen.subterm2 go go VersionRangeOr
      ]

genVersionOp :: Gen VersionOp
genVersionOp =
  Gen.element
    [ VERSION_LT
    , VERSION_LTE
    , VERSION_NEQ
    , VERSION_EQ
    , VERSION_GT
    , VERSION_GTE
    , VERSION_PVP_MAJOR
    ]

genVersion :: Gen Version
genVersion = makeVersion <$> Gen.list (Range.linear 1 4) (Gen.int (Range.linear 1 100))
