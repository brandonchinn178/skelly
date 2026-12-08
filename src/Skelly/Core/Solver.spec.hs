{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultilineStrings #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

import Control.Monad (forM_)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)
import Data.Function ((&))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Skelly.Core.CompilerEnv (CompilerEnv)
import Skelly.Core.CompilerEnv qualified as CompilerEnv
import Skelly.Core.Error (SkellyError (DependencyResolutionFailure))
import Skelly.Core.Logging qualified as Logging
import Skelly.Core.PackageIndex qualified as PackageIndex
import Skelly.Core.Types.PackageId (
  PackageId (..),
  PackageName,
  parsePackageId,
  renderPackageId,
 )
import Skelly.Core.Types.Version (
  VersionRange (..),
  makeVersion,
  parseVersionRange,
 )

spec :: Spec
spec = do
  it "gets latest version matching range" $ do
    let
      index =
        [ ("lt-1.1", [])
        , ("lt-2.1", [])
        , ("gt-2.1", [])
        , ("gt-3.1", [])
        , ("pvp-1.4.1", [])
        , ("pvp-1.5.1", [])
        , ("pvp-1.6.1", [])
        , ("any-1", [])
        , ("any-2", [])
        , ("exact-1.2.3", [])
        , ("and-0.1", [])
        , ("and-1.1", [])
        , ("and-2.1", [])
        , ("or-0.1", [])
        , ("or-1.1", [])
        , ("or-2.1", [])
        ]
      input =
        [ ("lt", "< 2")
        , ("gt", "> 3")
        , ("pvp", "^1.5")
        , ("any", "*")
        , ("exact", "1.2.3")
        , ("and", "> 1 && < 2")
        , ("or", "< 1 || > 2")
        ]
      expected =
        [ "pvp-1.5.1"
        , "or-2.1"
        , "lt-1.1"
        , "gt-3.1"
        , "exact-1.2.3"
        , "any-2"
        , "and-1.1"
        ]
    runSolver (mkSimpleService index) input `shouldSatisfy` P.returns (P.eq expected)

  it "throws when resolution fails" $ do
    let index =
          [ ("foo-1.0", [("bar", "<= 1.0")])
          , ("bar-1.0", [])
          , ("bar-2.0", [])
          ]
    let expectedError =
          """
          Because foo 1.0 depends on bar <= 1.0 and bar >= 2.0 was requested, foo = 1.0 is forbidden.
          So, because foo >= 1.0 was requested, version solving failed.
          """
    runSolver (mkSimpleService index) [("foo", ">= 1.0"), ("bar", ">= 2.0")]
      `shouldSatisfy` P.throws (P.eq $ DependencyResolutionFailure expectedError)

  it "throws when bounds are unsatisfiable" $ do
    let index = [("foo-" <> v, []) | v <- ["1.0", "2.0", "2.1"]]
    let expectedError =
          """
          No versions available for foo > 100
          Got: 1.0, 2.0, 2.1
          """
    runSolver (mkSimpleService index) [("foo", "> 100")]
      `shouldSatisfy` P.throws (P.eq $ DependencyResolutionFailure expectedError)

  prop "returns deps in reverse topological order" $ do
    packages <- forAll $ do
      fmap NonEmpty.fromList . Gen.shuffle . Set.toList
        =<< Gen.set (Range.linear 1 20) (Gen.text (Range.linear 1 20) Gen.unicode)

    let versionOne = makeVersion [1]
    let solvedPackages =
          [ SolvedPackage
              { id = PackageId{name = pkg, version = versionOne}
              , deps =
                  case next of
                    Just dep -> Map.singleton dep AnyVersion
                    Nothing -> Map.empty
              }
          | (pkg, next) <-
              zip
                (NonEmpty.toList packages)
                (map Just (NonEmpty.tail packages) <> [Nothing])
          ]

    let service =
          defaultTestService
            { getPackageDeps = \_ _ pkgId ->
                case filter (\solvedPkg -> solvedPkg.id == pkgId) solvedPackages of
                  solvedPkg : _ -> pure solvedPkg.deps
                  [] -> error $ "No deps for " <> show pkgId
            , getPackageVersionInfo = \_ _ ->
                pure
                  PackageIndex.PackageVersionInfo
                    { availableVersions = Set.singleton versionOne
                    , preferredVersionRange = AnyVersion
                    }
            }
    let initialDeps = Map.singleton (NonEmpty.head packages) AnyVersion

    result <- liftIO $ run service defaultEnv initialDeps
    result `shouldBe` reverse solvedPackages

  -- TODO: test helpful message with multiple backtracking failures
  -- TODO: test respects preferredVersionRange

  describe "regression tests" $ do
    forM_ regressionTests $ \RegressionTest{..} ->
      it label $ do
        packages <- run (mkSimpleService index) env (toPackageDeps input)
        map renderSolvedPackageId packages `shouldBe` expected

genName :: Gen PackageName
genName = Gen.text (Range.linear 1 20) $ Gen.frequency [(10, Gen.alphaNum), (1, pure '-')]

genRank :: Gen Int
genRank = Gen.int (Range.linear 0 1000)

{----- Helpers -----}

runSolver :: Service -> PackageDepsList -> IO [Text]
runSolver service input = map renderSolvedPackageId <$> run service defaultEnv (toPackageDeps input)

renderSolvedPackageId :: SolvedPackage -> Text
renderSolvedPackageId solvedPkg = renderPackageId solvedPkg.id

defaultEnv :: Env
defaultEnv =
  Env
    { compilerEnv = defaultCompilerEnv
    , packageFlags = mempty
    }

defaultCompilerEnv :: CompilerEnv
defaultCompilerEnv =
  CompilerEnv.CompilerEnv
    { ghcPath = "/usr/local/bin/ghc"
    , ghcVersion = makeVersion [9, 12, 4]
    , ghcPkgPath = "/usr/local/bin/ghc-pkg"
    , ghcPkgList = Map.empty
    }

toPackageDeps :: PackageDepsList -> Map PackageName VersionRange
toPackageDeps deps =
  Map.fromList
    [ (name, range)
    | (name, rangeStr) <- deps
    , let range = fromMaybe (error $ "Invalid range: " <> Text.unpack rangeStr) $ parseVersionRange rangeStr
    ]

toPackageId :: Text -> PackageId
toPackageId s =
  case parsePackageId s of
    Just p -> p
    Nothing -> error $ "Invalid package id: " <> Text.unpack s

-- | Dependencies and their version ranges, as a list.
type PackageDepsList = [(Text, Text)]

mkSimpleService :: [(Text, PackageDepsList)] -> Service
mkSimpleService index =
  defaultTestService
    & withIndex (map (first toPackageId) index)

defaultTestService :: Service
defaultTestService =
  Service
    { loggingService = Logging.disabledService
    , withCursor = \f -> f (error "cursor unexpectedly evaluated")
    , getPackageDeps = \_ _ -> error "getPackageDeps not implemented"
    , getPackageVersionInfo = \_ _ -> error "getPackageVersionInfo not implemented"
    }

withIndex :: [(PackageId, PackageDepsList)] -> Service -> Service
withIndex index service =
  service
    { getPackageDeps = \_ _ pkgId ->
        pure $ indexMap Map.! pkgId.name Map.! pkgId.version
    , getPackageVersionInfo = \_ name ->
        pure
          PackageIndex.PackageVersionInfo
            { availableVersions = Map.keysSet $ indexMap Map.! name
            , preferredVersionRange = AnyVersion
            }
    }
 where
  indexMap =
    Map.fromListWith (<>) $
      [ (pkgId.name, Map.singleton pkgId.version (toPackageDeps deps))
      | (pkgId, deps) <- index
      ]

showVer :: Int -> Text
showVer = Text.pack . show

{----- Regression tests -----}

data RegressionTest = RegressionTest
  { label :: String
  , index :: [(Text, PackageDepsList)]
  , env :: Env
  , input :: PackageDepsList
  , expected :: [Text]
  }

regressionTests :: [RegressionTest]
regressionTests =
  [ RegressionTest
      { label = "base + <lots of branches> + filepath"
      , index =
          concat
            [ [("base-" <> showVer i, []) | i <- [1 .. 10]]
            , [("bytestring-" <> showVer i, []) | i <- [1 .. 10000]]
            , [("containers-" <> showVer i, []) | i <- [1 .. 10000]]
            , [("directory-" <> showVer i, []) | i <- [1 .. 10000]]
            , [("filepath-1", [("base", "< 3")])]
            ]
      , input =
          [ ("base", "*")
          , ("bytestring", "*")
          , ("containers", "*")
          , ("directory", "*")
          , ("filepath", "*")
          ]
      , env = defaultEnv
      , expected =
          [ "base-2"
          , "bytestring-10000"
          , "containers-10000"
          , "directory-10000"
          , "filepath-1"
          ]
      }
  , RegressionTest
      { label = "installed base over newer base"
      , index = [("base-1", []), ("base-2", [])]
      , input =
          [ ("base", "*")
          ]
      , env =
          defaultEnv
            { compilerEnv =
                defaultCompilerEnv
                  { CompilerEnv.ghcPkgList =
                      Map.fromList
                        [ ("base", makeVersion [1])
                        ]
                  }
            }
      , expected =
          [ "base-1"
          ]
      }
  , RegressionTest
      { label = "exact constraints"
      , index = [("base-1", []), ("base-2", [])]
      , input =
          [ ("base", "1")
          ]
      , env =
          defaultEnv
            { compilerEnv =
                defaultCompilerEnv
                  { CompilerEnv.ghcPkgList =
                      Map.fromList
                        [ ("base", makeVersion [1])
                        ]
                  }
            }
      , expected =
          [ "base-1"
          ]
      }
  , RegressionTest
      { label = "backtracks from grandparent"
      , index =
          [ ("root-1", [("a", "*")])
          , ("a-2", [("b", "> 1")]) -- The b <=> c conflict's cause is actually here
          , ("a-1", [("b", "1")])
          , ("b-2", [("c", "> 1")]) -- b <=> c conflict here
          , ("b-1", [("c", "1")])
          , ("c-2", [])
          , ("c-1", [])
          ]
      , input =
          [ ("root", "*")
          , ("c", "1")
          ]
      , env = defaultEnv
      , expected =
          [ "c-1"
          , "b-1"
          , "a-1"
          , "root-1"
          ]
      }
  ]
