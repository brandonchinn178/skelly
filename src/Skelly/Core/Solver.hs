{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# OPTIONS_GHC -Wno-orphans #-}

{-|
This module uses pubgrub-hs to run dependency resolution.
-}
module Skelly.Core.Solver (
  Service (..),
  initService,
  Env (..),
  SolvedPackage (..),
  run,
  PackageDeps,

  -- * Helpers
  pickVersion,
  toVersionSet,
) where

import Control.Applicative ((<|>))
import Control.Monad (forM, when)
import Data.Foldable qualified as Seq (toList)
import Data.Interval qualified as Interval
import Data.IntervalSet (IntervalSet)
import Data.IntervalSet qualified as IntervalSet
import Data.List qualified as List
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (catMaybes, fromMaybe)
import Data.Ord (Down (..))
import Data.Sequence qualified as Seq
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Version qualified as Version
import PubGrub qualified
import PubGrub.SetOps qualified as PubGrub
import Skelly.Core.CompilerEnv (CompilerEnv)
import Skelly.Core.CompilerEnv qualified as CompilerEnv
import Skelly.Core.Error (
  SkellyError (..),
  internalError,
 )
import Skelly.Core.Logging qualified as Logging
import Skelly.Core.PackageIndex qualified as PackageIndex
import Skelly.Core.PackageIndex.Interface (PackageVersionInfo (preferredVersionRange))
import Skelly.Core.Service (IsService (..), loadService)
import Skelly.Core.Types.PackageId (
  PackageId (..),
  PackageName,
 )
import Skelly.Core.Types.Version (
  Version,
  VersionOp (..),
  VersionRange (..),
  renderVersion,
  renderVersionRange,
 )
import Skelly.Core.Utils.Cabal (FlagAssignment)
import Skelly.Core.WorkspaceConfig (PackageFlags)
import UnliftIO.Exception (throwIO)

type PackageDeps = Map PackageName VersionRange

data Service = Service
  { loggingService :: Logging.Service
  , withCursor :: forall a. (PackageIndex.PackageIndexCursor -> IO a) -> IO a
  , getPackageDeps :: PackageIndex.PackageIndexCursor -> FlagAssignment -> PackageId -> IO PackageDeps
  , getPackageVersionInfo :: PackageIndex.PackageIndexCursor -> PackageName -> IO PackageIndex.PackageVersionInfo
  }

instance
  ( IsService opts Logging.Service
  , IsService opts PackageIndex.Service
  ) =>
  IsService opts Service
  where
  initService = do
    loggingService <- loadService
    pkgIndexService <- loadService
    pure
      Service
        { loggingService
        , withCursor = PackageIndex.withCursor pkgIndexService
        , getPackageDeps = \flags cursor -> fmap PackageIndex.packageDependencies . PackageIndex.getPackageInfo flags cursor
        , getPackageVersionInfo = PackageIndex.getPackageVersionInfo
        }

data Env = Env
  { compilerEnv :: CompilerEnv
  , packageFlags :: PackageFlags
  }

data SolvedPackage = SolvedPackage
  { packageId :: PackageId
  , packageDeps :: PackageDeps
  }

-- | Get the list of transitive dependencies in topological order, where
-- packages may not depend on any packages later in the list.
run :: Service -> Env -> PackageDeps -> IO [SolvedPackage]
run service env initialDeps =
  withCursor $ \cursor -> do
    let getPackageDeps = makeGetPackageDeps service env cursor
    let getPackageVersions = makeGetPackageVersions service cursor
    let provider = makePubgrubProvider env getPackageDeps getPackageVersions
    inputs <-
      forM (Map.toList initialDeps) $ \(package, range) -> do
        allVersions <- getPackageVersions package
        let versions = restrictVersions range allVersions

        -- https://github.com/tweag/pubgrub-hs/issues/9
        when (PubGrub.isEmpty versions) $ do
          throwIO . DependencyResolutionFailure . Text.intercalate "\n" $
            [ "No versions available for " <> package <> " " <> renderVersionRange range
            , "Got: " <> Text.intercalate ", " (map renderVersion $ Set.toList allVersions.versions)
            ]

        pure $
          PubGrub.seed
            (SolverFact_Request package range)
            package
            (PubGrub.Negative versions)
    result <-
      PubGrub.solve logger provider inputs >>= \case
        Right result -> pure result
        Left (PubGrub.NoSolution e) -> throwIO . DependencyResolutionFailure $ PubGrub.reportConflict pubgrubFormatter e
        Left e -> internalError $ "Solver got unexpected error: " <> Text.show e
    resolveDeps getPackageDeps (Map.keys initialDeps) result
 where
  Service{withCursor} = service
  logger = makePubgrubLogger service

instance PubGrub.Domain PackageName where
  type ValueOf PackageName = Version
  type SetOf PackageName = PackageVersions
  type FactOf PackageName = SolverFact

  singleton _ v =
    PackageVersions
      { interval = IntervalSet.singleton (Interval.singleton v)
      , versions = Set.singleton v
      , preferredVersionRange = Nothing
      }

-- | The version range for a package, and the discrete versions in that range.
--
-- Invariants:
--   * All Versions in @versions@ are in @interval@
--   * @preferredVersionRange@, if set, is the same for all PackageVersions
--     of a package
data PackageVersions = PackageVersions
  { interval :: VersionSet
  , versions :: Set Version
  , preferredVersionRange :: Maybe VersionSet
  }
  deriving (Show, Eq)

restrictVersions :: VersionRange -> PackageVersions -> PackageVersions
restrictVersions range vs =
  vs
    { interval = IntervalSet.intersection vs.interval interval
    , versions = Set.filter (`IntervalSet.member` interval) vs.versions
    }
 where
  interval = toVersionSet range

instance PubGrub.SetOps PackageVersions where
  empty =
    PackageVersions
      { interval = IntervalSet.empty
      , versions = Set.empty
      , preferredVersionRange = Nothing
      }
  intersect vs1 vs2 =
    PackageVersions
      { interval = IntervalSet.intersection vs1.interval vs2.interval
      , versions = Set.intersection vs1.versions vs2.versions
      , preferredVersionRange = vs1.preferredVersionRange <|> vs2.preferredVersionRange
      }
  union vs1 vs2 =
    PackageVersions
      { interval = IntervalSet.union vs1.interval vs2.interval
      , versions = Set.union vs1.versions vs2.versions
      , preferredVersionRange = vs1.preferredVersionRange <|> vs2.preferredVersionRange
      }
  difference vs1 vs2 =
    PackageVersions
      { interval = IntervalSet.difference vs1.interval vs2.interval
      , versions = Set.difference vs1.versions vs2.versions
      , preferredVersionRange = vs1.preferredVersionRange <|> vs2.preferredVersionRange
      }
  isEmpty vs = Set.null vs.versions

data SolverFact
  = SolverFact_Request PackageName VersionRange
  | SolverFact_Dependency
      -- | The parent package and its version
      (PackageName, Version)
      -- | A dependency of the parent package, with the allowed versions
      (PackageName, VersionRange)
  deriving (Show)

type GetPackageDeps = PackageName -> Version -> IO PackageDeps

makeGetPackageDeps :: Service -> Env -> PackageIndex.PackageIndexCursor -> GetPackageDeps
makeGetPackageDeps service env cursor = getPackageDeps
 where
  getPackageDeps package version = do
    let flags = Map.findWithDefault [] package env.packageFlags
    service.getPackageDeps cursor flags (PackageId package version)

type GetPackageVersions = PackageName -> IO PackageVersions

makeGetPackageVersions :: Service -> PackageIndex.PackageIndexCursor -> GetPackageVersions
makeGetPackageVersions service cursor = getPackageVersions
 where
  getPackageVersions package = do
    info <- service.getPackageVersionInfo cursor package
    pure
      PackageVersions
        { interval = IntervalSet.whole
        , versions = info.availableVersions
        , preferredVersionRange = Just $ toVersionSet info.preferredVersionRange
        }

makePubgrubProvider ::
  Env ->
  GetPackageDeps ->
  GetPackageVersions ->
  PubGrub.Provider PackageName IO
makePubgrubProvider env getPackageDeps getPackageVersions =
  PubGrub.Provider $ \package vs -> do
    let preferredVersionRange = fromMaybe IntervalSet.empty vs.preferredVersionRange
    case pickVersion env.compilerEnv package preferredVersionRange vs.versions of
      Nothing -> pure (Nothing, [PubGrub.noValues package vs])
      Just version -> do
        incompats <- mkIncompats package version
        pure (Just version, incompats)
 where
  mkIncompats package version = do
    depsWithRange <- getPackageDeps package version
    deps <-
      flip Map.traverseWithKey depsWithRange $ \dep range -> do
        depVersions <- restrictVersions range <$> getPackageVersions dep
        pure (range, depVersions)
    pure
      [ PubGrub.fact
          ( SolverFact_Dependency
              (package, version)
              (dep, depRange)
          )
          [ (package, PubGrub.Positive (PubGrub.singleton package version))
          , (dep, PubGrub.Negative depVersionSet)
          ]
      | (dep, (depRange, depVersionSet)) <- Map.toList deps
      ]

-- https://github.com/tweag/pubgrub-hs/issues/8
type LogAction m a = forall x. (Monoid x) => x

makePubgrubLogger :: Service -> LogAction IO (PubGrub.SolverMsg PackageName)
makePubgrubLogger _ = mempty

pubgrubFormatter :: PubGrub.Formatter PackageName
pubgrubFormatter =
  PubGrub.Formatter
    { sayFact = \fact _ -> case fact of
        SolverFact_Request p r ->
          renderPkgRange p r <> " was requested"
        SolverFact_Dependency (p, v) (dep, r) ->
          renderPkgVer p v <> " depends on " <> renderPkgRange dep r
    , sayNoValues = \p _ ->
        p <> " has no versions"
    , sayTerms = PubGrub.summaryWith renderPkgVerSet renderPkgVerSet
    , prepare = id
    , lineRules = []
    , clauseRules = []
    }
 where
  renderPkgVer p v = p <> " " <> renderVersion v
  renderPkgRange p r = p <> " " <> renderVersionRange r
  renderPkgVerSet p vs = p <> " " <> renderVersionSet vs.interval

-- | Order versions in the following order first, then latest to oldest.
--     1. Pre-installed versions
--     2. Preferred versions
--     3. Other versions
pickVersion ::
  CompilerEnv ->
  PackageName ->
  VersionSet ->
  Set Version ->
  Maybe Version
pickVersion compilerEnv pkgName preferredVersionRange allVersions =
  fmap NonEmpty.head . NonEmpty.nonEmpty . List.sortOn toKey . Set.toList $ allVersions
 where
  toKey version = (toVersionType version, Down version)

  toVersionType :: Version -> Int
  toVersionType version
    | Just version == installedVersion = 1
    | version `IntervalSet.member` preferredVersionRange = 2
    | otherwise = 100

  installedVersion = Map.lookup pkgName (CompilerEnv.ghcPkgList compilerEnv)

{----- VersionSet -----}

type VersionSet = IntervalSet Version

toVersionSet :: VersionRange -> VersionSet
toVersionSet = \case
  AnyVersion -> IntervalSet.whole
  VersionWithOp op v -> compileOp v op
  VersionRangeAnd r1 r2 -> IntervalSet.intersection (toVersionSet r1) (toVersionSet r2)
  VersionRangeOr r1 r2 -> IntervalSet.union (toVersionSet r1) (toVersionSet r2)
 where
  compileOp v = \case
    VERSION_LT -> one $ Interval.NegInf Interval.<..< Interval.Finite v
    VERSION_LTE -> one $ Interval.NegInf Interval.<..<= Interval.Finite v
    VERSION_NEQ -> IntervalSet.complement $ compileOp v VERSION_EQ
    VERSION_EQ -> one $ Interval.Finite v Interval.<=..<= Interval.Finite v
    VERSION_GT -> one $ Interval.Finite v Interval.<..< Interval.PosInf
    VERSION_GTE -> one $ Interval.Finite v Interval.<=..< Interval.PosInf
    VERSION_PVP_MAJOR -> one $ Interval.Finite v Interval.<=..< Interval.Finite (nextPvpVersion v)

  one = IntervalSet.singleton

  nextPvpVersion v =
    case take 2 (Version.versionBranch v) <> repeat 0 of
      x : y : _ -> Version.makeVersion [x, y + 1]
      l -> error $ "list was unexpectedly not infinite: " ++ show l

renderVersionSet :: VersionSet -> Text
renderVersionSet = renderBoolOps . map renderBounds . IntervalSet.toList
 where
  renderBounds i
    | Just v <- Interval.extractSingleton i = ["= " <> renderVersion v]
    | otherwise =
        let fromLo = \case
              (Interval.Finite v, Interval.Open) -> Just $ "> " <> renderVersion v
              (Interval.Finite v, Interval.Closed) -> Just $ gteSymbol <> " " <> renderVersion v
              _ -> Nothing
            fromHi = \case
              (Interval.Finite v, Interval.Open) -> Just $ "< " <> renderVersion v
              (Interval.Finite v, Interval.Closed) -> Just $ lteSymbol <> " " <> renderVersion v
              _ -> Nothing
         in catMaybes
              [ fromLo $ Interval.lowerBound' i
              , fromHi $ Interval.upperBound' i
              ]

  -- render ranges as "> 1 && < 2" if there's just one range, otherwise
  -- wrap in parens: "(> 1 && < 2) || (> 3 && < 4)"
  renderBoolOps parts =
    Text.intercalate " || " $
      [ (if needsParens then \s -> "(" <> s <> ")" else id) $
          Text.intercalate " && " bounds
      | bounds <- parts
      , let needsParens = length parts > 1 && length bounds > 1
      ]

  gteSymbol = "≥"
  lteSymbol = "≤"

{----- Final resolution -----}

-- FIXME: the next package we choose needs to have no dependents in the queue
--        both for the initialDeps and in the loop step
resolveDeps ::
  GetPackageDeps ->
  [PackageName] ->
  Map PackageName Version ->
  IO [SolvedPackage]
resolveDeps getPackageDeps initialDeps versions = go Seq.empty Set.empty (Seq.fromList initialDeps)
 where
  go acc seen = \case
    Seq.Empty -> pure $ Seq.toList acc
    pkg Seq.:<| rest
      | pkg `Set.member` seen -> go acc seen rest
      | otherwise -> do
          version <- getVersion pkg
          deps <- getPackageDeps pkg version
          let solvedPkg =
                SolvedPackage
                  { packageId = PackageId pkg version
                  , packageDeps = deps
                  }
          go
            (acc Seq.|> solvedPkg)
            (Set.insert pkg seen)
            (rest <> Seq.fromList (Map.keys deps))

  getVersion pkg =
    case Map.lookup pkg versions of
      Just v -> pure v
      Nothing -> internalError $ "Unexpectedly found unsolved package after running pubgrub: " <> pkg
