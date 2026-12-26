{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DisambiguateRecordFields #-}

module Skelly.CLI.CommandBase (
  BaseOptions,
  parseBaseOptions,
) where

import Options.Applicative qualified as Opt
import Skelly.Core.Logging (Options (..))
import Skelly.Core.Logging qualified as Logging
import Skelly.Core.PackageIndex qualified as PackageIndex
import Skelly.Core.Utils.Default (defaultOpts)
import Skelly.Core.Utils.HList (HList (..))

type BaseOptions = HList '[Logging.Options, PackageIndex.HackageOptions]

parseBaseOptions :: Opt.Parser BaseOptions
parseBaseOptions = do
  optionVerbose <-
    fmap length . Opt.many . Opt.flag' () . mconcat $
      [ Opt.long "verbose"
      , Opt.short 'v'
      , Opt.help "Output more verbose logs (repeatable up to -vvv)"
      ]
  pure $
    toLoggingOptions optionVerbose
      `HCons` toPackageIndexHackageOptions ()
      `HCons` HNil

toLoggingOptions :: Int -> Logging.Options
toLoggingOptions verbosity =
  foldr (\f acc -> acc . f) id (take verbosity updates) $
    defaultOpts
 where
  updates =
    [ \opts -> opts{level = Logging.LevelInfo}
    , \opts -> opts{level = Logging.LevelDebug}
    , \opts -> opts{verbose = True}
    ]

-- TODO: allow user to configure the index provider + hackage opts
toPackageIndexHackageOptions :: () -> PackageIndex.HackageOptions
toPackageIndexHackageOptions _ = PackageIndex.defaultHackageOptions
