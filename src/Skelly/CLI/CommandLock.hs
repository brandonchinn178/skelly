{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE UndecidableInstances #-}

module Skelly.CLI.CommandLock (commandLock) where

import Skelly.CLI.Command
import Skelly.CLI.CommandBase (BaseOptions)
import Skelly.Core.Lock qualified as Lock
import Skelly.Core.Lock.LockFile qualified as LockFile
import Skelly.Core.Output qualified as Output
import Skelly.Core.Service (IsService (..), loadService)

commandLock :: CommandSpec '[BaseOptions]
commandLock =
  CommandSpec
    { cmdName = "lock"
    , cmdDesc = "Manage lock files"
    , cmdImpl = run
    , cmdOptions =
        pure Lock.Options
    }

data Service = Service
  { lock :: Lock.Service
  , output :: Output.OutputFunc
  }

instance (IsService opts Lock.Service) => IsService opts Service where
  initService = do
    lock <- loadService
    Output.Service output <- loadService
    pure Service{..}

run :: Service -> Lock.Options -> IO ()
run service opts = do
  Lock.run service.lock opts >>= \case
    Lock.LockFileOutdated{path, new} -> doUpdate path new
    Lock.LockFileNew{path, file} -> doUpdate path file
    Lock.LockFileUpToDate{} -> do
      service.output "Lock file up-to-date."
 where
  doUpdate path lockFile = do
    LockFile.write path lockFile
    service.output "Lock file updated."
