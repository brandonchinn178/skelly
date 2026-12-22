{-# LANGUAGE DataKinds #-}

module Skelly.CLI.CommandLock (commandLock) where

import Skelly.CLI.Command
import Skelly.CLI.CommandBase (BaseOptions)
import Skelly.Core.Lock qualified as Lock
import Skelly.Core.Lock.LockFile qualified as LockFile

commandLock :: CommandSpec '[BaseOptions]
commandLock =
  CommandSpec
    { cmdName = "lock"
    , cmdDesc = "Manage lock files"
    , cmdImpl = run
    , cmdOptions =
        pure Lock.Options
    }

run :: Lock.Service -> Lock.Options -> IO ()
run service opts = do
  Lock.run service opts >>= \case
    Lock.LockFileOutdated{path, new} -> doUpdate path new
    Lock.LockFileNew{path, file} -> doUpdate path file
    Lock.LockFileUpToDate{} -> do
      putStrLn "Lock file up-to-date."
 where
  doUpdate path lockFile = do
    LockFile.write path lockFile
    putStrLn "Lock file updated."
