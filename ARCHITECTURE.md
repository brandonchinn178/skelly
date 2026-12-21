# Architecture

This document provides an overview of how the code is organized.

## Entrypoint

`Main.hs` is the entrypoint and parses CLI options for all of the Skelly commands we support. At a high level, `Main.hs` only imports from `Skelly.CLI.*`.

## Commands

`Skelly.CLI.Command` defines the base `CommandSpec` type that contains all the information to render, parse, and execute a Skelly command. Then each `Skelly.CLI.CommandFoo` module exports a `commandFoo` value, which has type `CommandSpec`.

`CommandSpec` takes a type-level list representing the options parsed by the parent command. For most commands, this is simply `'[BaseOptions]`. For nested commands like `skelly foo bar`, `commandBar` would specify `'[FooOptions, BaseOptions]`. The service initialized by a command may use any options provided in this list.

## Services pattern

Most modules should follow the Services pattern, which consists of the following:

* A `Service` data type
* An `IsService Service` instance
* Functions that take a `Service` and other args, and returns an `IO` action
  * Typically a single function `run :: Service -> Options -> IO _`

The module is intended to be imported qualified:

```hs
import Skelly.Core.Foo qualified as Foo
import Skelly.Core.Logging (LogLevel (..))
import Skelly.Core.Logging qualified as Logging

data Service = Service
  { loggingService :: Logging.Service
  , fooService :: Foo.Service
  }

instance
  ( IsService opts Logging.Service
  , IsService opts Foo.Service
  ) =>
  IsService opts Service
  where
  initService = do
    loggingService <- loadService
    fooService <- loadService
    pure Service{..}

data Options = Options
  { opt1 :: Int
  , opt2 :: Int
  }

run :: Service -> Options -> IO ()
run Service{..} opts = do
  loggingService.debug "Hello world"
  Foo.run fooService
  otherFunc opts.opt1 opts.opt2
```

This pattern is helpful for unit testing, where `run` can mock out all functionality defined in `Service`.
