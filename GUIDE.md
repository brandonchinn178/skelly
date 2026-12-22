# User Guide

> [!WARNING]
> Skelly is still in development. This doc is currently aspirational; some parts may not be implemented yet.

> [!NOTE]
> TODO: Turn this doc into a website

Skelly is an opinionated build system and workflow runner. It aims to make common workflows and patterns easy.

## Overview

The most common thing you'll use Skelly for is building your code and running tests.

```bash
# Build everything
skelly build

# Build only libraries
skelly build --libs --tests
```

```bash
skelly test

# Run test file(s) matching the given pattern.
# Will only compile that test file and its dependencies.
skelly test src/Foo/Bar.spec.hs
```

Skelly, by default, expects packages to be laid out in the following manner:

```
.
├── skelly.lock
├── hspackage.kdl
├── src/
│   ├── Main.hs
│   ├── MyLibrary/
│   │   ├── _.hs
│   │   ├── _.spec.hs
│   │   ├── Foo.hs
│   │   └── Foo.spec.hs
│   └── bin/
│       └── other-command.hs
└── tests/
    ├── MyIntegrationTest.hs
    └── MyIntegrationTest2/
        ├── Main.hs
        ├── Tests1.hs
        └── Tests2.hs
```

The `_.hs` files make it easy to keep relevant modules together. Specifically, `Foo/Bar/_.hs` will be imported with `import Foo.Bar`. It is an error for both `Foo/Bar.hs` and `Foo/Bar/_.hs` to exist.

## Package configuration

`hspackage.kdl` is the configuration for the package.

```kdl
name "my-package"
version "0.0.0"

toolchain {
    ghc ">= 9.12 && < 9.14"
}

// Dependencies shared by all libraries + binaries
dependencies {
    base ">= 4 && < 5"
    bar "^1.2.3" // >= 1.2.3 && < 1.3
    baz "*"
}

bin {
    // Binary-only dependencies
    dependencies {
        optparse-applicative "*"
    }
}
```

### Toolchain configuration

GHC version may be specified under `toolchain`. This determines the versions of GHC package resolution in `skelly.lock` is handled for.

Skelly does not install GHC for you; use `ghcup` to install GHC and put it on PATH. Skelly will check the currently set GHC against the toolchain version range and use it if it's supported.

### Library configuration

All library files should be found in `src` by default, which may be overridden with `src-dirs "lib" "gen"`.

By default, all modules are exposed. Modules may be hidden with:

```kdl
modules {
    hidden {
        MyLibrary.Hidden.Foo
        MyLibrary.Hidden.Bar
    }
}
```

Alternatively, modules may be explicitly exposed with

```kdl
modules {
    exposed {
        MyLibrary
        MyLibrary.Foo

        // MyLibrary.Bar and all submodules
        MyLibrary.Bar.*
    }
}
```

Modules may specify conditions

```kdl
modules {
    exposed {
        MyLibrary.LinuxOnly { when { os "linux" } }
    }
}
```

### Binary configuration

Binaries are specified with a `bin` section, labelled with the executable name. At most one `bin` section may omit the executable name, which will use the name of the package as the executable name. By default, the executable source is found at `src/bin/executable-name.hs` or `src/Main.hs` for the default binary. This may be overridden with `main-module "exe/my-executable.hs"`.

### Sublibrary configuration

Sublibraries may be specified in `lib` sections.

```kdl
lib "my-sub-library" {
    dependencies {
        base // Omitted version ranges inherit from main library
    }
}
```

By default, sublibraries' source files live at `src/my-sub-library/`, which may be overridden with `src-dirs`.

## Project configuration

`hsproject.kdl` is the configuration for the whole project. `hspackage.kdl` only contains configuration relevant for the package as a distributable unit, while the project configuration contains configuration relevant for the development workflow.

```kdl
skelly {
    build {
        // Explicitly specify cabal flags
        flags {
            unix "os-string"
        }

        // Override dependency bounds
        dependency-overrides {
            bar {
                base "*"
            }
        }
    }

    // Register custom scripts to run with 'skelly my-script'.
    script "my-script" {
        command python3 arg1 "arg2 with spaces"
    }

    // Extra dependencies to install for development.
    // Name is arbitrary
    dev-dependencies "lint" {
        hlint = "*"
        stan = "*"
    }
}
```

Skelly-specific configuration in `hsproject.kdl` is grouped under `skelly` so that other tools can be configured from `hsproject.kdl` as well.

## Tests

### Unit tests

Unit tests are specified in a `.spec.hs` file colocated with the module being tested. All exported definitions in the module are available in the test file without importing.

Unit tests use the [`skeletest`](https://hackage.haskell.org/package/skeletest) framework, and automatically includes the following imports, which puts all test definition identifiers (like `Spec`, `describe`, or `assert`) into scope.

```hs
import Skeletest
import Skeletest.Predicate qualified as P
import Skeletest.Prop.Gen qualified as Gen
import Skeletest.Prop.Range qualified as Range
```

Unit tests look something like this:

```hs
-- src/MyLibrary/Foo.spec.hs

spec :: Spec
spec = do
  describe "fooFunc" $ do
    it "returns True when input is 1" $ do
      fooFunc 1 `shouldBe` True

    prop "returns False when input is > 10" $ do
      x <- forAll $ Gen.int $ Range.between (11, 1000)
      fooFunc x `shouldBe` False

  describe "complexFunc" $ do
    it "thing" $ do
      complexFunc 1 True `shouldNotSatisfy` P.any (P.== 10)

    it "matches a snapshot" $ do
      complexFunc 10 False `shouldSatisfy` P.matchesSnapshot
```

Skeletest arguments may be specified directly on the command line:

```bash
# Run all tests with "foo" in the name OR with the "bar" marker
skelly test '[foo]' @bar
skelly test '[foo] or @bar'

# Run all tests with "foo" in the name AND with the "bar" marker
skelly test '[foo] and @bar'

# Run all tests in the given test files
skelly test src/Foo/Bar.spec.hs 'src/Foo/Baz/**/*'
```

### Integration tests

TODO

## Package management

### Dependency specification

Dependencies are specified in `hspackage.kdl`. Dependencies are specified as a list of package names and version ranges.

```kdl
foo "*" // Any version

foo "1.2.3" // Equivalent to "= 1.2.3"
foo "= 1.2.3"
foo "> 1.2.3"
foo ">= 1.2.3"
foo ">= 1.2.3 && < 1.6"
foo "(>= 1.2.3 && < 1.6) || > 1.7"

foo "^1.2.3" // Shorthand for "up to next PVP"; i.e. ">= 1.2.3 && < 1.3"
```

Dependencies may also specify attributes:

```kdl
// Only included in tests
foo "*" { when { test } }

// Only if flag is set/unset
foo "*" { when { flag "my-flag" } }
foo "*" { when { flag "-my-flag" } }

// Only for platform
foo "*" { when { os "darwin" } }
foo "*" { when { arch "!x86_64" } }

// Only for GHC versions
foo "*" { when { impl ghc "< 9.12" } }

// Combining conditions
foo "*" {
    when {
        // Implicitly joined with AND
        os "darwin"
        arch "!x86_64"

        // Explicitly joined with AND
        and {
            os "darwin"
            arch "!x86_64"
        }

        // Joined with OR
        or {
            os "darwin"
            arch "!x86_64"
        }
    }
}
```

The top-level `dependencies` is shared by the main library (not sublibraries) and binaries. Binaries may specify additional dependencies that override shared dependencies (if conflict). Sublibraries may omit version ranges, which inherit from the main library, but will not automatically inherit dependencies not named.

```kdl
dependencies {
    foo "1"
}

// Depends on foo-1 and bar-1
bin "my-exe1" {
    dependencies {
        bar "1"
    }
}

// Depends on foo-2
bin "my-exe2" {
    dependencies {
        foo "2"
    }
}

// Depends on foo-1 (version ranges inherited from main library)
lib "my-other-lib1" {
    foo
}

// Depends on bar-1, NOT foo
lib "my-other-lib2" {
    bar "1"
}
```

Instead of manually editing `hspackage.kdl`, you can also add/remove dependencies on the command line with `skelly add` and `skelly remove`.

### `skelly.lock`

Skelly uses a lock file named `skelly.lock` that pins the versions to use when building. This is most useful for building applications, where everyone should be using the same, pinned versions of all dependencies, to get reproducible builds. `skelly.lock` should ALWAYS be checked into your VCS.

`skelly build` will automatically create this file if it doesn't already exist. Adding and removing dependencies with `skelly add` or `skelly remove` will update the lock file.

If you've manually edited your dependencies, you can run `skelly lock`, which will make the minimum modifications needed to update the lock file. To upgrade a specific dependency in the lock file, you can run `skelly lock --upgrade 'foo < 2'`, or `--upgrade=*` to upgrade all dependencies to their latest version.

`skelly.lock` is a general lock file with versions resolved for:
* All platforms
* All GHC versions specified in `toolchains`

### Testing version ranges

If you're building a library, you'll still get a `skelly.lock` file, to ensure reproducible builds in development (and you'll want to commit this file also). But you'll also want to test that your library works for _all_ the versions allowed by your constraints.

Skelly commands also take in a `--unlock` flag, which will ignore `skelly.lock` and recompute dependencies from scratch, to ensure testing against the latest versions on Hackage. This flag can be paired with `--dependency-resolution`, which specifies the strategy for resolving dependency versions:

* `--dependency-resolution=newest` (default) - Choose the newest version of all dependencies that satisfy version ranges
* `--dependency-resolution=oldest` - Choose the oldest version of all dependencies that satisfy version ranges
* `--dependency-resolution=random` - Choose an arbitrary version for each dependency that still satisfies version ranges

## Development experience

### Formatting

`skelly fmt` uses [Tilia](https://github.com/mrkkrp/tilia) to format your code. Tilia options may be specified in `hsproject.kdl`:

```kdl
// If version is not specified, it defaults to a hardcoded version bundled in Skelly
tilia version=1.3.0 {
    column-limit 100
    leading-commas #true
}
```

By default, it will modify files in-place. You may use `skelly fmt --check` to only check formatting without modifying files.

Tilia is the recommended formatter to use with Skelly, but you may configure a different formatter in `hsproject.kdl`:

```kdl
skelly {
    formatter {
        command my-formatter arg --some-flag {
            check-args --check
            fix-args --fix
        }
    }
}
```

### Custom scripts

As mentioned in [Project configuration](#project-configuration), you may specify custom scripts in `hsproject.kdl` that may be run like `skelly my-script`.
