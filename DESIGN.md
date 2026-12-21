# Design

> [!WARNING]
> Skelly is still in development. This doc is currently aspirational; some parts may not be implemented yet.

This document provides an overview of what Skelly does, under the hood.

## Build

Unlike Cabal, which builds dependencies, libraries, and executables as separate units of compilation, Skelly effectively treats everything as one giant library and lets `ghc --make` build everything in parallel and handle caching. Say you have the following project:

* `dep`
    * Library: `Dep.hs`, `Dep/Feature1.hs`, `Dep/Feature2.hs`
* `foo`
    * Library: `Foo.hs`, `Foo/Bar.hs`
    * Executables: `prog1.hs`, `prog2.hs`
    * Depends on `dep`

Cabal would build the `dep:lib` target first, then the `foo:lib` target, then the `foo:exe:prog1` and `foo:exe:prog2` targets. But if `Foo/Bar.hs` only depends on `Dep.Feature1` and `prog2.hs` only depends on `Foo.Bar`, there's a lot of wasted cycles you could parallelize.

Instead, if you tell Skelly to build everything, Skelly does the following:
1. Rewrite `prog1.hs` as `Main_prog1.hs` in some temporary directory (same for `prog2.hs`)
2. Add a new `prog1.hs` file that just defines `main = Main_prog1.main`
3. Build all the files in batch mode + in parallel:
    ```bash
    ghc -j Dep.hs Dep/Feature1.hs Dep/Feature2.hs Foo.hs Foo/Bar.hs /tmp/Main_prog1.hs /tmp/Main_prog2.hs
    ```
4. Build the new entrypoint files (should be fast, since the object files were just built)
    ```bash
    ghc prog1.hs
    ```

### `_.hs` files

Skelly desugars `Foo/Bar/_.hs` files by writing `Foo/Bar.hs` to some temporary directory.

### Test files

When running `skelly test`, Skelly will find all `Foo/Bar.spec.hs` files and do the following:

1. Add `module Foo.BarSpec`
2. Add `Skeletest` imports (as described in `GUIDE.md`)
3. Add `Foo.Bar` import
4. Write to `Foo/BarSpec.hs` in some temporary directory

When specific test files are selected, Skelly will only do these steps for the specified test files.

## PackageIndex

A "package index" is an abstraction for anything that provides a registry of Haskell packages. For the most part, this is simply Hackage, but this could conceptually be swapped out by another index: a database, a directory of files, etc. See the `PackageIndex` type for the interface a package index must implement.

Package indexes can cache files at `~/.cache/skelly/package-index/`.
