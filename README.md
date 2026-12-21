# Skelly

> [!WARNING]
> Skelly is still in development. This doc is currently aspirational; some parts may not be implemented yet.

<img src="assets/mascot.jpg" height="200px" align="left" hspace="20" />

Skelly is an opinionated build system for Haskell.

Features:
* Package configuration with [KDL](https://kdl.dev) in `hspackage.kdl`
* Standardized file structure
* Built-in test runner + formatter
* CLI-driven workflow

## Usage

See [GUIDE.md](/GUIDE.md).

## Bootstrap

If you don't already have Skelly installed, you can build Skelly with Cabal:

```bash
bootstrap/build.py
```

Then run any normal Skelly commands as

```bash
bootstrap/dist/skelly --help
```
