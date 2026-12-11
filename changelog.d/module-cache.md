---
synopsis: "New opt-in module cache: reusing compiled modules across separate checkouts of the same package"
packages: [Cabal, cabal-install]
---

A local package checked out twice at the same commit no longer has to be
recompiled twice. With `module-cache: True` in the user config (or
`--enable-module-cache` on a single build), the second checkout restores the
first one's compiled modules instead of invoking GHC for them.

    cabal build --enable-module-cache

The cache is keyed per module on the module's source content, so editing one
module invalidates only that module and its interface dependents. Entries live
under a `module-cache` directory beside the store, and can be overridden with
`--module-cache-dir`.

Enablement is deliberately user-level rather than per project: it is a property
of the machine, not of the project. There is no `cabal.project` field.

Components the cache cannot vouch for are skipped automatically, because a
false hit would be a wrong build: `build-type: Custom`, setup hooks, Template
Haskell (declared or via a module pragma), preprocessed sources (`.hsc`, `.chs`,
`.x`, `.y`), and components with CPP include paths.

Measured on a 40-module package: 4.20s cold, 1.62s from cache with zero GHC
invocations. The remaining time is cabal's own startup, so the benefit grows
with module count and with how much compilation dominates the build.

Two GHC behaviours this relies on are not documented contracts, and are pinned
by tests: object files are location-independent (byte-identical across build
roots), and an object is reused only when it is strictly newer than its own
interface file.
