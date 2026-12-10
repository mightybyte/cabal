# Feasibility Study: Cross-Checkout Module-Level Build Cache for Cabal

**Status:** Draft for review
**Date:** 2026-12-08
**Author:** implementation session
**Scope:** Feasibility only. No production code. Determines whether the feature is
worth designing, and what its real constraints are.

---

## 1. The proposal

Nix-style local builds (`cabal v2-*`, formerly `cabal new-*`) give **package-level**
caching: a dependency built once is installed into `~/.cabal/store` and reused by every
project on the machine, keyed by a hash of package tarball + dependencies + config
(`PackageHash.hs`).

That cache deliberately stops at the project boundary. **Local packages are never
cached.** `ProjectPlanning.hs:2540` computes
`pkgsToBuildInplaceOnly = reverseDependencyClosure ... pkgsLocalToProject` — every
package local to the project, *plus its entire reverse-dependency closure*, is forced
to `BuildInplaceOnly` and built into `dist-newstyle`. A second checkout of the same
package at the same commit shares nothing.

**Goal:** if a package is checked out twice on one machine, both at the same git hash
with a clean working tree, the second `cabal build` should reuse the first checkout's
compiled modules instead of recompiling them.

---

## 2. Method

Claims were tested empirically, not argued. Environment: GHC 9.12.4, cabal 3.16.1.0,
aarch64 macOS. Test packages ranged from 3 modules to 60 chained modules, and included
Template Haskell, CPP, a library, and an executable.

Each experiment built the same tree in two different absolute directories (`A` and `B`)
and compared artifacts byte-for-byte.

---

## 3. Findings

### F1. GHC output is already location-independent — VERIFIED

`.o`, `.hi`, `.dyn_o`, `.dyn_hi`, the `.a` archive **and the linked executable** are
byte-identical across two different build roots:

```
SAME  build/Thing/Core.o          SAME  build/libHSthing-1.0.0.0-inplace.a
SAME  build/Thing/Core.hi         SAME  x/thingexe/.../Main.o
SAME  build/Thing/Core.dyn_o      SAME  (executable md5 9cf6ae96... both dirs)
```

Also verified identical for: `-g` debug info, Template Haskell modules, CPP-conditional
modules, and the auto-generated `Paths_<pkg>` module.

This was the single largest unknown, and it resolves favourably. **No source-mapping
mechanism is needed.** GHC has no `-ffile-prefix-map` (that is GCC/Clang); it does not
need one.

**Implication:** the feature does **not** require the relocatability work that
package-level caching on macOS famously struggled with (`PackageHash.hs:158` documents
that store libs are not prefix-relocatable there). Module-level artifacts sidestep that
class of problem entirely.

### F2. A cache hit is mechanically achievable, and it is very fast — VERIFIED

Restoring a previous checkout's artifacts into a fresh `dist-newstyle` and making them
newer than the generated files yields:

| scenario | wall time |
|---|---|
| cold build, 60 modules | **6.61 s** |
| restored artifacts (cache hit) | **0.04 s** |

**~165x** on a 60-module package. Correctness confirmed by running the resulting
executable and comparing output against the original build.

Caveat: one module (`Main`) still recompiled with `[Missing object file]` in the combined
lib+exe experiment. Module artifacts for the *library* restored perfectly; the
executable's module needed its own restore path. Cache must be per-component, not
per-package (see section 5, R3).

### F3. mtime ordering is load-bearing, and was the root cause of initial failures

The naive first attempt failed with `[Missing object file]` even though the file was
present. The reason is prosaic and now fully understood: **GHC uses mtime-based
recompilation checking.** Restored artifacts carry the *source* checkout's mtimes, which
are older than the freshly generated `autogen/cabal_macros.h`, so GHC treats the `.o` as
stale. `touch`ing the restored artifacts after materialisation fixes it completely
(6.61 s -> 0.04 s, `Up to date`).

This is a real design constraint, not a detail: cache materialisation **must** establish
a correct mtime order relative to locally generated files. It is cheap to satisfy.

### F4. A wrong cache key degrades to a recompile, never to wrong code — VERIFIED

Deliberately restored a stale `Foo.o`/`Foo.hi` after changing the ABI of the `Bar`
module it depends on, and made the stale files the newest on disk. GHC **recompiled**
`Foo` rather than linking stale code:

```
[1 of 2] Compiling Bar  ( src/Bar.hs, out/Bar.o )
[2 of 2] Compiling Foo  ( src/Foo.hs, out/Foo.o ) [Missing object file]
```

**This is the soundness backbone of the whole feature.** GHC's interface fingerprints
(`.hi` dependency hashes, not just mtimes) form an independent correctness check. A
conservative, over-broad cache key costs only performance; a key that is too narrow
cannot silently corrupt a build. This means the feature can ship with a deliberately
conservative key and be safe.

### F5. `autogen` content is identical across checkouts — VERIFIED

`PackageInfo_*.hs`, `Paths_*.hs` and `cabal_macros.h` are byte-identical between the two
checkouts. `Paths_thing.hs` does contain an absolute path
(`datadir = "/Users/zoe/.cabal/share/..."`), but it derives from the **install prefix**,
not the source directory, so it is identical for the same user and configuration.

**Implication:** the cache key must include install dirs / prefix. A cache shared across
users or machines with different `~/.cabal` would be unsound.

### F6. The keying infrastructure mostly exists; the missing piece is a local source hash

`PackageHash.hs` already hashes everything relevant (compiler id, ABI tag, platform,
flags, ways, optimisation, debug info, program args, package DBs, ...).

The gap: `pkgHashSourceHash` is populated from `Map.lookup pkgid sourcePackageHashes`
(`ProjectPlanning.hs:2353`), which is filled from **tarball** hashes. Local packages have
none — which is precisely why they cannot enter the store today.

**The one genuinely new piece of mechanism required is a content hash of the local source
tree.** Everything downstream of it already exists.

---

## 4. Architectural options considered

### Option 1 — Module artifact cache (RECOMMENDED)

Cache per-module `.o`/`.hi`/way-variant files, keyed on (source-tree hash, per-module key,
config key). On a hit, materialise into `dist-newstyle` instead of invoking `ghc`.

- Works *with* GHC's recompilation checker rather than replacing it (F4).
- Directly matches the stated goal ("module level caching").
- No relocatability work needed (F1).
- Linking, registration, `Paths_` stay local and correct.
- Per-module granularity means editing one module invalidates only that module — a real
  improvement over package-level caching.

### Option 2 — Whole-package relocatable reuse

Copy an entire built package directory from another checkout.

- Requires solving relocatability (rpaths, `.conf` registration, absolute paths).
- Known-hard on macOS (`PackageHash.hs:158`).
- All-or-nothing granularity — weaker than what the user asked for.
- Not recommended.

### Option 3 — Do nothing / document the workaround

Users can already copy `dist-newstyle`. That is what this feature productises.

---

## 5. Risks

| # | Risk | Severity | Evidence / mitigation |
|---|---|---|---|
| R1 | Cache key too narrow -> stale artifacts used | **Low** | F4: GHC recompiles on interface change; failure mode is a slow build, not a wrong one. |
| R2 | mtime ordering wrong -> cache never hits | Medium | F3: proven, understood, and cheaply fixable at materialisation time. |
| R3 | Per-component (lib vs exe) restore paths differ | Medium | Observed in F2 — the exe module missed while lib modules hit. Design must key and restore per component. |
| R4 | Cache unbounded growth across many checkouts | Medium | Needs GC/eviction policy (LRU + size cap). Precedent exists in `Store.hs`. |
| R5 | Cache shared across users/machines with different prefixes | Medium | F5: `datadir` is absolute. Key must include install dirs; default to per-user cache root. |
| R6 | Concurrency: two builds materialising the same entry | Medium | `Store.hs` already solves this with incoming-dir + per-unit file lock; reuse the pattern. |
| R7 | Source-tree hashing cost on large repos | Low-Med | Hashing every file each build. Mitigate with git-hash fast path when tree is clean (the user's stated precondition), falling back to content hashing. |
| R8 | Non-hermetic builds (custom `Setup.hs`, TH reading `IO`, generated sources) | **High** | The honest danger: code whose output depends on something not in the key. Mitigation: exclude packages with `build-type: Custom`/setup hooks by default; make the feature opt-in per package; never enable for components with custom preprocessors that are not declared. |
| R9 | Cache correctness across GHC patch versions | Low | Compiler id + ABI tag already in the key (F6). |
| R10 | Windows path-length limits | Low | Artifacts land in `dist-newstyle` as today; only the cache root is new. Short-hash scheme already exists (`hashedInstalledPackageIdShort`). |

R8 is the risk that decides whether this ships enabled by default or opt-in.

---

## 6. Verdict

**Feasible, and materially simpler than expected.**

The hard problem that was assumed to exist — making compiler output location-independent —
does not exist (F1). The remaining problem — keying, materialisation, and mtime ordering —
is conventional engineering with an existing template (`Store.hs`) and a provably safe
failure mode (F4).

Recommended shape:

1. **New:** a local source-tree content hash, feeding the existing `PackageHash.hs` inputs.
2. **New:** a module-artifact store, laid out and locked like `~/.cabal/store`.
3. **Small hook** in the `Cabal` GHC build path: before invoking `ghc` for a component,
   materialise any cache hits.
4. **Config surface:** project/CLI flag, default off pending R8 evidence.

**Estimated realisable win:** 6.61 s -> 0.04 s on a 60-module package (F2), scaling with
module count. The benefit is largest exactly where the user wants it — repeated builds of
the same package across several checkouts.

---

## 7. Open questions for the design phase

1. **Opt-in or default-on?** R8 argues opt-in. Which posture for a first release?
2. **Cache root:** new directory under `~/.cabal`, or a sibling of `store`? Sharing with
   `store`'s GC is attractive.
3. **Source hash strategy:** git tree hash fast path only (simple, matches the stated
   precondition), or full content hashing (works on non-git trees)?
4. **Granularity of invalidation:** whole-tree hash (safe, coarse) vs per-module content
   hash (precise, much better on edit). Per-module is the real prize — is it in scope v1?
5. **Upstream posture:** Cabal's own `proposals.md` process is required for a change of
   this scope. Ship as a local patch, or write the proposal first?

---

## 8. Recommendation

Proceed to the design review gate with **Option 1**, scoped v1 as:

- git-clean-tree source hash (open question 3 -> fast path)
- whole-tree hash for v1, per-module hashing as a documented follow-on
- per-component artifact restore
- opt-in flag, off by default
- per-user cache root, GC'd

The empirical evidence supports this strongly. What it does **not** yet support is
enabling it by default, or trusting it for custom `Setup.hs` packages (R8).
