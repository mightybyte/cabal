# Module Build Cache — Handoff

**Branch:** `module-build-cache` (pushed to `origin`, 12 commits)
**Status:** working end to end; not upstream-ready
**Requirements:** [2026-12-08-module-build-cache-requirements.md](../requirements/2026-12-08-module-build-cache-requirements.md) (frozen, amended 3×)
**Design:** [2026-12-08-module-build-cache-design.md](2026-12-08-module-build-cache-design.md) (rev 3)
**Feasibility:** [2026-12-08-module-build-cache-feasibility.md](../feasibility/2026-12-08-module-build-cache-feasibility.md)

---

## What it does

A local package checked out twice at the same commit recompiles nothing the
second time. Measured on a 40-module package:

```
checkout A (cold)   40 of 40 Compiling Big.M40     real 4.20s
checkout B (fresh)  0 compilations, exit 0         real 1.62s
```

The remaining 1.6s is cabal's own startup, not compilation.

```
cabal build --enable-module-cache
# or: module-cache: True   in ~/.config/cabal/config
```

Enablement is **user-level only** by design — there is deliberately no
`cabal.project` field.

## The three orderings the feature depends on

These are the actual content of the work. All three were found by debugging,
none are documented by GHC.

1. **Keys must contain no absolute path.** GHC's `.o`/`.hi` are byte-identical
   across build roots (verified), so a key built from package-relative paths
   makes two checkouts address the same entry.

2. **Restored artifacts must be newer than Cabal's autogen headers.** GHC's
   recompilation checker is mtime-based; restored files carry the *source*
   checkout's timestamps, so without intervention they look stale next to
   `autogen/cabal_macros.h` and nothing ever hits.

3. **An object must be STRICTLY NEWER than its own interface file.** GHC
   reports "Missing object file" otherwise. Reproducible with plain `ghc`, no
   cabal involved: copy `.o`/`.hi`/`.dyn_o`/`.dyn_hi` into a fresh directory,
   `touch` them all to one instant, and GHC refuses to reuse them. This one
   silently defeated the entire cache while looking correct on disk. Interfaces
   are now stamped at T0 and objects at T0+1s.

## Where the code is

| Module | Role |
|---|---|
| `Cabal/src/Distribution/Utils/ModuleCache.hs` | Pure keying + manifest. No IO, no GHC knowledge. |
| `Cabal/src/Distribution/Utils/ModuleCache/Store.hs` | On-disk cache: layout, atomic publish, locking, degradation. Mirrors `Client/Store.hs`. |
| `Cabal/src/Distribution/Simple/GHC/Build/ModuleCache.hs` | Restore/populate/count/exclude/report. |
| `Cabal/src/Distribution/Simple/GHC/Build/Modules.hs` | The hook: restore before GHC, populate after. |
| `cabal-install` | `InstallFlags` → `ProjectConfigBuildOnly` → `BuildTimeSettings` → `Cabal.BuildFlags`. |

`Cabal.BuildFlags` gained `buildModuleCache` / `buildModuleCacheDir`. It is
**not** persisted in `setup-config`, which is what keeps a disabled build
byte-identical to today.

**Important:** cabal-install builds via `InLibrary.build ... flags lbi` where
`flags` is the in-process `Cabal.BuildFlags`. Passing the switches as Setup
argv does *not* work — they land in the target position and are rejected as
unrecognised targets. The record is the channel.

## What is verified, and how

- 295 `Cabal-tests` pass (50 of them new for this feature).
- Both libraries and the `cabal` binary build.
- Default builds unchanged: same modules compiled, same order.
- End-to-end in `/tmp/e2e`: two checkouts, zero compilations in the second,
  artifacts byte-identical to a fresh build.

Every safety-critical test was **mutation-verified** — the test was confirmed
to fail when the behaviour it guards was broken. This mattered: several tests
initially passed for the wrong reason (see "Vacuity traps" below).

## Gaps before this could be upstreamed

1. **No `cabal-testsuite` coverage.** The end-to-end proof lives in a throwaway
   `/tmp` harness, not the repo's suite. This is the biggest gap: the headline
   claim is not covered by the project's own tests. The blocker is
   environmental (see below), but the tests need writing somewhere real.
2. **No benchmark harness / CI smoke check.** The requirements ask for ≥5×
   measured as a benchmark with a retried CI assertion. Measured 2.6× at 40
   modules; the ratio grows with module count because cabal's ~1.5 s startup is
   fixed. Not yet encoded as anything runnable.
3. **Acceptance gate not run.**
4. **No cache GC.** Deliberately out of scope per the requirements; layout
   permits `rm -rf`, and a policy is a follow-on.
5. **`kill -9` during populate leaves debris** in `incoming/`. Harmless (that
   directory is never read by a lookup), but untested.

## Environment notes for whoever picks this up

- **The repo's `cabal.project` does not resolve here.** `cabal-testsuite` is
  `build-type: Custom` with `setup-depends: Cabal ^>= 3.18.1.0`, which needs a
  newer Cabal than the installed `cabal` 3.16.1.0 provides. That is why
  `cabal-testsuite` could not run all session.
- Build/test with minimal project files listing only the packages you need
  (e.g. `Cabal-syntax Cabal Cabal-QuickCheck Cabal-described Cabal-tree-diff
  Cabal-tests` + `tests: True`). These are gitignored; recreate as needed.
- The installed `cabal` is 3.16.1.0 but this tree is Cabal 3.19 — **behavioural
  probes of the installed binary describe a different program** and are only
  indicative.

## Vacuity traps (worth reading before trusting a green test)

Four tests in this feature initially passed without testing anything. All four
were caught by adversarial review or mutation testing, not by the suite going
green:

1. **Location independence** discarded its `root` argument and read nothing
   from disk, so both sides hashed the same constant. It could never fail.
2. **The mtime test** copied with a plain write, so the destination got "now"
   for free; removing the touch step left it green.
3. **The preprocessor exclusion was inverted** — it built candidate names
   ending in `.hsc` and asked whether those names had a preprocessor extension.
   Always true. Every component was excluded; the cache was a silent no-op
   while all tests passed.
4. **`case_key_unambiguous`** used input that differs even without the
   length-prefixing it claimed to guard.

The lesson: for this feature, a test is only worth its green tick after you
have watched it fail for the right reason.

## Process notes

- Design review gate: 2 rounds, 3 of 5 reviewers responding. Every finding was
  re-verified against the source by the orchestrator rather than trusted; three
  of my own round-1 fixes were themselves wrong and were corrected in round 2.
- Orchestrated execution: 9 work units, each with IMPLEMENT → VALIDATE →
  ADVERSARIAL REVIEW → COMMIT. Every unit needed at least one round of fixes.
  Most defects were plumbing, not concept.
- The feasibility claims all held: GHC output is location-independent, and
  GHC's `.hi` fingerprints are a real safety net (a stale artifact newest on
  disk is still recompiled when a dependency's interface changes).
