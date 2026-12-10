# Design Review Gate — Round 1 Triage

**Design under review:** [2026-12-08-module-build-cache-design.md](2026-12-08-module-build-cache-design.md)
**Requirements (frozen):** [2026-12-08-module-build-cache-requirements.md](../requirements/2026-12-08-module-build-cache-requirements.md)

## Reviewer status

| Agent | Verdict |
|---|---|
| Product | CHANGES REQUIRED |
| Designer | CHANGES REQUIRED |
| CTO | CHANGES REQUIRED |
| Architect | TIMED OUT (1200s) — no result |
| Security | ERROR — no result |

Gate is **NOT passed**. Architect and Security must be re-run.

## Triage

Every finding independently re-verified against the tree by the orchestrator.
Reviewer claims that were wrong are marked as such.

| # | Finding | Reviewer | Bucket | Verified? | Action |
|---|---|---|---|---|---|
| 1 | `cabal build --enable-module-cache` invalid: `GlobalFlags` must precede subcommand | Designer, CTO | IN SCOPE | **YES** — `cabal build --store-dir=/tmp/x` → `unrecognized 'build' option` | Move CLI flag off `GlobalFlags` (see D2) |
| 2 | User-config keys silently rejected: `Config.hs` allow-list `filterFields` excludes new keys | Designer | IN SCOPE | **YES** — `Legacy.hs:1379-1386` allow-lists only 6 keys | Extend that list explicitly (D2) |
| 3 | `boolOpt` (not `optionNumJobs`) is the enable/disable generator | Designer | IN SCOPE | **YES** — `Command.hs:286` builds `enable-`/`disable-` from field name | Corrected in D2 |
| 4 | `setup-config` is `structuredEncode`, not `Show`/`Read`; structure-hash mismatch **hard-errors** | CTO, Product, Designer | IN SCOPE | **YES** — `Configure.hs:339`; `UnpackedPackage.hs` `Left err -> throwIO err` | **Eliminated** by D1 (no `BuildOptions` field) |
| 5 | `md5CheckLocalBuildInfo` (`Structured.hs:33`) would fail on any `LocalBuildInfo` change | CTO | IN SCOPE | **YES** — pins `0x1707be2e…` | **Eliminated** by D1 |
| 6 | `elaborateInstallPlan` never receives `GlobalFlags`, so a global-only flag cannot reach the build | CTO | IN SCOPE | **YES** — signature at `ProjectPlanning.hs:1671` takes `ProjectConfigShared` | **Eliminated** by D1/D2 |
| 7 | "Beside `globalStoreDir`" implies a `ProjectConfig` field, contradicting the no-project-field decision | CTO | CONSTRAINT CORRECTION | **YES** — `store-dir` *is* a project field (`FieldGrammar.hs:124`) | Design's stated precedent was wrong; conclusion unchanged |
| 8 | Cabal cannot compute the key: `PackageHashConfigInputs` is cabal-install-only; Cabal has no JSON **parser** | CTO | IN SCOPE | **YES** — `Cabal/src/Distribution/Utils/Json.hs` is write-only (`Json(..)`, `renderJson`) | **Eliminated** by D3 (Cabal hashes locally, `Binary` manifest) |
| 9 | Package-wide source hash means editing one module invalidates everything → req #4 unreachable | Product | IN SCOPE | **YES** — correct reading of §3.3/§4 | **Fixed** by D4 (per-module keys) |
| 10 | Test #4 passes without the feature (GHC's own incremental build) | Product | IN SCOPE | **YES** | Test must assert cache-specific evidence (D6) |
| 11 | mtime-diff reporting yields booleans only, no reasons; can't distinguish off vs no-entry vs recompiled | Product, Designer | IN SCOPE | Partly | Fixed by D5 + D6 |
| 12 | `--verbose` **is** `-v2` (`Verbose`), so "per-module at --verbose, summary at -v2" is one threshold | Designer | IN SCOPE | **YES** — `Verbosity.hs:242` `intToVerbosity 2 = Verbose` | Single explicit level table (D5) |
| 13 | ≥5× assertion is flaky; testsuite has no timing helper; cold-vs-warm conflates `dist-newstyle` reuse | CTO, Product | IN SCOPE | **YES** | Moved to a non-CI benchmark + labelled smoke check (D6) |
| 14 | Constraint #1 at risk for non-hermetic `build-type: Simple` (TH doing IO, undeclared preprocessors) | Product | NEW REQUIREMENT (relax constraint) or IN SCOPE (mitigate) | **YES** — genuinely uncovered | Mitigation chosen: exclude components using TH/QQ or custom preprocessors (D7). No requirement change. |
| 15 | Default root `~/.cabal/module-cache` wrong; store uses `getDefaultDir XdgState` | Designer, Product | CONSTRAINT CORRECTION | **YES** — `Config.hs:828` | Use `getDefaultDir XdgState "module-cache"` |
| 16 | No `changelog.d/` entry; no `cabal path` entry; no hint when user tries project field | Designer | IN SCOPE | **YES** | Added to deliverables (D8) |
| 17 | `Compiling N modules from cache` reuses a verb that means "actually compiling" | Designer | IN SCOPE (wording is designer's call) | Agreed | `Restored N modules from cache` (D5) |
| 18 | Stale line ref: `Modules.hs:385` → `:376` | Product, CTO | IN SCOPE (cosmetic) | **YES** | Fixed |
| 19 | Cache GC deferred to `rm -rf` | CTO | CONSTRAINT CORRECTION | — | Requirements out-of-scope #7. Not re-opened. |
| 20 | `build-type: Custom` exclusion | CTO | CONSTRAINT CORRECTION (satisfied) | **YES** — `elabSetupScriptStyle` available pre-hook | Confirmed sound |
| 21 | Feature rests on undocumented GHC freshness behaviour | CTO | IN SCOPE risk | Agreed | Recorded as explicit non-contract + version-gated canary |

**Corrections to my own design:** findings 4, 5, 6, 8, 9, 12, 15, 18 were factual
errors in the design document. I verified each against the source rather than
trusting the reviewers, and they hold up.

---

## Revisions

Six substantive changes. The first three together remove most of the blast radius.

### D1 — No change to `LocalBuildInfo` / `BuildOptions`. Carry config in `BuildFlags`.

The CTO's key contribution, independently confirmed: **`BuildFlags` is not
serialized into `setup-config`** (verified: no `BuildFlags` reference in
`Types/LocalBuildInfo.hs` or `Types/LocalBuildConfig.hs`), and it *is* already
plumbed to the hook — `build_setupHooks` receives `flags` and places them in
`pbci` as `BuildNormal flags` (`Build.hs:212`).

```haskell
data BuildFlags = BuildFlags
  { ...
  , buildModuleCache :: Flag ModuleCacheFlags   -- NEW, not serialized
  }
```

This **eliminates findings 4 and 5 entirely**: no `setup-config` break, no
structure-hash churn, no `md5CheckLocalBuildInfo` update, no reconfigure storm
on first enable.

### D2 — CLI flag lives on the build command; config key in the user-config allow-list.

`--enable-module-cache` / `--disable-module-cache` are generated by **`boolOpt`**
(`Command.hs:286`) from a `BuildFlags` field named `module-cache`, so they appear
*after* `cabal build` — matching the frozen requirement syntax (finding 1).

The user-config key is added to the explicit allow-list at
`ProjectConfig/Legacy.hs:1379-1386` (finding 2), with a test asserting no
`Unrecognized field` warning. Effective value: CLI → user config → `False`.

No `ProjectConfig` field. `store-dir` being a project field
(`FieldGrammar.hs:124`) is the precedent the first design wrongly cited; the
requirement stands and the design no longer claims otherwise (finding 7).

Trying `module-cache:` in `cabal.project` yields the existing unrecognized-field
error; D8 adds a hint pointing at the user-level location.

### D3 — Cabal computes its own keys; no cross-package dependency, no JSON.

Cabal cannot import `Distribution.Client.PackageHash` (finding 8). It does not
need to: it hashes locally with the MD5 machinery already used by
`Distribution.Utils.Structured` in Cabal-syntax (`md5FromInteger`,
`structureHash`).

The manifest is `Binary`-encoded (Cabal-syntax already provides
`structuredEncode`/`structuredDecode`), not JSON. Cabal's `Json` module is
write-only and is not used.

### D4 — Per-module keys on **source content only**; GHC provides transitive invalidation.

This fixes finding 9, the most serious design defect.

Each module's artifacts are cached under
`key = hash(module name, module source content, component config, way set)`.
The key deliberately **excludes dependency interfaces** — because Cabal cannot
know them, and because GHC already tracks them via `.hi` fingerprints
(feasibility F4).

Restore: for every module of the component, compute its key; on a hit, copy its
artifacts into the component build dir. Then GHC runs and recompiles exactly
those whose interfaces changed.

Consequence, which is the requirement's actual behaviour: editing `M03`
misses `M03`'s entry and hits every other module's; GHC then additionally
recompiles dependents of `M03` on interface change. That is per-module
invalidation (req #4) *with* dependency safety (constraint 5), and it is
reachable — unlike the package-wide hash in v1 of this design.

### D5 — Reporting: distinct verb, one level table, cache-side counts.

`Restored N modules from cache` (not "Compiling") — finding 17. Counts are
`restored` and `recompiled`, both derived from the cache's own manifest plus
post-build artifact identity, not by reconstructing GHC's reasoning.

Single level table (finding 12):

| Level | Output |
|---|---|
| silent (`-v0`) | nothing |
| normal (default) | `Restored N modules from cache` on the build line; warning if enabled-but-unusable |
| verbose (`-v2`, a.k.a. `--verbose`) | per-module `hit` / `miss (reason)` + `N modules: H hit, M miss` |

GHC's own `[Source file changed]` lines remain the per-module compile detail;
we do not duplicate them.

### D6 — Tests that can actually fail.

- Test #4 must assert **cache-specific** evidence: with cache enabled, the
  hit count is `N-1` and GHC's recompile lines are the edited module plus its
  interface dependents. The v1 test (finding 10) would pass with the feature off.
- The ≥5× claim becomes a **non-CI benchmark** (`bench/`) plus a generous,
  retried smoke assertion on a fixed 60-module fixture, excluding
  configure/plan from the "cold" leg so it is not measuring `dist-newstyle`
  reuse (finding 13).
- Add the missing cases the CTO identified: **way-set restore**
  (`-static -dynamic-too`), **dirty-tree** behaviour, **hit-count arithmetic**,
  and a **GHC-version-gated** canary (finding 21).
- Add the user-config round-trip test (finding 2) and the disabled-implies-no-cache-dir
  test (req #6).

### D7 — Non-hermetic components are excluded.

Finding 14 is real: `build-type: Simple` packages can still be non-hermetic via
Template Haskell performing IO, or undeclared custom preprocessors. Since
enablement is user-level with no per-package opt-out, this cannot be left to the
user.

Exclusion is extended to components that use `TemplateHaskell`/`QuasiQuotes` or
declare custom preprocessors, in addition to `build-type: Custom`/setup hooks.
This is conservative — TH *without* IO is safe but indistinguishable — and it is
the honest cost of satisfying constraint #1 (never a wrong build). Reported at
`-v2` as `pkg: skipped (template haskell)`.

### D8 — Deliverables and discoverability.

`changelog.d/` entry; `module-cache-dir` added to `cabal path`; a hint when
`module-cache` is used as a project field; `-v2` line naming excluded packages;
degradation warning when the cache is enabled but unusable.

---

## Revised component placement

Unchanged in shape, corrected in two places: config arrives via `BuildFlags`
(D1/D2), and keying is per module on source content (D3/D4).

| Unit | Location | Note |
|---|---|---|
| Config surface | `BuildFlags` + user-config allow-list | not serialized |
| `localSourceHash` + per-module keys | `Cabal/…/Utils/ModuleCache.hs` | MD5, local to Cabal |
| Cache store (layout/lock/atomic) | `Cabal/…/Utils/ModuleCache/Store.hs` | protocol mirrors `Store.hs` |
| Restore/populate hook | `buildHaskellModules`, before `sequence_ orderedBuilds` (`Modules.hs:376`) | |
| Reporting | same module | counts from manifest + artifact identity |

The hook stays in `Cabal` because it needs the component build dir, the module
list, and the way set — all already in `pbci`. With D1 and D3, that no longer
requires a serialization break or a layering inversion, so the CTO's proposed
relocation to `cabal-install` is not needed to de-risk it.

---

## Gate status

Round 1: **3 of 3 responding reviewers requested changes; all findings triaged.**
Architect and Security produced no result and must be re-run. Design revised
above; round 2 pending.
