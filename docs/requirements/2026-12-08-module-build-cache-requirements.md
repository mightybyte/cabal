# Cross-Checkout Module Cache — Requirements

**Status**: approved (2026-12-08, human), amended twice.
**Amendment log**:
- rev 2 — decision 2 revised to user-level enablement.
- rev 3 — (a) observable wording `Compiling` → `Restored`; (b) dropped
  `cache miss (dependency … changed)` from the reason vocabulary; (c) cache root
  expressed as the XDG state dir sibling of `store` (the `~/.cabal/...` gloss was
  stale); (d) decision 3 revised: one line per *package*, suppressed when N = 0.

**Branch**: `module-build-cache`
**Scope**: Reuse compiled modules across separate checkouts of the same package
at the same commit.
**Waivers**: 1 of 9 (Done when #9)
**Upstream posture**: local patch in this clone; written to be liftable into a
Cabal proposal.

> **What this document is.** The operator's review surface: complete user-facing
> behaviour, nothing else. ~2 minutes to review.

---

## Behaviour

The feature is opt-in and off by default. All behaviour below applies only when
enabled.

**Enabling it — a machine-level preference, not a project property.**

Configuration lives with the user, alongside the other machine-wide settings.
There is **no** `cabal.project` field for this feature.

- Persisted enablement, in the user config file (`cabal path --config-file`,
  normally `~/.config/cabal/config`):

  ```
  module-cache: True
  ```

- Per-invocation override on any command that builds:

  ```
  cabal build --enable-module-cache
  cabal build --disable-module-cache
  ```

The CLI flag wins over the user config.

**What it changes.** Nothing about *what* gets built — only whether a module is
recompiled or restored from cache. The resulting artifacts must be identical.

**Cache location.** A per-user directory under the existing Cabal state directory
(`getDefaultDir XdgState "module-cache"`), i.e. a sibling of `store`. On this
machine that is `~/.local/state/cabal/module-cache`, not `~/.cabal/...`.
Overridable by:

`--module-cache-dir <dir>` or `module-cache-dir: <dir>` in the user config.

**Cross-checkout reuse.** Given two independent checkouts of the same package at
the same commit with clean working trees, building the second reuses the first's
compiled modules.

**Per-module granularity.** A module is reused independently of its siblings.
Editing one module invalidates that module and anything downstream of it, not the
whole package.

**Automatic per-package exclusion.** Packages and components the cache cannot
vouch for are skipped regardless of enablement: `build-type: Custom` and setup
hooks; components using Template Haskell or QuasiQuotes (declared *or* via a
module pragma); components with custom preprocessors or with `.hsc`/`.c2hs`/
`.x`/`.y` sources or CPP include paths. This is a safety property of the build,
not a user-facing setting, and has no configuration knob in v1.

---

## What the user sees

### On a cold cache

```
$ cabal build
[12 of 60] Compiling Big.M12   ( src/Big/M12.hs, ... )
...
```
No cache messages. A miss is unremarkable.

### On a full cache hit

```
$ cabal build
Restored 60 modules from cache
[1 of 1] Linking dist-newstyle/.../thingexe
```
The package builds without compiling; only linking runs locally.

Note: `Restored`, not `Compiling` — nothing is compiled in this case, and
`Compiling` would contradict the `Linking` line beneath it.

### On a partial hit (one module edited)

```
$ cabal build
Restored 59 modules from cache
[3 of 60] Compiling Big.M03   ( ... ) [Source file changed]
[4 of 60] Compiling Big.M04   ( ... ) [Big.M03 changed]
```
The restored count excludes modules GHC subsequently recompiled, so the restored
count and the compile lines always sum to the component's module count.

### Reporting

One `Restored N modules from cache` line **per package**, suppressed when N = 0.

`--verbose` (identical to `-v2`) adds per-module detail:

```
  Big.M11  cache hit
  Big.M12  cache miss (source changed)
  Big.M13  cache hit
```

The closed set of miss reasons, all of which the cache can actually determine:

| Reason | Meaning |
|---|---|
| `no entry` | nothing cached for this module key |
| `source changed` | this module's source content changed |
| `way set changed` | requested build ways differ from the entry |
| `compiler changed` | compiler id / ABI tag differs |
| `flags changed` | a configuration input differs |
| `excluded: <reason>` | component is excluded (e.g. `template haskell`) |

There is deliberately **no** `dependency … changed` reason. Modules whose
*dependencies* changed are cache **hits** — GHC then recompiles them using its own
interface fingerprints, and that shows in GHC's own `[Big.M03 changed]` lines.

Summary at `-v2`: `60 modules: 57 hit, 3 miss`.

### Warning when the cache cannot be used

If the feature is enabled but the cache root is unusable, exactly one warning per
build:

```
Warning: module cache unusable (permission denied: /path/to/cache);
building without it. Fix module-cache-dir in <config path>, or pass
--disable-module-cache.
```

### Trying to set it per-project

`module-cache: True` in `cabal.project` is rejected with a hint pointing at the
user-level location:

```
Warning: cabal.project: Unrecognized field 'module-cache' on line 2
  This setting is user-level. Set it in <config path>, or pass
  --enable-module-cache.
```

### Disabling

`--disable-module-cache` overrides a user-level `module-cache: True` for a single
invocation. A build with the cache disabled must behave exactly as a build before
this feature existed.

---

## Constraints

1. **Never produces a wrong build.** If the cache cannot prove a module is
   reusable, it recompiles. A conservative miss is always acceptable; a false hit
   never is.
2. **Never stores or reuses artifacts for packages it cannot vouch for.**
   Excluded automatically per the list in Behaviour.
3. **A clean working tree at an identifiable commit is required for
   cross-checkout reuse.** Uncommitted changes do not error — they compute a
   different key, so reuse does not occur across checkouts. Within one checkout,
   per-module caching still applies.
4. **Disabled means disabled.** With the feature off, no cache directory is
   created, read, or written, and build behaviour is byte-identical to today.
5. **No stale-artifact corruption on dependency ABI change.** Changing a
   dependency's interface must force recompilation of dependents, whether or not
   a cached artifact exists.
6. **Concurrent builds are safe.** Two builds populating the same cache entry must
   not corrupt it or each other's `dist-newstyle`.
7. **The cache is per-user.** Not shared across machines or users with different
   install prefixes.
8. **Failed builds do not poison the cache.** A module that failed to compile is
   never stored as a hit.

---

## Out of scope

1. **Tarball / Hackage dependencies.** Already package-cached in `store`.
2. **`build-type: Custom`, setup-hook, TH/QQ and custom-preprocessor
   packages/components.** Excluded automatically.
3. **Per-project configuration.** Enablement is user-level only. No
   `cabal.project` field, no per-package override. Projects opt out with
   `--disable-module-cache`.
4. **Sharing the cache across machines or CI.**
5. **Cross-GHC-version reuse.**
6. **`cabal repl` and `cabal haddock`.**
7. **Cache size bounding / GC.** Layout permits GC; policy is a follow-on. v1
   documents manual deletion.
8. **Upstream Cabal proposal submission.**
9. **Windows path-length hardening beyond existing practice.**

---

## Done when

1. **Cross-checkout reuse works.** Clean checkout A at commit X;
   `cabal build --enable-module-cache`. Clean checkout B of commit X, no
   `dist-newstyle`; `cabal build --enable-module-cache` prints
   `Restored N modules from cache` and links, with **zero** module compilations.
2. **Artifacts are correct.** B's executable produces byte-identical output to
   A's.
3. **Measurable speedup.** B's build is at least 5x faster than a cold build with
   the cache disabled, on a 60-module fixture, measured with configure/plan
   excluded from both legs. Recorded as a benchmark; the CI check is a retried
   smoke assertion gated behind an env var.
4. **Per-module invalidation.** With a populated cache, editing one module's body
   recompiles only that module (and any interface dependents), and the restored
   count is exactly `module count − 1`.
5. **Dependency-ABI safety.** Changing a module's exported interface forces
   recompilation of its dependents despite a populated cache; the program is
   correct.
6. **Off by default.** `cabal build` with no flag and no user-config entry creates
   no cache directory and produces a build identical to current behaviour.
7. **Cache poisoning is impossible on failure.** A failed build followed by a
   fixed build does not serve the failed module from cache.
8. **User-level enablement persists.** `module-cache: True` in the user config
   makes an unrelated project with no project-level setting participate;
   `--disable-module-cache` opts one invocation out; `cabal.project` is rejected
   with the hint.
9. **WAIVED (2026-12-08, approved)** — "Concurrent builds are safe." An agent
   cannot reliably observe a genuine data race. **Substitute**: an integration
   test launching two `cabal build --enable-module-cache` processes against one
   cache root, asserting both succeed and the cache validates afterwards; plus
   code review of the lock protocol against `Store.hs`.

---

## Notes for the design phase

Not requirements — facts the design should not have to rediscover.

- **GHC output is already location-independent.** Verified byte-identical across
  build roots for `.o`/`.hi`/`.dyn_o`/`.dyn_hi`/`.a`/executables, including `-g`,
  TH, CPP and `Paths_`. No `-ffile-prefix-map` equivalent exists or is needed.
- **mtime ordering is load-bearing.** GHC's recompilation checker is mtime-based;
  restored artifacts must end up newer than locally generated `autogen` files.
- **GHC provides an independent safety net.** Stale artifacts are recompiled on
  interface change even when newest on disk.
- **Per-module keys on source content, not dependency interfaces** — GHC owns
  dependency invalidation.
- **`PackageHash.hs` covers config but has no local source hash**;
  `elabPkgSourceHash` comes from tarball hashes only
  (`ProjectPlanning.hs:2353`), which is why local packages are forced
  `BuildInplaceOnly` (`ProjectPlanning.hs:2540`).
- **Cabal has no module graph**; GHC is invoked once per way with all modules in
  `--make` mode (`Simple/GHC/Build/Modules.hs:126`).
- **Config carrier: `InstallFlags`.** It is the existing mechanism for
  "user-config key + accepted on `cabal build` + not a `cabal.project` field":
  parsed into the user config (`Config.hs:1275`), lifted into `cabal build` via
  `installOptionNames` (`NixStyleOptions.hs:81-86`), and documented in-source as
  something `ProjectConfig.Legacy` "never reads" (`NixStyleOptions.hs:247-251`).
  `offline` already works exactly this way.
- **`Cabal.BuildFlags` is constructed, not parsed**, in
  `ProjectPlanning.setupHsBuildFlags:4310`. `BuildFlags` is not in
  `setup-config`, but is inside `HooksABI`, so adding a field changes a subprocess
  ABI hash (safe fallback via `SetupWrapper.hs:508-517`).
- **`usesTemplateHaskellOrQQ` only sees *declared* extensions**
  (`BuildInfo.hs:288-292`); per-module pragmas need a source scan.
- **`--verbose` is `-v2`** (`Verbosity.hs:242`).

---

## Decisions taken at approval

| # | Decision | Outcome |
|---|---|---|
| 1 | Cache root | `getDefaultDir XdgState "module-cache"` — true sibling of `store` |
| 2 | Enablement surface | User-level config + CLI flag only; no project field |
| 3 | Observable output | `Restored N modules…`, per **package**, suppressed when N = 0; per-module detail at `-v2` |
| 4 | Edit granularity | Per-module invalidation in v1 |
| 5 | Concurrency observability | Waived to a two-process test + lock-protocol review |
| 6 | Wording | `Restored`, not `Compiling` |
| 7 | Miss reasons | Closed set; no dependency-based reason |
| 8 | TH handling | Strict exclusion: declared **and** pragma-detected, plus custom preprocessors and `.hsc`/`.c2hs`/`.x`/`.y` |
