# Round 2 Triage — and resolution of the config-carrier problem

Supersedes the conflicting sections of
[design rev 2](2026-12-08-module-build-cache-design.md). Where this document and
rev 2 disagree, **this document wins**.

## Reviewer status, round 2

| Agent | Verdict |
|---|---|
| Designer | CHANGES REQUIRED |
| CTO | CHANGES REQUIRED |
| Architect | TIMED OUT (1200s) |
| Security | TIMED OUT (1200s) |
| Product | TIMED OUT (1200s) |

Two rounds, no approval. Architect and Security have now failed to produce a
result in both rounds.

---

## What I got wrong (verified against the tree, not taken on trust)

### My round-1 fix for the CLI flag was wrong again

The Designer and CTO both said `cabal build --enable-module-cache` still fails
with a `Cabal.BuildFlags` field. **Their conclusion is right; their headline
evidence was wrong.** I verified:

```
cabal build --keep-temp-files   -> ACCEPTED  (CommonSetupFlags reaches v2 build)
cabal build --cabal-file=zz     -> REJECTED
cabal build --only-configure    -> ACCEPTED
```

`--keep-temp-files` is a pure `CommonSetupFlags` option and it *is* accepted, so
"v2 build never reads Cabal's common flags" is false. But the *real* reason my
fix fails is different and still fatal:

**`Cabal.BuildFlags` is not parsed by cabal-install at all — it is constructed**
in `ProjectPlanning.setupHsBuildFlags` (`ProjectPlanning.hs:4310-4327`) and
passed to the Setup executable. There is no option list that could produce
`--enable-module-cache` from a field on it. Adding the field changes the *wire
format to the Setup process*, not the CLI.

### I also mis-stated the serialization claim

Rev 2 said "nothing is persisted in `setup-config`" — true for
`md5CheckLocalBuildInfo` (verified: `BuildFlags` does not appear in
`Types/LocalBuildInfo.hs`), but **false overall**. `BuildingWhat = BuildNormal
BuildFlags` is inside `PreBuildComponentInputs`, which is inside `HooksABI`,
whose `structureHash` (`HooksMain.hs:132`) is sent over a subprocess pipe. So
there *is* an ABI-hash surface, with a safe fallback
(`SetupWrapper.hs:508-517`). Bounded, but the blanket claim was wrong.

### And the user-config fix was aimed at the wrong parser

`Legacy.hs:1379`'s `filterFields` list governs **`cabal.project`**, not the user
config. Verified:

```
cabal --config-file=<with module-cache: True> path
  -> Warning: Unrecognized field module-cache on line 2
```

Editing that list would have (a) failed to fix the user config and (b) created
the `cabal.project` field the requirements forbid.

---

## Resolution: `InstallFlags` is exactly the right carrier

This is the existing, working mechanism for **"readable from the user config,
accepted on `cabal build`, not a `cabal.project` field"** — which is precisely
the requirements' shape.

The evidence:

- `InstallFlags` is parsed into the **user config**:
  `toSavedConfig liftInstallFlag (installOptions ParseArgs)`
  (`Config.hs:1275-1277`).
- `nixStyleOptions` lifts it into **`cabal build`'s CLI**, filtered by an
  explicit allow-list:
  `selectOptions installOptionNames (const False) $ installOptions …`
  (`NixStyleOptions.hs:81-86`).
- `installOptionNames` already contains `"offline"` (`NixStyleOptions.hs:239`) —
  which is *why* `cabal build --offline` works (verified: accepted), and why
  `offline: True` works in both the user config (verified: no warning) and
  `cabal.project`.
- The `cabal.project` exclusion is documented in the source itself:
  `excludedInstallOptionNames` is described as "knobs … that
  `Distribution.Client.ProjectConfig.Legacy` never reads into the project
  configuration" (`NixStyleOptions.hs:247-251`).

### The fix

1. Add to `InstallFlags`:
   ```haskell
   , installModuleCache    :: Flag Bool     -- enable/disable
   , installModuleCacheDir :: Flag FilePath -- --module-cache-dir  (req: missing entirely in rev 2)
   ```
2. Add `"module-cache"` and `"module-cache-dir"` to `installOptionNames`.
3. Ensure they are **not** added to `Legacy.legacySharedConfigFieldDescrs`, and
   add a test asserting `cabal.project` rejects them with a hint (the project-field
   discoverability item).
4. Thread to the build: `InstallFlags` → `BuildTimeSettings` (the existing
   `par_strat` channel, `UnpackedPackage.hs:352-354`) → a new parameter on
   `setupHsBuildFlags`, which then sets `Cabal.BuildFlags.buildModuleCache`.

Step 4 is the part rev 2 never specified, and it is the whole reason the flag
reached nothing. It is a small, precedented change.

**This closes three round-2 blockers at once**: the CLI position, the
user-config parse, and `--module-cache-dir` having no home.

---

## Remaining blockers and how each is resolved

| # | Blocker | Resolution |
|---|---|---|
| 1 | Config carrier (B3/N1) | `InstallFlags` + `installOptionNames` + `BuildTimeSettings` + `setupHsBuildFlags`, above. |
| 2 | `--module-cache-dir` unimplemented | Added to `InstallFlags`; also `cabal path` entry. |
| 3 | `N` defined twice (`restored` vs `restored − recompiled`) | **`recompiled` count is the honest number.** Report `Restored N modules from cache` where N = modules whose artifacts were materialised **and not then recompiled by GHC**. Implement by recording artifact identity at materialisation and re-checking after GHC returns. |
| 4 | Per-component vs one line per build | Aggregate at the **package** level: accumulate across components in `build_setupHooks`'s `foldM` and emit once. |
| 5 | `N = 0` prints on cold builds | Suppress when N = 0. `Restored` line appears only for N > 0. |
| 6 | Degradation warning undefined | Specify text + trigger: on first cache access per build, if the cache root is unusable, `warn` (fires at ≥ Normal, `Utils.hs:646-648`): `Warning: module cache unusable (<reason>: <path>); building without it. Disable with --disable-module-cache or fix module-cache-dir in <config path>.` |
| 7 | Miss-reason vocabulary | Publish a closed set the key can support: `no entry`, `source changed`, `way set changed`, `compiler changed`, `flags changed`, `excluded: <reason>`. **`dependency … changed` is dropped** — unproducible by design (§4.1) and requires human sign-off (see below). |
| 8 | Per-module TH escapes exclusion | **Real gap** — verified: `usesTemplateHaskellOrQQ` checks only `allExtensions` (`BuildInfo.hs:288-292`), i.e. declared extensions; per-module `{-# LANGUAGE TemplateHaskell #-}` is invisible. Resolution: scan module sources for `LANGUAGE`/`OPTIONS_GHC` pragmas during the same pass that computes the module key (cheap: we already read every source), treating a hit as excluded. Documented limitation: pragmas hidden behind CPP are still undetectable. |
| 9 | Header / `.hsc` inputs not in key | Exclude components with `.hsc`, `.c2hs`, `.x`, `.y` sources **or** `cpp-options` containing `-include`/`-I`; add a test that editing a local header forces recompile. Conservative, per constraint 1. |
| 10 | `BuildFlags` ABI-hash surface | Add a `HooksABI` structure pin; correct the "no serialization surface" claim. |
| 11 | Wrong MD5 citations | Cite `Distribution.Utils.MD5.md5` / `showMD5` for content hashing; `structureHash`/`md5FromInteger` are for type structure only. |
| 12 | Store layering inconsistency | Store lives in **`Cabal`** because the hook needs it in-process and Cabal cannot depend on cabal-install. The *protocol* is copied from `Client/Store.hs`, not the module. State this explicitly as a deliberate choice with the dependency-direction rationale. |

---

## Escalations: three things I cannot decide alone

These change frozen requirements or constraint 1, so they need the human.

1. **`Compiling` → `Restored` wording.** Frozen Done-when #1 quotes
   `Compiling N modules from cache`; the design now prints `Restored …`. I
   believe `Restored` is correct (the round-1 Designer and I agree "Compiling"
   misleads when nothing compiled), but the frozen text must be amended or the
   acceptance test is unsatisfiable. **Request: amend requirements.**

2. **Dropping `cache miss (dependency M12 changed)`.** The frozen Reporting
   section names this reason; the per-module key deliberately omits dependency
   interfaces, so Cabal cannot produce it. It is not a bug — it is the design
   that makes per-module hits possible. **Request: amend requirements to drop
   that reason.**

3. **The TH exclusion trade-off (the big one).** Both the CTO and I independently
   landed on the same uncomfortable finding:
   - Excluding only *declared* TH (rev 2) leaves constraint 1 open for
     pragma-based TH — the majority style — so a non-hermetic package can get a
     stale hit.
   - Excluding pragma-detected TH closes constraint 1 but drops hit rates on
     exactly the large, slow packages the feature exists for (aeson, lens,
     servant and most codegen-heavy libraries).

   With user-level-only enablement and no per-package opt-out
   (out-of-scope #3), there is no escape valve. **Request: choose** —
   (a) strict exclusion, accept a smaller v1;
   (b) allow a per-package opt-in, amending out-of-scope #3;
   (c) accept the risk, documenting it against constraint 1.

---

## Honest gate assessment

The mechanical core is sound and empirically validated (feasibility F1–F6).
The problems across two rounds have all been in **plumbing and specification**,
not in the idea:

- round 1: serialization, CLI position, keying, layering;
- round 2: *the fixes to those* were wrong in three places, which I verified
  and corrected above.

I do not think a third automated round is a good use of effort: two of five
reviewers have never returned a result, and the remaining findings are now
either resolved with evidence or escalated as decisions only the human can make.
