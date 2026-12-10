# W0 Spike Result: Config Carrier

**Question:** Can a user-level `module-cache: True` setting reach
`setupHsBuildFlags` (and thence `Cabal.BuildFlags.buildModuleCache` → `pbci` →
`buildHaskellModules`) **without** creating a `cabal.project` field?

**Verdict: YES — with one correction to rev 3.** The carrier works, but it needs
two conversion edits that rev 3 did not identify. The spike found them.

---

## Method note (important)

The installed `cabal` is **3.16.1.0**; this tree is **Cabal 3.19 / cabal-install
3.19**. Behavioral probes of the installed binary are therefore *indicative only*
and cannot validate a change to this tree. W0 is consequently a **source-analysis**
result, traced through the actual conversion path, not an end-to-end run. The
end-to-end confirmation is W1's DoD.

---

## The verified path

```
~/.config/cabal/config  "module-cache: True"
  │
  ├─ Config.hs: configFieldDescriptions
  │    ++ toSavedConfig liftInstallFlag (installOptions ParseArgs) …   (Config.hs:1275)
  │      → SavedConfig.savedInstallFlags :: InstallFlags
  │
  ├─ ProjectConfig/Legacy.hs: legacyInstallFlags ← savedInstallFlags
  │      (Legacy.hs:934; fields registered via liftFields legacyInstallFlags,
  │       Legacy.hs:1440-1442)
  │
  ├─ ProjectConfig/Legacy.hs: convertLegacyBuildOnlyFlags  **EDIT 1**
  │      legacyInstallFlags → ProjectConfigBuildOnly.projectConfigModuleCache
  │      (mirrors installOfflineMode = projectConfigOfflineMode, Legacy.hs:886)
  │
  ├─ ProjectConfig.hs: resolveBuildTimeSettings  **EDIT 2**
  │      ProjectConfigBuildOnly → BuildTimeSettings.buildSettingModuleCache
  │      (mirrors buildSettingOfflineMode = fromFlag projectConfigOfflineMode,
  │       ProjectConfig.hs:436)
  │
  ├─ UnpackedPackage.hs: the par_strat precedent (352-354) reads buildSettings
  │
  └─ ProjectPlanning.setupHsBuildFlags  **EDIT 3**
         → Cabal.BuildFlags { buildModuleCache = … }
         → build_setupHooks → pbci (Build.hs:212) → buildHaskellModules
```

CLI side is independent and already correct:
`InstallFlags.installModuleCache` → `installOptionNames` entry →
`nixStyleOptions` (`NixStyleOptions.hs:81-86`) → `cabal build --enable-module-cache`
→ merged into `NixStyleFlags.installFlags`
(`commandLineFlagsToProjectConfig`, `Legacy.hs:430-441`), so the CLI value arrives
through the same channel.

---

## `cabal.project` stays rejected — for free

`installOptions` are **not** wholesale readable from `cabal.project`. Verified
in source: `Legacy.hs:1440-1442` registers only the explicitly
`addFields`-listed `installOptions` names — `installOfflineMode` and
`installBuildTimings` are *not* in that list, yet are still set from
`projectConfigOfflineMode` / `projectConfigBuildTimings` on the way out
(`Legacy.hs:886-887`). That asymmetry is exactly the shape we want:

- **outbound** (legacy → project config): our field converts, so the user config
  reaches `BuildTimeSettings`;
- **inbound** (project file → project config): we do *not* add an `addFields`
  entry, so `cabal.project` rejects `module-cache` and the requirement's hint
  applies.

No extra work is required to keep `cabal.project` clean; omitting one `addFields`
entry is the whole mechanism. This also confirms rev 1's instinct was right and
my round-2 correction (via `InstallFlags`) is compatible with it — but rev 3's
claim that `InstallFlags` alone suffices was **incomplete**: without EDITS 1–3
the value is parsed and then dropped.

---

## What rev 3 got wrong

| Claim in rev 3 | Reality |
|---|---|
| "`InstallFlags` … parsed into the user config … lifted into `cabal build` … Thread to the build via `BuildTimeSettings`" — implied one edit | **Three** edits needed: `convertLegacyBuildOnlyFlags`, `resolveBuildTimeSettings`, `setupHsBuildFlags`. Missing any one silently drops the value. |
| `BuildTimeSettings` is derived from `ProjectConfig` generally | It is derived from **`ProjectConfigBuildOnly`**, which is a distinct conversion (`convertLegacyBuildOnlyFlags`). The field must live there. |
| CLI and user config merge for free | True, but only because `commandLineFlagsToProjectConfig` (`Legacy.hs:430`) funnels CLI flags into the same `ProjectConfigBuildOnly`. Worth stating. |

---

## Residual risks W0 did not eliminate

1. **`ProjectConfigBuildOnly` has a `Binary`/`Structured` instance** (it rides in
   the elaborated plan / plan cache). Adding a field there is another
   structure-hash surface, like the `HooksABI` one already documented. Must be
   pinned in tests, and — per the CTO's earlier finding — a mismatched plan cache
   is a *cache*, so it re-plans rather than hard-erroring, but this needs
   confirming in W1 rather than assuming.
2. **`setupHsBuildFlags` is also used for the `setup-config`-driven path.** Its new
   parameter must default to "off" for callers that do not supply it, so a
   `Setup.hs` user sees today's behaviour (requirement constraint 4).
3. **This is static analysis.** The first real proof is W1's DoD: a debug print in
   `setupHsBuildFlags` showing a user-config `module-cache: True` arriving.

---

## Decision

**W0 passes: proceed to W1.** Cost of the three edits is small and each has a
same-file precedent to copy (`offline`, `keep-temp-files`, `build-timings`).

Rev 3 §3.4 is amended accordingly: the threading is a **three-point** change, not
a one-point one, and `ProjectConfigBuildOnly` — not `BuildTimeSettings` directly —
is where the value must be carried.

**Stop-the-project condition was not triggered.**
