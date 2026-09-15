# zBuilder Uplift Plan

## Overview

The goal of this plan is to revamp the IBM DBB community repository to support **zBuilder only** as the
build framework, dropping zAppBuild support. The work is organized into nine staged, independently
reviewable sub-tasks. The GitLab z/OS-native runner pipeline is the primary reference implementation;
other pipeline templates (Jenkins, Azure DevOps, GitHub Actions) are out of scope until the GitLab
template is fully functional and stable.

### Guiding principles

- **No packaging stage in the pipeline.** `Package` and `Publish` are embedded inside the zBuilder
  `impact` and `release` lifecycles. There is no separate pipeline packaging step.
- **Artifactory is the primary publish target.** Nexus uses the same structure with a different `type`
  value and is noted in comments only.
- **`wazideploy-generate.sh` remains.** Its package-URL computation must be simplified to remove the
  `ArtifactRepositoryHelpers.groovy` Groovy subprocess dependency.
- **One build script.** `dbbBuild.sh` (zAppBuild) and `zBuilder.sh` are consolidated into a single
  `build.sh` modeled on `zBuilder.sh`.
- **GitLab z/OS-native runner is the reference.** The new
  `Templates/GitlabCIPipeline-for-zos-native-runner/.gitlab-ci.yml` (already dropped) is the
  authoritative pipeline template for this uplift.

### Key findings that inform the design

- `zBuilder/zbuilder/` is a separate Git repo (`gitlab.dat.ibm.com/dat/zbuilder.git`) containing the
  internal IBM product configuration template. It is the canonical source for the community `build/`
  reference implementation.
- `dbb-build.yaml` already defines `Package` and `Publish` inside the `impact` and `release`
  lifecycles. The `Publish` task carries a hardcoded internal Artifactory URL and repository name that
  must be replaced with documented placeholders.
- `packagingUtilities.sh:computePackageUrl()` spawns a `groovyz ArtifactRepositoryHelpers.groovy
  --computeArchiveUrl` subprocess solely to assemble a URL string from parts already available in
  bash variables. This can be replaced by a pure-bash function.
- The new GitLab template (`zos-native-runner`) has already eliminated the `Packaging` stage (present
  in the old template). It calls `wazideploy-generate.sh` directly after build. The
  `wazideploy-generate.sh` script still calls `packagingUtilities.sh` → `ArtifactRepositoryHelpers.groovy`
  when `publish=true`. That dependency must be removed.
- `Pipeline/PackageBuildOutputs/`, `Pipeline/SimplePackageDeploy/`, and
  `Pipeline/RunIDZCodeReview/` are to be retired. `Pipeline/CreateUCDComponentVersion/` is to be
  migrated to a zBuilder task. `Pipeline/DeployUCDComponentVersion/` and
  `Pipeline/AnalyzeCodeCoverageReport/` are retained.

### Target `zBuilder/` directory layout

```
zBuilder/
├── README.md                          # Updated top-level index
├── build/                             # Reference build configuration (from zBuilder/zbuilder/)
│   ├── README.md
│   ├── dbb-build.yaml
│   ├── Languages.yaml
│   ├── Cobol.yaml
│   ├── Assembler.yaml
│   ├── BMS.yaml
│   ├── CPP.yaml
│   ├── CobolTestcase.yaml
│   ├── LinkEdit.yaml
│   ├── PLI.yaml
│   ├── REXX.yaml
│   ├── Transfer.yaml
│   ├── Db2Binds.yaml
│   ├── .gitattributes
│   └── groovy/
│       └── gitUtilsTask.groovy
├── extensions/                        # Custom tasks and language step extensions
│   ├── AddCustomDependencies/
│   ├── CheckFileExistsVariable/
│   ├── CliToBuildContext/
│   ├── CreateUCDComponentVersion/     # Migrated from Pipeline/ (Sub-Task 5)
│   ├── FileNameBaseVariable/          # Retained; superseded by DBB 3.0.3
│   ├── LanguageConfiguration/         # Retained; superseded by DBB 3.0.3
│   ├── ProcessDeletedFiles/
│   └── ReasonToBuildDocumentation/
└── MortgageApplication/               # Sample application (unchanged)
```

---

## Sub-Task 0 — Repository Sync and Branch Setup

**Status:** `[x] done`

### Intent

Before any implementation work begins, establish a clean, shared starting point on the internal
GitLab server. This involves:

1. Syncing the `gitlab` remote (`http://gitlab.dat.ibm.com/dat/dbb.git`) with the latest state of
   `upstream` (`https://github.com/IBM/dbb.git`) so that the `simplify/community-templates` project
   branch is available as the integration branch for this uplift.
2. Checking out `simplify/community-templates` locally from `gitlab`.
3. Ensuring the z/OS USS working copy at `/u/gitlabr/zdevops` on the `ztec.rse` Zowe profile is
   updated to track the same branch for pipeline testing.

All implementation feature branches in subsequent sub-tasks are branched from
`simplify/community-templates` and merged back into it via pull/merge requests on the internal
GitLab server. The `gitlab` remote is the authoritative push target for this work.

### Remote topology

| Remote name | URL | Role |
|---|---|---|
| `upstream` | `https://github.com/IBM/dbb.git` | Public IBM community repo — source of truth for `simplify/community-templates` |
| `origin` | `https://github.com/dennis-behm/dbb.git` | Personal GitHub fork |
| `gitlab` | `http://gitlab.dat.ibm.com/dat/dbb.git` | Internal GitLab — test bed and integration target |
| `internal` | `https://github.ibm.com/zDevOps-Acceleration/dbb.git` | Internal GitHub Enterprise |

The `gitlab` remote is already registered in `.git/config` but has never been fetched — no
`gitlab/*` refs exist locally yet.

### Branch strategy for this uplift

```
gitlab/simplify/community-templates          ← integration branch (merge target for all sub-tasks)
  └── feature/st1-zbuilder-layout            ← Sub-Task 1
  └── feature/st2-build-reference-impl       ← Sub-Task 2
  └── feature/st3-package-url-simplify       ← Sub-Task 3
  └── feature/st4-build-sh                   ← Sub-Task 4
  └── feature/st5-baseline-redesign          ← Sub-Task 5
  └── feature/st6-retire-pipeline-scripts    ← Sub-Task 6
  └── feature/st7-gitlab-template            ← Sub-Task 7
  └── feature/st8-readme-housekeeping        ← Sub-Task 8
```

Each feature branch is:
- Created locally from `simplify/community-templates`
- Pushed to `gitlab` before any z/OS USS testing
- Merged into `gitlab/simplify/community-templates` via GitLab MR after testing

### Expected Outcomes

- `upstream/simplify/community-templates` is fetched locally.
- `gitlab/simplify/community-templates` exists and is up to date with `upstream`.
- A local tracking branch `simplify/community-templates` exists, tracking `gitlab/simplify/community-templates`.
- The z/OS USS checkout at `/u/gitlabr/zdevops` on Zowe profile `ztec.rse` is on branch
  `simplify/community-templates` and is current.
- Feature branch naming convention is agreed and documented (see Branch strategy above).

### Todo List

- [ ] Fetch `upstream` to get the latest `simplify/community-templates` ref:
  ```sh
  git fetch upstream
  ```
- [ ] Push `upstream/simplify/community-templates` to `gitlab`:
  ```sh
  git push gitlab upstream/simplify/community-templates:refs/heads/simplify/community-templates
  ```
- [ ] Create and check out a local tracking branch:
  ```sh
  git fetch gitlab
  git checkout --track gitlab/simplify/community-templates
  ```
- [ ] Verify the USS checkout is on the correct branch and up to date via Zowe:
  ```sh
  zowe rse issue unix-shell "cd /u/gitlabr/zdevops && git fetch gitlab && git checkout simplify/community-templates && git pull gitlab simplify/community-templates" --user ... --password ... --cwd /u/gitlabr/zdevops
  ```
  (Replace credentials with the configured Zowe profile `ztec.rse` values or use `--user $RSEAPI_USER --password $RSEAPI_PASSWORD`)
- [ ] Confirm USS working copy state:
  ```sh
  zowe rse issue unix-shell "cd /u/gitlabr/zdevops && git status && git log --oneline -3" --cwd /u/gitlabr/zdevops
  ```
- [ ] For each subsequent sub-task, create its feature branch from `simplify/community-templates`:
  ```sh
  git checkout simplify/community-templates
  git pull gitlab simplify/community-templates
  git checkout -b feature/st<N>-<short-name>
  # ... implement ...
  git push gitlab feature/st<N>-<short-name>
  ```

### Relevant Context

- `.git/config` line 276–278: `gitlab` remote is registered at `http://gitlab.dat.ibm.com/dat/dbb.git`
- `.git/packed-refs`: no `gitlab/*` refs present — remote has not been fetched yet
- `upstream/main` is at commit `e71ffc2979724f3e778f3af4a0e90b587fa62c69` (from packed-refs)
- `simplify/community-templates` exists on `upstream` (referenced in root `README.md` line 26)
  but is not yet present locally or on `gitlab`
- USS path: `/u/gitlabr/zdevops` on Zowe RSE profile `ztec.rse`
- The GitLab pipeline tag `zos-native` is used by the runner configured on this internal GitLab
  instance — the USS checkout at `/u/gitlabr/zdevops` is the working directory for pipeline test runs

---

## Sub-Task 1 — Reorganize `zBuilder/` Directory Layout

**Status:** `[x] done`

### Intent

Restructure the `zBuilder/` directory into three clearly separated concerns: `build/` for the
reference build configuration, `extensions/` for custom tasks and language step extensions, and
`MortgageApplication/` for the sample application. This makes the repository easier to navigate
and aligns the layout with how users consume the assets: they configure `build/`, optionally adopt
`extensions/`, and reference `MortgageApplication/` for IDE user-build examples.

The `zBuilder/zbuilder/` internal repo directory is not moved — it is left in place as the upstream
source and is explicitly excluded from the new layout.

### Expected Outcomes

- All seven existing extension directories (`AddCustomDependencies`, `CheckFileExistsVariable`,
  `CliToBuildContext`, `FileNameBaseVariable`, `LanguageConfiguration`, `ProcessDeletedFiles`,
  `ReasonToBuildDocumentation`) are moved under `zBuilder/extensions/`.
- `FileNameBaseVariable` and `LanguageConfiguration` retain their existing READMEs unchanged;
  a note is added to each that the capability was delivered as a product feature in DBB 3.0.3.
- `MortgageApplication/` stays at the same path (`zBuilder/MortgageApplication/`) — no content
  changes.
- `zBuilder/README.md` is rewritten as a top-level index referencing all three sub-directories.
- All cross-references within individual extension READMEs that use relative paths are updated
  to remain valid under the new `extensions/` prefix.

### Todo List

- [ ] Move `zBuilder/AddCustomDependencies/` → `zBuilder/extensions/AddCustomDependencies/`
- [ ] Move `zBuilder/CheckFileExistsVariable/` → `zBuilder/extensions/CheckFileExistsVariable/`
- [ ] Move `zBuilder/CliToBuildContext/` → `zBuilder/extensions/CliToBuildContext/`
- [ ] Move `zBuilder/FileNameBaseVariable/` → `zBuilder/extensions/FileNameBaseVariable/`; add
      DBB 3.0.3 superseded note to its `README.md`
- [ ] Move `zBuilder/LanguageConfiguration/` → `zBuilder/extensions/LanguageConfiguration/`; add
      DBB 3.0.3 superseded note to its `README.md`
- [ ] Move `zBuilder/ProcessDeletedFiles/` → `zBuilder/extensions/ProcessDeletedFiles/`
- [ ] Move `zBuilder/ReasonToBuildDocumentation/` → `zBuilder/extensions/ReasonToBuildDocumentation/`
- [ ] Audit all moved extension READMEs for relative path references that break under `extensions/`
      and update them
- [ ] Rewrite `zBuilder/README.md` as a top-level index with three sections: `build/`,
      `extensions/`, `MortgageApplication/`; include the existing extension table content under
      `extensions/`
- [ ] Update root `README.md` content table entries that link into `zBuilder/` to use the new paths

### Relevant Context

- extensions currently link to each other and to `zBuilder/zbuilder/` docs — check for relative
  `../` paths in each extension's README
- `zBuilder/CliToBuildContext/README.md` documents copying `CliToBuildContext.groovy` to
  `$DBB_BUILD/groovy/` — no path changes needed for that instruction
- `MortgageApplication/dbb-app.yaml` references `zBuilder/zbuilder/dbb-build.yaml` implicitly
  (via `additionalDependencies`) — no file path changes affect this

---

## Sub-Task 2 — zBuilder Build Reference Implementation

**Status:** `[x] done`

### Intent

Populate `zBuilder/build/` with the working build framework configuration from `zBuilder/zbuilder/`.
Retain existing working configurations (dataset names, GitLab runner config, Artifactory settings) to
support ongoing testing across the uplift tasks. A subsequent task (Sub-Task 9) will introduce
placeholders and sanitize values prior to publishing changes.

This sub-task depends on Sub-Task 1 (the `build/` directory is created as part of the new layout).

### Expected Outcomes

- `zBuilder/build/` exists with all files from `zBuilder/zbuilder/` populated and verified.
- `Db2Binds.yaml` is included with documentation explaining why it is intentionally not in `Languages.yaml`.
- `groovy/gitUtilsTask.groovy` is included and its deployment instruction documented.
- A `README.md` explains the directory layout, how to install the configuration into `$DBB_BUILD`,
  and the purpose of each file and lifecycle.
- The `zBuilder/zbuilder/` directory is not modified or committed.

### Todo List

- [x] Create `zBuilder/build/` directory structure and remove `.gitkeep`
- [x] Copy all build configuration files (`dbb-build.yaml`, `Languages.yaml`, `Cobol.yaml`,
      `Assembler.yaml`, `BMS.yaml`, `CPP.yaml`, `CobolTestcase.yaml`, `LinkEdit.yaml`, `PLI.yaml`,
      `REXX.yaml`, `Transfer.yaml`, `.gitattributes`) to `zBuilder/build/`
- [x] Copy `Db2Binds.yaml` and add a comment explaining it is not included in `Languages.yaml` by
      design (user-build only; include explicitly in `dbb-app.yaml` or lifecycle if pipeline Db2 bind is required)
- [x] Copy `groovy/gitUtilsTask.groovy` and document placement in `$DBB_BUILD/groovy/`
- [x] Write `zBuilder/build/README.md` covering purpose, installation, configuration files overview,
      lifecycles, `Db2Binds.yaml` notes, and Publish task options

### Relevant Context

- Source: `zBuilder/zbuilder/` (separate git repo, do not modify)
- Hardcoded values to replace in `dbb-build.yaml`:
  - `db2Conf: /var/dbb/config/db2Connection_GitLab.conf` (line 188)
  - `url: http://10.3.20.231:8081/artifactory` (line 220)
  - `repositoryName: ${APPLICATION}-gitlabr-repo-local` (line 222)
- `Db2Binds.yaml` is not in `Languages.yaml` include list — this is intentional and must be documented
- `gitUtilsTask.groovy` uses `com.ibm.dbb.task.TaskScript` base class (not `ScriptLoader`)

---

## Sub-Task 3 — Simplify Package URL Computation in `wazideploy-generate.sh`

**Status:** `[x] done`

### Intent

Remove the dependency on `ArtifactRepositoryHelpers.groovy` for computing the artifact repository
URL inside `wazideploy-generate.sh`. The URL is a simple string assembled from variables that are
already available in bash. Replace the Groovy subprocess call with a pure-bash function in
`packagingUtilities.sh`.

The URL pattern (already documented in `packagingUtilities.sh`) is:

```
# Release:
<artifactRepositoryUrl>/<artifactRepositoryName>/release/<releaseIdentifier>/<App>-<releaseIdentifier>-<buildIdentifier>.tar

# Build (snapshot):
<artifactRepositoryUrl>/<artifactRepositoryName>/build/<Branch>/<App>-<buildIdentifier>.tar
```

This pattern is sufficient to construct the full URL entirely in bash.

### Expected Outcomes

- `packagingUtilities.sh:computePackageUrl()` no longer invokes `groovyz` or references
  `ArtifactRepositoryHelpers.groovy`.
- A new bash function assembles the URL from: `artifactRepositoryUrl`, `artifactRepositoryName`,
  `artifactRepositoryDirectory`, `artifactVersionName`, `tarFileName` — all of which are already
  set by `getReleasePackageConfiguration()` or `getPreliminaryPackageConfiguration()` before
  `computePackageUrl()` is called.
- `wazideploy-generate.sh` behavior is unchanged from the pipeline's perspective.
- `packagingUtilities.sh` no longer references
  `${SCRIPT_HOME}/../../Pipeline/PackageBuildOutputs/ArtifactRepositoryHelpers.groovy`.
- The validation check for `artifactRepositoryHelpersScript` file existence is removed.

### Todo List

- [x] In `packagingUtilities.sh`, replace `computePackageUrl()` with a pure-bash implementation:
  ```bash
  computePackageUrl() {
      getArtifactRepositoryName
      if [ -z "${artifactRepositoryUrl}" ] || [ -z "${artifactRepositoryName}" ] \
         || [ -z "${artifactRepositoryDirectory}" ] || [ -z "${artifactVersionName}" ] \
         || [ -z "${tarFileName}" ]; then
          rc=8
          echo $PGM": [ERROR] Cannot compute artifact URL: missing required variables. rc=${rc}"
      else
          artifactRepositoryAbsoluteUrl="${artifactRepositoryUrl}/${artifactRepositoryName}/${artifactRepositoryDirectory}/${artifactVersionName}/${tarFileName}"
          echo $PGM": [INFO] Computation of Archive Url completed. rc=${rc}"
      fi
  }
  ```
- [x] Remove the `artifactRepositoryHelpersScript` variable and its file-existence validation from
  `computePackageUrl()`
- [x] Verify that `artifactRepositoryUrl` is correctly sourced from `pipelineBackend.config`
  (confirm the config variable name matches what `packagingUtilities.sh` reads)
- [x] Update `pipelineBackend.config` if the Artifactory base URL config variable needs
  renaming or a clarifying comment
- [x] Add a comment in `packagingUtilities.sh` documenting the assembled URL pattern for both
  release and build conventions

### Relevant Context

- `packagingUtilities.sh:computePackageUrl()` lines 61–116 — current Groovy-subprocess implementation
- `packagingUtilities.sh:getReleasePackageConfiguration()` lines 7–25 — sets `artifactRepositoryDirectory`, `artifactVersionName`, `tarFileName`
- `packagingUtilities.sh:getPreliminaryPackageConfiguration()` lines 29–51 — same for build/snapshot
- `wazideploy-generate.sh` lines 481–503 — calls `getArchiveLocation()` which calls `computePackageUrl()`
- `pipelineBackend.config` must expose `artifactRepositoryUrl` (verify exact variable name)

---

## Sub-Task 4 — Consolidate Build Scripts: `zBuilder.sh`

**Status:** `[x] done`

### Intent

Replace `dbbBuild.sh` (zAppBuild wrapper) and the old `zBuilder.sh` (zBuilder wrapper) with a
single, simplified `zBuilder.sh` that wraps the native zBuilder `dbb build` command directly.
The name `zBuilder.sh` is retained so that existing pipeline references remain valid.
`dbbBuild.sh`, `packageBuildOutputs.sh`, and `utilities/dbbBuildUtils.sh` are retired.

### Expected Outcomes

- `Templates/Common-Backend-Scripts/zBuilder.sh` is replaced with the new consolidated version.
- It accepts the same core options (`-w`, `-a`, `-b`, `-p`, `-q`, `-t`, `-i`, `-r`, `-u`, `-s`,
  `-v`) with any zAppBuild-specific flags removed.
- Branch/lifecycle/HLQ computation is handled by `utilities/dbbzBuilderUtils.sh` (unchanged).
- `packageBuildOutputs.sh` is deleted (packaging is now inside the zBuilder lifecycle).
- `utilities/packagingUtilities.sh` is retained (still used by `wazideploy-generate.sh`).
- `utilities/dbbBuildUtils.sh` is deleted (zAppBuild-specific).
- `dbbBuild.sh` is deleted.
- No GitLab template changes needed — the call already uses `zBuilder.sh`.
- `pipelineBackend.config` has zAppBuild-specific settings removed or clearly marked as retired.

### Todo List

- [x] Replace `Templates/Common-Backend-Scripts/zBuilder.sh` with the new consolidated version:
  - Retain the `#!/bin/env bash` shebang, `Help()` function, `Maintenance Log` header, manual `rc`
    propagation pattern
  - Remove any zAppBuild-specific flags or logic
  - Remove the separate `packageBuildOutputs.sh` invocation path (no longer needed)
  - Source `utilities/dbbzBuilderUtils.sh` for lifecycle/HLQ computation
  - Pass `--build-id`, `--release-id`, `--arid`, `--arpf` to `dbb build`
- [x] Delete `Templates/Common-Backend-Scripts/dbbBuild.sh`
- [x] Delete `Templates/Common-Backend-Scripts/packageBuildOutputs.sh`
- [x] Delete `Templates/Common-Backend-Scripts/utilities/dbbBuildUtils.sh`
- [ ] Update `pipelineBackend.config`: remove or comment out `zAppBuild`, `zAppBuildPropFiles`,
      and UCD-packaging settings that no longer apply; add a clear header marking the file as
      zBuilder-only
- [ ] Update `Templates/Common-Backend-Scripts/README.md` script inventory table

### Relevant Context

- `utilities/dbbzBuilderUtils.sh` — retained as-is; contains `computeBuildConfiguration()`,
  `getBaselineReference()`, `getMergeBaseCommit()`, `writezBuilderOverride()`
- `pipelineBackend.config` zAppBuild settings block: `zAppBuild`, `zAppBuildPropFiles` variables

---

## Sub-Task 5 — Baseline Reference Redesign: From `baselineReference.config` to `dbb-app.yaml`

**Status:** `[x] done`

### Intent

Today the CBS computes the `--baselineRef` argument for the `dbb build impact` command in
`utilities/dbbzBuilderUtils.sh:computeBuildConfiguration()`. This function reads a
**per-application flat-property file** (`application-conf/baselineReference.config`) that maps
branch names to Git refs (tags or commits):

```
main=refs/tags/rel-2.1.0
release/rel-2.1.0=refs/tags/rel-2.1.0
epic/implementAI=refs/tags/rel-2.1.0
```

This design was intentionally shared between zAppBuild and zBuilder so both frameworks could use
the same CBS utility. With zAppBuild dropped, **the baseline reference becomes a pure zBuilder
concern**. zBuilder's `ImpactAnalysis` task accepts `mainBuildBranch` and `baselineRef` as
first-class build context variables that can be expressed directly in `dbb-app.yaml` using the
`select:` conditional syntax — the same syntax already used in `Cobol.yaml` for `deployType`.

This sub-task is an **analysis and design** task. It must produce a concrete recommendation and
reference configuration before `build.sh` (Sub-Task 4) is written, because the outcome determines
whether `dbbzBuilderUtils.sh` is retained, simplified, or retired.

### Current mechanism — how baseline resolution works today

Three distinct cases are handled in `dbbzBuilderUtils.sh:computeBuildConfiguration()`:

| Branch pattern | Baseline source | How passed to zBuilder |
|---|---|---|
| `main`, `release/*`, `epic/*` | Read `baselineReference.config` for the matching branch key | `--baselineRef refs/tags/rel-x.y.z` on CLI |
| `feature/*` (merge-base mode) | `git merge-base <branch> origin/main` computed at pipeline time | `--baselineRef <commit-sha>` on CLI |
| `feature/*` (cumulative mode) | `origin/main` or `origin/epic/<name>` | `--baselineRef origin/main` on CLI |
| `hotfix/release/<name>/*` | Same as feature, with `origin/release/<name>` as base | `--baselineRef origin/release/<name>` on CLI |

The `mainBuildBranch` override (for `hotfix/*` and `feature/epic/*` branches) is written to a
temporary YAML file via `writezBuilderOverride()` and passed to `dbb build` as an additional config
file, so the `MetadataInit` task reads the correct dependency database branch.

### What zBuilder's `dbb-app.yaml` `select:` syntax can express

The `select:` conditional on a variable in `dbb-app.yaml` evaluates **build context variables**
at task execution time. The build context exposes `${BRANCH}` (the current Git branch),
`${LIFECYCLE}` and any CLI-injected variables. This means:

```yaml
- task: ImpactAnalysis
  variables:
    - name: baselineRef
      select:
        - condition: ${BRANCH} == "main"
          value: "refs/tags/rel-2.1.0"        # <-- still hardcoded per release
        - condition: ${BRANCH} =~ "release/.*"
          value: "refs/tags/rel-2.1.0"
        - condition: ${BRANCH} =~ "epic/.*"
          value: "refs/tags/rel-2.1.0"
```

**What this can replace:** The file-read logic for `main`, `release/*`, and `epic/*` branches — but
only if the tag value is acceptable to be configured in `dbb-app.yaml`. This is semantically
equivalent to what `baselineReference.config` provides, but expressed in YAML, version-controlled
with the application, and directly interpreted by zBuilder without a shell intermediary.

**What it cannot replace without a dynamic value:** The `feature/*` and `hotfix/*` merge-base
computation, because `git merge-base` must be run at pipeline time to produce a commit SHA that
changes with every commit. The `BRANCH` variable is available in context but `git` commands are
not executable inside `dbb-app.yaml` variable expressions.

### Design options

**Option A — Full migration: `dbb-app.yaml` owns all static baseline references; CBS computes merge-base only**

- Move `main`, `release/*`, `epic/*` baseline refs into `ImpactAnalysis` variable `select:` blocks
  in `dbb-app.yaml`.
- The application team updates `dbb-app.yaml` (not `baselineReference.config`) when a new release
  tag is cut — this happens already in the `3-Create next release version` GitLab job.
- The CBS `build.sh` computes `git merge-base` for `feature/*` and `hotfix/*` branches and passes
  it as a CLI override: `dbb build impact --baselineRef <sha>`. All other branches pass no
  `--baselineRef` — zBuilder reads it from `dbb-app.yaml`.
- `getBaselineReference()` in `dbbzBuilderUtils.sh` is deleted. `getMergeBaseCommit()` is retained.
- `baselineReference.config` is retired from the application repository.
- `baselineReferenceLocation` is removed from `pipelineBackend.config`.

**Option B — Hybrid: `dbb-app.yaml` owns baseline refs; CBS passes merge-base AND a `--baselineRef` CLI override that wins for feature branches**

Same as Option A, but the `select:` block in `dbb-app.yaml` includes a catch-all for
`feature/*`/`hotfix/*` that defaults to a safe value (e.g., `origin/main`), which the CBS then
overrides at runtime via `--baselineRef <sha>`. This makes `dbb-app.yaml` self-contained for IDE
user builds that don't go through the CBS.

**Option C — No change to baseline ownership; only simplify the file format**

Keep `baselineReference.config` in the application repository, but replace the `grep`/`awk`
file-read in `getBaselineReference()` with a zBuilder `dbb-app.yaml` variable that is read
directly by zBuilder — effectively making it a YAML-native file. This avoids the CBS
knowing about baseline refs entirely.

### Recommendation

**Option B** is the recommended approach. It preserves self-contained IDE user build behavior
(zBuilder can resolve a reasonable baseline from `dbb-app.yaml` without the CBS), eliminates
`baselineReference.config` as a separate file artifact that must be updated in sync with release
tags, and reduces the CBS to only one runtime computation (merge-base for feature/hotfix branches).
The `3-Create next release version` GitLab job already performs a `git commit` to the application
repo — updating `dbb-app.yaml` in that same commit is a natural extension.

### Expected Outcomes

- `dbb-app.yaml` contains an `ImpactAnalysis` variable block with `select:` conditions for
  `main`, `release/*`, and `epic/*` branches pointing to their respective baseline tags.
- A `mainBuildBranch` variable override block in `dbb-app.yaml` handles the `hotfix/*` and
  `feature/epic/*` cases (replaces `writezBuilderOverride()`).
- `build.sh` calls `git merge-base` only for `feature/*` and `hotfix/*` branches and passes the
  result as `--baselineRef`; for all other branches it passes no `--baselineRef`.
- `getBaselineReference()` in `dbbzBuilderUtils.sh` is deleted.
- `writezBuilderOverride()` in `dbbzBuilderUtils.sh` is deleted (replaced by `dbb-app.yaml`
  static `mainBuildBranch` selects).
- `baselineReference.config` is removed from the sample application repository.
- `baselineReferenceLocation` is removed from `pipelineBackend.config`.
- The `3-Create next release version` GitLab job is extended to update the baseline tag value in
  `dbb-app.yaml` in addition to (or instead of) `baselineReference.config`.
- A reference `dbb-app.yaml` snippet documenting the pattern is added to `zBuilder/build/README.md`.

### Design Decision

The `baselineRef` variable cannot be configured inside `dbb-app.yaml` (no supported attribute).
The approach adopted is **Option D revised**: a standalone `baselineRef.yaml` file, co-located with
`dbb-app.yaml` in the application repository (under `application-conf/`). It replaces the flat
`baselineReference.config` property file with a structured YAML schema that:

- Expresses all long-lived branch baseline refs in a `long-lived-branches:` map
- Moves `featureBranchBuildBehaviour` from `pipelineBackend.config` into the application repo
  as `topic-branch-behaviour:`, making it an application-level decision
- Remains parseable by `grep`/`awk` on z/OS USS (no `yq` required)
- Is updated by the same `sed`/`iconv`/`chtag`/`git` pipeline flow as before

### Todo List

- [x] Create `Templates/Common-Backend-Scripts/samples/baselineRef.yaml` with YAML schema
      (replaces `baselineReference.config`)
- [x] Update `pipelineBackend.config`: point `baselineReferenceLocation` at `baselineRef.yaml`;
      remove `featureBranchBuildBehaviour` (now owned by `baselineRef.yaml`)
- [x] Update `utilities/dbbzBuilderUtils.sh`: read `topic-branch-behaviour` from `baselineRef.yaml`;
      update `getBaselineReference()` to parse YAML key-value syntax
- [x] Update `computeReleaseVersion.sh`: update `getBaselineReference()` to parse `baselineRef.yaml`
- [x] Update GitLab `3-Create next release version` job to target `baselineRef.yaml` with
      updated `sed` patterns matching the YAML `value:` format
- [x] Remove `baselineReference.config` from `Templates/Common-Backend-Scripts/samples/`

### Relevant Context

- `utilities/dbbzBuilderUtils.sh:computeBuildConfiguration()` — full current implementation
- `utilities/dbbzBuilderUtils.sh:getBaselineReference()` lines 235–261 — reads `baselineReference.config` via `grep`/`awk`
- `utilities/dbbzBuilderUtils.sh:writezBuilderOverride()` lines 328–340 — writes temporary `dbb-app.yaml` override for `mainBuildBranch`
- `Templates/Common-Backend-Scripts/samples/baselineReference.config` — the flat-property file being replaced
- `pipelineBackend.config:baselineReferenceLocation` line 79 — path to the config file, relative to `AppDir`
- `zBuilder/MortgageApplication/dbb-app.yaml` — the application config that will own baseline refs
- `zBuilder/zbuilder/dbb-build.yaml:ImpactAnalysis` task — `baselineRef` is a documented CLI option on the `impact` lifecycle (lines 57–64)
- `zBuilder/zbuilder/dbb-build.yaml:MetadataInit` — `mainBuildBranch` can be overridden per application
- GitLab template `3-Create next release version` job (lines 363–458) — already does `iconv`, `chtag`, `git commit`, `git push` to update `baselineReference.config`; this job will be updated to modify `dbb-app.yaml` instead

---

## Sub-Task 6 — Retire and Migrate Pipeline/ Groovy Scripts

**Status:** `[x] complete`

### Intent

Apply the agreed disposition for each script in `Pipeline/`:

| Script | Action |
|--------|--------|
| `PackageBuildOutputs/` | **Retire** — fully remove |
| `SimplePackageDeploy/` | **Retire** — fully remove |
| `RunIDZCodeReview/` | **Retire** — fully remove (future replacement is a zBuilder task for zCodeScan, out of scope here) |
| `CreateUCDComponentVersion/` | **Migrate** — convert to a zBuilder custom Groovy task |
| `DeployUCDComponentVersion/` | **Retain** — keep as a Groovy script sample, no changes |
| `AnalyzeCodeCoverageReport/` | **Retain** — keep as-is |

For `CreateUCDComponentVersion`, the migration converts `dbb-ucd-packaging.groovy` from a
standalone `ScriptLoader` script into a zBuilder custom Groovy task using `TaskScript` as the
base class, placed under `zBuilder/extensions/CreateUCDComponentVersion/`.

### Expected Outcomes

- `Pipeline/PackageBuildOutputs/`, `Pipeline/SimplePackageDeploy/`, `Pipeline/RunIDZCodeReview/`
  directories are deleted.
- `Pipeline/CreateUCDComponentVersion/` is retired in place; a new
  `zBuilder/extensions/CreateUCDComponentVersion/` directory contains the migrated zBuilder task.
- The migrated task reads build context variables (application, branch, HLQ, build report path)
  from the zBuilder build context rather than CLI arguments.
- A `README.md` for the new task documents how to wire it into `dbb-build.yaml` as a post-`Languages`
  task.
- Root `README.md` content table is updated.

### Todo List

- [ ] Delete `Pipeline/PackageBuildOutputs/`
- [ ] Delete `Pipeline/SimplePackageDeploy/`
- [ ] Delete `Pipeline/RunIDZCodeReview/`
- [ ] Create `zBuilder/extensions/CreateUCDComponentVersion/` directory
- [ ] Write `zBuilder/extensions/CreateUCDComponentVersion/CreateUCDComponentVersion.groovy`:
  - Use `@groovy.transform.BaseScript com.ibm.dbb.groovy.TaskScript baseScript`
  - Read application, branch, HLQ, UCD component, buztool path from build context variables
    (e.g. `config.getStringVariable("APPLICATION")`)
  - Port the shiplist-generation and `buztool.sh` invocation logic from
    `Pipeline/CreateUCDComponentVersion/dbb-ucd-packaging.groovy`
  - Return `0` on success, non-zero on error (consistent with zBuilder task contract)
- [ ] Write `zBuilder/extensions/CreateUCDComponentVersion/README.md`: purpose, required build
      context variables, example `dbb-build.yaml` task entry, pre-requisites (buztool, UCD component)
- [ ] Retire `Pipeline/CreateUCDComponentVersion/` — move to archive comment in root README or delete
- [ ] Update root `README.md` content table

### Relevant Context

- `Pipeline/CreateUCDComponentVersion/dbb-ucd-packaging.groovy` — source logic to port
- `zBuilder/zbuilder/groovy/gitUtilsTask.groovy` — canonical example of `TaskScript` base class
  pattern and build context variable access (`config.getStringVariable(...)`, `config.setVariable(...)`)
- `TaskScript` base class differs from `ScriptLoader`: no `@Field` helper loading, direct `config`
  object access, return integer status

---

## Sub-Task 7 — GitLab z/OS-Native Runner Template: Review and Finalize

**Status:** `[ ] pending`

### Intent

Review the already-updated `Templates/GitlabCIPipeline-for-zos-native-runner/.gitlab-ci.yml`
against the agreed zBuilder-only design, identify gaps and issues, and produce a clean final
version. This is the reference template from which other pipeline templates will be uplifted.

### Expected Outcomes

- The template calls `build.sh` (from Sub-Task 4) instead of `zBuilder.sh`. Baseline ref computation is simplified per Sub-Task 5.
- The `Packaging` stage is absent (it is already gone in the new template — confirm).
- `wazideploy-generate.sh` is called with `-I` (buildIdentifier) and `-R` (releaseIdentifier)
  as appropriate; the deprecated `-b` (branch) flag is not used.
- `computeReleaseVersion.sh` is called once per pipeline run, not duplicated across jobs
  (currently called in both `Build application` and `1-Generate Deployment Plan`).
- The `releaseVersion` value is passed between jobs via a GitLab dotenv artifact rather than
  recomputed.
- The template's README is updated to reflect the zBuilder-only design, required CBS environment
  variables, and the `AutomationToken` CI variable requirement.
- `.gitlab-ci.yml_old` is deleted.

### Todo List

- [ ] Audit the new `.gitlab-ci.yml` for any remaining references to `zBuilder.sh`,
      `packageBuildOutputs.sh`, or `dbbBuild.sh`; update to `build.sh`
- [ ] Confirm `Packaging` stage is absent — it is still listed in `stages:` but has no jobs;
      remove it from the `stages:` list
- [ ] Fix `computeReleaseVersion.sh` duplication: extract into the `Build application` job only;
      export `releaseVersion` via a dotenv artifact:
      - Write `releaseVersion` to a `build.env` file as `releaseVersion=rel-x.y.z`
      - Declare `artifacts: reports: dotenv: build.env` on the `Build application` job
      - Remove the duplicate `computeReleaseVersion.sh` call from `1-Generate Deployment Plan`
      - Downstream jobs receive `releaseVersion` automatically via GitLab dotenv injection
- [ ] Standardize the `releaseVersion` extraction `awk` pattern — the `Build application` job
      (line 107) and `1-Generate Deployment Plan` (line 180) use different `awk` expressions for
      the same output; use one consistent pattern
- [ ] Verify `wazideploy-generate.sh` invocations use `-I ${CI_PIPELINE_ID}` and `-R ${releaseVersion}`
      not the deprecated `-b` flag
- [ ] Review and update `Templates/GitlabCIPipeline-for-zos-native-runner/README.md`
- [ ] Delete `Templates/GitlabCIPipeline-for-zos-native-runner/.gitlab-ci.yml_old`

### Relevant Context

- New template: `Templates/GitlabCIPipeline-for-zos-native-runner/.gitlab-ci.yml`
- `computeReleaseVersion.sh` duplication: line 96 (Build job) vs line 176 (Generate Deployment Plan)
  — both parse the same output with inconsistent `awk` patterns
- `wazideploy-generate.sh` deprecated `-b` flag prints a warning (line 333 of the script)
- GitLab dotenv artifacts: `artifacts: reports: dotenv: build.env` — variables written to
  `build.env` as `KEY=VALUE` are injected into all downstream jobs automatically

---

## Sub-Task 8 — Update Root README and Repository Housekeeping

> **Note:** Previously listed as Sub-Task 7 — renumbered to accommodate Sub-Task 7 (GitLab template).

**Status:** `[ ] pending`

### Intent

Update the root `README.md` to reflect the new repository state: retired scripts removed from the
content table, new assets added with correct paths under the new `zBuilder/` layout, and the branch
strategy note updated. Clean up any remaining references to zAppBuild in documentation.

### Expected Outcomes

- Root `README.md` content table reflects the current asset set accurately, using the new
  `zBuilder/build/`, `zBuilder/extensions/`, `zBuilder/MortgageApplication/` paths.
- The `## Versions` note about the upcoming `groovy-based` branch is updated to reflect that the
  transition to zBuilder-only on `main` is now complete (or in progress, as appropriate).
- `AGENTS.md` is updated to reflect retired scripts and the new `zBuilder/build/` layout.
- Any remaining `zAppBuild`-specific documentation in `Templates/Common-Backend-Scripts/README.md`
  is removed or clearly marked as historical.

### Todo List

- [ ] Update root `README.md`: remove retired Pipeline entries (`PackageBuildOutputs`,
      `SimplePackageDeploy`, `RunIDZCodeReview`), add `zBuilder/build/` and
      `zBuilder/extensions/` sub-entries (including `CreateUCDComponentVersion`), update Versions section
- [ ] Update `Templates/Common-Backend-Scripts/README.md`: update script inventory (replace
      `dbbBuild.sh`/`zBuilder.sh` with `build.sh`, remove `packageBuildOutputs.sh`), remove all
      zAppBuild references
- [ ] Update `AGENTS.md`: remove retired scripts, add `build.sh`, update `zBuilder/` layout section
- [ ] Search for any remaining `dbbBuild.sh`, `zBuilder.sh`, `packageBuildOutputs.sh` references
      in documentation files and update them

---

## Sub-Task 9 — Sanitize Internal Values Before Publishing

**Status:** `[ ] pending`

### Intent

This is the **last sub-task before merging `simplify/community-templates` into `main`**. Internal
environment-specific values that were kept in place throughout development (to keep the configuration
immediately testable on the internal GitLab) must be replaced with documented placeholders before
the branch is published to the public community repository.

The values to replace are known precisely from reading the source files during development.

### Values to replace in `zBuilder/build/Languages.yaml`

| Variable name | Current internal value | Placeholder |
|---|---|---|
| `MACLIB` | `SYS1.MACLIB` | `<MACLIB>` |
| `SCEELKED` | `CEE.SCEELKED` | `<SCEELKED>` |
| `SCEESAMP` | `CEE.SCEESAMP` | `<SCEESAMP>` |
| `SASMMOD1` | `HLASM.SASMMOD1` | `<SASMMOD1>` |
| `SIGYCOMP` | `COBOL.V6R4.SIGYCOMP` | `<SIGYCOMP>` |
| `SDFHMAC` | `CICSTS.V5R4.CICS.SDFHMAC` | `<SDFHMAC>` |
| `SDFHCOB` | `CICSTS.V5R4.CICS.SDFHCOB` | `<SDFHCOB>` |
| `SDFHLOAD` | `CICSTS.V5R4.CICS.SDFHLOAD` | `<SDFHLOAD>` |
| `SDSNLOAD` | `DBC0CFG.DB2.V12.SDSNLOAD` | `<SDSNLOAD>` |
| `SEQASAMP` | `DEBUG.V17.SEQASAMP` | `<SEQASAMP>` |
| `SCSQCOBC` | `WMQ.V9R4.SCSQCOBC` | `<SCSQCOBC>` |
| `SCSQLOAD` | `WMQ.V9R4.SCSQLOAD` | `<SCSQLOAD>` |

Each placeholder line must be accompanied by an inline comment with a generic example, e.g.:
```yaml
value: <SIGYCOMP> # COBOL compiler library, e.g. COBOL.V6R1M0.SIGYCOMP
```

### Values to replace in `zBuilder/build/dbb-build.yaml`

| Location | Current internal value | Replacement |
|---|---|---|
| `MetadataInit.db2Conf` | `/var/dbb/config/db2Connection_GitLab.conf` | `<DB2_CONNECTION_CONF> # Absolute path to the Db2 connection configuration file on USS` |
| `Publish.url` | `http://10.3.20.231:8081/artifactory` | `<ARTIFACTORY_BASE_URL> # e.g. https://artifactory.example.com/artifactory` |
| `Publish.repositoryName` | `${APPLICATION}-gitlabr-repo-local` | `${APPLICATION}-<REPO_SUFFIX> # Replace <REPO_SUFFIX> with your suffix, e.g. repo-local` |

### Expected Outcomes

- No internal IP addresses, internal hostnames, or environment-specific dataset names remain in
  any file under `zBuilder/build/`.
- Every placeholder has an inline comment with a representative example value.
- `zBuilder/build/README.md` contains a **Configuration** section with a table mapping each
  placeholder to its description — update or verify this table is current.
- A final scan of all files under `zBuilder/build/` confirms no remaining internal values.

### Todo List

- [ ] In `zBuilder/build/Languages.yaml`: replace all 12 internal dataset values with `<PLACEHOLDER>` tokens and inline example comments (see table above)
- [ ] In `zBuilder/build/dbb-build.yaml`: replace `db2Conf` path, Artifactory `url`, and `repositoryName` with placeholders and inline comments (see table above)
- [ ] Verify `zBuilder/build/README.md` Configuration section accurately lists all placeholders
- [ ] Scan all files under `zBuilder/build/` for any remaining internal values: `grep -r "CICSTS\|DBC0CFG\|WMQ\|DEBUG\.V17\|HLASM\.\|10\.3\.\|gitlabr" zBuilder/build/`
- [ ] Commit, push to `gitlab`, and open MR into `simplify/community-templates`
- [ ] After merge: tag the commit or note it as the publication-ready checkpoint before merging to `main`

### Relevant Context

- `zBuilder/build/Languages.yaml` — all 12 internal values are in the `variables:` block between lines 54–232
- `zBuilder/build/dbb-build.yaml` — `db2Conf` at line 188, `url` at line 221, `repositoryName` at line 223
- This sub-task is intentionally deferred to the end — internal values allow the configuration to be tested against the real environment during all preceding sub-tasks

---

## Technical Note — Revisit `baselineRefUtils.sh` grep robustness

**Filed after:** Sub-Task 5

The current implementation in `utilities/baselineRefUtils.sh` (and the callers in
`dbbzBuilderUtils.sh` / `computeReleaseVersion.sh`) uses `grep` to extract baseline ref
values from `baselineRef.yaml`. It works correctly today and has been tested, but the
following edge cases are worth hardening in a future pass:

1. **First-occurrence ambiguity** — `grep "^  main:"` returns all matching lines. If
   `baselineRef.yaml` ever contains a commented-out example that still starts with `  main:`
   (e.g. a duplicate key by mistake, or a template comment that was left uncommented), the
   pipeline would silently pick up the wrong value. `awk` sees the first match, but there is
   no guard that asserts exactly one match was found.

   **Suggested fix:** pipe through `grep -m 1` to make the "first match wins" behaviour
   explicit and intentional, and/or add a post-read assertion that rejects the value if it
   contains whitespace or doesn't start with `refs/tags/` or `refs/heads/`.

2. **Strict key anchoring** — the pattern `^  <branch>:` relies on exactly two leading
   spaces matching the YAML indentation in `baselineRef.yaml`. A reformatted or
   re-indented file (e.g. edited by a YAML formatter) would silently fail to match.

   **Suggested fix:** consider a more resilient awk-based parser that strips leading
   whitespace before matching the key, or add a YAML lint step to the CI job that updates
   `baselineRef.yaml` to enforce consistent indentation.

3. **No schema validation** — there is currently no check that the parsed value looks like a
   valid Git ref before passing it to `dbb build --baselineRef`. A malformed or empty YAML
   value would propagate as an empty or garbage `--baselineRef` argument.

   **Suggested fix:** after parsing, validate with a pattern match:
   `[[ "${baselineRef}" =~ ^refs/ ]]` before use; fail with rc=8 if the check fails.


---

## Technical Note — Revisit `CreateUCDComponentVersion`: Build Report Access via Build Context

**Filed after:** Sub-Task 6

The current implementation in
`zBuilder/extensions/CreateUCDComponentVersion/groovy/CreateUCDComponentVersion.groovy`
reads the DBB build report by directly parsing the `BuildReport.json` file from the
`BUILD_OUTPUT_DIR` path:

```groovy
def buildReport = BuildReport.parse(new FileInputStream(buildReportPath))
```

This works but bypasses any in-memory build report that zBuilder may maintain internally
during the build lifecycle. Before this extension is published or adopted, the following
question must be investigated:

**Does the zBuilder `TaskScript` build context expose the current build report as a
live object (e.g. via `BuildReportFactory.getBuildReport()` or an equivalent
`context`/`config` accessor)?**

If an in-process build report object is available, the task should use it instead of
re-parsing the file, for two reasons:

1. **Completeness** — records written to the in-memory build report by the current
   lifecycle (e.g. the `Languages` task that ran just before) may not yet have been
   flushed to `BuildReport.json` at the point the `CreateUCDComponentVersion` task
   executes. Using the file risks missing the most recently appended records.

2. **Consistency** — other custom tasks in the community repository (e.g.
   `ProcessDeletedFiles.groovy`) interact with `BuildReportFactory.getBuildReport()`
   directly. If a supported API exists, this task should follow the same pattern.

### Suggested Investigation Steps

1. Review the `TaskScript` base class Javadoc / DBB 3.x API docs for any
   `getBuildReport()` or equivalent method on the `context` or `config` objects.
2. Check whether `BuildReportFactory.getBuildReport()` (a static singleton call, the
   same pattern used by `ProcessDeletedFiles.groovy`) returns the live in-process report
   when called from within a `TaskScript`.
3. If a live report is available, replace the `FileInputStream` parsing block with the
   appropriate API call and remove the `BUILD_OUTPUT_DIR`/`workDir` dependency for
   report access (it is still needed for writing `shiplist.xml` and `buztool.output`).
4. If no in-process API is available and file parsing is the correct approach, document
   this explicitly in the extension README and add a note that the task must run only
   after the zBuilder framework has flushed the build report to disk.

---

## Technical Note — Retire `ucdPackaging.sh` from Common-Backend-Scripts

**Filed after:** Sub-Task 6

`Templates/Common-Backend-Scripts/ucdPackaging.sh` is a CBS wrapper script whose sole
purpose is to locate and invoke the now-retired
`Pipeline/CreateUCDComponentVersion/dbb-ucd-packaging.groovy` standalone script:

```bash
ucdPackagingScript="${SCRIPT_HOME}/../../Pipeline/CreateUCDComponentVersion/dbb-ucd-packaging.groovy"
...
CMD="$DBB_HOME/bin/groovyz ${log4j2} ${ucdPackagingScript} --buztool ${BuzTool} ..."
```

With `dbb-ucd-packaging.groovy` retired and its logic migrated into the zBuilder task
`zBuilder/extensions/CreateUCDComponentVersion/`, the packaging step is now triggered
automatically by the zBuilder build lifecycle — the pipeline no longer needs to call an
external Groovy script after the build. `ucdPackaging.sh` therefore has no target to
invoke and must be retired.

### Action Required

- Delete `Templates/Common-Backend-Scripts/ucdPackaging.sh`.
- Update `Templates/Common-Backend-Scripts/README.md` to remove the `ucdPackaging.sh`
  row from the script inventory table.
- Review any pipeline templates in `Templates/` that reference `ucdPackaging.sh`
  (search for the string `ucdPackaging`) and update or remove the corresponding
  pipeline step, replacing it with a note that UCD packaging is now handled by the
  `CreateUCDComponentVersion` zBuilder task wired into `dbb-build.yaml`.
- Update the CBS `pipelineBackend.config` if it contains a `BuzTool=` entry that was
  only consumed by `ucdPackaging.sh`; confirm whether `ucdDeploy.sh` still needs it
  before removing.
