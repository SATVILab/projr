# AGENTS.md

Configuration for autonomous coding agents (e.g., Google Jules, GitHub
Copilot) working on the `projr` R package.

## Using projr with an existing analysis

Read the [project
guidance](https://github.com/SATVILab/projr/blob/main/inst/templates/projr-agents.md)
before editing a research workflow. This file is also the source for the
opt-in
[`projr_agentsmd_add_projify()`](https://satvilab.github.io/projr/reference/projr_agentsmd_add_projify.md)
helper. Keep its examples executable with the package that ships them.
Keep the researcher’s instructions outside the managed section. Leave
release, issue and PR procedures here.

## Working towards 1.0

Use [the release epic](https://github.com/SATVILab/projr/issues/1406)
for scope and sequencing. Check the active issue, installed version and
source. The reference below describes the checkout. Change its
instructions alongside the implementation. A roadmap example can
describe a future interface.

- Prove the smallest useful workflow first. Run existing code with local
  inputs, check the result, then add fetching, publication and a cold
  restore separately. Count generated configuration, manual changes,
  code edits and overrides separately. Never equate a completed command
  with a verified result.
- Keep one completed build per version within a selected project
  history. Two independent archives can use the same version. Refuse an
  ambiguous lookup or conflicting records in one history. Distinguish
  checkout locks, a publication run ID, commits, and hashes of bytes.
  Keep old records readable. Do not infer ownership or permission from
  an ID or prefix.
- Let build and dev selections say what runs. Settings say how. Ordinary
  mappings merge, whole selections replace, and an explicit empty
  selection differs from omission. Preserve these rules through
  profiles, generated YAML and one-off arguments. Prefer a single
  spelling for a new interface.
- Keep inspection read-only. Detect predictable failures before
  downloads, writes and hooks. Recheck changing inputs at the point of
  use. Keep optional metadata failures distinct from missing required
  tools or failed verification. Preserve the last good evidence on
  failure.
- Verify the working tree and Git index separately. Distinguish recovery
  before the build commit from publication retry afterwards. A post hook
  cannot undo a completed publication. Test one worker and several with
  the same inputs. Optimise only after measuring and comparing results.

### Coordinating implementation

Use one linked worktree per independent issue or closely related family,
under the **primary checkout’s** ignored `.worktrees/<issue>-<slug>/`.
Find that checkout with `git worktree list`. Avoid sibling directories
and nested worktrees inside workers. Keep each change on a task branch.
Remove only finished, clean worktrees you created once their work is
preserved.

The coordinator assigns distinct changes, tracks dependencies, checks
reviews and integrates on the current base. Use a fresh independent
local `ponytail-review` for each change family. When the operator
explicitly requests `ponytail-task-to-pr` for a programme, apply it to
each issue or closely related family in scope. Follow the operator’s
publication and merge permissions. Run focused regression tests and
relevant format, generated-file and package checks for each change. Run
broader CI on combined changes while independent work continues. Check
integration results and address regressions before calling a phase
complete. Respect required checks and release gates.

### Agent assignments and local resources

For this programme, use subagents freely for independent implementation,
investigation and review. Prefer Astra 6.3 medium for routine
implementation where available. Increase effort for complex changes or
those spanning several parts of the package. Give each review to a fresh
independent agent at xhigh or ultra. These choices apply to workers.
Leave the coordinator’s own effort unchanged. When assigning work in an
older worktree, pass on any newer instructions from the operator or the
main branch.

Coordinate local testing across all workers. Keep implementation, review
and CI moving in parallel. Start independent work as soon as it is
ready. Run focused checks in the background and allow concurrent checks
when the host has headroom. Avoid making independent work wait for test
results.

Keep the operator’s machine responsive. Use low-priority jobs and bound
the resources used by their child processes. Monitor host and guest
memory, paging, CPU and disk activity during tests. Reduce concurrency
or throttle our jobs when memory headroom shrinks or sustained load
risks interfering with foreground work. Stop only our jobs if pressure
persists. Move costly checks to CI and restore local capacity as
pressure eases. Record skipped or interrupted checks accurately.

### Release boundary for this programme

Release publication is on hold while CI capacity is needed for testing.
Do not bump DESCRIPTION to a new release on main, push release tags or
dispatch a release during the hold. When publication resumes, use
occasional 0.x milestones. Keep 1.0.0 for a separate maintainer decision
informed by CRAN, rOpenSci review and feedback from researchers. R
orders 1.0-1 after 1.0.0. Analysis project versions are independent of
the package version.

### Task records

For substantive work, keep a private handoff in the primary checkout
under `.comp/notes/<UTC-start>/<issue-or-task>/notes.md`. Use UTC
timestamps like `2026-12-14T132800Z`. Continue the same task in its
original folder. Identify the workspace, branch, starting commit and
existing changes. Record decisions and reasons, authors of parallel
work, tests and gaps, issue and PR links, merged commits and remaining
work. Put larger selected evidence under `.comp/artefacts/` with the
same suffix. Exclude credentials, private data and raw conversations.
Verify ignored paths before writing. Keep secrets and private planning
out of PRs and package distributions.

Start with current code and the issue. Look up earlier notes only to
answer a specific question. For off-machine backup use only the
project’s verified private destination, preserve the task path, check
uploaded files, and record the link and date. Keep a local copy if no
destination is configured.

------------------------------------------------------------------------

## Core Philosophy / Project Context

`projr` is an R package that facilitates reproducible and archived
research projects. Its primary goal is to automate the full lifecycle of
a research build: rendering documents, bumping versions, committing to
Git, and archiving outputs to remote destinations (local directories,
GitHub Releases, S3, Hugging Face or Zenodo).

Key architectural patterns:

- **Single build entry point**: `projr_build_patch/minor/major()` for
  production;
  [`projr_build_dev()`](https://satvilab.github.io/projr/reference/projr_build_dev.md)
  for development.
- **YAML-driven configuration**: Create `_projr.yml` at the project root
  by default. Also read default, named and local configuration files in
  `.projr/config/`. A root file takes precedence over a nested file of
  the same name. Update the selected file in place and interpret
  configured paths relative to the project root.
  - A `profile` key in the default or local file names projr profiles
    (string or sequence) or `projr`/`quarto`/`renv` profiles (mapping).
    `profile.projr` accepts a string/sequence (shorthand for `default`)
    or a mapping with `default` and/or `always`. `always` profiles are
    always merged in below selected profiles (`default`, `PROJR_PROFILE`
    or build `profile`), with `default` and `always` resolved
    independently across the local and default files. Resolve projr
    selection first. A named file can set only `profile.quarto` and
    `profile.renv` inside `profile`. Resolve each tool independently
    from the local file, selected profiles, always-loaded profiles, then
    the base file. Environment overrides take priority over files,
    one-off arguments take priority over the environment. Quarto accepts
    multiple profiles and renv accepts one. Keep recorded tool profiles
    for fresh replay.
- **Directory paths**: Require a default configuration at the root or in
  `.projr/config/`. On the first build, write the starter at the project
  root if both supported locations lack a base YAML. The starter
  disables Git outside a repository and disables pushing for a
  repository with no upstream. Keep existing configurations intact. The
  reserved `data` label resolves to the package’s root `data/` directory
  (or its staged location). Other directory labels require an explicit
  path in the merged active configuration. The initialization template
  declares conventional paths explicitly. Stage build files under
  `.projr/staging/` with one version folder per build. Use the short
  path on main or without Git and a branch subdirectory otherwise. The
  cache label with `projr: true` moves staging under that cache with a
  subdirectory per branch and checkout (project name and checkout
  without Git). Clear only this branch’s version folders in this
  checkout. Keep staging out of cache hashes, copies and publication.
  Use
  [`projr_path_get_staging()`](https://satvilab.github.io/projr/reference/projr_path_get_staging.md)
  and
  [`projr_path_get_staging_dir()`](https://satvilab.github.io/projr/reference/projr_path_get_staging.md)
  for paths inside staging and `staged = FALSE` for final paths in
  [`projr_path_get()`](https://satvilab.github.io/projr/reference/projr_path_get.md),
  [`projr_path_get_dir()`](https://satvilab.github.io/projr/reference/projr_path_get_dir.md)
  and
  [`projr_use_data()`](https://satvilab.github.io/projr/reference/projr_use_data.md).
  A production build snapshots `VERSION`, `DESCRIPTION`, the final
  output and docs directories inside the project, package `data/`,
  `R/sysdata.rda` and the records it regenerates (build record,
  `CHANGELOG.md`, `.projr/manifests/`, citation files, the active renv
  lockfile, `.projr/renv.lock`, `.projr/pkg.lock`, the configured Python
  lockfile, `NAMESPACE`, `man/`) (into the Git-ignored
  `.projr/recovery/`) before changing them, and restores them exactly,
  with their Git index entries, on any failure before the post-build
  commit; from that commit on it keeps the new state. The pre-build
  commit precedes the version bump and output clearing. Only the build
  that took the snapshot restores it automatically. Write its
  `state.rds` atomically after making the directory copies, before
  changing managed files. Include the checkout lock attempt, original
  file bytes, path mapping and command-line Git index entries. Keep the
  snapshot after a process kill. Production builds clear their build
  folders when they finish; development builds only with
  `dev.clear-old-builds: true` (default `false`). Require a docs
  directory for automatic collection. With `build.docs-collect: false`,
  leave native renderer paths in place, keep input checks and
  post-output hooks, and exclude docs labels from clearing, includes,
  hashing and publication. Resolve configured paths, staged build paths
  and ignore rules from the project root, including when called from a
  nested renderer working directory.
- Save Git staging immediately before each commit attempt. On rejection,
  undo the changes made by staging and preserve partially staged edits.
  Verify each managed path independently, report blockers and keep the
  snapshot after incomplete recovery. Once the final commit succeeds or
  the equivalent step finishes with commits disabled, keep the completed
  build even if publication fails.
- Preview interrupted production attempts with
  [`projr_build_recover()`](https://satvilab.github.io/projr/reference/projr_build_recover.md).
  Check the last recorded phase, Git HEAD, build history, working files
  and staging. Require an explicit checkout and matching preview token
  to retry or acknowledge manual resolution. Keep backups and preserve
  later edits. Unlocking alone never resolves recovery. Warn in
  development, ask once with a default of no in interactive production
  and stop unattended production before changes when a rollback remains
  unresolved.
- **Manifest tracking**: Production builds record each hashed directory
  independently under `.projr/manifests/<label>/`. Its `versions.csv`
  maps project versions to the earliest matching directory version and
  the SHA-256 of a file list. Each distinct list of relative paths and
  `<algorithm>:<hex>` file hashes is stored once (legacy bare
  32-character MD5 hashes remain readable and verifiable). In file
  history queries, an unchanged file keeps the version where it first
  appeared or most recently changed.
- **Remote destinations**: A unified dispatcher pattern (`R/remote.R`)
  routes file operations to local, GitHub, S3 and Hugging Face backends
  (Zenodo through the GitHub layer).
- **Internal vs. exported functions**: Internal helpers use a `.` prefix
  (e.g., `.hash_file()`); exported functions use the `projr_` prefix
  (e.g.,
  [`projr_build_patch()`](https://satvilab.github.io/projr/reference/projr_build.md)).

The public `projr_manifest_*()` functions read the current checkout’s
history. Resolve both endpoints for
[`projr_manifest_changes()`](https://satvilab.github.io/projr/reference/projr_manifest_query.md)
and
[`projr_manifest_file_changed()`](https://satvilab.github.io/projr/reference/projr_manifest_file_query.md)
before filtering by label or file. Default to the two highest completed
production versions, counting repeated snapshots. Report a missing
predecessor and compare each path within its label. A destination’s
history reflects the builds it received. The same list of files can
therefore have a different first recorded version in the checkout and in
an archive. Compare the snapshot identifiers and verify the files when
retrieving a build. Keep manifest queries local and use the retrieval
and restore APIs for archive reads.

[`projr_reconcile()`](https://satvilab.github.io/projr/reference/projr_reconcile.md)
(`R/reconcile.R`) resolves Git merge conflicts in projr’s own
bookkeeping (`VERSION`, `DESCRIPTION` `Version:`, `CHANGELOG.md`,
`.projr/builds/`, `.projr/manifests/`, projr ignore sections) during a
merge. `merge` combines different production versions; `ours`/`theirs`
keep one side. It validates everything before writing, stops on two
builds of the same version or on conflicts in other files, and commits
only with `commit = TRUE`.

A project with a legacy root `manifest.csv` can be queried and restored
before migration. The next production build imports its history. Local
destinations store directory histories in `manifests/`. GitHub Releases
keep all projr metadata (`manifest.zip`, `VERSION.zip`, `CHANGELOG.zip`
and both history CSVs) as members of one `projr.zip` asset
(`R/remote-github-bundle.R`). Release listings expand it into virtual
member assets, so readers name members as before; writes go through
`.gh_bundle_put()` and a publication uploads the bundle once, at the end
of `.pub_write()`. Never upload or delete a member by name. Separate
legacy assets are read until the first bundle write and removed by the
next one. The directory label `projr` is reserved. The `split` send
option for GitHub and Zenodo (`R/remote-github-split.R`) packs whole
files into numbered ZIP parts. For a file that exceeds `max-size` with
ZIP overhead, stream numbered `.bin` parts followed by the UTF-8 path in
`.path` parts. Group a complete set into one virtual asset
(`.gh_parts_group()`). Join and verify the files in private staging.
Avoid repacking large files into a single ZIP because R can truncate
members of 4 GiB or more. A local latest destination with
`path-append-label: false` shares its root with release metadata.
Preserve that metadata across payload purges. Confirm an empty build
from the destination’s `VERSION` and matching directory snapshot before
clearing local files on restore.

Use
[`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md)
inside an existing checkout to restore its recorded inputs. For restore,
restore checks and reproduction, resolve an explicit `destination`
against the checkout and selected build’s registered archives. Require a
unique title or `<type>:<title>` even with complete checkout metadata.
Keep the selected archive for missing output manifests, inputs and
requested caches. Only an omitted destination permits automatic
discovery, including the implicit GitHub release `archive`. Use
`projr_get_github(repo = ..., tag = ...)` for direct tag reads. Resolve
the completed production version from the checkout, fetch missing
directory snapshots from the release, and verify every filename and hash
in a staging directory before installing it. Try the exact version and
earlier matching assets first. When they are unavailable, a later upload
may supply the files only if the release index records the same
directory snapshot and its downloaded file list and hashes match the
requested build. Preserve user changes unless `clear = TRUE`.

`build.source` selects registered remotes (same forms as `build.dest`)
to supply raw inputs, defaulting to every declared raw label. Fetch
settings live under `remotes.<type>.<title>.get` and can be overridden
for all of `build.source` or per remote: `version`, `cue` (`if-empty` in
builds), `inspect`, `strategy` and `conflict`.

- `projr_build_dev(fetch = TRUE)` keeps the active profile’s copy cues.
  Use `FALSE` to skip discovery and transfer, or `"if-empty"`,
  `"if-change"` or `"always"` to override all copy cues once. Resolve
  direct inputs independently. Keep pre-hooks active even when no
  sources are selected.
- Plan every fetch before any hook or script, downloading only into
  staging. Stop on conflicts before changing files, then install
  verified files before hashing raw inputs. `if-empty` skips populated
  directories and fills missing file group members. Recheck source and
  receiver selection at an exact pin. Keep a complete unchanged
  selection usable offline. Leave unselected files on disk and omit
  excluded members from the group’s build payload.
- Keep private `.projr-source-*` transfers under the build root
  (`.projr/staging/` in the checkout or its `projr: true` cache) on the
  target filesystem. Fall back near the target otherwise. Reclaim only
  verified downloads for this checkout with a released lock. Leave
  rollback backups and unknown stages alone. On failure, preserve edits
  to newly installed files and report retained originals.
- A conflict is a local edit since the last fetch. Keep fetch records in
  the Git-ignored, machine-local `.projr/source/<label>.json`; without
  one, differing files conflict. A projr-written raw `LICENSE` is not a
  local change. Retain earlier origins and conflict hashes for kept
  files. Under `if-empty` or `never`, use `.source_reuse()` to warn on
  known source or pin mismatches without contacting the remote or
  hashing inputs. Accept unknown provenance. Production builds record
  the configured remote and requested version, fetch outcome, known
  discrepancies and last fetch details under `raw_sources` separately
  from the actual input manifest.
- [`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md)
  fetches outside a build (default `cue: if-change`), using
  `build.source` or the single registered remote publishing each label.
  Interactive conflicts ask keep/replace/cancel. `version = "current"`
  shares the restore path with
  [`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md).
  Match `files` against one file group’s checkout manifest and install
  only those paths. Reject directory filters and path remapping before
  restoring. For current restores, `if-empty` fills missing group
  members and skips populated directories. Honour `never` before
  discovery and validate effective version overrides before reading the
  cache or fetching.
  [`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md),
  [`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md)
  and `projr_get_*()` share the get backend.
- `directories.<label>.source` and a remote’s `source:` field are
  errors; use `build.source`.
- `content` may map our label to the remote’s (`{raw-data: output}`).
  `remotes.project.<title>` (read-only; `path` or `repo`, `profile`,
  `stage`) reads another projr project: `stage: output` via the producer
  resolution in `.get_resolve()`, `stage: dev` (local only) by copying
  `projr_path_get(label)` inside the producer with its profile.
  `remotes.url.<title>` (`url`, `path`, `sha256`, `extract`) and
  `remotes.zenodo.<title>` (`record`, `concept` or `draft`, `files`,
  `extract`, `token` → `ZENODO_TOKEN_<NAME>`) are read-only downloads
  (`R/remote-download.R`) planned through the same plain-directory path;
  `version` must be `latest`. Zenodo drafts require a token and checksum
  verification. Treat their IDs as mutable for fetch cues and verify
  their files against the original build manifest on restore.

Set `settings.cache-content: true` to retain verified source and restore
objects in `.projr/cache/`. A cache label with `cache-store: true`
relocates the store to `<path>/.projr/cache/` without enabling
retention. This flag is independent of `projr: true`. An individual
label can opt out with `cache: false`. Verify complete cache hits before
installing files, preserve the managed subtree during directory
replacement and replay, and keep ordinary sibling files eligible for
hashing and publication. Bind exact source pins to the resolved source
even with caching disabled. If objects are unavailable or corrupt,
verify the archive instead.

Set the file hashing approach, worker limit and algorithm under
`settings.hashing`. The defaults are `approach: cpp`, `cores: 1` and
`algorithm: blake3` (`blake3` or `sha256`). New file hashes are prefixed
with `<algorithm>:<hex>`, while legacy bare 32-character MD5 hashes in
existing manifests, archives and fetch records remain readable and
verifiable. A positive whole-number core count can parallelize file
hashing with either the C++ or historical `legacy` approach. Both
preserve file ordering, identical hashes and per-directory histories.

Production builds default to `build.r-packages.snapshot: true`. Set the
timing with `settings.r.packages.snapshot` (`pre`, `post`, or
`pre-and-post` by default). Prefer renvvv with `renv3_snapshot()`,
falling back to renv in existing renv projects or pak elsewhere. Never
initialize renv. Use the selected renv lockfile, `.projr/renv.lock` for
an ordinary project or `.projr/pkg.lock` for a pak installation plan.
Only replace verified, complete snapshots after successful package
preparation. Record every phase and warn by default, respecting
`settings.r.packages.must-work.snapshot`. Standalone
[`projr_packages_snapshot()`](https://satvilab.github.io/projr/reference/projr_packages_snapshot.md)
stops by default. When `profile.renv` (or `RENV_PROFILE` in a renv
project) selects an renv profile, validate that the profile has a
lockfile (`renv/profiles/<name>/renv.lock`) or activation before
modifying files, use that profile’s lockfile and library for dependency
checks, snapshots, recovery and child R/render sessions, record
`renv_profile` in the production build record, and restore the calling
session’s `RENV_PROFILE` and libraries on exit. Check dependencies
before remote preparation and rendering. Take snapshots noninteractively
and report missing package names before modifying the lockfile. When
adding DESCRIPTION makes renv choose an empty package library, builds
may reuse the same checkout’s populated analysis library. Keep parent
checks and render processes on the chosen project library and restore
the calling session on exit.

### Build preview

Keep
[`projr_build_plan()`](https://satvilab.github.io/projr/reference/projr_build_plan.md)
and the actual build on the same decision helpers. Include one-off
arguments, empty selections and the starter in memory. Inspection must
work in an unapproved checkout. Never activate a project, execute a
configured interpreter or filter, install packages, contact a remote or
write project files during inspection. Label conditional decisions,
including stage reuse, package preparation and remote deletion.

### Build script selection and rendering

- Use ordered `build.steps` and `dev.steps`. Omitted development steps
  inherit the production sequence. An explicit sequence replaces it
  whole. Omitted production steps use automatic discovery. An explicit
  empty selection (`steps = character()` in R or `steps: []` in YAML)
  skips all scripts, documents and pipelines while preserving separately
  configured lifecycle hooks.
- A selection made up entirely of quoted exclusions (for example,
  `["!scratch.R"]`) filters automatic discovery, retaining the
  project-first order and its native membership for untouched documents.
- Resolve paths and glob patterns in `_projr.yml` from the project root.
  Opt-in `directories.scripts*` labels (prefix class, not in the starter
  YAML) declare script directories that default to `ignore-git: false`
  and `ignore-rbuild: true`, respect `ignore-even-if-inactive` across
  profiles, are scanned by
  [`projr_ignore_auto()`](https://satvilab.github.io/projr/reference/projr_ignore_auto.md)
  for document outputs/intermediates (including unrun documents), are
  never hashed/staged/cleared/archived or used as stage inputs/outputs,
  and can be referenced as `@<label>/...` in `build.steps`, `dev.steps`,
  `pipelines`, `stages` (`steps`, `hooks`, `raw.files`), and hooks. Keep
  each renderer’s default code execution directory and honor its native
  options, including Quarto’s `execute-dir` and R Markdown’s
  `knit_root_dir`. Run Quarto synchronously so output collection and
  hooks see the completed render in RStudio; when the `quarto` R package
  is not installed, fall back to the Quarto CLI (`QUARTO_PATH` or
  `quarto` on `PATH`) via `processx`, mapping `args_engine` options to
  CLI flags and accepting either the package or the CLI in dependency
  checks.
- Start a noninteractive Rscript process for each R script, hook and
  standalone R Markdown document by default
  (`settings.r.session: isolated`). Evaluate user code in its global
  environment unless `args_engine` supplies a render environment.
  `shared` keeps one analysis process per sequence across stages and
  disables reuse. Copy environment variables and library paths once on
  entry to a parallel group, isolate each branch at every worker count
  and resume the outer process afterwards. Keep stage checks independent
  of analysis state. Use normal R startup by default.
  `settings.r.startup: exclude-user` selects only project user files,
  retaining site files and project renv. Record deduplicated package
  inventories and changes under `r_analysis`, and use the detailed log
  for steps after recording.
- Opt into separate libraries with `settings.r.library` naming an
  existing study library or `renv` for the selected project library.
  Keep the caller and build tool installation on the tooling libraries.
  Use the study and R system libraries for user code, renderer checks,
  package preparation and snapshots. Preserve the selected profile and
  keep machine paths out of build records. Never use the tool
  installation policy to supply missing study packages.
- Keep `args_engine` as the public build argument. Count distinct
  selected build engines. One engine accepts flat options even across
  repeated documents. With several engines, require named option lists
  for any overrides and list the selected engine names on an ambiguous
  call before build work. Omitted engines and an empty list use
  defaults. Use the matching options for rendering, Quarto profile
  selection and output collection. Plain R and Python scripts have no
  render options.
- In `build.steps` and `dev.steps`, allow `- exclude: path-or-glob`
  among path entries. Each exclusion takes one string. Quoted
  `"!path-or-glob"` entries remain supported. Apply exclusions within
  their own list before expanding pipelines. Only an exclusion-only list
  filters automatic discovery. A pipeline entry alongside exclusions
  suppresses discovery.
- Allow `parallel` entries in script selections. Each branch is one
  R/Python script or standalone `.Rmd`/`.qmd` document, an ordered list,
  or a mapping with `steps` and optional exclusive output/cache
  directory labels under `writes`. With
  `settings.parallel.enabled: true` and more than one worker, execute
  ready branches up to `settings.parallel.workers` (default two),
  passing matching `args_engine` options and collecting standalone
  document outputs and companion assets identically to sequential
  renders. Otherwise execute branches in declaration order. Finish all
  branches before the next step. Validate directory collisions,
  intermediate-path collisions across branches (same document or same
  stem in the same directory; same basename in different directories is
  allowed), and Quarto/Bookdown project boundaries (rejecting project
  members inside parallel groups) before hooks. Keep the build claim and
  recovery in the parent and terminate worker process trees on failure.
- In `build.steps` and `dev.steps`, allow a `parallel` group of
  `pipeline` entries. Keep stage order and stage hooks within each
  isolated branch, with build-wide pipeline hooks in their usual phases.
  Reject sibling dependencies and conflicting declared writes before
  execution, even with one worker. Use one worker budget for pipelines
  and their nested script groups. Warn when the active worker or hashing
  limit exceeds the available CPU budget, preserving explicit settings
  and thread variables.
- Define named pipelines under top-level `pipelines.<name>` with `steps`
  and optional `hooks` (`pre`, `post-output`, `post`, `both`). Reject
  names containing `:` or `,`. Only build and dev lists can contain
  `- pipeline: name` entries. Expand them in place, preserving scripts
  and documents before, between and after pipelines. The position of
  `hooks` relative to `steps` must never affect this sequence.
- A pipeline may define `stages.<name>` in place of `steps`. Each stage
  has ordered `steps` and optional pre/post/both hooks. Preserve stage
  declaration order. Before hooks or writes, reject any producer that
  does not precede its consumer, naming both stages and the label.
  Reject cycles, unknown labels, multiple producers, overlapping paths,
  a renderer project split across stages, and consumption of a
  renderer’s collected docs inside the graph.
- Stage `raw` and `output` accept directory labels or mappings of
  `directories` and `files`. Resolve `raw.files` as exact file groups
  first, then project-relative paths or globs (`./` forces a path).
  Require registered output groups for `output.files`. Reject
  independent file dependencies that collide with managed outputs,
  including production README intermediates and assets. Check
  predictable failures before downloads. Recheck file membership after
  pre-hooks and predecessors, allowing generated inputs from earlier
  stages.
- Run every stage by default. Require declared outputs for
  `reuse: true`. Reuse only successful stages whose complete signatures
  and available physical outputs match and whose results survive
  clearing. Commit reusable records under Git-ignored `.projr/stages/`
  at build success, separately per build mode and profile. Honor the
  one-build `force_stages` override (true or exact qualified stage IDs).
  Report each decision, preserve build-wide hooks, always render
  document stages for the final collection, and rerun all selected
  stages during reproduction.
- Top-level `files` groups accept named literal paths and unnamed
  project-relative wildcards. Expand each pattern in byte order and keep
  each member once with its alias. Use `**` for recursion. Exclude
  hidden paths, README files, configuration and environment files,
  managed metadata, scripts, hooks and renderer outputs. Check missing
  patterns after fetching raw inputs or running post-output hooks. Apply
  ignore and clearing settings to the actual members. Resolve incoming
  names after source mapping. Use the recorded members for historical
  retrieval, even when today’s matches differ.
- Expand pipeline globs in definition order. Run each pipeline once at
  its first match. Reject unknown selections before hooks, scripts or
  file changes. A profile replaces each build, dev, pipeline or stage
  step list whole. Keep remotes, versioning, renv, Git and publication
  under `build`.
- On
  [`projr_build()`](https://satvilab.github.io/projr/reference/projr_build.md),
  the bump helpers and
  [`projr_build_dev()`](https://satvilab.github.io/projr/reference/projr_build_dev.md),
  `steps` replaces the entire configured sequence. The mutually
  exclusive `pipeline` shortcut selects only the supplied names or
  globs.
- Within each lifecycle phase run the selected mode’s hooks first, then
  the selected pipelines’ hooks in order. Apply `both` to pre and post,
  keeping the first occurrence of each hook per phase. Dev builds use
  `dev.hooks` and skip production hooks. Inheriting the production
  sequence skips pipeline and stage hooks too. Explicit development
  pipeline selections include their pipeline and stage hooks.
- Report the selected pipelines and their scripts in the console, their
  hooks in the detailed log, and their names, scripts and hooks in the
  production build record.
- Hook phases: `pre` (before the pre-build commit), `post-output` (after
  collecting documents, before post-build clearing and before outputs
  move from the build folder, are included and hashed; reproduction runs
  it) and `post` (last, after publication, with the project at the
  completed build version; a failure is reported after the build is
  recorded as successful; reproduction skips it). `both` covers `pre`
  and `post`.
- Build scripts are `.R` and `.py` scripts and `.qmd` and `.Rmd`
  documents; hooks are `.R` or `.py`. Run `.py` files (the `python`
  engine) with the declared project environment when enabled. Otherwise
  use `PROJR_PYTHON`, then `settings.python.path`, then the first
  working `python3` or `python`, from the project root with the build’s
  environment. Stop before any hook or script when a selected Python
  script or hook has no Python. A non-zero exit fails the build with the
  script name and its stderr.
- Declare interpreter version ranges under `settings.r.version` and
  `settings.python.version`. Use `settings.r.path` (Rscript for child
  sessions) and `settings.python.path` in Git-ignored
  `_projr-local.yml`. Warn about paths in shared or tracked
  configuration. Check the calling and child R and the selected Python
  before any build write or hook. If a Python range is configured, check
  it even without selected Python scripts or hooks. Record versions
  without machine-local paths and report differences on reproduction.
- Opt in with `build.python.manager: uv` (`pyproject.toml`, `uv.lock`)
  or `requirements` (`requirements.txt`, `requirements.lock`). Use the
  checkout’s Git-ignored `.venv` for Python scripts and hooks. Check the
  interpreter and installed dependencies before build changes. Builds
  never initialize or sync the environment. Apply
  `build.python.snapshot` in production (`pre`, `post`, `pre-and-post`
  by default, or `never`). Keep the lock with the build commit, restore
  it on build failure, and record its relative path and SHA-256 with
  normalized line endings. Reproduction verifies the recorded lock and
  creates the environment in the replay checkout. The requirements
  manager uses uv to create the replay virtual environment when
  available, falling back to Python’s `venv`. Keep uv caches under the
  existing projr user cache.
- Run explicitly selected scripts in the listed order. Sort matches
  alphabetically (byte order, the same in every locale) within each glob
  and keep repeated literal R and Python scripts and standalone
  documents in place. Overlapping glob matches run once. Quarto and
  Bookdown projects reject explicit repeats of a project document
  because they render each member only once.
- Build a Quarto or Bookdown project once at the position of its last
  selected project document. Use `"@quarto-project"` alone among scripts
  to render the configured Quarto project or, without one, a temporary
  default project. Merge `quarto-project` over active native settings,
  replacing sequences. Explicit Quarto documents replace
  `project.render`, book chapters (keep parts and appendices), or
  manuscript article and notebooks. Restore native files and remove
  generated configuration after collection or failure. Bookdown uses
  `rmd_files`.
- An explicit selection of only R and Python scripts runs those scripts
  without rendering the project. A document for the other engine renders
  as a standalone document. A directory with both project configurations
  is ambiguous and should report an error.
- With automatic selection, render the project first and run top-level R
  and Python scripts alphabetically afterward. With no project, run
  top-level documents and R and Python scripts alphabetically. Automatic
  script discovery skips configured hooks, underscore-prefixed files,
  and `renv_repos.R`.
- Save the original project YAML bytes before preparation, apply the
  selection after the pre-build commit, and keep it through output
  collection and `post-output` hooks. Restore the saved bytes before the
  README render and build commit, and on failure. Render Bookdown in a
  fresh R session so a preceding standalone render cannot supply another
  book’s configuration.
- Keep path lookups with `create = FALSE` read-only. Stage the
  renderer’s output directory only when the build includes that project.
  Preserve its original YAML bytes for both automatic and explicit
  project selections.
- Unversioned projects start at zero (`0.0.1` on first patch).
  Production builds leave `VERSION` and `DESCRIPTION` on the completed
  build version so the working tree stays clean. Development builds must
  leave `VERSION` and `DESCRIPTION` version fields untouched on success
  and failure, with two exceptions: when neither `VERSION` nor
  `DESCRIPTION` supplies a version, the first development build creates
  `VERSION` with the initial development version (e.g., `0.0.0-1`); and
  a development build that starts on the version of the last completed
  production build first sets its development successor. They may use
  the version in `@version` templates.
- Prepare R analysis packages before hooks and snapshots only when
  selected with `build.r-packages` or `dev.r-packages`. Restore before
  install. Verify actual package versions in the selected libraries,
  report unresolved packages and keep the last good lockfile on
  incomplete preparation. Under `settings.r.packages.must-work: auto`,
  builds warn and standalone calls stop. Apply a scalar policy to all
  operations or override `restore`, `install` and `snapshot`
  independently. Keep required build-tool checks and installation
  permissions separate.
- Use the selected steps, active hooks and effective source and
  destination cues to check build requirements in both modes. Check
  physical packages in the selected library even when the caller has
  already loaded them. Inspect production-only dependencies during
  development without requiring credentials or contacting destinations.
  Keep those extras optional. Obey `settings.build-dependencies.install`
  (`ask`, `always` or `never`) with `PROJR_AUTO_INSTALL` taking
  precedence. Ask once during preparation, use the selected renv
  lockfile for pinned installations and verify the results. Never
  auto-install during replay. Record production tool versions under
  `build_tools` and leave `_dependencies.R` alone during builds.
- Generate roxygen documentation only for a named package with tagged R
  sources. Check Depends, Imports, LinkingTo and the selected Suggests
  for documentation, output packages and temporary README packages.
  Check vignette builders, engines and executables only when building
  vignettes. Production package checks include `rmarkdown` for a root
  `README.Rmd`, and `pkgbuild` when it uses its own project package.
  `build.readme: false` skips the README render and those dependencies.
  When using command-line Git with the usethis README hook, check
  whether the staged README files would cause it to reject a commit
  before building. Run those checks before the analysis.
- Resolve interactive choices during preparation. After source planning,
  keep execution, publication and post hooks noninteractive. Report a
  missing package with the failing step and installation guidance. Leave
  setup commands interactive.
- Package startup must leave files alone. Before a development or
  production build first mutates a checkout, obtain approval for its
  full root path and the build’s file, script, hook, dependency, Git and
  archive operations. Ask once interactively for the checkout as a
  whole; interactive
  [`projr_init()`](https://satvilab.github.io/projr/reference/projr_init.md)/[`projr_init_full()`](https://satvilab.github.io/projr/reference/projr_init.md)
  may offer the same consent prompt and save approval only on an
  affirmative answer (declining still finishes initialization). Save
  positive interactive approval in the user’s projr configuration
  directory, outside the checkout. Existing project files do not imply
  approval, and separate checkout paths have separate approvals.
- Accept `project` as an explicit checkout root for an unattended build.
  This authorizes that invocation without saving approval. A
  subdirectory never grants consent for a different root. For
  [`projr_build()`](https://satvilab.github.io/projr/reference/projr_build.md),
  [`projr_build_dev()`](https://satvilab.github.io/projr/reference/projr_build_dev.md)
  and the three bump helpers, `approve = TRUE` authorizes only this
  invocation from the root or with an explicit root, without changing
  saved approval. The default `FALSE` retains existing checks. Stop an
  unattended build without approval before writing files. Remote
  operations still require their configured credentials.
- Keep ordinary build writes in the project, its configured paths or the
  R session’s temporary directory. User-wide R settings belong to
  explicit setup commands.
- Restores, raw-input fetches and build clears may write to or clear a
  configured directory only inside the checkout, the session temporary
  directory, or a non-hidden directory next to the checkout whose parent
  is neither a filesystem root nor a home directory or its ancestor.
  Anything else needs an approval from
  [`projr_path_allow()`](https://satvilab.github.io/projr/reference/projr_path_allow.md)
  (current checkout, projects under a directory, or all projects;
  specific paths or any), saved in the user’s projr configuration
  directory, or an interactive yes. Neither `_projr.yml` nor an
  environment variable grants it, and `_environment` files cannot set
  `R_USER_CONFIG_DIR` or `XDG_CONFIG_HOME`.
- Keep source documents and their directories trackable. Ignore
  renderer-generated output and intermediates at their project-relative
  paths, including beside nested documents. Install predictable rules
  before rendering and retain ignore rules for newly created
  intermediates after a failed render. The root `README.Rmd` renders to
  `README.md`. Keep that Markdown and its `README_files/` figures
  trackable, and predict `README.html` only when another document
  produces it.
- Collect project outputs from the staged documentation directory.
  Collect standalone outputs and their companion assets together in the
  configured documentation directory. When names collide, keep the
  affected documents in their project-relative subdirectories and report
  any remaining conflicts before collecting outputs. For collected
  standalone GitBook reports, default to a single page with the
  document’s own `_files/` folder for dependencies. Preserve explicit
  `lib_dir` and leave shared library folders in place. Reject explicit
  multi-page splitting before rendering a collected standalone GitBook.

### Compendiums

- Top-level `comp` holds `repos` (repos.list lines, passed verbatim to
  `repos clone --file` by
  [`projr_comp_clone()`](https://satvilab.github.io/projr/reference/projr_comp_clone.md))
  and `projects` (each a directory name, or a mapping with `project`,
  `profile` and `build`: `dev` (default), `patch`, `minor` or `major`).
  A profile replaces either list whole.
  [`projr_comp_run()`](https://satvilab.github.io/projr/reference/projr_comp_clone.md)
  builds them sequentially, starting `Rscript` in each project’s
  directory so its `.Rprofile` can select its libraries. Clear
  `PROJR_PROFILE` and `PROJR_RUN_CONFIG` and pass `project = <root>`.
  Inputs between projects come from each project’s `build.source`
  (`R/comp.R`).

### Including directories in an output

- Set `directories.<receiving output>.include` to declared raw, docs or
  output labels. Copy each complete directory to a subdirectory named
  for its source label, including nested outputs in dependency order.
- Create declared output directories before production scripts run so
  scripts can write directly to their configured paths on the first
  build.
- Collect development copies in staging and production copies in the
  configured output before hashing or archiving it. Preserve existing
  source-side `output` settings. A request made in both places copies
  once.
- [`projr_use_data()`](https://satvilab.github.io/projr/reference/projr_use_data.md)
  checks the active configuration when called. If another label resolves
  to root `data/` or a descendant, name the conflicting label before
  saving anything. Analyses may use those paths freely until they call
  the helper. Collect staged public datasets into `data/` and staged
  internal datasets into `R/sysdata.rda` during production. Preserve
  other package datasets and R sources during cleanup.
- Reserve the receiving subdirectory for the included label. Reject
  cycles, conflicting files or links, and directory paths that would
  copy recursively or clear the source.

Store package bookkeeping under `.projr/` (optional configuration in
`config/`, versioned directory histories in `manifests/`, untracked
build diagnostics and history in `logs/`, and Git-ignored build folders
under `staging/`). Keep the first-build starter at the project root as
`_projr.yml`. A build or restore may move recognized legacy state from
`_projr/`. Ordinary reads must work without moving files.

After recording the manifest and before rendering `README.Rmd`, write
one immutable production build record under
`.projr/builds/v<version>.json` and regenerate root `CHANGELOG.md` from
those records in descending version order. Use
[`projr_buildlog()`](https://satvilab.github.io/projr/reference/projr_buildlog.md)
to read a record and
[`projr_buildlog_render()`](https://satvilab.github.io/projr/reference/projr_buildlog_render.md)
to render the history as Markdown. On the first production build using
JSON records, move the prior `BUILDLOG.md` and `CHANGELOG.md` into
`.projr/legacy/`. Preserve the original bytes and restore all affected
history files on failure before the post-build commit. Older records
remain readable from the archived log and previous log locations. Both
`.projr/builds/` and `.projr/legacy/` are tracked project state
protected from cleanup and replay.

### Directory ignores across profiles

- Keep user rules outside the managed block intact, including their
  ordering, duplicates and line endings. Seed editable `.vdoc.*` ignores
  during initialization and respect their removal on refresh.

- Match complete file suffixes at the project root. Keep exempt inputs
  visible under directories such as `surveys.csv`. Recheck root files
  before each build commit that stages untracked files, including files
  created by hooks and analysis steps. During builds, report newly
  ignored, untracked, undeclared root files once and include all their
  names in the detailed log. Honour
  `settings.git.ignore-undeclared: false`. Generate each complete ignore
  file before replacing it and skip unchanged bytes.

- When updating `.gitignore`, combine directory rules from active and
  inactive profiles per literal project-relative path. Apply the same
  logic to `.Rbuildignore` when the project root contains `DESCRIPTION`.
  Include a path for each ignore type enabled by any contributing
  profile.

- `directories.<label>.ignore-even-if-inactive` defaults to `true` and
  extends the directory’s existing `ignore`, `ignore-git`, and
  `ignore-rbuild` settings. With `false`, that profile contributes the
  directory’s rules only while active.

- Generate rules only for paths inside the checkout. Skip foreign
  absolute paths in inactive profiles without accessing or validating
  their directories.

- Refresh directory rules from the current configuration. When the last
  qualifying profile reference disappears, drop its generated rule on
  refresh. Keep one managed block in each ignore file. Regenerate rules
  from their sources and preserve user entries outside the block,
  including during migration. Keep package datasets under `data/`
  available to Git and R source packages by default. A `data` label can
  explicitly select either ignore type for that folder.

### Named archives and retrieving files

- Before a production build changes its version, renders, or creates a
  release, compare the local last completed build and proposed version
  with the selected archives. Report each destination’s version and
  outcome. `build.restrictions.not_behind_remote` defaults to the
  planned publishing destinations, including one-off archives. A list
  selects specific remote names (`<type>:<title>` when a title is
  ambiguous), including read-only destinations. `false` skips the check.
  `build.restrictions.rule` defaults to `base_version_not_behind`
  (`base`), requiring local base \>= remote and proposed \> remote.
  `target_version_not_behind` (`target`) requires only proposed \>
  remote. Empty archives pass. Keep Git’s upstream check separate under
  `not_behind_git`. Development builds skip both checks.
- Allow only one build per resolved checkout. Reject nested development
  and production builds before approval or planning, even with an
  inherited `PROJR_BUILD_LOCK`. Restore and source helpers can still
  participate in the active build. Other worktrees acquire independent
  locks and respect shared archive claims.
- [`projr_build_unlock()`](https://satvilab.github.io/projr/reference/projr_build_unlock.md)
  previews a checkout claim and requires an explicit root and
  confirmation token for that exact claim before removal. Refuse a live
  local owner or a changed claim. Preserve recovery directories and
  pending publications. Diagnose archive claims before rendering and
  direct users to publication recovery.
- Compare each destination’s preflight observation again under its
  publication claim before changing payloads. Check prerequisites and
  credentials before fetching `build.source` inputs, and create releases
  only when sending, after the build commit, so a failed build leaves
  none. For a production build with Git pushing enabled, the upstream
  branch must accept its build commit before projr creates a release or
  sends files. Generate help, `NAMESPACE` and citation files before
  building an output package. On a collision preserve local work and
  identify the branch, version and destination progress. Retry accepted
  builds with
  [`projr_publish_retry()`](https://satvilab.github.io/projr/reference/projr_publish_retry.md)
  in the publishing checkout, reusing their original version, run
  identity and verified files. Preserve subsequent CAS locator commits
  for reproduction.
- Group publishing titles that share one archive metadata namespace
  (including GitHub prefixes, local paths, S3 prefixes and HF
  revisions). Hold one claim, preserve each title’s send settings, and
  write its directory histories, changelog, completed build row and
  VERSION only after all contributing labels send. Reject overlapping
  labels and layouts before analysis.
- Local, GitHub and S3 publication recovery keeps verified backups and
  the claim identity until the archive completes. The original checkout
  can resume recovery after an ordinary rollback failure or a dead
  same-host writer. Record rollback completion before refreshing the
  receipt. Maintain the local/S3 publication generation under the claim
  and check it after staging and before any reader writes to its
  destination. A kill before journal creation, a lost journal, or a
  partial Hugging Face repository write requires operator recovery.
  Preserve native Hugging Face bucket marker and close-plan recovery
  separately when integrating \#1273.
- `remotes.s3.<title>` (`bucket` required; `prefix`, `endpoint`,
  `region`, `aws-profile`, `path-style`) uses the local destination’s
  hierarchical layout and semantics as object keys under the prefix
  (`R/remote-s3.R`, transport in `R/remote-s3-client.R` via the optional
  `paws.storage`). Object stores have no directories: a “directory”
  exists when a key exists under it, and an empty version is a zero-byte
  `.projr-empty` object. The bucket root is `.` in handles. Inventory
  the prefix under the claim and download first-touch rollback backups
  in bounded batches. Install retrieval payloads by rename from private
  stages on the destination filesystem after generation verification.
  Stage metadata (manifests) in a temporary directory and upload
  `FORMAT` last. Claim a destination with a conditional
  `If-None-Match: *` PUT of `<prefix>/.projr/build.lock`. Never put
  credentials in `_projr.yml`. Reuse S3 clients only within one build or
  standalone remote operation, keyed by endpoint, region, profile and
  effective addressing mode. Release them on success and failure.
  Default to path style with an explicit endpoint and the SDK default
  otherwise. On custom HTTPS endpoints request virtual hosting for
  explicit `path-style: false` when the SDK supports it. Keep HTTP on
  loopback. Sign each queued transfer and retry as a connection becomes
  available.
- `remotes.hf.<title>` (`repo` required; `repo-type`, `revision`,
  `prefix`, `token`) uses the same layout in a Hugging Face Hub
  repository (`R/remote-hf.R`, transport in `R/remote-hf-client.R`).
  Call the Python `huggingface_hub` only through
  `.hf_helper_run()`/`.hf_helper_command()` and
  `inst/python/projr_hf.py`; the runner is a Python with
  `huggingface_hub` and `hf_xet`, else `uv run --script` (PEP 723
  header; `R/uv.R`). `token` names a token (`HF_TOKEN_<NAME>`, then
  huggingface_hub’s stored token of that name, then `HF_TOKEN`/active
  login), resolved in the helper; never write tokens to config.
  [`projr_init_hf()`](https://satvilab.github.io/projr/reference/projr_init_hf.md)
  (`R/init-hf.R`) sets up runner, token, repository and write access;
  tests mock that seam (`tests/testthat/helper-hf.R`). Pin reads to one
  commit per `.with_hf_target()` scope. Publish with bookend commits
  chained by `parent_commit`: an opening commit adds
  `<prefix>/.projr/publish.json`, capped data commits upload payload,
  one closing commit holds deletions, metadata and the removal of
  `publish.json`, then tag it. Readers refuse while `publish.json`
  exists. Downloads land as plain files, never cache links.
- Define local and GitHub archives under `remotes.<type>.<title>`. Store
  the address, layout and sending options there. Select archives with
  `build.dest`: a name, a list of names, or a mapping whose option keys
  (`content`, `cue`, `inspect`, `strategy`) apply to every listed
  archive and whose archive keys take per-archive overrides. Per-archive
  settings take precedence over `build.dest` options, then
  `remotes.<type>.<title>.send`, then defaults. A bare selection
  publishes all eligible raw, output and docs directory labels. An
  explicit `content` list selects the labels to publish and can include
  cache. A title omitted from `build.dest` remains readable. Reject
  inline `build.local` and `build.github` with a pointer to `remotes`
  and `build.dest`.
- Name an archive by its title when unique across types, otherwise as
  `<type>:<title>`. Report unknown and ambiguous names. `content`,
  `cue`, `inspect`, `strategy`, `conflict` and `version` cannot be
  titles.
- A one-off `archive_github` or `archive_local` build registers
  `remotes.github.archive` or `remotes.local.archive` (path `_archive`)
  when absent, without selecting it in `build.dest`.
- A GitHub remote’s optional `prefix` starts every asset name except the
  shared `projr-manifest.lock` and package tarballs
  (`.gh_asset_name()`), so projects can share a release. The GitHub
  layer views a release through the prefix (`.gh_asset_view()`), so code
  above it uses unprefixed names. Readers without a prefix detect a
  single prefixed project’s `<prefix>-projr.zip` (or legacy
  `<prefix>-manifest.zip`). CAS remotes reject a prefix.
- A `remotes.zenodo.<title>` with `concept` or `draft` selected in
  `build.dest` becomes a GitHub-shaped remote with `transport: zenodo`
  (`.yml_zenodo_as_github()`, `R/remote-zenodo.R`). The GitHub release
  functions then call `.zen_*()`: a deposition is a release and its
  bucket files are assets (ID = bucket `version_id`). Builds write only
  to the draft and never publish; readers outside a build
  (`projr.github.transport = "zenodo-read"`) read a concept’s latest
  published record. The prefix defaults to the GitHub owner-repo. The
  not-behind check reads the open draft, else the latest published
  record. Uploads stop before a file over GitHub’s 2 GiB asset limit.
  Before a Zenodo publication’s first upload, `.zen_quota_check()`
  compares the build’s labels (uncompressed estimate), bundle and lock
  with the draft’s remaining quota and file count; Zenodo does not
  report quotas, so `.zen_quota()` assumes 50 GB and 100 files unless
  `PROJR_ZENODO_QUOTA` / `PROJR_ZENODO_MAX_FILES` are set.
- For GitHub, default the destination repository to the producer’s
  repository and the tag and title to the configured name. An explicit
  `repo` or `tag` overrides its respective default. Expand templates
  using the producer’s build context. Keep the source branch,
  destination repository, concrete release tag and requested build
  version distinct.
- [`projr_get_local()`](https://satvilab.github.io/projr/reference/projr_get.md)
  accepts a local analysis path or a current-project remote name.
  [`projr_get_github()`](https://satvilab.github.io/projr/reference/projr_get.md)
  accepts a producer repository (optionally qualified with `@branch`) or
  a registered remote name, and an optional release tag. Direct reads
  work outside a project. Local reads require neither Git nor a network
  connection.
- Use the source manifest and available files to retrieve labels from a
  completed build, independently of the current publishing selection.
  Default to the latest completed build, accept an exact version and
  verify filenames and hashes before installing files under
  `out/<label>/`. Require `overwrite = TRUE` to replace conflicting
  contents. Return the absolute output paths named by label.

### Content-addressed archives

`structure: cas` uses projcli tree-v1 metadata and BLAKE3. Store file
objects, directory trees and completed snapshot references separately.
Preserve recorded empty directories and verify restored bytes before
making them visible. Local stores default to remote metadata and support
project or both placement. S3 and Hugging Face store individual objects.
GitHub stores immutable full-store ZIPs and verifies them against
checkout locators. Keep projr accounting under `.projr/publication/` on
hierarchical CAS remotes so projcli can export the store. Keep the
default ordinary archive layout and its existing histories readable.

### Reproducing a completed build

- [`projr_reproduce()`](https://satvilab.github.io/projr/reference/projr_reproduce.md)
  compares current working files, inputs and environments with the
  latest completed build or an explicit `version`. Require checkout
  approval or an explicit `project` for unattended local runs. Isolate
  direct and staged writes in a bounded private copy. Preserve Git
  state, production results and local inputs even on failure.
- Supplying `repo` (including `"."`), `path` or `commit` always clones
  into a new or empty directory. Use the selected build’s code,
  including for the latest build at or before a commit. When both commit
  and version are specified, run that commit’s code against the named
  version.
- In fresh clones restore dependencies from the selected build’s
  lockfile (using `renv/profiles/<name>/renv.lock` and setting
  `RENV_PROFILE` when the build record or configuration names a renv
  profile). With only a DESCRIPTION, use pak and report the unpinned
  versions. Restore verified raw inputs, clear the clone’s outputs and
  run its production scripts and hooks. Run the analysis without bumping
  its version, committing, pushing or publishing artifacts.
- Compare raw inputs before execution and outputs and documents after
  collection. Use recorded membership for historical file groups and
  resolved selections for the new run. Report each category separately.
  Return overall and per-directory matches plus per-file statuses. A
  recorded empty directory can match. Missing hashes prevent a
  successful comparison.
- The `projr_init_gha("reproduce")` workflow uses its host repository’s
  read-only permissions. Stage checkout metadata, verified inputs and
  dependency downloads before starting the offline Bubblewrap sandbox.
  Keep credentials, Actions command files and the report directory
  outside the replay sandbox. Compare against the staged baseline in a
  separate read-only sandbox and upload only the comparison.
- Share pinned R, Pandoc, Quarto and projr setup across the analysis,
  production and reproduction workflows. Production dispatches run on
  the default branch with full Git history, serialize within the
  repository and pass the checkout root explicitly. Scope archiving
  credentials to the build step.

### Destination and directory templates

- Expand `@version`, `@branch`, and `@uuid` in configured directory
  paths, local destination names and paths, and GitHub release names. A
  token ends at the end of the string or before a hyphen, underscore,
  period, ordinary space, or path separator. Preserve unknown names
  literally.
- Use the build version with one `v` prefix. Capture one UUIDv4 and Git
  HEAD per build and share them with child render processes and retries.
  Encode branch names as one portable path component, preserving the
  distinction between `feature/foo` and `feature-foo`. Detached HEAD
  uses the commit SHA.
- Generate directory ignore patterns from the current YAML templates,
  including local archives. Keep the template in YAML and record the
  concrete archive destination in the production build record for
  restore.
- After every selected label reaches a destination, record the
  publication there: upsert `VERSION-history.csv` rows (by run ID and
  directory) before the `BUILD-history.csv` row, then regenerate
  `VERSION` from both. A build is published at a destination only once
  its build row exists; drop directory rows of runs without one. Keep
  the `Project:` and `<label>: <version>[*]` lines in `VERSION`, and
  make sure no other line starts with `<word>:`. Before rendering, stop
  if two selected remotes would publish the same label to the same
  release or path.
- Store local release histories in `<destination>/manifests/` for every
  layout. With `path-append-label: false` and `structure: latest`, keep
  the root’s `manifests/`, `manifest.csv`, `VERSION`,
  `VERSION-history.csv`, `BUILD-history.csv` and `CHANGELOG.md` separate
  from payload listing, hashing, purge, and restore. Report a
  conflicting payload name before writing.
- Keep a GitHub release’s title and tag identical. Only an explicitly
  configured target branch selects the commit for a new tag. Resolve
  that branch in the destination repository and leave existing release
  tags in place.

------------------------------------------------------------------------

## Tech Stack & Tooling

### Language

- **R** (≥ 4.1.0) in `R/`, with native manifest code in `src/`
  registered through `cpp11`

### Core R package dependencies (Imports)

| Package | Purpose |
|----|----|
| `renv` | Reproducible dependency management |
| `callr` | Run isolated setup, replay and Bookdown processes |
| `yaml` ≥ 2.3.4 | Read/write `_projr.yml` |
| `jsonlite` | JSON serialisation |
| `commonmark` ≥ 1.8.1 | Locate code blocks in legacy Markdown build logs |
| `curl` | All GitHub API and release-asset requests, through [`.gh_request()`](https://satvilab.github.io/projr/reference/dot-gh_request.md) (`R/github-request.R`), including reads from a restored renv library |
| `processx` | Run analysis R sessions and external commands (git, Python, uv) |
| `gitcreds` | Read GitHub tokens from git’s credential store |
| `askpass` | Hidden token prompts |
| `rprojroot` | Reliable project-root detection |
| `desc` | Read/write `DESCRIPTION` |
| `fs` | File-system operations |
| `digest` | SHA-256 snapshot IDs and historical MD5 hashing |
| `uuid` | Random UUIDv4 identifiers for build templates |
| `filelock` | Serialize concurrent updates to project manifests |
| `cli` | Console output |

### Suggested / optional dependencies

`gert`, `gh` (Git/GitHub), `rmarkdown`, `quarto`, `bookdown`, `knitr`
(document rendering), `testthat` ≥ 3.1.7 (testing), `devtools`,
`usethis`, `roxygen2` (development). `usethis` is for tests only
([`usethis::with_project()`](https://usethis.r-lib.org/reference/proj_utils.html)):
projr’s own code must not call it. Project setup creates GitHub
repositories through
[`.gh_request()`](https://satvilab.github.io/projr/reference/dot-gh_request.md)
([`.gh_repo_create_httr()`](https://satvilab.github.io/projr/reference/dot-gh_repo_create_httr.md))
and writes licence and README files from `inst/templates/`
(`R/init-template.R`).

### What NOT to use

- **Do not use `piggyback`** for GitHub Release operations — all GitHub
  API calls go through curl via
  [`.gh_request()`](https://satvilab.github.io/projr/reference/dot-gh_request.md)
  (`R/github-request.R`; callers in `R/remote-github-httr.R`). Do not
  add `httr`, `httr2`, `glue` or `xfun` back to Imports. Tests mock
  [`.gh_request()`](https://satvilab.github.io/projr/reference/dot-gh_request.md)
  with `local_mocked_bindings()` (see `tests/testthat/helper-github.R`).
- **Do not use the `magrittr` pipe (`%>%`)** — use the native R pipe
  `|>` instead.
- **Do not edit files in `man/`** — they are auto-generated by
  `roxygen2`.

### Document rendering

- Quarto (`quarto-dev/quarto-actions`)
- R Markdown / Bookdown

------------------------------------------------------------------------

## Setup Commands

Run these commands once to configure a local development environment.

### 1. Install system dependencies (Ubuntu / Debian)

``` bash
sudo apt-get update -y
sudo apt-get install --no-install-recommends -y \
  libcurl4-openssl-dev libfontconfig1-dev libfreetype6-dev \
  libgit2-dev libjpeg-dev libpng-dev libx11-dev pandoc
```

### 2. Install Quarto

Follow the instructions at <https://quarto.org/docs/get-started/> or
use:

``` bash
# Via quarto-dev/quarto-actions (CI)
# Locally: download installer from https://quarto.org
```

### 3. Restore R dependencies with renv

``` r

# Inside an R session at the project root:
renv::restore()
```

### 4. Load the package for interactive development

``` r

devtools::load_all()
```

------------------------------------------------------------------------

## Build & Test Instructions

### Run the test suite (LITE mode — recommended for development)

``` r

devtools::load_all()
.test_set_lite()
devtools::test()
```

LITE mode skips exhaustive parameter combinations. Enable it in each
development session.

### Run the full test suite

``` r

Sys.setenv(NOT_CRAN = "true")
Sys.unsetenv(c("R_PKG_TEST_CRAN", "R_PKG_TEST_LITE"))
devtools::load_all()
devtools::test()
```

Use full mode for pre-release validation.

### Debug a specific test

From the repository root, run
`testthat::test_local(filter = "^build-hooks$")` for one file. See [test
selection](https://satvilab.github.io/projr/test-strategy.html#rerun-specific-tests)
for a repeatable subset across files, including a case skipped in LITE.
With testthat 3.2.0 or newer, select an exact test by description. Check
the reported names and counts. Earlier top-level code still runs,
including loops that create tests. Keep expensive cases inside named
tests. Confirm that LITE or CRAN mode did not skip the intended case.

``` r

Sys.setenv(NOT_CRAN = "true")
Sys.unsetenv(c("R_PKG_TEST_CRAN", "R_PKG_TEST_LITE"))
pkgload::load_all(".")
testthat::test_file(
  "tests/testthat/test-build-hooks.R",
  desc = ".build_hooks_run executes pre hooks for production builds",
  package = "projr", load_package = "source"
)
```

### R CMD check

``` r

devtools::check()
```

### Format R code

Use Air for package code and tests. From the repository root, run the
first command to format and the second to check for pending changes.

``` sh
air format R tests
air format --check R tests
```

Positron includes Air. In Positron or VS Code, use **Format Document**
on an R file. For the terminal command, see the [Air CLI installation
guide](https://posit-dev.github.io/air/cli.html).

### Update documentation

``` r

devtools::document()   # Regenerates man/ and NAMESPACE from roxygen2 comments
```

### Website examples

Use the conventional `_raw_data/` and `_output/` folders in the first
example so a new user can publish with
`projr_build(archive_github = TRUE)` before writing any YAML. Show how
to run
[`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md)
in a fresh checkout. Keep the homepage and getting-started example in
sync, and put the complete list of options and conventions in the
configuration and function references.

Keep each introductory diagram’s Mermaid source beside its rendered SVG
in `vignettes/figures/`. Update both when the workflow changes. Use the
folder paths readers see on disk and give each figure a text
alternative.

### Verify pkgdown reference index

``` r

pkgdown::check_pkgdown()
```

------------------------------------------------------------------------

## Coding Style & Conventions

### Naming

- **Exported functions**: `projr_` prefix, `snake_case` (e.g.,
  [`projr_build_patch()`](https://satvilab.github.io/projr/reference/projr_build.md)).
- **Internal functions**: `.` prefix, `snake_case` (e.g.,
  `.hash_file()`).
- **Variables**: descriptive `snake_case`; avoid single-letter or highly
  abbreviated names.
- **Temporal pairs**: prefer `before`/`after`, `previous`/`current`,
  `old`/`new` over generic `_pre`/`_post` suffixes.
- **File paths**: use `filename` (name only) or `filepath` (full path);
  use plural (`filenames`, `filepaths`) for vectors.

### Code style

- Indent with **2 spaces**.
- Use the **native pipe** `|>`, not `%>%`.
- Keep functions focused and modular.
- Validate public inputs before modifying files or contacting a remote.
  Use the shared `.assert_*()` helpers from `R/check.R`. Use
  `.assert_flag()` for scalar switches, `.assert_in_single()` for a
  single choice and `.assert_count()` for whole-number counts. Optional
  NULL arguments pass validation.

### Documentation (roxygen2)

All **exported** functions must include:

``` r

#' @title Short title
#' @description Detailed description.
#' @param x character. Description of x.
#' @return Describe the return value.
#' @export
#' @examples
#' \dontrun{
#'   projr_example()
#' }
```

Internal functions (`.` prefix) must **not** have `@export`.

### Logging

- Use
  [`.cli_debug()`](https://satvilab.github.io/projr/reference/dot-cli_debug.md),
  `.cli_info()`,
  [`.cli_success()`](https://satvilab.github.io/projr/reference/dot-cli_success.md),
  [`.cli_step()`](https://satvilab.github.io/projr/reference/dot-cli_step.md)
  — they automatically read the `PROJR_OUTPUT_LEVEL` environment
  variable.
- Do **not** pass `output_level` as a function parameter.
- Announce steps at the point the build attempts them. Reserve success
  messages for confirmed outcomes and keep routine skips out of standard
  output.
- Record the build version, active profiles, script and hook paths,
  destination decisions, and failure reason in the detailed log.
  Summarize file operations per directory or batch. Preserve prior
  history and the current log through cache cleanup.

### Tests

- Framework: `testthat` edition 3 (`Config/testthat/edition: 3` in
  `DESCRIPTION`).
- Test files: `tests/testthat/test-{feature}.R`.
- Helper functions: `tests/testthat/helper-*.R` (not in `R/`).
- Give each top-level `test_that()` a unique literal description within
  its file. Share repeated work in functions called inside named tests.
- Add `skip_if(.is_test_lite())` to comprehensive / exhaustive-parameter
  tests.
- Add `skip_if(.is_test_cran())` to any test that is slow or hits the
  network.
- Keep the installed CRAN check offline and under one minute. Its file
  selection lives in `tests/testthat.R`. LITE and Full discover all test
  files.
- Keep Git test identities in temporary fixture repositories and scope
  author and committer environment variables to the test session. When
  project initialization needs a Git identity, write it to the project
  repository.
- Wrap tests that need a temporary project in
  [`usethis::with_project()`](https://usethis.r-lib.org/reference/proj_utils.html).

### Commits / PRs

- When publication resumes, follow [package release
  verification](https://satvilab.github.io/projr/test-strategy.html#package-release-verification).
  A stable three-part version change on `main` or a matching tag push
  starts candidate checks. Publish only the tested tarball, keep
  released version tags fixed and use a fresh manual run for tag-only
  repair.

- Make **minimal, surgical changes** — change as few lines as possible.

- Run the relevant tests and Air checks before committing. Regenerate
  documentation for changes to help or exports. Run LITE and broader
  checks on integrated changes.

- Update `_pkgdown.yml` when adding or removing exported functions, then
  verify with
  [`pkgdown::check_pkgdown()`](https://pkgdown.r-lib.org/reference/check_pkgdown.html).

- Ensure files end with a **single newline** and have **no trailing
  whitespace**.

- Never leave [`browser()`](https://rdrr.io/r/base/browser.html) or
  unguarded interactive debugging calls in committed code.

### Environment variables

| Variable | Values | Purpose |
|----|----|----|
| `PROJR_AUTO_INSTALL` | `TRUE` / `FALSE` | Override build tool installation policy with always or never |
| `PROJR_OUTPUT_LEVEL` | `none` / `std` / `debug` | Console verbosity |
| `PROJR_CLEAR_OUTPUT` | `pre` / `post` / `never` | When to clear output dirs (overrides `build.clear-output`; default `never`) |
| `PROJR_LOG_DETAILED` | `TRUE` / `FALSE` | Create detailed log files |
| `PROJR_ZENODO_QUOTA` | size (`200GB`) | Quota of a Zenodo record with a raised quota (default 50 GB, assumed) |
| `PROJR_ZENODO_MAX_FILES` | count | File limit of such a Zenodo record (default 100) |
| `PROJR_LOG_PROGRESS_SECONDS` | seconds | Interval between transfer progress lines in the detailed log (default 30) |
| `PROJR_PYTHON` | path or command | Python for `.py` scripts and hooks (default `python3`, then `python`) |
| `PROJR_CHECK_PATH_LENGTH` | `TRUE` / `FALSE` | `FALSE` skips the Windows path-length check before restores, fetches, extraction and directory copies (build includes, docs collection, local archives) |
| `PROJR_S3_CONCURRENCY` | count | Concurrent S3 payload uploads and downloads, including CAS downloads (default 8; `1` = sequential; maximum 64) |
| `PROJR_MAX_DOWNLOAD_SIZE` | size (`50GB`) / `none` | Largest download or unpacked ZIP archive (default `20GB`) |
| `R_PKG_TEST_LITE` | set / unset | Enable LITE test mode |
| `R_PKG_TEST_CRAN` | set / unset | Enable CRAN test mode |
| `GITHUB_PAT` | token | GitHub authentication (highest priority) |
| `GITHUB_PAT_<NAME>` | token | Token for GitHub remotes with `token: <name>` (then git credential `https://<name>@github.com`, then the usual chain) |
| `HF_TOKEN_<NAME>` | token | Token for hf remotes with `token: <name>` (then huggingface_hub’s stored token `<name>`, then `HF_TOKEN`/active login) |

## Ponytail

For coding, refactoring, bug-fixing, review and implementation design,
read `.agents/skills/ponytail/SKILL.md` and apply Ponytail in **full**
mode by default. Use **ultra** only when explicitly requested.
Repository-specific correctness, security, architecture and validation
requirements take precedence over generic simplification guidance.

Read the matching `.agents/skills/<name>/SKILL.md` for each task. Use
`ponytail-audit` for a repository audit and `ponytail-review` for a
change. Both normally report findings only. Run `ponytail-task-to-pr`
only when the operator names it.

### Ponytail free mode

When the operator explicitly requests **free** mode for one of these
three workflows, treat that request as the go-ahead for the named task.
State the plan and proceed without asking for the same permissions
again. For `ponytail-task-to-pr` this satisfies the confirmation in
step 1. For a free audit or review, complete the report and follow up on
verified findings within scope. Keep independent reviewers read-only on
code.

You may fix findings, run checks, commit and push the task branch, open
or continue its PR, publish independent reviews, reply to GitHub
comments and resolve addressed review threads. Explain rejected findings
and leave disputed human threads open. Leave the PR open for the
operator to merge.

Free mode applies only to that task in this repository. Respect narrower
instructions such as `local only` or `report only`. Ask before expanding
scope. Free mode grants no permission to force-push, merge, release or
publish research data. Keep the usual validation and review
requirements.

## GitHub issues and Projects

For issue and Project administration, use the canonical
[MiguelRodo/github-projects-skill](https://github.com/MiguelRodo/github-projects-skill/tree/main/skills/github-projects)
skill and read [the issue routing
contract](https://github.com/SATVILab/projr/blob/main/.projects/project.md)
before choosing a destination. Use `SATVILab/projr` for ordinary package
work. The contract lists the private exceptions for Miguel Rodo’s PhD
thesis and exploratory roadmap work.

## Engineering principles

Optimise for operational simplicity, reliability, reproducibility and
recoverability. Assume capable coding agents will maintain the
implementation. Additional implementation complexity is acceptable when
it demonstrably improves these properties or reduces human intervention.
Prefer the simplest design that achieves those outcomes. Avoid
unnecessary coupling, dependencies and failure modes. Preserve
deliberate safeguards unless they are redundant, obsolete or better
addressed by a simpler design.

Record newly discovered bugs with a short reproducer or other evidence
and explain the impact. Fix confirmed bugs within the scope of the task
when appropriate, with a focused regression test. Track unrelated bugs
separately. Investigate plausible risks in proportion to their impact.
If a failure could erase research data, expose private files or silently
change results, probe it even before anyone reports it. For minor
concerns, start with a quick check and move on unless the evidence
warrants more work. Do not let speculative edge cases expand the work
indefinitely.

Keep scientific assumptions, statistical methods, data transformations
and analytical decisions transparent, independently testable and
understandable to human researchers.

Development builds never clear final local output directories.
Development staging cleanup is independent of final-output clearing.

Development builds accept `clear_staging = NULL` (resolve
`dev.clear-staging`, default true). True uses the existing active
staging cleanup, false or an empty sequence retains staging, positive
regular expressions select relative directory subtrees, and quoted
exclusions beginning with `!` protect subtrees, even inside selected
parents. Preserve the staging root, root-level files and reserved `old`;
`docs` and `docs-*` follow the same staging rules as outputs. Never
traverse links during selective cleanup. Profiles replace this setting
whole. Production staging remains unchanged, as does
`dev.clear-old-builds`.
