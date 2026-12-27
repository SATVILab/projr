# Changelog

## projr 0.28.0

- Set `quarto-project` in `_projr.yml` or a profile to override native
  Quarto settings. Selecting book chapters keeps the appendices. Projr
  restores the original project YAML even if the build fails
  ([\#1538](https://github.com/SATVILab/projr/issues/1538)).

- Put `"@quarto-project"` between scripts in `steps` to render the
  project once at that point. Without project settings, projr creates a
  temporary default project and lets Quarto discover and render the
  documents ([\#1565](https://github.com/SATVILab/projr/issues/1565)).

- Use `approve = TRUE` to approve one development or production build
  without saving approval. Run from the checkout root or pass its path
  in `project`
  ([\#1537](https://github.com/SATVILab/projr/issues/1537)).

- Build previews and builds now use the active profile’s version format
  when choosing the default version bump
  ([\#1555](https://github.com/SATVILab/projr/issues/1555)).

- [`projr_build_recover()`](https://satvilab.github.io/projr/reference/projr_build_recover.md)
  can restore a cleared file such as `stats-model.csv` if it still
  matches `stats-*.csv`. A new conflict with an input invalidates the
  previous confirmation
  ([\#1552](https://github.com/SATVILab/projr/issues/1552)).

- Keep hashing enabled for directories you publish to `latest` or
  `archive` destinations. Projr checks files against the manifest and
  stops if the manifest is missing or the files have changed. This
  prevents a missing file list from emptying an archive
  ([\#1547](https://github.com/SATVILab/projr/issues/1547),
  [\#1549](https://github.com/SATVILab/projr/issues/1549)).

- GitHub and Zenodo uploads with `split` enabled can now split a single
  oversized file into parts that fit `max-size`. Projr reassembles and
  verifies the file on download
  ([\#1530](https://github.com/SATVILab/projr/issues/1530)).

- [`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md)
  now resolves the requested producer version before updating local
  inputs. If the recorded file list is missing, it stops and leaves your
  inputs in place
  ([\#1548](https://github.com/SATVILab/projr/issues/1548)).

- Build lookup skips fenced examples in legacy logs and stops when
  conflicting histories leave the requested build ambiguous
  ([\#1532](https://github.com/SATVILab/projr/issues/1532),
  [\#1554](https://github.com/SATVILab/projr/issues/1554)). Hosted
  reproduction now detects inputs changed by pre-build hooks even when
  the outputs match
  ([\#1553](https://github.com/SATVILab/projr/issues/1553)).

- Editing one Git setting preserves disabled commits and pushes. Builds
  using gert now record tracked deletions even with
  `add-untracked: false`
  ([\#1550](https://github.com/SATVILab/projr/issues/1550),
  [\#1551](https://github.com/SATVILab/projr/issues/1551)).

- `projr_comp_run(restore = TRUE)` uses the calling session’s copy of
  projr to restore dependencies and keeps each project’s library search
  order ([\#1514](https://github.com/SATVILab/projr/issues/1514)).

- The projr package release workflow now waits for GitHub’s listing to
  reflect draft creation, upload and publication without repeating those
  operations ([\#1527](https://github.com/SATVILab/projr/issues/1527)).

## projr 0.27.0

- Breaking change. Replace `build.scripts` and `dev.scripts` with
  `build.steps` and `dev.steps`. Use `steps =` in R. Place a pipeline in
  the list with `- pipeline: analysis` where it should run. A dev list
  replaces the whole build list. Keep hooks separate.

- Within a pipeline, use `steps` for scripts and documents. Declare
  stages in execution order with `raw` and `output`. Stages run on every
  build unless you opt into reuse with `reuse: true`
  ([\#1374](https://github.com/SATVILab/projr/issues/1374),
  [\#1375](https://github.com/SATVILab/projr/issues/1375)).

- First builds and previews now work with rprojroot 2.0.2
  ([\#1406](https://github.com/SATVILab/projr/issues/1406)).

- Inspect a development or production build offline before approving it
  with
  [`projr_build_plan()`](https://satvilab.github.io/projr/reference/projr_build_plan.md)
  ([\#1359](https://github.com/SATVILab/projr/issues/1359)).

- Set `settings.r.library` to an existing path or `renv` to run analysis
  code with its own packages. Build tools use the calling R session’s
  libraries. In-place reproduction uses the same study library. Leave
  the setting out for the usual behaviour
  ([\#1353](https://github.com/SATVILab/projr/issues/1353),
  [\#1489](https://github.com/SATVILab/projr/issues/1489)).

- Breaking change
  ([\#1401](https://github.com/SATVILab/projr/issues/1401)). Use
  [`projr_init_full()`](https://satvilab.github.io/projr/reference/projr_init.md),
  [`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md)
  and
  [`projr_par_get()`](https://satvilab.github.io/projr/reference/projr_par_get.md)
  for initialisation, fetching inputs and reading parameters. Use
  `parameters`, `settings.version-format`, `settings.hashing.approach`
  and `build.restrictions.not_behind_git` in YAML. Development builds
  manage their own version and leave final outputs in place. Use
  `clear_staging` to control development cleanup.

- [`projr_reproduce()`](https://satvilab.github.io/projr/reference/projr_reproduce.md)
  now runs the edited analysis with local inputs and the current project
  environment. Supply `repo = "."`, `path` or `commit` for a fresh
  clone. Compare inputs, outputs and documents separately. An input
  change now prevents an overall exact match even if outputs agree
  ([\#1376](https://github.com/SATVILab/projr/issues/1376)).

- Run independent pipelines together with a `parallel` group of
  `pipeline` entries in `build.steps` or `dev.steps`. Nested script
  groups share the worker limit. Builds warn if worker or hashing limits
  exceed available CPUs
  ([\#1382](https://github.com/SATVILab/projr/issues/1382),
  [\#1304](https://github.com/SATVILab/projr/issues/1304)).

- Production builds snapshot R dependencies with renvvv, native renv or
  pak. Use
  [`projr_packages_snapshot()`](https://satvilab.github.io/projr/reference/projr_packages_snapshot.md)
  for one snapshot. Failed build snapshots now warn by default and
  preserve the last good lockfile. Replace `build.renv: false` or
  `never` with `build.r-packages.snapshot: false`. Move `pre`, `post`
  and `pre-and-post` to `settings.r.packages.snapshot`. Omit the old
  `true` or `auto` setting for both phases
  ([\#1367](https://github.com/SATVILab/projr/issues/1367),
  [\#1383](https://github.com/SATVILab/projr/issues/1383)).

- Set `build.docs-collect: false` to leave rendered reports where their
  renderers write them and select what to archive with a `post-output`
  hook.

- Production builds now check for undeclared root files before each Git
  commit that stages new files. By default, CSVs and PDFs created by
  hooks and analysis steps stay out of Git
  ([\#1477](https://github.com/SATVILab/projr/issues/1477)).

- Top-level `files` groups accept patterns such as `"survey-*.csv"` and
  `"data/**/*.csv"`. Builds record the matching files, and restores use
  the members recorded for the selected version
  ([\#1369](https://github.com/SATVILab/projr/issues/1369)).

- Restore and reproduction now use the selected archive for inputs and
  missing manifests. An explicit `destination` must be a registered
  title, qualified when ambiguous (for example, `"local:reports"`). Omit
  it for automatic discovery. Register custom GitHub tags under
  `remotes.github` or download directly with
  `projr_get_github(repo = ..., tag = ...)`
  ([\#1384](https://github.com/SATVILab/projr/issues/1384)).

- Projr signs S3 transfers when a connection becomes available and signs
  each retry again. Set `path-style: false` to request bucket hostnames
  on custom HTTPS endpoints with a compatible SDK. Custom endpoints
  still use path style by default
  ([\#1312](https://github.com/SATVILab/projr/issues/1312)).

- Use
  [`projr_packages_restore()`](https://satvilab.github.io/projr/reference/projr_packages_restore.md)
  to restore missing locked packages and
  [`projr_packages_install()`](https://satvilab.github.io/projr/reference/projr_packages_restore.md)
  to install new analysis dependencies. Opt in during builds with
  `build.r-packages` or `dev.r-packages`. Incomplete preparation
  preserves the previous lockfile. Set `settings.r.packages.must-work`
  to require success
  ([\#1355](https://github.com/SATVILab/projr/issues/1355),
  [\#1383](https://github.com/SATVILab/projr/issues/1383)).

- Standalone reports use the same Quarto wrapper or command line and the
  same R Markdown embedding options at every worker count
  ([\#1381](https://github.com/SATVILab/projr/issues/1381)).

- Each R script, hook and standalone R Markdown document now starts in a
  fresh R process and uses its global environment. Load dependencies in
  each step or set `settings.r.session: shared` to carry state between
  sequential steps. Parallel branches stay separate at every worker
  count. Set `settings.r.startup: exclude-user` to skip home startup
  files. Build records include the package versions observed in the
  analysis processes
  ([\#1352](https://github.com/SATVILab/projr/issues/1352),
  [\#1360](https://github.com/SATVILab/projr/issues/1360),
  [\#1361](https://github.com/SATVILab/projr/issues/1361)).

- Build staging under `.projr/staging/` is isolated by checkout and
  branch, including when several projects use a shared cache. Locate
  files with
  [`projr_path_get_staging()`](https://satvilab.github.io/projr/reference/projr_path_get_staging.md)
  or directories with
  [`projr_path_get_staging_dir()`](https://satvilab.github.io/projr/reference/projr_path_get_staging.md).
  Use `staged = FALSE` in
  [`projr_path_get()`](https://satvilab.github.io/projr/reference/projr_path_get.md),
  [`projr_path_get_dir()`](https://satvilab.github.io/projr/reference/projr_path_get_dir.md)
  and
  [`projr_use_data()`](https://satvilab.github.io/projr/reference/projr_use_data.md)
  to write directly to final locations
  ([\#1370](https://github.com/SATVILab/projr/issues/1370)).

- Post-output hooks can read staged documents and outputs before
  `clear-output: post` removes unchanged files from the previous build.

## projr 0.26.0

- Declare individual raw and output files in `_projr.yml`. File groups
  retain their project-relative paths for builds, manifests, archives
  and restores. Use
  [`projr_path_get_files()`](https://satvilab.github.io/projr/reference/projr_path_get_files.md)
  to read the active paths and
  [`projr_restore_check()`](https://satvilab.github.io/projr/reference/projr_restore_check.md)
  to verify that archived inputs are available.
- Builds check declared files against predicted render intermediates.
  Overlapping sources must agree even when one already matches the
  checkout.

## projr 0.25.2

- Builds and manual version changes protect the stable components of
  recorded releases. You can still change the development suffix or
  separator.

- All 18 documented version formats now support stable and development
  versions, including major-only versions and fixed `1` or `9000`
  suffixes. Version reads reject misplaced separators instead of
  silently changing a development version such as `1.2-1` into the
  stable version `1.2.1`.

- Archive comparisons accept major-only versions. Requesting a bump
  absent from the configured format now names the missing component
  before the build.

## projr 0.25.1

- Version reads and development builds now report a component count
  mismatch before formatting or incrementing a version. For a stable
  version such as `1.2`, set `settings.version-format` to
  `major.minor-dev`
  ([\#1336](https://github.com/SATVILab/projr/issues/1336)).

## projr 0.25.0

- Development builds accept `clear_staging` and `dev.clear-staging` to
  retain or selectively clear directories in the current staging area.
  Clean staging remains the default. Quoted `!` regular expressions
  protect subtrees, including nested exclusions. Production builds keep
  their existing staging and final-output policies.

## projr 0.24.0

- Development builds never clear final local output directories, even
  with `clear_output = "pre"` or `"post"`, or a production clearing
  policy set through the environment or configuration. Development
  staging is still cleared separately.

## projr 0.23.3

- [`projr_comp_run()`](https://satvilab.github.io/projr/reference/projr_comp_clone.md)
  loads each checkout’s own `.Rprofile` before running its build so the
  project can select its library and other startup settings.
- Close streamed upload files when GitHub and Zenodo requests finish or
  fail.
- Stage and verify only changed files when fetching local project dev
  outputs with `sync-diff`, `inspect: manifest` and `cue: if-change`.
  When content caching is enabled, retain verified files needed to
  restore the full snapshot, including unchanged files missing from the
  cache ([\#1312](https://github.com/SATVILab/projr/issues/1312)).
- Reject a local archive generation change between direct input
  resolutions before running consumer hooks or scripts
  ([\#1317](https://github.com/SATVILab/projr/issues/1317)).
- Use the configured S3 client when signing and sending requests.
  Presigned streaming uploads send the same `Content-MD5` value used by
  the signer.
- Read GitHub CAS locators without temporary filesystem paths and
  shorten the private reproduction worktree paths on Windows.
- Check local output, build cache and archive paths before they can
  overwrite versioned data or clear a checkout, raw inputs or a CAS
  store. Keep earlier build folders that contain declared raw inputs.
- Keep fetched raw inputs and their records when rolling back an
  enclosing output directory.
- With post-build output cleanup, verify unchanged file bytes before
  deleting old results. Files rewritten with the same size and timestamp
  survive.
- Reject filename collisions that would lose files on a case-insensitive
  local archive filesystem.

## projr 0.23.2

- Dev builds can read whole directories in local `archive` and `latest`
  remotes with `mode: direct`. A pinned archive build can reuse an
  earlier payload. A `latest` remote needs a separate directory per
  label. Use `inspect: file` to verify the hashes in place before hooks
  and scripts run
  ([\#1303](https://github.com/SATVILab/projr/issues/1303)).
- Dev builds can read a local `stage: dev` project source in place with
  `build.source.<name>.mode: direct`. Each build resolves its
  whole-directory inputs at startup. The producer must finish first and
  keep its outputs stable while the consumer runs
  ([\#1305](https://github.com/SATVILab/projr/issues/1305)).
- Ignore `.projr-source-*` staging directories in Git, R package builds
  and raw-input scans. An input directory containing only abandoned
  stages still triggers an `if-empty` fetch. Keep rollback backups on
  disk during
  [`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md)
  and omit them from CAS publication
  ([\#1306](https://github.com/SATVILab/projr/issues/1306)).
- Recognize a live checkout lock owner on macOS when JSON rounds the
  stored process start time.
- Shorten local and Zenodo publication recovery backup paths on Windows.

## projr 0.23.1

- Quarto builds preserve CLI options on older R wrappers that expose
  `pandoc_args`, including the default for offline HTML and staging
  paths for profiled projects. If the wrapper cannot express a requested
  option, projr checks the installed CLI before rendering and uses it
  directly when it supports the option
  ([\#1297](https://github.com/SATVILab/projr/issues/1297)).
- Builds use older `cli` and `gert` interfaces where possible. Package
  citation entries require `cffr` 1.0.0, and publication retry without
  the Git CLI requires `gert` 2.4.0. S3 publishing checks conditional
  upload support before the build and uses Signature V4 for presigned
  downloads. The Hugging Face helper checks that uv can run isolated
  scripts ([\#1297](https://github.com/SATVILab/projr/issues/1297)).
- Compatibility CI runs the same tests on R 4.1 with historical packages
  and on current R with current packages and tools. The historical job
  uses the declared minimums for `renv`, `ps`, `curl`, `gert`, `cffr`,
  `paws.storage` and `zip`, which postdate 2022
  ([\#1297](https://github.com/SATVILab/projr/issues/1297)).

## projr 0.23.0

- Use
  [`projr_remote_prune()`](https://satvilab.github.io/projr/reference/projr_remote_prune.md)
  to preview and confirm local archive retirement, and resume
  interrupted removal from the saved plan
  ([\#230](https://github.com/SATVILab/projr/issues/230)).
- Reject local archives whose writable paths overlap analysis
  directories, hashed caches or caches selected for publication
  ([\#1291](https://github.com/SATVILab/projr/issues/1291)).
- Preserve the standard cache exclusion when no projr project is active
  ([\#1292](https://github.com/SATVILab/projr/issues/1292)).

## projr 0.22.0

- Enable offline content caching with `settings.cache-content: true`.
  The store defaults to `.projr/cache/`. Use `cache-store: true` on a
  cache directory to relocate it, or `cache: false` on a label to opt it
  out. Verified file contents are deduplicated across snapshots and
  reused by
  [`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md)
  and
  [`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md)
  for offline restores
  ([\#1060](https://github.com/SATVILab/projr/issues/1060)).

- S3 publications inventory the claimed prefix once and back up
  overwritten objects concurrently. Retrieval stages payloads on the
  destination filesystem so verified files can be installed by rename.

- [`projr_init_gha()`](https://satvilab.github.io/projr/reference/projr_init_gha.md)
  generates default-branch production workflows and isolated
  reproduction workflows with per-file comparison artifacts
  ([\#1242](https://github.com/SATVILab/projr/issues/1242),
  [\#1235](https://github.com/SATVILab/projr/issues/1235)).

- S3 archives and latest destinations transfer small payload files
  concurrently and retry individual requests on HTTP 429 and 5xx
  responses. Set `PROJR_S3_CONCURRENCY` to change the default of eight
  transfers ([\#1268](https://github.com/SATVILab/projr/issues/1268)).

- Use `repo-type: bucket` under `remotes.hf` to publish and restore
  files with native Hugging Face Storage Bucket Xet transfers and
  `HF_TOKEN` ([\#1269](https://github.com/SATVILab/projr/issues/1269)).

- Recover interrupted local, GitHub and S3 publications from the
  original checkout and verify the saved build before retrying. Local
  and S3 readers reject a changed archive generation before installing
  staged files. An abandoned claim without a journal, including one left
  on an ephemeral runner that lost its recovery state, requires manual
  verification and recovery
  ([\#1236](https://github.com/SATVILab/projr/issues/1236)).

- Publish all titles targeting the same archive under one claim and
  finalize their shared metadata once
  ([\#1231](https://github.com/SATVILab/projr/issues/1231)).

- `settings.r.path` now accepts a working Rscript on Windows; its output
  was previously misread because of Windows line endings.

- Reproduction results identify cold and cache-assisted replays and list
  restored cache labels and their verified snapshot IDs
  ([\#1229](https://github.com/SATVILab/projr/issues/1229)).

- `projr_reproduce(cache = ...)` can restore verified cache directories
  from the selected build’s archive before replaying the analysis
  ([\#1229](https://github.com/SATVILab/projr/issues/1229)).

- Declare supported R and Python versions and machine-local interpreter
  paths. Builds validate versions before writing, record them, and
  report differences during reproduction
  ([\#1239](https://github.com/SATVILab/projr/issues/1239)).

- Opt in to a project Python environment with `build.python`. Builds run
  scripts and hooks in an existing `.venv` and record the dependency
  lock. Reproduction verifies that lock and restores the environment
  ([\#1238](https://github.com/SATVILab/projr/issues/1238)).

- Deprecated `projr_yml_script_add()` and its pre/post wrappers in
  favour of
  [`projr_yml_hooks_add()`](https://satvilab.github.io/projr/reference/yml-hooks.md)
  and its wrappers
  ([\#1248](https://github.com/SATVILab/projr/issues/1248)). The
  deprecated helpers append unique paths regardless of `title` or
  `overwrite`. Pass `overwrite = FALSE` to append with the modern
  helpers, which replace the phase’s paths by default. Remove new hooks
  by editing their paths in `build.hooks` and `dev.hooks`. Removal by
  title only applies to legacy `build.script` entries. All cues register
  hooks for every production build. Only `NULL`, `"build"` and `"dev"`
  also register development hooks. Production `pre` hooks run before the
  pre-build commit and version bump, and `post` hooks run after
  publication. Use `post-output` for changes that belong in the hashed,
  committed and published outputs.

- `clear-output: post` compares file times to the millisecond, so
  unchanged files are reliably cleared (it could keep them on 32-bit
  Windows).

- Windows R 4.1 and older-dependency compatibility fixes
  ([\#1199](https://github.com/SATVILab/projr/issues/1199)):

  - Windows path-length checks no longer fail in
    [`base::dirname()`](https://rdrr.io/r/base/basename.html) on paths
    of 260 characters or more, and now stop early before CAS and
    manifest store writes.
  - Updating `.gitignore` and `.Rbuildignore` no longer duplicates a
    leading UTF-8 BOM on non-UTF-8 locales (such as Windows R 4.1).
  - Build recovery directory copies delegate to
    [`fs::dir_copy()`](https://fs.r-lib.org/reference/copy.html) on
    Windows and guard against `NA` entry types.
  - Relative `RENV_PATHS_LOCKFILE` paths are resolved against the
    project root when using `renv` \< 1.3.0.
  - Concurrent download support checks parse pre-release libcurl
    versions (such as `8.14.1-DEV`) via `.curl_version_at_least()`.
  - Publication retry verification falls back from
    [`gert::git_restore()`](https://docs.ropensci.org/gert/reference/git_restore.html)
    to
    [`gert::git_reset_hard()`](https://docs.ropensci.org/gert/reference/git_reset.html)
    on `gert` \< 2.5.0.

- Publishing with gert no longer requires gert 2.5.0 or later (it called
  [`gert::git_config_get()`](https://docs.ropensci.org/gert/reference/git_config.html)).

- The build-record ignore preflight error now reads “Git ignore rules
  block required production build record path(s)”.

- Preview and safely remove abandoned checkout locks with
  [`projr_build_unlock()`](https://satvilab.github.io/projr/reference/projr_build_unlock.md).
  Interrupted production builds preserve checkout recovery metadata, and
  preflight errors give recovery steps for upstream and archive blockers
  ([\#1267](https://github.com/SATVILab/projr/issues/1267)).

## projr 0.21.1

- projr compiles on Windows with R 4.1 (Rtools40), whose headers lack
  `WC_ERR_INVALID_CHARS`.

- Production builds now check during preflight whether Git ignores any
  required build record paths (such as `.projr/manifests/<label>/` or
  `.projr/builds/`) before running scripts or building the package,
  reporting the ignored path and the matching ignore rule
  ([\#1260](https://github.com/SATVILab/projr/issues/1260)).

- Production builds no longer fail with “subscript out of bounds” after
  copying the built package when another output directory has no
  `package: true`.

- The `CITATION.cff` version update no longer fails without a
  `preferred-citation` block (or with one as the last line), and now
  updates unquoted `version:` fields.

- A `DESCRIPTION` without a `Package` field no longer breaks
  package-name lookup.

- Reading `_projr.yml`, profile files and `.projr/config/*.yml` no
  longer warns “incomplete final line found” when a file lacks a
  trailing newline.

## projr 0.21.0

- Quarto documents, Jupyter notebooks, and Quarto projects now render
  and inspect directly through the Quarto CLI (`QUARTO_PATH` or `quarto`
  on `PATH`) via `processx` when the `quarto` R package is not
  installed, honouring profiles, `args_engine` options (`output_file`,
  `metadata`, `execute_params`, etc.), the build’s R executable and renv
  libraries; dependency checks accept either the R package or the CLI
  ([\#1237](https://github.com/SATVILab/projr/issues/1237)).

- CRAN preparation
  ([\#146](https://github.com/SATVILab/projr/issues/146)), continued:
  most exported help pages now have examples that run in the temporary
  directory (builds, restores and other slower examples under
  `\donttest{}`); the remaining `\dontrun{}` examples say what they need
  (credentials, network access, Git or interactive input). New
  [`projr_cache_clear()`](https://satvilab.github.io/projr/reference/projr_cache_clear.md)
  removes projr’s user cache. The GitHub metadata cache drops entries
  unused for 30 days, and the least recently used beyond

  50. uv’s package cache and downloaded Pythons for projr’s helpers now
      live under projr’s cache directory instead of uv’s default
      location in the home directory (unless `UV_CACHE_DIR` or
      `UV_PYTHON_INSTALL_DIR` is set), and projr asks before uv first
      fills it in an interactive session.

- Parallel hashing with `settings.hashing.approach: legacy` now uses
  socket workers on every platform instead of forked ones, which R could
  not reap after callr had started a process, delaying R’s exit by ten
  seconds with “unable to terminate some child processes”. Setting
  `options(projr.supervise = FALSE)` stops the build’s R session
  starting a processx supervisor, which keeps two connections open in
  the calling session; the help-page examples use it. The supervisor
  stays on by default so the build’s R session stops if the calling R
  process dies.

- `settings.self-contained-html: false` now also passes
  `self_contained: false` to standalone R Markdown HTML formats (with
  document YAML and `args_engine` taking precedence, leaving Quarto and
  Bookdown projects unchanged, and collecting companion `<name>_files/`
  folders into `docs`)
  ([\#1241](https://github.com/SATVILab/projr/issues/1241)).

- [`projr_restore_repo()`](https://satvilab.github.io/projr/reference/projr_restore_repo.md)
  and
  [`projr_restore_repo_wd()`](https://satvilab.github.io/projr/reference/projr_restore_repo.md)
  now accept a `version` argument (validated before cloning and passed
  to
  [`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md))
  so a cloned repository can restore an exact completed build version
  ([\#1230](https://github.com/SATVILab/projr/issues/1230)).

- `profile.renv` in `_projr.yml` and `_projr-local.yml` (overridden by
  `RENV_PROFILE`) now selects a single renv profile across dependency
  checks, pre/post snapshots (`renv/profiles/<name>/renv.lock`), child R
  and render sessions, build recovery, production build records
  (`renv_profile`), and
  [`projr_reproduce()`](https://satvilab.github.io/projr/reference/projr_reproduce.md),
  restoring the calling session’s `RENV_PROFILE` and library paths on
  exit ([\#1232](https://github.com/SATVILab/projr/issues/1232)).

- Production builds no longer bump `VERSION`/`DESCRIPTION` to a
  development version (e.g. `0.0.2` to `0.0.2-1`) after completing, so
  the working tree stays clean and matches the build commit and pushed
  version. `post` hooks now see the completed build version via
  [`projr_version_get()`](https://satvilab.github.io/projr/reference/projr_version_get.md),
  and the next
  [`projr_build_dev()`](https://satvilab.github.io/projr/reference/projr_build_dev.md)
  moves the checkout to its development successor
  ([\#1234](https://github.com/SATVILab/projr/issues/1234)).

- `parallel` script groups now accept standalone `.Rmd` and `.qmd`
  documents alongside `.R` and `.py` scripts, rendering them
  concurrently in separate worker processes with `args_engine` options,
  ignore prediction, and standard output/companion-asset collection
  while rejecting Quarto/Bookdown project members and colliding
  intermediate paths across branches
  ([\#1233](https://github.com/SATVILab/projr/issues/1233)).

- `projr_init_prompt()`, deprecated since 0.16.0, is removed. Use
  [`projr_init()`](https://satvilab.github.io/projr/reference/projr_init.md),
  which offers the same prompts in an interactive session (or
  [`projr_init_full()`](https://satvilab.github.io/projr/reference/projr_init.md)).

- CRAN preparation
  ([\#146](https://github.com/SATVILab/projr/issues/146)): `DESCRIPTION`
  lists the bundled BLAKE3 and licence-template authors and the optional
  system requirements, and
  [`projr_path_get()`](https://satvilab.github.io/projr/reference/projr_path_get.md),
  [`projr_path_get_dir()`](https://satvilab.github.io/projr/reference/projr_path_get_dir.md),
  [`projr_version_get()`](https://satvilab.github.io/projr/reference/projr_version_get.md),
  [`projr_version_set()`](https://satvilab.github.io/projr/reference/projr_version_set.md),
  [`projr_yml_get()`](https://satvilab.github.io/projr/reference/projr_yml_get.md)
  and
  [`projr_profile_get()`](https://satvilab.github.io/projr/reference/projr_profile_get.md)
  have runnable examples that work in the temporary directory.

- `profile.always` and `profile.default` are accepted as shorthand for
  `profile.projr.always` and `profile.projr.default`. The configuration
  guide now states the profile precedence rule: the first-listed profile
  wins, as in Quarto.

- New
  [`projr_reconcile()`](https://satvilab.github.io/projr/reference/projr_reconcile.md)
  helper to resolve Git merge conflicts in `projr`’s own bookkeeping
  files (`VERSION`, `DESCRIPTION`’s `Version` field, `CHANGELOG.md`,
  `.projr/builds/`, and `.projr/manifests/`), supporting both
  disjoint-history `"merge"` and single-side `"ours"`/`"theirs"` modes
  ([\#1215](https://github.com/SATVILab/projr/issues/1215)).

- `vignettes/collaboration.Rmd` now explains how `VERSION`,
  `DESCRIPTION`, `.projr/builds/`, `.projr/manifests/` and
  `CHANGELOG.md` behave when branches merge, and how to recover from
  dev-only, disjoint-version and colliding-version merges
  ([\#1215](https://github.com/SATVILab/projr/issues/1215)).

- `profile.projr` now accepts `always` alongside `default` (for example
  `profile: {projr: {always: [remotes], default: [standard]}}`) so
  modular configuration files are always merged in below any active
  profiles, while shorthand `profile.projr: <profile>` continues to map
  to `default`.

- GitHub CAS retrieval resolves the temporary checkout before finding
  the producer locator, including on macOS
  ([\#1199](https://github.com/SATVILab/projr/issues/1199)).

- Selective Git commits through gert resolve equivalent filesystem paths
  and handle filenames containing glob characters
  ([\#1199](https://github.com/SATVILab/projr/issues/1199)).

- Windows path-length checks report planned copies and ZIP extractions
  before filesystem operations fail
  ([\#1171](https://github.com/SATVILab/projr/issues/1171)).

- Directory hashing preserves native filenames with malformed UTF-8 on R
  4.1 and 4.2.

- Builds on macOS no longer fail with “missing value where TRUE/FALSE
  needed” when hashing directories: the C++ directory walker returned a
  malformed flag there
  ([\#1197](https://github.com/SATVILab/projr/issues/1197)).

## projr 0.20.0

- New opt-in `scripts` directory class (`directories.scripts`,
  `directories.scripts-*`) for script folders. Reference them as
  `"@<label>/..."` in `build.scripts`, `dev.scripts`, pipelines, stages
  and hooks, and
  [`projr_ignore_auto()`](https://satvilab.github.io/projr/reference/projr_ignore_auto.md)
  ignores rendered output beside documents in them. Script directories
  are never hashed, cleared or archived.

- File hashes use BLAKE3 by default and are stored as
  `<algorithm>:<hex>`. Choose `sha256` with
  `settings.hashing.algorithm`. Bare MD5 hashes in existing manifests,
  archives and fetch records stay readable and verifiable
  ([\#427](https://github.com/SATVILab/projr/issues/427),
  [\#1185](https://github.com/SATVILab/projr/issues/1185)).

- Directory listings for hashing use one C++ pass, including when
  directories are excluded, instead of listing and then checking each
  entry again. Trees with links or special files still use the existing
  checks ([\#1197](https://github.com/SATVILab/projr/issues/1197)).

- Production build recovery snapshots use copy-on-write clones on APFS,
  Btrfs and XFS, and in-kernel copies elsewhere on Linux, so large
  outputs are no longer duplicated byte for byte before every build.
  Other systems copy as before
  ([\#1195](https://github.com/SATVILab/projr/issues/1195)).

- With `settings.hashing.cores` above 1, the `cpp` hashing approach
  hashes files on C++ threads in the R process instead of starting R
  worker processes, and hands out files one at a time for better load
  balance. The `legacy` approach keeps its worker processes
  ([\#1196](https://github.com/SATVILab/projr/issues/1196)).

- Content-addressed (`structure: cas`) archives copy and hash each
  object in one pass. S3 checkouts download objects concurrently
  (`PROJR_S3_CONCURRENCY`, default 8), and S3 publications that add many
  new objects list object shards instead of checking each object with a
  `HEAD` request
  ([\#1193](https://github.com/SATVILab/projr/issues/1193),
  [\#1194](https://github.com/SATVILab/projr/issues/1194)).

- Size-limited downloads no longer fail with “invalid version
  specification” when libcurl reports a suffixed version such as
  `8.14.1-DEV` (common on Windows and macOS)
  ([\#1199](https://github.com/SATVILab/projr/issues/1199)).

- `projr_init(paths = ...)` accepts a supplied directory whose path is
  spelled differently from its resolved form (a link, `/private/var` on
  macOS or a Windows short name), and
  [`projr_init_workspace()`](https://satvilab.github.io/projr/reference/projr_init_workspace.md)
  keeps such folders relative to the workspace root
  ([\#1199](https://github.com/SATVILab/projr/issues/1199)).

- [`projr_publish_retry()`](https://satvilab.github.io/projr/reference/projr_publish_retry.md)
  ignores carriage returns in the build commit’s `CHANGELOG.md` when
  checking the saved changelog, and a mismatch now names the first
  differing line
  ([\#1199](https://github.com/SATVILab/projr/issues/1199)).

- With `clear-output: post`, clearing the final output directories after
  the build no longer deletes files that scripts wrote there directly.
  Only files present before the build and unchanged are removed
  ([\#1174](https://github.com/SATVILab/projr/issues/1174)).

- New `post-output` hook phase (`build.hooks.post-output`, also under
  `dev.hooks` and `pipelines.<name>.hooks`). It runs after scripts and
  renders, while outputs are still in the build folder, so its changes
  are hashed, committed, archived and checked by
  [`projr_reproduce()`](https://satvilab.github.io/projr/reference/projr_reproduce.md)
  ([\#1174](https://github.com/SATVILab/projr/issues/1174)).

- `post` hooks now run last, after the build is published and the
  development version is set:
  [`projr_version_get()`](https://satvilab.github.io/projr/reference/projr_version_get.md)
  gives the development version and `PROJR_BUILD_VERSION` the released
  one. A failing `post` hook no longer marks a published build as
  failed; projr records the build, then reports the error.
  [`projr_reproduce()`](https://satvilab.github.io/projr/reference/projr_reproduce.md)
  no longer runs `post` hooks
  ([\#1174](https://github.com/SATVILab/projr/issues/1174)).

- The renderer configuration projr edits to select documents
  (`_quarto.yml`, `_bookdown.yml`) is restored once outputs are
  collected, so the README, the build commit and code archives hold the
  authored file
  ([\#1174](https://github.com/SATVILab/projr/issues/1174)).

- Production builds check packages, required environment variables and
  remote credentials before fetching `build.source` inputs, so a missing
  prerequisite fails before any download
  ([\#1174](https://github.com/SATVILab/projr/issues/1174)).

- GitHub releases are created when a build sends its files, after the
  build commit. A build that fails earlier no longer leaves an empty
  release or tag
  ([\#1174](https://github.com/SATVILab/projr/issues/1174)).

- An output package (`directories.<label>.package`) is built after
  roxygen and the citation files, so its help, `NAMESPACE` and
  `inst/CITATION` match the build commit
  ([\#1174](https://github.com/SATVILab/projr/issues/1174)).

- On Windows, a rejected build commit now restores the build’s own Git
  index entries. The restore wrote its input with CRLF line endings, so
  Git saw a trailing carriage return on every path and left the index
  unchanged.

- Build R scripts, hooks and standalone R Markdown now share a separate
  R session for each build. The caller’s workspace and session settings
  stay isolated from project code.
  [`projr_init_renviron()`](https://satvilab.github.io/projr/reference/projr_init_renviron.md)
  previews changes and asks for confirmation before editing. The renv
  restore and update helpers read the lockfile directly
  ([\#146](https://github.com/SATVILab/projr/issues/146)).

## projr 0.19.0

- Production builds record each version in
  `.projr/builds/v<version>.json` and regenerate `CHANGELOG.md` from
  those records
  ([\#1117](https://github.com/SATVILab/projr/issues/1117)).
  [`projr_buildlog()`](https://satvilab.github.io/projr/reference/projr_buildlog.md)
  reads a record,
  [`projr_buildlog_render()`](https://satvilab.github.io/projr/reference/projr_buildlog_render.md)
  renders the history as Markdown and
  [`projr_changelog()`](https://satvilab.github.io/projr/reference/projr_changelog.md)
  rebuilds the changelog, for example after merging branches. The first
  such build moves the old `BUILDLOG.md` and `CHANGELOG.md` into
  `.projr/legacy/`; older builds stay readable for retrieval, restore
  and reproduction.

- A production build that fails before its build commit now also
  restores the directory histories (`.projr/manifests/`), `man/`,
  `NAMESPACE`, `CITATION.cff`, `codemeta.json`, `inst/CITATION` and
  `renv.lock`, so no record claims an unfinished build
  ([\#1174](https://github.com/SATVILab/projr/issues/1174)).

- The pre-build Git commit now runs before the version bump and output
  clearing, so a failed build leaves no commit holding its version
  ([\#1174](https://github.com/SATVILab/projr/issues/1174)).

- A `content` entry under `build.source` or `remotes.<type>.<title>.get`
  can select files within the remote label
  ([\#1170](https://github.com/SATVILab/projr/issues/1170)):
  `raw-data: {from: output, root: sub, files: ["**/*.fcs", "!qc/**"]}`.
  `root` is a folder inside the remote label that becomes the local
  folder’s root; `files` lists globs relative to it (`*` within a
  folder, `**` across folders, `!` to exclude). Change detection,
  verification, fetch records and restores use only the selected files,
  and local, S3, Hugging Face, GitHub and `project` sources transfer
  only them.
  [`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md)
  accepts one-off `from`, `root` and `files` arguments.

- A YAML sequence of mappings (such as `metadata.authors`) is no longer
  emptied when configuration files are merged. The highest-precedence
  file’s sequence replaces lower ones whole.

## projr 0.18.1

- A Zenodo draft can receive `code` and `package`: a tarball of the
  build commit and the R source package, uploaded as
  `<prefix>-code-v1.2.3.zip` and `<prefix>-package-v1.2.3.zip` like any
  label. Unlike a GitHub release, the draft needs no matching Git tag.

## projr 0.18.0

- GitHub remotes accept `prefix`, which starts every asset name
  (`<prefix>-output-v1.2.3.zip`, `<prefix>-manifest.zip`), so several
  projects can share one release
  ([\#1160](https://github.com/SATVILab/projr/issues/1160)). Readers
  detect the prefix when a release holds one project’s metadata.
- A GitHub release now keeps projr’s metadata (directory histories,
  `VERSION`, changelog and publication histories) in one `projr.zip`
  asset, replaced once per publication instead of five separate assets
  ([\#1161](https://github.com/SATVILab/projr/issues/1161)). Releases
  from earlier versions are read as before and converted on their next
  publication. The directory label `projr` is now reserved.
- GitHub remotes accept a `split` send option (in `build.dest` or
  `remotes.github.<title>.send`) that caps each label’s archive by
  `max-size` and `max-files`, uploading larger archives as
  `<archive>-partNNofMM.zip` parts
  ([\#1162](https://github.com/SATVILab/projr/issues/1162)). Settings
  can differ per label. Readers merge the parts and need no settings.
- Builds can be sent to Zenodo
  ([\#303](https://github.com/SATVILab/projr/issues/303)): select a
  `remotes.zenodo.<title>` with `concept` (the concept’s new-version
  draft) or `draft` in `build.dest`. projr uploads to the unpublished
  draft only; publish on Zenodo’s website. Files are prefixed (default:
  the GitHub owner-repo) and carry the same `projr.zip` metadata as a
  GitHub release, so several projects can share a record.
  [`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md)
  reads the published record. The not-behind check compares the open
  draft, or else the latest published record. A new version’s draft
  starts with the published files and history, so builds continue the
  record’s history. Requests that hit Zenodo’s rate limit wait and
  retry.
- A production build checks that its Git branch is not behind its
  upstream before downloading raw inputs from `build.source`, so a stale
  checkout fails in seconds rather than after a long download.
- A build sending to a Zenodo draft checks before each upload or
  deletion that its publication lock has not been replaced by another
  build.
- The detailed build log follows each download and upload: its start,
  progress every 30 seconds (`PROJR_LOG_PROGRESS_SECONDS`) with the rate
  and time left, and its size, duration and rate at the end. Checksum
  checks and extraction are timed, and a failed transfer is logged as
  failed. The console is unchanged unless `PROJR_OUTPUT_LEVEL` is
  `debug`.
- `projr_source(log = TRUE)` writes a detailed log of the fetch, with
  the same transfer progress, to `.projr/logs/source/`.
  [`projr_log_clear()`](https://satvilab.github.io/projr/reference/projr_log_clear.md)
  accepts `build_type = "source"`.
- An upload to GitHub stops before sending a file over the 2 GiB asset
  limit and suggests a split `max-size`.
- Before sending anything to a Zenodo draft, a build checks that what it
  will upload (labels unchanged since their last upload count for
  nothing) fits the record’s remaining quota and file count, and
  otherwise stops with nothing sent
  ([\#1166](https://github.com/SATVILab/projr/issues/1166)). Zenodo does
  not report quotas, so projr assumes its defaults of 50 GB and 100
  files per record; `PROJR_ZENODO_QUOTA` and `PROJR_ZENODO_MAX_FILES`
  set them for a record with a raised quota.
- [`projr_auth_gh()`](https://satvilab.github.io/projr/reference/projr_auth.md),
  [`projr_auth_hf()`](https://satvilab.github.io/projr/reference/projr_auth.md)
  and
  [`projr_auth_zenodo()`](https://satvilab.github.io/projr/reference/projr_auth.md)
  store a token outside the project (Git credential store, OS keyring or
  a private file), and
  [`projr_auth_status()`](https://satvilab.github.io/projr/reference/projr_auth.md)
  shows where each token comes from. A `suffix` stores a named token,
  such as `projr_auth_zenodo(suffix = "sandbox")` for `token: sandbox`.
  [`projr_devcontainer_auth_forward()`](https://satvilab.github.io/projr/reference/projr_devcontainer_auth_forward.md)
  forwards host token variables into a devcontainer without writing
  their values.

## projr 0.17.0

- `build.git.tag: true` now uses `@version` (such as `v1.2.3`) on `main`
  and `@version-@branch` with projr’s branch encoding (such as
  `v1.2.3-feature_2ffoo`, distinct from `v1.2.3-feature-foo`) on other
  branches. `build.git.tag` also accepts an explicit template string
  such as `"@version-@branch"`, while keeping `VERSION`, `DESCRIPTION`,
  and `@version` as the project version.
- Added the `@git-tag` placeholder so versioned GitHub Releases match
  the build’s resolved lightweight Git tag across branches and
  [`projr_publish_retry()`](https://satvilab.github.io/projr/reference/projr_publish_retry.md)
  runs, while preserving rolling archive tags and existing
  omitted/`false` tagging behavior.
- Expanded supported document types to include Jupyter notebooks
  (`.ipynb`, with `build.execute-notebooks` defaulting to `true` and
  `args_engine$notebook`), Typst (`.typ`), LaTeX (`.tex`), and Markdown
  (`.md`) documents.
- Standalone document routing (`directories.<label>.documents`) now
  collects each document and its companion assets into every matching
  docs directory, sending unmatched documents to `docs`
  ([\#1156](https://github.com/SATVILab/projr/issues/1156)).

## projr 0.16.3

- Route standalone Quarto and R Markdown documents and their companion
  assets to named documentation directories with
  `directories.<label>.documents`. Each directory has its own manifest
  and can be selected for archiving.
- Use `*` and `?` in Zenodo file lists and remote content selections. A
  change to the file selection triggers a fresh fetch of the same Zenodo
  record when using `cue: if-change`.

## projr 0.16.2

- Authenticated GitHub and Zenodo reads work with older libcurl
  versions, including 7.76.1 and 7.81.0. Redirects must use HTTPS and
  credentials stay on the original host and port. Zenodo draft requests
  stay on the configured API origin.

- GitHub, Hugging Face, S3, and local archives accept explicit `package`
  and `code` content. A production build shares one R source tarball
  across its destinations. Ordinary GitHub releases can attach it under
  a stable tag.

- Codespaces add and update helpers default to the active compendium’s
  same-owner GitHub repositories.

- Projr ignores the obsolete `build.package` key when reading old YAML
  files.

## projr 0.16.1

- Production builds can push a Git version tag and publish an
  installable R source tarball alongside research artifacts on a
  versioned GitHub Release. Select `code` or `package` explicitly,
  including through the shared `remotes.content` default.

## projr 0.16.0

- Production builds with Git pushing enabled push the build commit to
  its upstream branch before creating a release or uploading files. Each
  publisher checks the archive again under its claim before changing a
  payload.

- Use
  [`projr_publish_retry()`](https://satvilab.github.io/projr/reference/projr_publish_retry.md)
  in the original publishing checkout to finish an interrupted upload
  using the same version and saved files. The Collaboration guide shows
  how to share a release branch and how to give independent publishing
  branches their own archives with `@branch`.

- [`projr_init()`](https://satvilab.github.io/projr/reference/projr_init.md)
  can collect project metadata for the README and citation files.
  [`projr_init_full()`](https://satvilab.github.io/projr/reference/projr_init.md)
  also offers renv, licensing, package metadata and literate
  documentation. It replaces the deprecated `projr_init_all()` and
  `projr_init_prompt()`.

- [`projr_init_compendium()`](https://satvilab.github.io/projr/reference/projr_init_compendium.md)
  configures a compendium and
  [`projr_init_workspace()`](https://satvilab.github.io/projr/reference/projr_init_workspace.md)
  creates its VS Code workspace.
  [`projr_init_devcontainer()`](https://satvilab.github.io/projr/reference/projr_init_devcontainer.md)
  creates an R development container.
  [`projr_devcontainer_add_codespace()`](https://satvilab.github.io/projr/reference/projr_devcontainer_add_codespace.md)
  and
  [`projr_devcontainer_update_codespace()`](https://satvilab.github.io/projr/reference/projr_devcontainer_add_codespace.md)
  configure repository access for new Codespaces.
  [`projr_init_gha()`](https://satvilab.github.io/projr/reference/projr_init_gha.md)
  generates a manual analysis workflow or a devcontainer workflow with
  optional publishing.

- Register raw-input sources from R with
  [`projr_yml_remote_add_project()`](https://satvilab.github.io/projr/reference/projr_yml_remote_add_url.md),
  [`projr_yml_remote_add_url()`](https://satvilab.github.io/projr/reference/projr_yml_remote_add_url.md)
  and
  [`projr_yml_remote_add_zenodo()`](https://satvilab.github.io/projr/reference/projr_yml_remote_add_url.md).
  Zenodo sources accept `draft` with a token for an unpublished
  deposition.
  [`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md)
  can retrieve the recorded Zenodo record or draft and checks that its
  files still match the build.

- Development builds that inherit `build.pipeline` run its scripts and
  the development hooks. Select the pipeline through `dev.pipeline` or
  the `pipeline` argument to run its pipeline and stage hooks too. Set
  `build.readme: false` to skip the root README render in production.

- Restores, raw-input fetches and build cleanups check where they write.
  For an external directory that needs approval, use
  [`projr_path_allow()`](https://satvilab.github.io/projr/reference/projr_path_allow.md).
  Inspect or revoke saved approvals with
  [`projr_path_allow_get()`](https://satvilab.github.io/projr/reference/projr_path_allow.md)
  and
  [`projr_path_allow_rm()`](https://satvilab.github.io/projr/reference/projr_path_allow.md).
  Project metadata writes also check symbolic links so they stay inside
  the checkout.

- Downloads, ZIP extraction and content-addressed restores have a
  default size limit of 20 GiB, configurable with
  `PROJR_MAX_DOWNLOAD_SIZE`. Raw inputs are verified after staging. URL
  sources require HTTPS, and authenticated Zenodo reads require system
  libcurl 7.83.0 or newer. The default uv installer now checks its
  download against a checksum shipped with projr.

- Project YAML and generated README metadata are treated as data.
  Project environment files cannot redirect API credentials, and tracked
  build logs omit credentials and query strings from source URLs.
  Package and website builds run with read-only permissions in the
  release workflows.

## projr 0.15.0

- [`projr_comp_clone()`](https://satvilab.github.io/projr/reference/projr_comp_clone.md)
  and
  [`projr_comp_run()`](https://satvilab.github.io/projr/reference/projr_comp_clone.md)
  clone and build the projects of a compendium. List repos.list lines
  under `comp.repos` and projects under `comp.projects`, each with its
  own profile and build (dev, patch, minor or major). Each project
  builds in a fresh R session in its directory, in order, stopping at
  the first failure. Compendium profiles can replace either list.

- A `project` remote reads another projr project’s outputs through
  `build.source`, from a local checkout (`path`) or GitHub (`repo`).
  `stage: dev` copies a local producer’s latest dev build output, so a
  chain of projects can run without committing. `profile` selects the
  producer’s configuration.

- `url` and `zenodo` remotes download files into raw directories through
  `build.source`, verifying `sha256` pins or Zenodo checksums and
  optionally unzipping. A Zenodo `record` pins a version; `concept`
  follows the latest.

- `content` under `build.source` or `remotes.<type>.<title>.get` can map
  our label to the remote’s, e.g. `{raw-data: output}`.

## projr 0.14.0

- Script selections, including staged pipelines, accept explicit
  parallel groups of ordered R and Python branches.
  `settings.parallel.enabled` opts in and `settings.parallel.workers`
  limits concurrent branches.

- Named pipelines can declare dependency-aware stages. A report edit can
  reuse a verified model fit. Missing or edited outputs rerun their
  producer. Use `force_stages` to rerun a stage for one build.

- [`projr_reproduce()`](https://satvilab.github.io/projr/reference/projr_reproduce.md)
  uses the recorded profiles and pipeline selection, including one-build
  overrides, when running the selected checkout’s scripts. Older logs
  with profile names on separate lines are also supported.

## projr 0.13.0

- Local, GitHub, S3 and Hugging Face archives support `structure: cas`.
  Builds share immutable file and directory objects across versions, and
  restores verify the selected tree before replacing any files. Local
  tree stores and GitHub CAS export ZIPs use projcli’s tree-v1 format.

- `build.renv` accepts `pre`, `post`, `pre-and-post` (the default), or
  `never`. Existing `auto` and `true` settings select both phases, and
  `false` skips both. Builds now skip snapshots in projects without a
  renv lockfile or activation script, including projects with
  `build.renv: true`. Initialize renv separately to opt into snapshots.

- Builds reuse their merged configuration across scripts and renderers.
  Outside a build, editing a configuration file invalidates the cached
  settings on the next lookup.

- Clearing output checks the target’s real path against the checkout. A
  build refuses to clear the checkout or a directory containing it. Git
  checks also perform fewer subprocess calls.

- GitHub archives batch publication metadata across directory labels.
  Retrieval reuses release metadata and retries transient download
  failures.

## projr 0.12.0

- Setting up a project
  ([`projr_init()`](https://satvilab.github.io/projr/reference/projr_init.md),
  [`projr_init_github()`](https://satvilab.github.io/projr/reference/projr_init.md),
  [`projr_init_license()`](https://satvilab.github.io/projr/reference/projr_init.md)
  and the other `projr_init_*()` functions) no longer installs usethis.
  projr creates the GitHub repository, adds the `origin` remote and
  pushes the current branch itself, and writes the same licence files as
  before.

- [`projr_init()`](https://satvilab.github.io/projr/reference/projr_init.md)
  and `projr_init_prompt()` write a new README, laid out like setupmjr’s
  `repo readme`: a title, an opening “This repository …” sentence, up to
  two contacts (the second optional and left out when not given), and
  Links and Details sections. In an interactive session projr asks for
  the title, the opening sentence, the details and the contacts,
  offering the project title and author as defaults. An R Markdown
  README has the same content under a `github_document` header and is
  rendered to README.md. projr no longer installs a Git pre-commit hook
  for README.Rmd, and never overwrites an existing README.

- New `hf` remote type for Hugging Face Hub dataset and model
  repositories.
  [`projr_init_hf()`](https://satvilab.github.io/projr/reference/projr_init_hf.md)
  sets one up: it finds or installs the tools, registers the remote,
  stores a token and checks write access, offering to create the
  repository. Register remotes yourself with
  [`projr_yml_remote_add_hf()`](https://satvilab.github.io/projr/reference/projr_yml_remote_add.md)
  or
  [`projr_yml_dest_add_hf()`](https://satvilab.github.io/projr/reference/projr_yml_dest_add_hf.md)
  (`repo`, and optionally `repo-type`, `revision`, `prefix` and
  `token`). It uses the local and S3 destinations’ layout, archive and
  latest structures, manifests, VERSION and publication records. projr
  publishes through the Python `huggingface_hub` client, run by an
  existing Python that has it or else by uv, which provides Python and
  the packages itself. A publication is a short sequence of commits: an
  opening commit adds `<prefix>/.projr/publish.json`, files go up in
  capped data commits, and one closing commit writes the deletions and
  metadata and removes `publish.json`; the closing commit is tagged
  `v<version>`. A commit by anyone else in between stops the
  publication. `projr_get("hf", remote = ...)`,
  [`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md)
  and `projr_restore(destination = "hf:<title>")` read plain files from
  it, and refuse a repository whose `publish.json` shows an unfinished
  publication.

- GitHub remotes accept a `token` key naming the token they use, so one
  project can publish to repositories under different accounts: projr
  uses `GITHUB_PAT_<NAME>`, else git’s credential store entry for
  `https://<name>@github.com`, else the usual GitHub token. Remotes
  without one behave as before.
  [`projr_init_github()`](https://satvilab.github.io/projr/reference/projr_init.md)
  now asks for a missing default or named token (input hidden), checks
  it with GitHub, stores it in git’s credential store and reports
  whether each remote’s repository accepts pushes. A value that looks
  like a token itself is rejected.

- A remote’s `token` key names its Hugging Face token instead of holding
  it, so `_projr.yml` can be shared: projr uses `HF_TOKEN_<NAME>`, else
  the token stored under that name in `huggingface_hub`’s token store,
  else `HF_TOKEN` or the active login. Different remotes can use
  different accounts.

- [`projr_uv_install()`](https://satvilab.github.io/projr/reference/projr_uv_install.md)
  downloads uv for this platform from its GitHub releases, verifies the
  archive’s SHA-256 checksum and keeps the executable in projr’s cache
  directory, with no administrator rights or `PATH` changes. projr uses
  uv to run its Python helpers with their own Python and packages. It
  uses an existing uv first (`PROJR_UV`, the `PATH`, `~/.local/bin`),
  and offers to install one only when needed: it asks in interactive
  sessions, installs without asking when `PROJR_AUTO_INSTALL=TRUE`, and
  otherwise stops with instructions.

- gitcreds is now a required dependency rather than a suggested one, so
  projr always reads GitHub tokens from git’s credential store (for
  example one saved with
  [`gitcreds::gitcreds_set()`](https://gitcreds.r-lib.org/reference/gitcreds_get.html)),
  and installing projr into a project library also installs gitcreds.

- curl is now a required dependency too; it was already installed with
  httr. The unused `credentials` package is no longer suggested.

- projr no longer depends on httr, glue or xfun. GitHub requests now use
  curl directly, so installing projr brings in five fewer packages
  (httr, mime, openssl, glue and xfun), including openssl, which needs
  the system OpenSSL library when built from source. GitHub uploads,
  downloads and error messages are unchanged.

## projr 0.11.0

- Builds now run Python (`.py`) scripts and hooks anywhere R scripts are
  accepted: `build.scripts`, `dev.scripts`, `build.hooks`, `dev.hooks`,
  pipelines, globs, exclusions and `projr_build_dev(scripts = ...)`.
  projr runs each with `PROJR_PYTHON`, else `python3`, else `python`,
  from the project root with the build’s environment variables. A
  non-zero exit fails the build and shows the script’s standard error.
  Output streams to the console as the script runs. A build that needs
  Python but cannot find it stops before running any hook or script.
  projr does not manage Python environments; point `PROJR_PYTHON` at one
  to use it.

- Breaking: automatic script discovery now also runs top-level `.py`
  files, alphabetically alongside top-level `.R` scripts. A project
  without `build.scripts` or `dev.scripts` that keeps Python modules or
  helpers (for example `setup.py` or `utils.py`) in its root will run
  them in the next build. Prefix such files with `_`, move them out of
  the root, exclude them (`- exclude: utils.py`), or list the scripts to
  run.

- Register a remote without selecting it with
  [`projr_yml_remote_add_local()`](https://satvilab.github.io/projr/reference/projr_yml_remote_add.md),
  [`projr_yml_remote_add_github()`](https://satvilab.github.io/projr/reference/projr_yml_remote_add.md)
  or
  [`projr_yml_remote_add_s3()`](https://satvilab.github.io/projr/reference/projr_yml_remote_add.md);
  in an interactive session they ask whether to also publish to it.
  Select a registered remote with
  [`projr_yml_dest_add()`](https://satvilab.github.io/projr/reference/projr_yml_select_remote.md)
  (publishing, `build.dest`) or
  [`projr_yml_source_add()`](https://satvilab.github.io/projr/reference/projr_yml_select_remote.md)
  (raw inputs, `build.source`).
  [`projr_yml_dest_add_local()`](https://satvilab.github.io/projr/reference/projr_yml_dest_add.md)
  and
  [`projr_yml_dest_add_github()`](https://satvilab.github.io/projr/reference/projr_yml_dest_add_github.md)
  still register and select in one call, joined by
  [`projr_yml_dest_add_s3()`](https://satvilab.github.io/projr/reference/projr_yml_dest_add_s3.md).

- New `s3` remote type for S3-compatible object storage: AWS S3, Hugging
  Face Storage Buckets, Cloudflare R2, Backblaze B2, MinIO and others
  ([\#1089](https://github.com/SATVILab/projr/issues/1089)). Register
  one under `remotes.s3.<title>` with a `bucket` (and optionally a
  `prefix`, `endpoint`, `region` and AWS credentials `aws-profile`) and
  select it under `build.dest`. It uses the local destination’s layout,
  archive and latest structures, manifests, VERSION and publication
  records, with files stored as individual objects. Credentials come
  from the standard AWS mechanisms. Install the optional `paws.storage`
  package. `projr_get("s3", remote = ...)`,
  [`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md)
  and `projr_restore(destination = "s3:<title>")` read from it,
  verifying names and hashes against the manifest.

- A production build that fails before its post-build commit now
  restores what it manages: `VERSION`, `DESCRIPTION`, the final output
  and docs directories, and package `data/` and `R/sysdata.rda`. Before,
  only the version was reverted, and only when a script or renderer
  failed; a failing hook or post-build step could leave outputs cleared
  or half-replaced. The build keeps a temporary copy of those
  directories in `.projr/recovery/`.

- Standalone Quarto documents rendered to HTML now embed their resources
  by default, so the file opens offline, as R Markdown HTML already
  does. A document’s own `embed-resources` or `self-contained` option
  takes precedence; set `settings.self-contained-html: false` to turn
  this off.

- Breaking: production builds no longer clear final output directories
  before building by default. Set `build.clear-output: pre` (or `post`)
  in `_projr.yml` to clear them. The `clear_output` argument and the
  `PROJR_CLEAR_OUTPUT` environment variable still take precedence, and
  the environment variable now also defaults to `never`.

- Breaking: development builds keep earlier build folders (`.projr/v*/`,
  `.projr/dev/`). Set `dev.clear-old-builds: true` to delete them after
  a successful development build. The `old_dev_remove` argument of
  [`projr_build_dev()`](https://satvilab.github.io/projr/reference/projr_build_dev.md)
  is removed. Production builds still clear their build folders.

- A development build that starts on the version of the last completed
  production build, for example in a fresh clone of the build commit,
  first sets its development version (such as `0.0.2-1`), as the
  post-build step would have.

- `version-format` now lives under `settings`
  (`settings.version-format`). The older `metadata.version-format` is
  still read; setting the format moves it.

- A build holds `.projr/build.lock` for its whole run, so a second build
  in the same project stops before changing anything. It uses the same
  protocol as projcli, so each tool also blocks the other. A build
  started from inside a build, for example by `README.Rmd`, shares its
  claim. After a crash, delete the file once you are sure no build is
  running.

- Publishing is safer. projr reads and checks each destination’s history
  before the build runs, so damaged or inconsistent history stops the
  build instead of being replaced. It holds one claim on each
  destination for the whole publication, replaces a history file only if
  it is unchanged since it was read, writes local history atomically,
  and names the directories already sent if a publication fails partway.

- [`projr_yml_check()`](https://satvilab.github.io/projr/reference/projr_yml_check.md)
  rejects unknown top-level keys, such as a misspelt `buid:`, in
  `_projr.yml`, `_projr-local.yml` and active profile files.

- Script discovery and glob matches run in byte order, which is the same
  in every locale. Capital letters now sort before lower case (`B.R`
  before `a.R`).

- Errors raised by projr have class `projr_error`, with subclasses for
  families you may want to handle: `projr_invalid_input`,
  `projr_config_error`, `projr_build_locked`,
  `projr_publication_history`, `projr_publication_conflict`,
  `projr_publication_failed` and `projr_source_conflict`.

## projr 0.10.0

- [`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md)
  can restore a checkout’s inputs from a local archive as well as a
  GitHub release
  ([\#1080](https://github.com/SATVILab/projr/issues/1080)). Name it
  with `destination`, as a title or `"local:<title>"`. It is the default
  when `remotes.local.archive` is the only archive registered.
  `projr_source(version = "current")` now accepts a local remote too.

- After a production build, projr no longer commits the development
  version bump (such as `0.0.2-1`). Its commit reused the build message
  (`Build v0.0.2-1: ...`), so it looked like a second build. The pushed
  branch now ends at the build commit, and the next build’s pre-build
  snapshot commits the bump.

- Each destination now keeps a publication history
  ([\#1057](https://github.com/SATVILab/projr/issues/1057)).
  `VERSION-history.csv` records every directory of each published build:
  the directory version it uses, whether it is available, empty,
  replaced or not published there, and how projr checked it.
  `BUILD-history.csv` records each publication’s run ID, analysis start
  and finish times, publication time, commit, branch, upstream and
  credential-free Git remotes. `VERSION` is now generated from them for
  readers, and keeps the `Project:` and `<label>:` lines older clients
  read. A production build also stops before rendering if two remotes
  would publish the same directory to the same release or path.

- Builds stage their working files in `.projr/v<version>/`
  (`.projr/dev/` before a version exists) instead of
  `<cache>/projr/v<version>/`, so a cache directory holds only your
  files and builds no longer require one. Set `projr: true` on one cache
  directory to keep using `<cache>/projr/`. Clearing old builds now
  removes only build folders. Existing `<cache>/projr/` folders are left
  in place and can be deleted.

- The `project` label always refers to the project root, so
  `projr_path_get_dir("project", ...)` works without configuration.
  Declaring `project` under `directories` is now an error.

- `remotes.<type>.<title>.content` records the labels a remote already
  holds.
  [`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md)
  uses it to find a label’s remote without checking that remote, and
  checks only remotes without it.
  [`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md)
  now defaults to the one GitHub remote whose `content` lists the labels
  (else `"archive"`) and stops before contacting a remote that does not
  list them.
  [`projr_get_local()`](https://satvilab.github.io/projr/reference/projr_get.md)/[`projr_get_github()`](https://satvilab.github.io/projr/reference/projr_get.md)
  skip such remotes too. Declaring content does not select the remote
  for sending, but when `build.dest` lists the remote without `content`,
  the declared labels are what a build sends.

- Breaking:
  [`projr_restore_repo()`](https://satvilab.github.io/projr/reference/projr_restore_repo.md)
  and
  [`projr_restore_repo_wd()`](https://satvilab.github.io/projr/reference/projr_restore_repo.md)
  take `remote` (a title, or `<type>:<title>`), as
  [`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md)
  does, in place of `pos`, `type`, `title` and `destination`.

- GitHub release uploads that return a server error after storing the
  file no longer fail. projr checks the release, accepts a fully stored
  asset, and otherwise retries once.

## projr 0.9.0

- Fetch raw inputs before a build runs. Register a remote under
  `remotes` and list it under `build.source`. Before any hook or script,
  the build checks the remote, stops if you have changed files locally
  since the last fetch, and then installs verified files. Pin a build
  with `version: "1.2.3"`, or follow the latest build within a major or
  minor version with `"1"` or `"1.2"`. Folders that already hold files
  are left alone by default, so offline builds keep working.

- [`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md)
  fetches inputs outside a build. It uses `build.source`, or finds the
  registered remote that has published each directory, and asks whether
  to keep or replace files you have changed.
  [`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md),
  [`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md)
  and
  [`projr_get_github()`](https://satvilab.github.io/projr/reference/projr_get.md)/[`projr_get_local()`](https://satvilab.github.io/projr/reference/projr_get.md)
  now share the same verified download code.

- Choose where a production build publishes with `build.dest`, as a name
  (`dest: archive`), a list, or a mapping with per-archive settings.
  Name a remote as `github:archive` when the same title is used for a
  GitHub and a local archive.

- Breaking: archives can no longer be defined inline under
  `build.github` or `build.local`. Move each one to
  `remotes.github.<title>` or `remotes.local.<title>` and list it under
  `build.dest`. The error message says what to change.
  `directories.<label>.source` and a remote’s `source:` field are also
  removed; use `build.source` instead.

- Breaking: `projr_content_update()` is deprecated in favour of
  [`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md).
  Its `destination` argument now errors, and `clear = FALSE` stops when
  local files differ instead of overwriting them.

- Run named pipelines. Define ordered scripts and hooks under
  `pipelines` and select them with `build.pipeline` or `dev.pipeline`,
  or for one build with `projr_build_patch(pipeline = "sensitivity")`.
  Select several pipelines or a glob such as `model-*`. Inline `scripts`
  and `hooks` run before or after the pipeline depending on where you
  place them relative to `pipeline`. `pipeline = FALSE` runs only the
  inline scripts.

- Choose profiles in configuration. A `profile` key in `_projr.yml` or
  `_projr-local.yml` selects projr profiles, or projr and Quarto
  profiles separately. The build’s `profile` argument and the
  `PROJR_PROFILE` and `QUARTO_PROFILE` environment variables still take
  precedence.

- Configuration files in `.projr/config/` can use short names such as
  `analysis.yml`, `default.yml` and `local.yml`.

- A one-off `archive_github = TRUE` or `archive_local = TRUE` build
  records the archive under `remotes`, so later restores know where it
  went.

- `build.restrictions.not_behind_remote` lists remote names, using
  `github:reports` when a title is ambiguous.

## projr 0.8.0

- Production builds check the versions already published to their
  archives before rendering. By default they stop if the checkout is
  behind an archive or the proposed version already exists there. Set
  `build.restrictions.rule` to `target` to publish a newer version from
  an older checkout.

- Builds that mix document types can pass different options to each
  build engine through `args_engine`. For example, use
  `list(quarto_project = list(profile = "print"), rmd = list(quiet = TRUE))`
  to build a Quarto project with its print profile and render a
  standalone R Markdown document quietly. A single engine still accepts
  a flat list.

## projr 0.7.0

- [`projr_reproduce()`](https://satvilab.github.io/projr/reference/projr_reproduce.md)
  runs a completed build in a fresh clone and shows which output files
  matched, changed, were missing or were added.
- Download reports or inputs from a completed build with
  [`projr_get_github()`](https://satvilab.github.io/projr/reference/projr_get.md),
  or copy them from a local analysis with
  [`projr_get_local()`](https://satvilab.github.io/projr/reference/projr_get.md).
  Choose the labels and version you need. projr verifies the files
  before copying them into the folder you choose.
- Installing projr now brings in `httr`, which it uses to download and
  upload GitHub release files. An older project pinned to projr 0.6.1
  can add the missing package with `renv::install("httr")`.
- [`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md)
  can recover missing files for an older build from a later upload when
  the release records an identical directory snapshot. It tries the
  requested version and earlier matches first and verifies every file.
- Name archives under `remotes` in `_projr.yml`. Select them under
  `build` when you want to publish. You can keep an archive available to
  readers after you stop uploading new builds to it.

## projr 0.6.1

- Development builds leave `VERSION` and the package version in
  `DESCRIPTION` alone, including after a failed render. You can run a
  development build before creating either file. A dev build run inside
  a production README also keeps the outer build’s archive at its
  production version.
- Use `- exclude: scratch.R` in a `build.scripts` or `dev.scripts` list
  to skip a file or glob. With only exclusions, projr discovers the
  usual scripts and documents and skips the matches. Quoted
  `"!scratch.R"` also works.
- Manual rules in `.gitignore` and `.Rbuildignore` survive a refresh.
  Initialization keeps the original ignore file outside the managed
  section and adds editable rules for `.vdoc.*`, `.DS_Store` and
  `Thumbs.db`.
- Package datasets use the standard `data/` folder without a YAML entry.
  A production build collects staged datasets into the package and
  preserves other datasets already there. Declaring `data: {path: data}`
  also keeps datasets available to Git and R source packages by default.
- Refreshing the managed ignore block removes its old directory heading
  and keeps figures linked from the root `README.md` visible to Git.
- Production builds check the packages needed for a root `README.Rmd`
  before running analysis scripts.
- If adding a package `DESCRIPTION` makes renv select an empty library,
  builds can still use the packages already installed in this checkout’s
  analysis library. Quarto and its pre-build checks use the same project
  library.
- The tracked build history is now `.projr/BUILDLOG.md`. Older checkouts
  keep their entries when the log moves. `CHANGELOG.md` stays at the
  root.
- When a file has stayed the same since its first build,
  [`projr_manifest_file_last_change()`](https://satvilab.github.io/projr/reference/projr_manifest_file_query.md)
  now reports the version where it first appeared.

## projr 0.6.0

### Changes for existing projects

- The first interactive build of a checkout asks once for permission to
  run its scripts and hooks, write configured files, and perform the
  requested Git or archive operations. For an unattended build, pass the
  checkout root as `project`. From that root, use
  `projr_build(project = ".", archive_github = TRUE)` to publish.
- Use `build.scripts` and `dev.scripts` to select scripts in project
  YAML. In
  [`projr_build_dev()`](https://satvilab.github.io/projr/reference/projr_build_dev.md),
  replace `file =` with `scripts =`. An empty selection skips scripts
  and rendering.
- Declare a path under `directories` for each label your project uses.
  Configured paths resolve from the project root, including when code
  runs in a subdirectory. A first build creates a starter `_projr.yml`
  if needed. It uses `_raw_data/` for inputs and `_output/` for results.
- Project metadata now lives under `.projr/`. You can keep the base
  `_projr.yml` at the project root or put it in `.projr/config/`
  alongside named profiles. Directory histories live in
  `.projr/manifests/`, and detailed build logs live in `.projr/logs/`.
- A production build imports history from an existing root
  `manifest.csv`. Each directory now has its own human-readable version
  index and file lists. Repeated directory contents reuse the earliest
  matching snapshot.

### Building and restoring an analysis

- Use `projr_build(archive_github = TRUE)` to publish versioned inputs
  and outputs to a GitHub release. In a fresh copy of the project, check
  out the desired build and call
  [`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md)
  to recover its raw inputs. Restore verifies file paths and hashes
  before replacing local files.
- Combine R scripts, standalone documents and one Quarto or Bookdown
  project in a single build. An explicit selection renders the project
  at its last selected document. With automatic selection, the project
  renders first, followed by top-level R scripts in alphabetical order.
- Native hashing streams file contents and defaults to one worker. Set
  `settings.hashing.cores` to increase parallelism or select
  `settings.hashing.approach: legacy` to use the previous hashing
  method. Both approaches produce compatible file hashes.
- A receiving output directory can include other declared directories. A
  destination name can use `@version`, `@branch` or `@uuid` to separate
  archived builds.
- Production builds detect an existing `renv` project and record package
  versions before and after rendering. Set `build.renv` to `true` to
  start a lockfile or `false` to skip snapshots.
- Build progress shows the steps projr actually attempts. When a render
  or Git push fails, the detailed build log records where it stopped.

## projr 0.0.8.9002

- Builds began checking for missing optional packages before rendering
  and reporting the installation commands for them.
- GitHub Releases gained diagnostic messages for uploads, downloads and
  retries.
