# Concepts

## Core concepts

This article covers the key ideas behind projr: single-purpose
directories, versioned builds, manifests, archiving, profiles,
environment variables, and dependency management with renv.

------------------------------------------------------------------------

### Single-purpose directories

projr organises projects so that each directory has one job:

    my-project/
    ├── _raw_data/          # Source data (never modified)
    ├── _output/            # Final outputs (figures, tables)
    ├── _tmp/               # Temporary/cache files
    ├── docs/               # Rendered documents (HTML, PDF)
    ├── R/                  # Source code
    ├── analysis.Rmd        # Analysis documents
    └── _projr.yml          # Configuration

This makes it straightforward to share specific parts of a project (e.g.
just the data and outputs), restore it on a new machine, or understand
the layout at a glance.

#### Directory labels

Every directory gets a label that describes its role. The label prefix
determines how projr treats the directory:

- `raw-*` — source inputs (e.g. `raw-data`)
- `cache-*` — temporary storage (e.g. `cache`)
- `output-*` — final outputs (e.g. `output`)
- `docs-*` — documentation (e.g. `docs`)

You can define multiple directories under the same prefix:

``` yaml
directories:
  raw-data-public:
    path: _raw_data_public
  raw-data-sensitive:
    path: _raw_data_sensitive
  output-figures:
    path: _output/figures
  output-tables:
    path: _output/tables
```

Labels must not end in `-empty` (reserved for internal use).

Two labels are built in and are not declared: `project` is the project
root and `data` is an R package’s `data/` directory. For example,
`projr_path_get_dir("project", "data")` returns `data`.

#### Staged vs final directories

When you request a directory path, the `staged` argument controls which
location you get:

- `staged = TRUE` — versioned build path
  (e.g. `.projr/staging/v0.0.1/output`). Both development and production
  builds stage outputs by default.
- `staged = FALSE` — the actual directory (e.g. `_output`). A production
  build installs staged outputs here after post-output hooks.

``` r

projr_path_get_dir("output")
projr_path_get_dir("output", staged = FALSE)
projr_path_get_staging_dir()
```

------------------------------------------------------------------------

### Versioned builds

Each build assigns a semantic version (`major.minor.patch`) to the
project and records which inputs produced which outputs:

    v0.1.0  Initial analysis
    v0.1.1  Fix typo in figure
    v0.2.0  Add sensitivity analysis
    v1.0.0  Final publication version

- Major (x): breaking changes or major milestones
- Minor (y): new features or analyses
- Patch (z): small fixes

You can read or set the version directly:

``` r

projr_version_get()
projr_version_set("0.2.0")
```

------------------------------------------------------------------------

### Development vs final builds

#### Development builds

Use
[`projr_build_dev()`](https://satvilab.github.io/projr/reference/projr_build_dev.md)
to iterate safely. Outputs go to the build folder
(`.projr/staging/v<version>/`), leaving `_output` and `docs` untouched.
No version bump, no archiving.

``` r

projr_build_dev()
```

Use dev builds when testing code changes, debugging, or checking output
before committing.

#### Final builds

Final builds bump the version, populate `_output` and `docs`, create a
manifest, optionally archive to remotes, and commit to Git:

``` r

projr_build_patch()   # increment patch (0.0.x)
projr_build_minor()   # increment minor (0.x.0)
projr_build_major()   # increment major (x.0.0)
```

[`projr_build()`](https://satvilab.github.io/projr/reference/projr_build.md)
is an alias for
[`projr_build_patch()`](https://satvilab.github.io/projr/reference/projr_build.md).

Use final builds when you are ready to share results, create a
milestone, or archive for posterity.

#### Build phases

Both build types follow the same phases.

1.  **Pre-execution** prepares inputs and runs pre-build hooks.
    Production builds also make the configured Git commit, bump the
    version and hash the inputs.
2.  **Execution** runs the selected scripts, documents and pipelines.
3.  **Post-execution** runs post-output hooks. Production builds record
    the results, commit changes and distribute files as configured.
    Post-build hooks run last.

Production builds clear final output directories during pre-execution
with `build.clear-output: pre`. With `post`, they remove unchanged old
outputs during post-execution before copying staged results. The default
is `never`. Development builds never clear final output directories.

------------------------------------------------------------------------

### Manifests

Each production build links its inputs and outputs through the directory
histories in `.projr/manifests/`. Within each label, `versions.csv`
identifies which file list belonged to each build. An unchanged
directory points back to its earliest matching version. Open its
`files-<snapshot>.csv` to inspect the relative filenames and their
hashes.

Query the manifest to see what changed:

``` r

# Changes between two versions
projr_manifest_changes("0.0.1", "0.0.2")

# Filter to a single label
projr_manifest_changes("0.0.1", "0.0.2", label = "output")

# File history across a range of versions
projr_manifest_range("0.0.1")

# Latest version that recorded files for each label
projr_manifest_last_change()
```

------------------------------------------------------------------------

### Archiving and restoration

projr can archive directory contents to GitHub Releases or local
directories after a production build.

#### Archive strategies

The `structure` setting controls how files are kept.

- `archive` keeps versioned copies. Builds with identical contents can
  share an earlier upload.
- `latest` updates one copy of each selected directory. Its history
  still records earlier builds, but earlier files can only be retrieved
  if matching contents remain available.

The R helpers below register each archive under `remotes` and select it
under `build.dest`. Remove an archive from `build.dest` to pause uploads
while keeping it available for reads, as shown in the [archive
guide](https://satvilab.github.io/projr/articles/send-to-remotes.md).

``` r

projr_yml_dest_add_github(
  title = "my-release",
  content = "output",
  structure = "archive"
)

projr_yml_dest_add_local(
  title = "backup",
  content = "raw-data",
  path = "/mnt/shared/backups",
  structure = "latest"
)
```

#### Restoration

Clone a project and restore its raw data:

``` r

projr_restore_repo("owner/repo")
```

Or update a single label:

``` r

projr_source(label = "raw-data")
projr_source(label = "output", remote = "local:shared")
```

Without `remote`, projr uses `build.source`, or else the registered
remote that published the label. A remote that lists the label under
`remotes.<type>.<title>.content` is trusted to hold it without being
checked.

------------------------------------------------------------------------

### Profiles

A profile is an alternative `_projr.yml` that overrides specific
settings. Profile files are named `_projr-<name>.yml` and inherit
everything not explicitly overridden from the base `_projr.yml`.

    _projr.yml            # Base configuration
    _projr-dev.yml        # Development overrides
    _projr-public.yml     # Public sharing overrides

Create and activate a profile:

``` r

projr_profile_create("dev")
projr_profile_get()
```

Activate via environment variable:

``` r

Sys.setenv(PROJR_PROFILE = "dev")
```

Or in `.Renviron`:

    PROJR_PROFILE=dev

Example `_projr-dev.yml` that disables Git commits:

``` yaml
build:
  git:
    commit: false
```

------------------------------------------------------------------------

### Environment variables

projr reads several environment variables. Set them in R, in
`.Renviron`, or with
[`projr_env_set()`](https://satvilab.github.io/projr/reference/projr_env_set.md):

``` r

# In R
Sys.setenv(PROJR_PROFILE = "dev")
Sys.setenv(PROJR_OUTPUT_LEVEL = "debug")

# Or use the helper
Sys.setenv(PROJR_PROFILE = "dev")
projr_env_set()
```

In `.Renviron`:

    PROJR_PROFILE=dev
    PROJR_OUTPUT_LEVEL=std

Key variables:

- `PROJR_PROFILE` — active profile name
- `PROJR_OUTPUT_LEVEL` — console verbosity (`none`, `std`, `debug`)
- `PROJR_CLEAR_OUTPUT` — when to clear output dirs (`pre`, `post`,
  `never`)
- `PROJR_LOG_DETAILED` — write detailed log files (`TRUE`/`FALSE`)
- `PROJR_AUTO_INSTALL` — control installation of build requirements
  (`TRUE`/`FALSE`)
- `PROJR_PYTHON` — Python executable for `.py` scripts and hooks
- `GITHUB_PAT` — GitHub personal access token

projr also supports per-project environment files that are loaded at
build time. In order of increasing priority:

1.  `_environment` — global (committed to Git)
2.  `_environment-<profile>` — profile-specific
3.  `_environment.local` — local overrides (git-ignored)

------------------------------------------------------------------------

### R analysis dependencies

Use the active project’s settings to prepare and record an analysis
library without running a build.

``` r

projr_packages_restore()  # restore missing locked packages
projr_packages_install()  # install missing analysis dependencies
projr_packages_snapshot() # record a new lockfile
```

Standalone commands stop on failure by default. See [Preparing R
analysis
packages](https://satvilab.github.io/projr/articles/configuration.html#preparing-r-analysis-packages)
to enable restore and install for a build.

------------------------------------------------------------------------

### The whole game

``` r

# 1. Initialise project
projr_init()

# 2. Place raw data in _raw_data/
# 3. Write analysis in .Rmd or .qmd files

# 4. Iterate with dev builds
projr_build_dev()
# Check outputs in .projr/staging/v0.0.1/

# 5. Write results to _output/ and publish this build on GitHub
projr_build_patch(archive_github = TRUE)

# 6. Keep working, then publish the next build
projr_build_minor(archive_github = TRUE)

# 7. In a fresh checkout, open the build commit and recover its raw inputs
projr_restore()
```

In short: organise files by purpose, iterate with dev builds, release
with versioned builds, and restore anywhere with a single command.
