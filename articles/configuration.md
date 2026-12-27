# Project configuration reference

Use this reference to look up a YAML setting, understand which files a
build will touch, or restore a saved result. For a first build, follow
the [getting started
guide](https://satvilab.github.io/projr/articles/get-started.md). For a
compact list of every key and its allowed values, see the [configuration
key
reference](https://satvilab.github.io/projr/articles/config-reference.md).

## The project root and profiles

Run the first build from the analysis project. If it has no base
configuration, projr creates `_projr.yml` with explicit paths for
`raw-data` (`_raw_data`), `output` (`_output`), `cache` (`_tmp`), and
`docs` (`docs`). Existing scripts using those folders can keep their
paths. If your files are already elsewhere, point the corresponding
label at the existing folder. Once a base file exists, its directory
declarations determine which labels are available.

| File                   | When it applies                            |
|------------------------|--------------------------------------------|
| `_projr.yml`           | Base configuration shared by the project.  |
| `_projr-<profile>.yml` | Overrides for a named analysis or machine. |
| `_projr-local.yml`     | Local overrides with highest precedence.   |

Run
[`projr_profile_create_local()`](https://satvilab.github.io/projr/reference/projr_profile_create_local.md)
to create a Git-ignored local file. The commented examples show
directory and cache paths, R and Python executable paths and profile
selection. To override one path, remove the leading `#` from its line
and its parent keys, keep the indentation and edit the value. Leave
other lines commented to inherit future changes to shared settings.

Each file can live at the project root or in `.projr/config/`. Inside
`.projr/config/`, the shorter names `default.yml`, `local.yml` and
`<profile>.yml` also work. When both locations contain the same file,
the root copy wins. All relative paths in either location start at the
project root. A nested script can therefore use the same directory
labels when run in RStudio or during a build.

Select profiles with a build’s `profile` argument or `PROJR_PROFILE`.
For example, `Sys.setenv(PROJR_PROFILE = "site-a,cluster")` applies both
named profiles, with the earlier name taking precedence when both
specify a value. Local overrides still win.

To choose profiles without an argument, add a `profile` key to
`_projr.yml` or `_projr-local.yml`. A string or sequence names projr
profiles. A mapping names projr, Quarto and renv profiles separately:

``` yaml
profile: [site-a, cluster]
```

``` yaml
profile:
  projr:
    always: [remotes]
    default: site-a
  quarto: [print]
  renv: analysis
```

Under `profile.projr`, `always` names profiles (for example modular
files such as `.projr/config/remotes.yml`) that are always merged in
below any active profiles, even when another profile is selected via
`profile = ...`, `PROJR_PROFILE` or `_projr-local.yml`. `default` names
the profile(s) used when no other projr profile is specified; shorthand
`profile: <profile>` and `profile.projr: <profile>` map to `default`,
and `profile.always` and `profile.default` mean `profile.projr.always`
and `profile.projr.default`.

**Profiles are listed in priority order, highest first,** as in Quarto.
Where two profiles set the same key, the one listed first wins. From
highest to lowest, a setting comes from:

1.  `_projr-local.yml`
2.  selected profiles (`profile` argument, `PROJR_PROFILE` or
    `profile.projr.default`), first listed wins
3.  `always` profiles, first listed wins
4.  `_projr.yml`

For example, with `profile: {always: [remotes, directories]}` and no
other profile selected, `remotes.yml` overrides `directories.yml`, which
overrides `_projr.yml`:

``` yaml
# _projr.yml:       directories: {output: {path: _output}}
# directories.yml:  directories: {output: {path: _out_dir}, cache: {path: _cache}}
# remotes.yml:      directories: {output: {path: _out_remotes}}
# Result:           output at _out_remotes, cache at _cache
```

Mappings merge key by key, so a lower layer still supplies any key a
higher one leaves unset. For example, setting only
`settings.parallel.workers` locally keeps the shared value of
`settings.parallel.enabled`. Selections such as `build.dest`,
`build.source` and `files.<group>.paths` replace the whole selection,
even when written as a mapping. To inherit a selection, omit its key. To
select nothing, use `[]`.

projr uses the first of these that names projr default profiles: the
build’s `profile` argument, `PROJR_PROFILE`, `profile` in
`_projr-local.yml`, then `profile` in `_projr.yml`, and merges
`profile.projr.always` after them so selected profiles override `always`
profiles.

A named profile can select Quarto content and an renv library together.
For example, put the following in `_projr-development.yml` and run
`projr_build_dev(profile = "development")`.

``` yaml
profile:
  quarto: draft
  renv: development
```

Each tool uses the first file that sets its own profile, starting with
the local file, then the selected profiles, always-loaded profiles and
the base file. An environment variable (`QUARTO_PROFILE` or
`RENV_PROFILE`) overrides the files. Quarto’s `profile` option in
`args_engine` takes priority over `QUARTO_PROFILE`. A named file cannot
select another projr profile.

Builds freeze the merged settings for their checkout. Scripts, hooks and
child renderers see those settings throughout the run, including after a
script edits a configuration file. Read a specific profile with, for
example, `projr_yml_get("default")` to inspect the file on disk. Outside
a build, projr checks the selected files’ contents on each lookup and
reuses the parsed settings until an input changes. Set
`options(projr.cache = FALSE)` to disable reuse between calls.

### renv profiles

An [renv profile](https://rstudio.github.io/renv/articles/profiles.html)
keeps an independent package library and lockfile under
`renv/profiles/<name>/` inside the same project, instead of the root
`renv.lock`. This is useful when one repository needs separate
dependency sets—for example, a lightweight `report` profile for
rendering figures and manuscripts alongside a heavier `analysis` profile
for modelling or HPC runs.

Set `profile.renv` in a configuration file to a single profile name (or
set `RENV_PROFILE` in your environment). Precedence is:

1.  `RENV_PROFILE` environment variable (if non-empty)
2.  `profile.renv` in `_projr-local.yml`
3.  `profile.renv` in selected profiles, then always-loaded profiles
4.  `profile.renv` in `_projr.yml`

Use `"default"` to explicitly select the root `renv.lock` (for example
in `_projr-local.yml` to override the active profile).

When a renv profile is active, projr uses it consistently across the
entire build:

- **Validation before changes:** projr never initializes renv. Before
  modifying any project files, a build checks that the selected renv
  profile has a lockfile (`renv/profiles/<name>/renv.lock`) or
  activation directory (`renv/activate.R` and `renv/profiles/<name>/`)
  and stops with a clear error if it does not. Projects without renv
  need no profile unless `profile.renv` is explicitly configured.
- **Dependency checks and snapshots:**
  [`projr_build_check_packages()`](https://satvilab.github.io/projr/reference/projr_build_check_packages.md),
  renderer checks and renv snapshots use the profile’s library. The
  snapshots write to `renv/profiles/<name>/renv.lock`. Failed production
  builds restore that profile’s lockfile along with other managed
  metadata.
- **Child R and render sessions:** the build sets `RENV_PROFILE` and
  places the profile’s library first on
  [`.libPaths()`](https://rdrr.io/r/base/libPaths.html) / `R_LIBS_USER`
  for child R scripts, hooks, Quarto, R Markdown and Bookdown renders,
  then restores the calling session’s `RENV_PROFILE` and library paths
  on exit.
- **Build record and reproduction:** production builds record
  `renv_profile` in `.projr/builds/v<version>.json`.
  `projr_reproduce(repo = ".")` reads that recorded profile (or falls
  back to `profile.renv` in the checkout), restores packages from
  `renv/profiles/<name>/renv.lock` into an isolated library, and runs
  the replay with `RENV_PROFILE` set.

#### Worked example

Create and activate the `analysis` profile once with renv:

``` r

renv::activate(profile = "analysis")
renv::install("dplyr")
renv::snapshot(prompt = FALSE)
```

This creates `renv/profiles/analysis/renv.lock` and its library under
`renv/profiles/analysis/renv/library/`. Point projr at that profile in
`_projr.yml`:

``` yaml
profile:
  renv: analysis

directories:
  raw-data: {path: _raw_data}
  cache: {path: _tmp}
  output: {path: _output}
  docs: {path: docs}

build:
  steps: [analysis.R]
  r-packages: {snapshot: true}
```

Running `projr_build_patch("Initial model fit")` now:

1.  Validates that `renv/profiles/analysis/` is initialized.
2.  Runs `analysis.R` in a child R session with `RENV_PROFILE=analysis`
    and the `analysis` library first on
    [`.libPaths()`](https://rdrr.io/r/base/libPaths.html).
3.  Snapshots dependencies into `renv/profiles/analysis/renv.lock`
    (leaving any root `renv.lock` untouched).
4.  Records `"renv_profile": "analysis"` in `.projr/builds/v0.0.1.json`.
5.  Restores your interactive session’s `RENV_PROFILE` and
    [`.libPaths()`](https://rdrr.io/r/base/libPaths.html) on exit.

On another machine, `projr_reproduce("owner/study", version = "0.0.1")`
reads `"renv_profile": "analysis"` from the build record and restores
from `renv/profiles/analysis/renv.lock`. To test a different profile
locally without editing `_projr.yml`, override it in `_projr-local.yml`:

``` yaml
profile:
  renv: report
```

or for a single run with `Sys.setenv(RENV_PROFILE = "report")`.

Use
[`projr_yml_get()`](https://satvilab.github.io/projr/reference/projr_yml_get.md)
to inspect the merged settings, `projr_yml_get("default")` to inspect
the base file, and
[`projr_yml_check()`](https://satvilab.github.io/projr/reference/projr_yml_check.md)
to validate the active configuration.

### Choosing the checkout for a build

By default the first interactive build names the full project root and
asks once for permission to run its scripts and hooks, modify or clear
files, install dependencies when enabled, push Git commits, or publish
to remotes. Some external directories require separate approval through
[`projr_path_allow()`](https://satvilab.github.io/projr/reference/projr_path_allow.md).
Approval is remembered for that checkout’s path in the user’s projr
configuration directory. Interactive
[`projr_init()`](https://satvilab.github.io/projr/reference/projr_init.md)
and
[`projr_init_full()`](https://satvilab.github.io/projr/reference/projr_init.md)
offer the same prompt so you can approve the checkout during setup;
declining leaves initialization intact and defers approval to the first
build. A fresh clone or existing checkout at another path still prompts
once, even if it contains the same `_projr.yml`.

Use `projr_build_dev(approve = TRUE)` from the checkout root to approve
a single build, interactively or in a script. The same option works with
[`projr_build()`](https://satvilab.github.io/projr/reference/projr_build.md)
and the patch, minor and major helpers. From another directory, also
pass the checkout root as `project`. This skips the checkout prompt and
leaves saved approvals unchanged. A one-off development build grants no
permission for a later production build. Checks for external
directories, recovery and publication still apply.

With the default `approve = FALSE`, unattended builds can use a saved
approval or pass the root of the checkout as `project`. Use
`projr_build(project = ".", archive_github = TRUE)` when the job starts
at that root, or pass the path to the root from another working
directory. The explicit path authorizes this invocation. Git and remote
destinations still use their own credentials.

### Files projr keeps

The `.projr/` folder belongs to the project. Git can track its
configuration and manifests so a fresh checkout knows which files
belonged to a build. The production build records go in `.projr/builds/`
and can be committed with the analysis. Detailed logs for individual
runs stay local in `.projr/logs/`. Reusable stage records stay local in
`.projr/stages/` across build-folder cleanup.

A build or restore moves recognized configuration files and manifests
from the earlier `_projr/` layout. Read-only queries still work on older
checkouts. If both locations contain the same configuration filename or
a manifest store, projr stops before moving anything so you can choose
which history to keep. The first production build using JSON records
moves the previous `BUILDLOG.md` and `CHANGELOG.md` to `.projr/legacy/`.
The generated root `CHANGELOG.md` links to the archived changelog. Older
build records remain readable with `projr_buildlog(version = "1.2.3")`.
Existing logs in a former cache directory remain readable with
`projr_log_view(log_file = "...")`.

## Directory declarations

This example keeps incoming data and generated figures where they
already live. It also creates a deliverable containing the figures and
the rendered documents.

``` yaml
directories:
  raw-data:
    path: incoming/site-a
  cache:
    path: scratch
  docs:
    path: reports/rendered
  output-figures:
    path: results/figures
  output-delivery:
    path: deliverables
    include: [output-figures, docs]
```

After a production build, the included copies are under
`deliverables/output-figures/` and `deliverables/docs/`. Each copy
reflects the current source, including file removals. Other files in the
receiving directory are separate from these copies. An output can
include another assembled output. Cycles, paths that would copy a
directory inside itself, and overlapping paths that could erase an input
are rejected.

For R package datasets,
`projr_path_get("data", "sample.rda", staged = FALSE)` resolves to
`data/sample.rda` in the project root. The `data` label is built in and
its location is fixed. A production build copies datasets staged by
`projr_use_data(sample)` into `data/` and internal datasets into
`R/sysdata.rda`. Development builds keep staged datasets in the build
folder. If an active directory label already uses `data/` or a
subdirectory such as `data/site-a/`, the helper reports that label
before saving. Projects that store their own files there can still build
and look up those paths.

| `directories.<label>` field | Meaning |
|----|----|
| `path` | Required for configurable labels. An absolute path can point outside the checkout. |
| `documents` | On a docs label, list standalone document source paths or globs to collect there. |
| `hash` | Include the directory in the version history. Defaults to true for raw data, outputs and docs, and false for cache. |
| `include` | On an output label, list declared raw, docs or output labels to copy under their label names. An empty list requests no includes. |
| `output` | Selects receiving outputs from the source directory. Use an output label or list to copy into those outputs, `true` for all other outputs, or `false` to skip. |
| `package` | On an output label, `true` also builds the R source package and copies it under `pkg/`. |
| `projr` | On one cache label, `true` stages build files in `<cache>/.projr/staging/<branch>-<checkout-id>/v<version>/` instead of `.projr/staging/v<version>/`. Defaults to false. |
| `license` | A license identifier such as `CC-BY`, or a mapping containing `type`, `authors` and `year`. See [`vignette("directory-licenses")`](https://satvilab.github.io/projr/articles/directory-licenses.md). |
| `ignore` | Controls both Git and R build rules. Defaults to false for package datasets (`data`) and true for other declared directories, including `raw-data`. Accepts YAML booleans, `ignore`, `no-ignore`, or `manual`. |
| `ignore-git`, `ignore-rbuild` | Set either type separately. When `ignore` is also supplied, the choices must agree. |
| `ignore-even-if-inactive` | Defaults to true. Applies that profile’s enabled ignore types while a different profile is active. |

Use a raw, cache, output or docs prefix when a label should participate
in the corresponding build stage, for example `raw-site-a` and
`output-tables`. Use
[`projr_path_get_staging_dir()`](https://satvilab.github.io/projr/reference/projr_path_get_staging.md)
to locate this build’s version folder. For a file inside it, use
`projr_path_get_staging("output", "table.csv")`. Both helpers default to
`create = FALSE`.

| Location | Version folder |
|----|----|
| Project on `main` or without Git | `.projr/staging/v<version>/` |
| Project on another branch | `.projr/staging/<branch>/v<version>/` |
| Cache with `projr: true` | `<cache>/.projr/staging/<branch>-<checkout-id>/v<version>/` |
| Same cache without Git | `<cache>/.projr/staging/<project-name>-<checkout-id>/v<version>/` |

Each checkout uses a stable identifier derived from its absolute path.
The branch `analysis/site` becomes `analysis_2fsite`, distinct from
`analysis-site`. Staging cleanup only affects the active checkout and
branch. A build keeps `output-clean/` and `output-model/` side by side
under its version folder, so later stages and hooks use the same paths
as the producer.

Labels used as directory lookups need a declared path, including `code`
if your scripts use that name. `data` and `project` are built in:
`project` always refers to the project root, for example
`projr_path_get_dir("project", "data")`, and declaring it under
`directories` is an error. The suffix `-empty` is reserved for archive
metadata.

A label starting with `scripts`, such as `scripts` or `scripts-eda`,
declares a folder of code. Refer to its files as `"@scripts/fit.R"` in
script, hook, pipeline and stage paths. projr keeps it tracked by Git,
excludes it from R package builds by default and never hashes, clears or
archives it. It cannot set `hash`, `license`, `include`, `output` or
`package`. See [script
directories](https://satvilab.github.io/projr/articles/scripts-and-hooks.html#script-directories).

`projr_path_get("output-figures", "plot.png")` returns a filename and
creates its parent if needed. `projr_path_get_dir("output-figures")`
returns a directory. Use `create = FALSE` for lookup only. Both accept
`format = "absolute"`, `"relative"`, or `"auto"` (the default follows
the resolved path format). Relative results are usable from the caller’s
working directory. The default `staged = TRUE` allows projr to route
output and document writes to the build’s working area. The same applies
to package data. Use `staged = FALSE` to address the configured final
location directly. Literal paths in your own code use R’s working
directory.

When refreshing ignores, projr considers each profile’s configured
paths. If any eligible profile requests a Git ignore, the project keeps
that rule. R package build ignores follow the same rule when the root
has a `DESCRIPTION`. Changing a path removes the old generated rule once
its last qualifying reference disappears. User-written rules outside the
managed section stay in place. Only paths inside the checkout generate
rules, so a Windows path in an inactive profile can coexist with a Linux
checkout.

Initialization keeps the contents of an existing `.gitignore` outside
the projr-managed section, including comments, duplicate rules and
exceptions. It also adds editable defaults for R session files,
`.vdoc.*`, `.DS_Store` and `Thumbs.db`. You can delete those defaults
after initialization. Use LF or CRLF line endings in `.gitignore`. If
any line ends with a bare carriage return, projr stops before rewriting
the file because Git would read adjacent rules as a single line.

## Documents, R and Python scripts and hooks

To collect standalone documents in different directories, give each docs
label a `path` and a `documents` list of source paths or globs, relative
to the checkout. The routes apply to whatever the build selects to
render.

``` yaml
directories:
  docs: {path: rendered/general, documents: ["reports/public/*.qmd"]}
  docs-public:
    path: rendered/public
    documents: ["reports/public/*.qmd"]
  docs-internal:
    path: rendered/internal
    documents: ["reports/internal/*.Rmd"]

build:
  steps: ["reports/public/*.qmd", "reports/internal/*.Rmd", summary.qmd]
```

Each standalone document renders once per scheduled occurrence. Its
outputs and companion assets go to every matching directory. A document
with no match goes to `docs`. Match it under `docs.documents` to include
that directory alongside its other destinations. Give each destination
its own path. A Quarto project or Bookdown book goes to `docs` as one
tree. Development builds use the corresponding build folders. Production
builds use the configured paths, and each label can be selected
separately in archive `content`.

| Setting | Selection |
|----|----|
| `build.steps` | Ordered inputs for a production build. Also used by dev builds when `dev.steps` is absent. |
| `dev.steps` | Ordered inputs for a development build. The `steps` argument to [`projr_build_dev()`](https://satvilab.github.io/projr/reference/projr_build_dev.md) takes precedence. |
| `dev.clear-old-builds` | `false` (default) or `true`: whether a development build deletes earlier build folders (`.projr/staging/v<version>/`) after it succeeds. Production builds always clear theirs. |
| `build.hooks`, `dev.hooks` | Each accepts `pre`, `post-output`, `post`, and `both`. Supply R or Python script paths under the stage. Dev and production hooks are configured independently. |
| `pipelines.<name>` | Define an ordered `steps` list or a `stages` mapping. Optional `hooks` run in their usual build-wide phases. |
| `pipelines.<name>.stages.<stage>` | Specify `steps` and optional stage `hooks` (`pre`, `post`, `both`). Use `raw` for inputs and `output` for results. Both accept directory labels or a mapping with `directories` and/or `files`. |
| `pipelines.<name>.stages.<stage>.raw.files` | Use a file group name, a project-relative path or a glob. An exact group name takes precedence. Use `./` to force a path. |
| `pipelines.<name>.stages.<stage>.output.files` | Use output group names registered under top-level `files`. |
| `pipelines.<name>.stages.<stage>.reuse` | Defaults to `false`, so the stage runs on every build. Set to `true` to allow reuse of verified results. This requires at least one declared output. |
| `build.readme` | Render the root README.Rmd during production builds (default `true`). Set to `false` to skip rendering. Builds that commit with command-line Git check for a stale README when the usethis pre-commit hook is installed. |
| `build.execute-notebooks` | Defaults to `true` in both build modes. Set to `false` to use Quarto’s usual notebook execution settings. A notebook can also opt out with `execute: {enabled: false}` in its first Markdown or raw cell. |

Use a `parallel` entry in a script list to group independent branches.
Each branch contains a script, a standalone `.Rmd` or `.qmd` document,
or a sequence of these that run in order (Quarto and Bookdown project
documents stay outside parallel groups). An optional branch mapping
accepts `steps` and `writes` for exclusive output or cache directory
labels. `settings.parallel.enabled` defaults to `false`. With `true`,
`settings.parallel.workers` limits concurrent workers (default two). The
hashing worker limit is configured separately. A local profile can
choose the limit for one machine. In `build.steps` or `dev.steps`, a
group may instead list independent pipelines. They share the same worker
limit with any script groups inside them. See [parallel
scripts](https://satvilab.github.io/projr/articles/scripts-and-hooks.html#parallel-script-groups)
and [parallel
pipelines](https://satvilab.github.io/projr/articles/scripts-and-hooks.html#parallel-pipelines).

A script selection accepts `.R`, `.py`, `.Rmd`, `.qmd` and `.ipynb`
paths or glob patterns. With a Quarto project, all selected `.qmd` and
`.ipynb` files render together. Standalone notebooks accept
`args_engine` options under `notebook`. Select `.typ`, `.tex` and `.md`
by path or extension-specific glob, such as `"reports/*.typ"`. Typst (or
Quarto’s bundled Typst) and `latexmk` produce PDFs, and Pandoc (or
Quarto’s bundled Pandoc) produces standalone HTML. The root `README.Rmd`
and `README.md` are reserved for the package README. To skip files, add
an item such as `- exclude: reports/draft.Rmd` to either step list. Each
`exclude` takes one path or glob pattern. Quoted strings such as
`"!reports/draft.Rmd"` also work. Matches within a glob are
alphabetical. Exclusions apply only within their own list. If every
entry is an exclusion, projr uses automatic discovery and skips the
matching files. For example, `steps: [{exclude: scratch.R}]` builds the
project first and then runs the other top-level R and Python scripts. In
a directory without a rendering project, the remaining documents and
scripts run together alphabetically. Overlapping globs select each file
once. Repeating a literal R or Python script or standalone document runs
it again. An explicit `steps: []`, or `steps = character()` in R, skips
document rendering and script execution.

Put `- pipeline: analysis` in `build.steps` or `dev.steps` to run a
[named
pipeline](https://satvilab.github.io/projr/articles/scripts-and-hooks.html#named-pipelines)
at that position. Only these two lists can reference pipelines. In each
phase, build or dev hooks run first, then selected pipeline hooks in
order. Inheriting the production sequence in development skips pipeline
and stage hooks. For one build, replace the whole sequence with the
`steps` argument or use `pipeline` alone to select just the named
pipelines.

Declare stages in execution order. For an analysis that feeds a report,
put the analysis first and list its output under the report’s `raw` key.
Pass `force_stages = TRUE` to run all selected stages once, or pass
qualified names such as `"primary:fit"` to force specific stages. See
the [worked stage
example](https://satvilab.github.io/projr/articles/scripts-and-hooks.html#dependency-aware-stages).

### Quarto projects

You can keep the contents of `_quarto.yml` under `quarto-project` in
`_projr.yml`. For example, omit `build.steps` to discover this book
automatically.

``` yaml
directories:
  docs: {path: docs}
quarto-project:
  project: {type: book}
  book:
    title: Report
    chapters: [index.qmd, methods.qmd, results.qmd]
    appendices: [supplementary.qmd]
  format:
    html: {toc: true}
```

For a shorter edition, put the following in `.projr/config/results.yml`
and run `projr_build_dev(profile = "results")`.

``` yaml
quarto-project:
  book:
    chapters: [index.qmd, results.qmd]
```

This edition inherits the appendix and HTML settings. Use
`appendices: []` to omit all appendices. Projr reads `_quarto.yml` first
and falls back to `_quarto.yaml`. Native settings and active Quarto
profiles form the base. Projr applies the merged `quarto-project`
mapping over that base. Nested mappings merge by key and sequences
replace earlier sequences. Quarto validates the resulting project. For a
website, put `project: {type: website}` and `website` settings such as
`navbar` under the same `quarto-project` key.

A leading slash in a Quarto chapter, appendix, manuscript document, or
metadata include starts at the project root. For example, `/paper.qmd`
refers to the paper beside the Quarto configuration file.

In `project.render`, `"pages/*.qmd"` matches pages at any depth. Use
`"./pages/*.qmd"` to restrict the match to the top-level `pages`
directory. The read-only plan estimates which documents match. Quarto
determines the final inputs when it inspects the project during the
build.

When a website step names an existing file such as `report[1].qmd`,
projr selects that exact file. For book and manuscript steps, rename
documents whose names Quarto would expand as patterns.

Use a quoted step to render the project once between scripts. Without
`_quarto.yml`, `_quarto.yaml` or a `quarto-project` mapping, the marker
creates a temporary project with `project: {type: default}`. Quarto
discovers the documents. In this temporary project, projr runs the
selected R and Python scripts and keeps them out of the render even if
they contain notebook cells (`# %%`). Omit the marker in an unconfigured
project to keep rendering standalone documents.

The offline preview lists local document candidates without running
Quarto. It can miss notebooks stored as scripts or list intermediate
files that Quarto skips. Quarto discovers the actual inputs at render
time. Projr applies exclusions such as `"!draft.jl"` to those inputs.

Projr checks Quarto document exclusions again at that step. For example,
`steps: [prepare.R, "@quarto-project", "!draft.qmd"]` skips `draft.qmd`
even when `prepare.R` creates it during the build. For websites and
default projects, exclusions also apply to pages created by Quarto’s own
`pre-render` scripts. When combining these scripts with exclusions, use
document patterns such as `"*.qmd"`. A pattern matching a directory can
cause Quarto to include all its pages, even those excluded individually.

``` yaml
directories:
  docs: {path: docs}
build:
  steps: [prepare.R, "@quarto-project", summarise.R]
```

With a configured project, you can also select individual documents in
place of that step.

``` yaml
build:
  steps: [prepare.R, intro.qmd, check-data.R, results.qmd, summarise.R]
  hooks:
    post: hooks/record-build.R
```

Here `prepare.R` and `check-data.R` run first. Quarto builds `intro.qmd`
and `results.qmd` together when the selection reaches `results.qmd`.
Then `summarise.R` runs. Explicit selections replace `project.render`
for websites and default projects. For books they replace
`book.chapters` in the selected order, retaining parts around adjacent
chapters and keeping both `book.references` and `book.appendices`. For
manuscripts the configured article remains the article if selected.
Otherwise the first selected document becomes the article. The remaining
documents are notebooks. Bookdown uses `rmd_files`. Projr keeps the
selection until outputs are collected, then restores the original YAML
before the README render and the build commit, and also on failure. It
removes any `_quarto.yml` that it generated for this build. For Quarto
document exclusions this also covers active profile and included
configuration files inside the checkout. A Quarto book needs its index
page whenever it renders any remaining chapters. Quarto also includes
local pages linked from the book footer and a root `404.qmd` if present.
Projr removes excluded footer links. If Quarto still includes an
excluded page, such as its automatic 404 page, projr stops before
rendering the book. Keep source documents and their dependencies outside
directories you ask projr to clear. Projr checks selected documents and
configuration files and uses the inputs Quarto reports when it can
inspect the project. Quarto may omit linked resources or need an earlier
step to generate a chapter before inspection.

When `RSTUDIO_PRODUCT=CONNECT` and no profile or default is selected,
Quarto activates `connect` before applying profile groups. For a one-off
Quarto profile, use `args_engine = list(profile = "print")`. Projr also
accepts `c("--profile", "print")` or `"--profile=print"` in
`quarto_args` or `pandoc_args`. Specify the profile only once. With
`docs-collect: false`, use `args_engine = list(output_dir = "site")` or
either flag form for `--output-dir`. The argument names `output-dir`,
`quarto-args` and `pandoc-args` also work. Specify each option only
once. When collecting documents, projr controls the staging directory. A
project render targets the project root. Select documents with `steps`
and leave `args_engine$input` unset. An R-only selection runs just those
scripts. Documents for a different engine render individually in their
listed positions. Choose one project configuration when both
`_quarto.yml` and `_bookdown.yml` are present.

When script selection is omitted, projr builds the Quarto or Bookdown
project using its own settings and then runs top-level R and Python
scripts in alphabetical order. In a directory without a rendering
project it runs top-level documents and scripts together in alphabetical
order. Discovery skips configured hooks, underscore-prefixed scripts and
`renv_repos.R`.

Renderers retain their own working-directory conventions, including
Quarto’s `execute-dir` and R Markdown’s `knit_root_dir`. When the
`quarto` R package is not installed, projr renders and inspects Quarto
documents, notebooks and projects directly through the Quarto CLI
(`QUARTO_PATH` or `quarto` on `PATH`), mapping `args_engine` options
(`profile`, `output_file`, `metadata`, `execute_params`, `quarto_args`,
etc.) to CLI flags while keeping the build’s working directory, R
executable and renv libraries. To pass options from R, use `args_engine`
in the build call. Group options by engine when the selection mixes
engines. See [options for a build
engine](https://satvilab.github.io/projr/articles/build-process.html#options-for-a-build-engine).

The collected document and its companion assets stay together. Where
basenames collide, projr preserves the affected documents’
project-relative subdirectories. Renderer intermediates such as
generated TeX files receive project-relative ignore rules, including for
nested source documents.

When a standalone R Markdown report uses
[`bookdown::gitbook`](https://pkgs.rstudio.com/bookdown/reference/gitbook.html),
including through `_output.yml`, projr defaults to a single page and
collects its generated scripts and styles in `<name>_files/`. If you set
`lib_dir` to a separate directory or link your own CSS, supply those
files alongside the report at the paths its HTML uses. Projr leaves
shared folders such as `libs/` in place. To split a report into several
pages, use a Bookdown project or set `build.docs-collect: false` to keep
the native layout.

## Builds, dependencies and versions

| Setting | Values and effect |
|----|----|
| `build.r-packages.snapshot` | Production builds snapshot R dependencies by default. Use `false` to skip both phases. |
| `build.git` | A boolean, or a mapping with booleans `commit`, `add-untracked`, and `push`, plus `tag` (boolean or template string). The first build writes `false` when there is no Git checkout, or disables push when the branch has no upstream. Production defaults enable commits, adding untracked files, and pushing. Automatic Git tags are opt-in: `tag: true` uses `@version` on `main` and `@version-@branch` on other branches, and an explicit template string such as `"@version-@branch"` always applies that template. |
| `build.restrictions.branch` | `true` allows any branch (default), a name or list allows those branches, and `false` or `[]` allows none. |
| `build.restrictions.not_behind_git` | Defaults to `true`. Checks whether the local Git branch is behind its upstream. |
| `build.restrictions.not_behind_remote` | Defaults to `true`. Checks the archives selected for publication, including one-off archives. Set `false` to skip archive version checks or supply the titles of the archives to check. |
| `build.restrictions.rule` | `base_version_not_behind` (or `base`, the default) checks the last completed local version and the proposed version. `target_version_not_behind` (or `target`) checks just the proposed version. |
| `build.clear-output` | `never` (default), `pre` or `post`: when production builds clear the final output directories. The `clear_output` argument and the `PROJR_CLEAR_OUTPUT` environment variable take precedence. |
| `dev.clear-staging` | `true` (default), `false`, or a string/sequence of regular expressions for directories in the current development staging folder. A quoted `!` prefix protects matching subtrees. The `clear_staging` argument overrides the active configuration; `NULL` uses it. See [Build process](https://satvilab.github.io/projr/articles/build-process.md) for examples and protected paths. |
| `build.cite` | A boolean or a mapping of booleans `cff`, `inst-citation`, and `codemeta`. Selects citation files for production build updates. |
| `settings.version-format` | Defaults to `major.minor.patch-dev`. Supported formats also allow `major.minor` or `major` before the development component, a dot separator before it, and a final `1` or `9000` in place of `dev`. |
| `settings.self-contained-html` | Defaults to `true`: standalone Quarto and R Markdown HTML documents embed their images and other resources so each file opens offline. Set `false` to leave Quarto’s default and pass `self_contained: false` to standalone R Markdown HTML formats (collecting each document’s `<name>_files/` folder alongside its HTML). A document’s own `embed-resources`, `self-contained`, or `self_contained` option, or one passed through `args_engine`, takes precedence. Quarto and Bookdown projects are unaffected. |
| `parameters` | Project-specific values available inside scripts, for example `parameters: {seed: 42}` and `projr_par_get("seed")`. |

Before the first production build you can choose any supported version
format. Set the current version to match it with
[`projr_version_set()`](https://satvilab.github.io/projr/reference/projr_version_set.md)
if needed. After a release, keep the same stable components in every
profile. For example, changing from `major.minor.patch-dev` to
`major.minor.dev` would turn the release `1.2.3` into development build
3 of `1.2`. Builds and manual version changes reject that switch based
on local production history.

You can still change the development separator or suffix. For example,
after switching to `major.minor.patch.9000`, keep a stable `1.2.3` as it
is. If the checkout is at `1.2.3-1`, run
`projr_version_set("1.2.3.9000")` before building. Existing release
names and archives stay unchanged.

Use
[`projr_build_dev()`](https://satvilab.github.io/projr/reference/projr_build_dev.md)
to iterate. It preserves the current project version; if the project has
no version yet, the first development build creates `VERSION` at the
initial development version (such as `0.0.0-1`). If the version is that
of the last completed production build, it first sets the development
successor (such as `0.0.1-1`). The staging folder follows the active
version (for example, `.projr/staging/v0.0.0-1/` on `main`). The
`@version` placeholder resolves from the active version. Development
builds keep earlier build folders; set `dev.clear-old-builds: true` to
remove earlier versions for this checkout and branch after a successful
build. Production builds always clear their own staging folders. Use
[`projr_build_patch()`](https://satvilab.github.io/projr/reference/projr_build.md),
[`projr_build_minor()`](https://satvilab.github.io/projr/reference/projr_build.md)
or
[`projr_build_major()`](https://satvilab.github.io/projr/reference/projr_build.md)
to choose the component for a versioned build. `msg` records a build
description. `clear_output` accepts `"pre"`, `"post"` or `"never"`.
Production builds default to `build.clear-output`, or `"never"` when
unset. Development builds leave final output directories untouched.
`PROJR_CLEAR_OUTPUT` overrides the configured value for production
builds. Use `"pre"` to clear final `output` directories before scripts
run. `"post"` removes pre-existing output files that are unchanged after
scripts run. Ordinary `cache` directories persist in either mode. For
console and file logging, profile environment files, and authentication,
see
[`vignette("environment")`](https://satvilab.github.io/projr/articles/environment.md).

### R package snapshots

Production builds record R dependencies before and after rendering. Set
`settings.r.packages.snapshot` to `pre` or `post` to run just one phase.
Development builds skip snapshots. Call
[`projr_packages_snapshot()`](https://satvilab.github.io/projr/reference/projr_packages_snapshot.md)
for one snapshot without running a build.

With `settings.r.packages.tool: auto`, projr prefers renvvv with
`renv3_snapshot()`. Interactive preparation can offer the GitHub release
of renvvv in a temporary library for the R session. Decline or disable
installation to use the available fallback.

- In an existing renv project, renvvv and native renv record the
  installed versions in the selected profile’s lockfile.
- For other projects, renvvv records the installed versions in
  `.projr/renv.lock`. The pak fallback writes an installation plan to
  `.projr/pkg.lock`. Its resolved versions can differ from those
  installed in your library. Neither tool initializes renv.
- Select `renv`, `renvvv` or `pak` explicitly to require that tool. A
  failed or incomplete snapshot leaves the last good lockfile in place.
  Builds warn by default. Use
  `settings.r.packages.must-work.snapshot: true` to stop instead. A
  standalone call stops by default.

The build record stores each phase under `r_packages.snapshot`. Fresh
replay verifies the latest successful snapshot’s path and SHA-256 before
restoring. The separate `r_analysis` record shows the package versions
loaded by the analysis.

A script that calls
[`projr::projr_path_get()`](https://satvilab.github.io/projr/reference/projr_path_get.md)
can run with a locally installed copy of projr even when pak cannot find
projr in the configured repositories. Check the source and version of
each package in the plan. For a missing package, make its source
available to pak or use renvvv or renv with the intended version
installed and its source recorded.

If every attempted snapshot fails, you can still retrieve the archived
files. Fresh replay stops to avoid using a stale lockfile. If you need a
complete snapshot, set `settings.r.packages.must-work.snapshot: true`
and test a fresh replay before sharing the project.

If you add a package `DESCRIPTION` to an existing renv analysis, renv
can choose a new library when the next R session starts. When that
library is empty apart from renv, builds reuse the populated analysis
library for this checkout. The build and its renderers use the same
packages. A populated new library takes precedence, and explicit renv
library settings are respected.

### Preparing R analysis packages

On a new checkout, restore pinned versions before installing newly
introduced dependencies. To run both operations during development, use

``` yaml
dev:
  r-packages:
    restore: true
    install: true
settings:
  r:
    packages:
      must-work:
        restore: true
```

Use the same switches under `build.r-packages` for production. Both
switches default to false in each mode. Choosing a tool or failure
policy leaves them off. Run either operation separately with
[`projr_packages_restore()`](https://satvilab.github.io/projr/reference/projr_packages_restore.md)
or
[`projr_packages_install()`](https://satvilab.github.io/projr/reference/projr_packages_restore.md).
Both respect the active profile.

- **Restore** reads the selected renv lockfile without scanning scripts.
  In ordinary projects it uses `.projr/renv.lock` or pak’s
  `.projr/pkg.lock`. If both exist, the last build’s successful snapshot
  identifies the file. With no suitable file, restore reports a failure.
  The default `settings.r.packages.restore: missing` keeps installed
  packages and reports version differences. Choose `exact` to replace
  differing versions too. Neither choice removes unrelated packages.
- **Install** looks for missing packages, including dependencies absent
  from the lockfile. In an ordinary project, projr reads a package’s
  `DESCRIPTION` or scans analysis code. In renv projects, implicit
  discovery scans source, explicit discovery reads `DESCRIPTION`, and a
  custom filter supplies its own list. The all-packages strategy has no
  missing packages to discover. The automatic tool is renv in a renv
  project and pak elsewhere. Set `settings.r.packages.tool` to `renv`,
  `renvvv` or `pak` to choose a tool. Keep the matching lockfile format
  for restore.

With `settings.r.packages.must-work: auto`, builds report incomplete
operations in the summary and continue. Standalone commands stop. Use
`true` to stop or `false` to warn in both cases. A mapping overrides
individual operations and omitted entries use `auto`. The example above
requires restore to succeed. Successful installs may remain after a
failure. Retry to pick up unresolved packages. Incomplete preparation
prevents replacement of the last good lockfile. Production build records
list the outcomes under `r_packages`.

Build requirements such as a selected renderer still have to be
available. A missing package in an unused script can produce a warning,
while an analysis that actually needs it can still fail. To update
packages deliberately, call a native tool such as
`renv::update(prompt = FALSE)` in a pre-build hook.

### Build requirements

Use
[`projr_build_check_packages()`](https://satvilab.github.io/projr/reference/projr_build_check_packages.md)
to check production dependencies without installing anything or
contacting an archive. With `dev = TRUE`, the result covers the
development steps. Its `production` element reports the configured
production build separately. Use `all_remotes = TRUE` to check clients
for registered but unused archives, including the optional `gh` client.
The GitHub transport can use curl and gitcreds directly.

``` r

# Inspect a checkout from its project directory
status <- projr_build_check_packages(dev = TRUE)
status$missing
status$production$install_cmds
```

A build checks the packages in the library its steps will use. This
includes the selected renderers, source and destination clients,
existing citation files, documentation, output packages and the README.
It skips clients for disabled copies and locally satisfied sources.
Direct inputs use local paths. During development, projr offers missing
production tools in the same prompt. Declining those extras or failing
to install them leaves a runnable development build usable.

The default `settings.build-dependencies.install` is `ask`. Projr shows
the target library or uv location and asks once during interactive
preparation. An unattended build gives installation instructions if
required tools are missing. Use `never` to report only, or `always` to
install missing requirements after checkout approval. The latter
includes production tools during development. `PROJR_AUTO_INSTALL=TRUE`
selects `always` and `PROJR_AUTO_INSTALL=FALSE` selects `never`,
overriding the YAML setting.

``` yaml
settings:
  build-dependencies:
    install: never
```

With [a separate study
library](https://satvilab.github.io/projr/articles/scripts-and-hooks.html#separate-analysis-library),
the first library in the calling session receives approved tool
installations. The study’s lockfile applies only to study dependencies.
Check the report’s `message` for missing analysis packages. Prepare them
separately with the selected study environment.

By default, when a tool is missing or its installed version differs from
the selected renv lockfile, projr offers to restore the pinned version
in the project library. It checks the result on disk before continuing.

This policy does not enable a scan or restore of the whole analysis
library, synchronise a Python environment, or install build tools during
reproduction. Production records include tool versions in
`projr_buildlog()$build_tools`. Builds leave `_dependencies.R` alone.

### Package documentation and vignettes

Production builds update documentation with roxygen2 when the root
`DESCRIPTION` names a package and an R source under `R/` has a roxygen
tag. A dependency-only `DESCRIPTION` or an ordinary analysis helper by
itself does not trigger documentation.

Set `package: true` on an output directory to include a source package.
The build checks pkgbuild, required package dependencies and R version
constraints before running hooks. A package with vignettes also needs
its `VignetteBuilder` packages and engines. For example,
`knitr::rmarkdown` uses knitr, rmarkdown and the Pandoc executable.
Declare any extra packages those documents use in `Suggests`. Other
suggestions stay optional. Use `BuildVignettes: false` in `DESCRIPTION`
to skip vignette builds.

When the root `README.Rmd` uses the project package, projr also needs
pkgbuild to prepare a temporary installation. That installation always
skips vignettes. Use `build.readme: false` to skip rendering the README.

### Project metadata

For an analysis project, initialization can store the title, description
and contributors in the base configuration. A new README and citation
file use these fields. Existing R packages use their DESCRIPTION.

``` yaml
metadata:
  title: Field survey
  description: Summarizes field measurements.
  authors:
    - given-name: Nandi
      family-name: Mokoena
      email: nandi@example.org
```

Each author can also specify `role`, `orcid` or `affiliation`. The
optional `license` and `url` project fields record metadata. Applying a
licence is a separate initialization choice.

### Interpreter versions and paths

Share the supported versions in `_projr.yml`.

``` yaml
settings:
  r:
    version: ">= 4.3"
  python:
    version: ">= 3.10, < 3.13"
```

Put machine-specific paths in your Git-ignored `_projr-local.yml`.

``` yaml
settings:
  r:
    path: /opt/R/4.4/bin/Rscript
  python:
    path: /opt/python/3.11/bin/python3
```

Quote versions so YAML preserves every component, especially `"3.10"`.
Use `"4"` for any R 4 release, `"4.4"` for any 4.4 patch and `"4.4.0"`
for that exact version. A leading `=` or `==` is optional. Combine
comparisons with commas, as in `">=4.2, !=4.4, <4.6"`, to allow 4.2, 4.3
and 4.5.

Each comparison uses the precision you supply. This changes earlier
configurations that treated an omitted patch as zero. For instance,
`">4.4"` now starts at 4.5.0 and `"<=4.4"` includes the whole 4.4
series. Use `">4.4.0"` to include 4.4.1 and later patches.

All comparisons must pass. Builds check the calling R and the R selected
for child processes. A configured Python range is checked even when no
Python script or hook is selected. For Python, `PROJR_PYTHON` overrides
the configured path, followed by discovery of `python3` and `python`
when neither is set. Relative configured paths resolve from the project
root.

Production records store the interpreter versions. Reproduction reports
differences from the recorded versions.

### Project Python environments

Use `build.python` to run Python scripts and hooks in the project’s
`.venv` and record a dependency lock. Start with a project that runs
`analysis.py`. Add this configuration to `_projr.yml`:

``` yaml
build:
  steps: [analysis.py]
  python:
    manager: uv
    snapshot: pre-and-post
settings:
  python:
    version: ">= 3.11, < 3.13"
```

Put the dependencies in a root `pyproject.toml`.

``` toml
[project]
name = "measurements"
version = "0.1.0"
requires-python = ">=3.11,<3.13"
dependencies = ["pandas==2.2.3"]
```

Run `uv sync` once from the project root to create `.venv` and
`uv.lock`. Use a recent uv. If you run
[`projr_uv_install()`](https://satvilab.github.io/projr/reference/projr_uv_install.md),
use the executable path it returns to run the shell commands. Run
`uv sync` again when editing dependencies. Commit `pyproject.toml` and
`uv.lock`. Keep `.venv/` Git-ignored. uv must find its workspace root in
the projr checkout. projr uses its usual user cache settings for uv.

For a pip project, set `build.python.manager: requirements` and put the
dependencies in `requirements.txt`, for example `pandas==2.2.3`. Run the
following commands once and repeat the install command after editing the
requirements.

``` sh
python3 -m venv .venv
.venv/bin/python -m pip install -r requirements.txt
```

On Windows, use `python` and `.venv\Scripts\python.exe`. Use pip 22.2 or
later for dependency checks. Production builds write `requirements.lock`
from the installed package versions reported by `pip freeze`. List named
packages with optional version constraints in `requirements.txt` and
commit it with `requirements.lock`. Use uv for editable projects, direct
dependencies, and other requirement forms.

Development and production builds require an existing, isolated `.venv`
with the declared dependencies installed. They check it before running
hooks or scripts. Production builds snapshot the lock `pre`, `post`,
`pre-and-post` (the default), or `never`. With `never`, provide an
existing lock matching the environment. Development builds skip
snapshots. A post snapshot describes the environment at the end of the
build. Keep dependencies fixed throughout the analysis for reproducible
builds.

A production record stores the lockfile’s name and SHA-256 (with
normalized line endings). `projr_reproduce(repo = ".")` verifies that
lock in the clone and creates a fresh `.venv` before running the
analysis. For requirements projects, replay uses uv to create the
virtual environment when available, or Python’s built-in `venv`
otherwise. The replay base interpreter follows `PROJR_PYTHON`,
`settings.python.path`, then the system Python discovery order. Projects
can set `build.python: false` to disable this behavior in a profile. The
requirements lock checksum verifies the list of versions. Package
artifact hashes and multi-platform locks are not yet supported by that
manager. Use a local build or replay for managed Python. The generated
hosted production and reproduction workflows stop when they encounter
`build.python` because they do not provision a Python environment or
stage its packages for offline installation.

## Archive version checks

Before a production build publishes, projr shows the last completed
version in the checkout, the proposed build version, and the version
recorded by each selected archive. A new or empty archive passes. For an
existing archive the proposed version must be newer than its last
successful upload. By default the checkout must also be at least as
recent as that upload.

The local base comes from the latest completed build record. For an
older checkout without a recorded build, projr can use its stable
project version. A development version alone does not establish a
completed build.

The archive records its completed project version after all selected
directories have uploaded. If a populated archive has missing or
unreadable version information, the build stops so you can inspect it
before publishing.

For example, suppose your checkout last built `0.1.0` and the archive
already contains `0.2.0`. The default rule stops even if you request a
major build to `1.0.0`. Choose `rule: target` when you intend to publish
that version from the older checkout. Both rules stop a proposed build
of `0.2.0`, since the archive already has that version.

By default projr checks the destinations this build is scheduled to
publish to, including those requested with `archive_github` or
`archive_local`. To check specific archives on every production build,
list their configured titles. This also checks registered archives that
the build only reads.

``` yaml
build:
  restrictions:
    not_behind_remote: [reports, backup]
    rule: target
```

If the same title appears under both `remotes.github` and
`remotes.local`, write it as `<type>:<title>`, for example
`not_behind_remote: [github:reports]`. Set `not_behind_remote: false` to
skip archive checks. Git upstream checks have their own `not_behind_git`
setting. Development builds skip both checks.

## Hashing and history

``` yaml
settings:
  hashing:
    approach: cpp
    cores: 1
    algorithm: blake3
```

`cpp` streams files through the native implementation. `legacy` uses the
historical R hashing method. Both produce the same file hashes and use
the same directory histories. `cores` is a positive integer. Increase it
to hash several files at once: on C++ threads with `cpp`, or in R worker
processes with `legacy`. The default uses a single worker. `algorithm`
is `blake3` (the default) or `sha256`. New hashes are stored as
`<algorithm>:<hex>`; bare MD5 hashes recorded by earlier versions of
projr stay readable and verifiable.

Each production build records its selected inputs before rendering and
its outputs afterward. Each directory has its own history. For example,
a change in `output` adds a new file list for that directory while
`raw-data` can keep using its existing list. Development builds leave
these histories alone.

| Where to look | Where the history for `raw-data` lives |
|----|----|
| Project checkout | `.projr/manifests/raw-data/` |
| Local archive | `manifests/raw-data/` inside the archive folder |
| GitHub Release | The `raw-data/` directory of `manifest.zip`, inside the `projr.zip` asset |

Open `versions.csv` in any of those directories to find a build’s
version, the earliest version that recorded identical contents there,
and the snapshot identifier. The matching `files-<snapshot>.csv` lists
relative filenames and their hashes. A directory that returns to an
earlier state reuses the same list. projr can also read a legacy root
`manifest.csv` and imports its history on the next production build.

Run
[`projr_manifest_changes()`](https://satvilab.github.io/projr/reference/projr_manifest_query.md)
in the checkout to compare two builds, or
[`projr_manifest_file_history()`](https://satvilab.github.io/projr/reference/projr_manifest_file_query.md)
to see when an individual file changed. An archive records the builds it
received, so its first copy of a file list can have a different version.
For a worked example with a published archive, see [restoring an earlier
build](https://satvilab.github.io/projr/articles/restore-artifacts.html#when-builds-share-the-same-inputs).

## Saving artifacts

Use `remotes` to give an archive a name and record where it lives. Use
`build.dest` to select which archives a production build writes to. This
example keeps a complete local archive called `shared` and sends just
the figures to a GitHub repository. The project declares
`output-figures` under `directories`.

``` yaml
remotes:
  local:
    shared:
      path: ../team-archives/study
  github:
    reports:
      repo: research-team/study-results
      tag: "figures-@branch"
      structure: archive
      send:
        cue: if-change
        inspect: manifest
        strategy: sync-diff
build:
  dest:
    shared:
    reports:
      content: [output-figures]
```

`build.dest` takes one of three forms.

| `build.dest` | What a production build sends |
|----|----|
| `dest: shared` | All declared raw, output and docs labels to one archive. Cache is included only when explicitly selected. |
| `dest: [shared, reports]` | All of those labels to each listed archive. |
| A mapping | Each key is an archive name or a setting. A setting (`content`, `cue`, `inspect` or `strategy`) applies to every listed archive. Settings under an archive’s name apply to that archive only. |

A per-archive setting takes precedence over a setting for the whole of
`build.dest`, which takes precedence over `remotes.<type>.<title>.send`.
An archive left out of `build.dest` receives nothing, but its saved
files remain available to readers. Readers can ask for any label
actually saved for a build, even after its publishing selection changes.
A profile’s `build.dest` replaces the default selection, so `dest: []`
in a profile turns uploads off.

A remote can also record what it already holds with
`remotes.<type>.<title>.content`, for example
`content: [raw-data, docs]`. This alone does not send anything: only
remotes listed under `build.dest` receive files. When `build.dest` lists
the remote without `content`, a build sends the declared labels;
`content` in `build.dest` takes precedence. When
[`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md)
looks for a remote that supplies a label, it trusts a remote’s declared
`content` instead of checking the remote, and checks only the remotes
that declare nothing. `content: []` says the remote holds no labels.

In a `content` list, use quoted patterns such as
`content: ["output-*", docs]`. `*` matches any number of characters and
`?` matches one. For publishing, patterns match declared directory
labels, including cache labels when the pattern matches them. To publish
generated code or a source package, name `code` or `package` explicitly.
Each pattern must match at least one label.

Name an archive by its title when no other type uses that title, or as
`<type>:<title>`, for example `github:reports`. The words `content`,
`cue`, `inspect`, `strategy`, `conflict` and `version` cannot be archive
titles.

For GitHub, `repo` defaults to the repository that produced the build.
The name under `remotes.github` supplies the release tag and title
unless `tag` supplies a different name. For example, `reports: {}` under
`remotes.github` registers a release named `reports` in the producer’s
repository. `repo: research-team/study-results` sends the files to a
separate repository. A release such as `figures-main` can hold files
from several project versions. Set `GITHUB_API_URL` in the calling
environment to select a GitHub Enterprise HTTPS endpoint. GitHub reads
follow HTTPS redirects and drop credentials when the host or port
changes. GitHub writes use the original endpoint.

| Field under `remotes.<type>.<title>` | Values and effect |
|----|----|
| `path` | Local archive path, relative to the project root or absolute. |
| `repo` | GitHub repository in `owner/repo` form. Defaults to the repository where the analysis is built. |
| `structure` | `archive` (default) stores versioned payloads. `latest` keeps the current payload for each label. `cas` stores immutable BLAKE3 objects and a tree snapshot for each completed build. |
| `manifest-style`, `manifest` (CAS) | `tree` selects the projcli tree-v1 format. `manifest: remote` (also `auto`, the default) keeps full recovery metadata with the objects. A local CAS also accepts `project` and `both`. |
| `content` | Labels the remote already holds. Does not select the remote for sending, but supplies what is sent when `build.dest` lists the remote without `content`. [`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md) and [`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md) use it to choose a remote without checking it. `[]` means the remote holds nothing. |
| `path-append-label` | Defaults to true. On a local destination, false lays out artifacts without the label subdirectory. A dedicated path per label avoids overlapping payloads. |
| `tag` | GitHub release name, used for both the Git tag and the displayed release title. Defaults to the registered name. A literal `archive` shares one release across versions. |
| `branch` | Optional GitHub target branch for a new tag. The branch must exist in the destination repository. `@branch` selects the checkout’s named branch. Reusing a release preserves its tag target. |
| `prefix` | For `remotes.github`: optional start of every asset name (`<prefix>-output-v1.2.3.zip`), so several projects can share one release. Letters, digits, `.`, `_` and `-`. Not for CAS. |
| `token` | For `remotes.github`: optional name of the token this remote uses, never the token itself. projr uses `GITHUB_PAT_<NAME>`, else git’s credential store entry for `https://<name>@github.com`, else the usual GitHub token. [`projr_init_github()`](https://satvilab.github.io/projr/reference/projr_init.md) stores missing tokens. |
| `send.cue` | `if-change` (default) or `always`. |
| `send.inspect` | `manifest` (default) compares recorded hashes, `file` inspects the files themselves, and `none` treats the destination as empty for comparison. |
| `send.split` | GitHub and Zenodo. Caps each label’s parts by `max-size` and `max-files`. Oversized files are split into binary chunks and restored automatically. A directory-label key overrides the settings for that label (`false` turns it off). Off by default. See [`vignette("send-to-remotes")`](https://satvilab.github.io/projr/articles/send-to-remotes.md). |
| `send.strategy` | `sync-diff` sends changes and removes obsolete files. `sync-purge` replaces the remote contents, `upload-all` sends every local file, and `upload-missing` sends only absent names. Defaults to `sync-diff`, or `upload-all` with `inspect: none`. |
| `bucket`, `prefix`, `endpoint`, `region`, `aws-profile`, `path-style` | For `remotes.s3` (S3-compatible storage, including Hugging Face Storage Buckets): the bucket (required), key prefix, service URL, region, AWS credentials profile and path-style addressing. See [`vignette("send-to-remotes")`](https://satvilab.github.io/projr/articles/send-to-remotes.md). |
| `repo`, `repo-type`, `revision`, `prefix`, `token` | For `remotes.hf` (Hugging Face Hub repositories and buckets): the `namespace/name` repository or bucket (required), `dataset` (default), `model` or `bucket`, the repository branch (default `main`, omit for buckets), the path prefix, and the name of the token to use (`HF_TOKEN_<NAME>`, else the stored token of that name, else `HF_TOKEN` or the active login; never the token itself). [`projr_init_hf()`](https://satvilab.github.io/projr/reference/projr_init_hf.md) sets these up. Runs `huggingface_hub` through an existing Python with it installed, else through uv. Repository publications are bookend commits around `<prefix>/.projr/publish.json`; a leftover `publish.json` marks an unfinished publication. See [`vignette("send-to-remotes")`](https://satvilab.github.io/projr/articles/send-to-remotes.md). |
| `concept`, `draft`, `prefix` | For `remotes.zenodo` selected in `build.dest`: the concept whose new-version draft receives builds, or an unpublished deposition, and the start of every file name (default: the project’s GitHub owner-repo). projr never publishes. See [`vignette("send-to-remotes")`](https://satvilab.github.io/projr/articles/send-to-remotes.md). |

For a one-off production archive, pass labels to `archive_local` or
`archive_github`. `TRUE` chooses the available archive labels.
`always_archive` controls whether those one-off archives are sent even
when unchanged. The first one-off archive also registers
`remotes.github.archive: {}` or
`remotes.local.archive: {path: _archive}` in `_projr.yml`, so projr
knows where the files went. It does not add the archive to `build.dest`.

### Installing a package from a production build

Use
[`projr_use_data()`](https://satvilab.github.io/projr/reference/projr_use_data.md)
in your build scripts to include generated datasets in the package.
Enable version tags in `_projr.yml` for a project that pushes its builds
to GitHub.

``` yaml
build:
  git:
    tag: true
```

With commits and pushing enabled, projr resolves one lightweight Git tag
per production build and pushes it to the branch’s upstream remote in
the same Git transaction as the production commit. With `tag: true`,
`main` uses `@version` (such as `v1.2.3`) and other branches use
`@version-@branch` with projr’s branch encoding (for example,
`v1.2.3-feature_2ffoo` on `feature/foo`, distinct from
`v1.2.3-feature-foo` on `feature-foo`). Supply a template string such as
`tag: "@version-@branch"` to always include the branch suffix, including
on `main`. `VERSION`, `DESCRIPTION`, and `@version` keep the project
version. The tag identifies the commit containing the released
`DESCRIPTION` and any tracked package data. It requires the Git
executable and a remote that supports atomic pushes. A conflicting tag
on another commit causes the push to fail before archive uploads.
Development builds skip tagging.

``` r

remotes::install_github("owner/repo@v1.2.3")
```

To also create a GitHub Release, select `code` or `package` explicitly
on a GitHub destination in the repository receiving the Git push. Use
`tag: "@git-tag"` to match the build’s resolved Git tag across branches
(or `tag: "@version"` on `main` or when `build.git.tag` is omitted or
`false`). Add any directory labels you want on the same release.

``` yaml
build:
  git:
    tag: true
  dest:
    release:
      content: [code, package, docs]
remotes:
  github:
    release:
      tag: "@git-tag"
```

Use `remotes.content: [code, package]` to share a content default across
selected remotes. Entries under `build.dest` and content declared for an
individual remote take precedence. `build.dest` still selects which
remotes receive the build.

In this example `docs` is a declared directory. `code`, `package` and
`cache` are all opt-in. For `code` and `package`, projr pushes the
version tag as part of the build and creates the release using a GitHub
token with write access. GitHub supplies the repository ZIP and tarball
from that tag. `package` adds a separate `R CMD build` source tarball
from the tagged commit. It can be installed from the downloaded file
with `install.packages(file, repos = NULL, type = "source")`.
`install_github()` continues to install the package from the Git ref. An
existing ordinary GitHub archive can also attach a versioned package
tarball under its stable release tag. Select the same `package` content
on a local, S3, Hugging Face or Zenodo destination to publish this
tarball under the `package` label. Select `code` on those destinations
to publish a tarball of the build commit under the `code` label. A
GitHub CAS destination archives these files under their content labels
inside the CAS store, using the store’s stable release tag.

### Naming a destination for a branch or build

Directory paths, local destination names and paths, and GitHub release
names can contain the following placeholders.

| Placeholder | Example |
|----|----|
| `@version` | `archive-@version` becomes `archive-v1.2.3` for build 1.2.3. |
| `@branch` | `archive-@branch` on `feature/foo` becomes `archive-feature_2ffoo`. A detached checkout uses `__detached-` followed by the full commit SHA. |
| `@git-tag` | Resolves to the build’s Git tag (`v1.2.3` on `main` and `v1.2.3-feature_2ffoo` on `feature/foo` with `build.git.tag: true`, or the expanded `build.git.tag` template; `@version` when `build.git.tag` is omitted or `false`). |
| `@uuid` | A fresh UUIDv4 for each build, shared by that build’s scripts, renderers, paths and release operations. |

The build supplies the values for these placeholders. For example,
`figures-@branch` uses the branch of the analysis being built even when
the release is hosted in a separate repository. The optional `branch`
setting selects the commit for a new GitHub tag in that destination
repository.

Quote a YAML string that begins with `@`. A placeholder ends at the end
of the string or before a hyphen, underscore, period, ordinary space or
path separator. For instance, `"@branch/@version"` expands both tokens,
and `archive-@branching` stays literal. Ignore rules cover the
configured path template across runs.

### Archive layout and restore

Local destinations keep per-label histories under `manifests/`. GitHub
Releases carry those histories in `manifest.zip`, inside the `projr.zip`
metadata asset, alongside the artifact ZIPs. In an archive structure, a
GitHub artifact is named, for example, `output-figures-v1.2.3.zip`. An
empty directory version can have an explicit empty marker. In a flat
local latest destination the names `manifests`, `manifest.csv`,
`VERSION`, `VERSION-history.csv`, `BUILD-history.csv` and `CHANGELOG.md`
at its root belong to projr.

For a GitHub destination using `latest`, the release’s `VERSION` also
records the GitHub asset ID for each published label. When a previous
build stopped after replacing a ZIP, the new ID tells the next build to
check its contents before trusting the manifest. A release written by an
older version of projr receives the same content check on its first
manifest-based sync.

To reproduce a checked-out build published to GitHub, run
[`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md)
in the checkout. It discovers the archive automatically and restores the
declared raw directory labels. It reads the checkout’s production
version, or the most recent completed build record when on the follow-up
development commit. Supply `version = "1.2.3"` for a specific build or
`destination = "github:reports"` for the release registered as `reports`
under `remotes.github`. projr verifies every selected directory’s paths
and hashes before installing any downloads. Local changes and extra
files stop the restore unless you explicitly allow replacement with
`clear = TRUE`.

Run
[`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md)
to fetch the raw labels from their latest builds on the remotes
registered under `remotes`. Supply `label` to fetch other directories
and `remote` (a title, or `<type>:<title>`) to choose the remote.
Without `remote`, projr uses `build.source`, or else the single
registered archive that published each label. `project`, `url` and
`zenodo` remotes are used only when `build.source` or `remote` names
them. `conflict = "remote"` replaces local changes, including when the
archive records an empty version.

If a destination contained `@uuid`, find its concrete path or release
tag in `projr_buildlog(version = "1.2.3")$destinations`.

``` r

projr::projr_source(label = "output-delivery", remote = "local:shared")
```

`projr_restore_repo("owner/repo")` clones a repository and fetches its
directories with
[`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md).
Use `projr_restore_repo_wd("owner/repo")` to clone into the current
directory. Both accept `label`, `remote`, and `version`.

## Fetching raw inputs

Use `build.source` to fetch raw inputs from registered remotes before a
build runs. It takes the same three forms as `build.dest`. By default
each listed remote supplies every declared raw label. This example takes
the latest survey files from a colleague’s GitHub release and pins the
codebook to their build 0.6.3 in a local archive.

``` yaml
remotes:
  github:
    survey-team:
      repo: example/survey
      tag: archive
      get:
        cue: if-change
  local:
    shared:
      path: ../team-archives/survey

directories:
  raw-survey:
    path: _raw_data/survey
  raw-codebook:
    path: _raw_data/codebook

build:
  source:
    survey-team:
      content: [raw-survey]
    local:shared:
      content: [raw-codebook]
      version: "0.6.3"
```

Set defaults under `remotes.<type>.<title>.get`. A setting under
`build.source` applies to every listed remote, and a setting under a
remote’s name applies to that remote only.

| `get` setting | Values and effect |
|----|----|
| `version` | `latest` (default), `x` for the latest build within major version `x`, `x.y` for the latest within that minor version, or an exact `x.y.z`. |
| `cue` | `if-empty` (default in builds) skips populated folders and fills only missing file group members. `if-change` fetches when the remote’s snapshot differs. `always` fetches every time. `never` skips the remote. |
| `inspect` | `manifest` (default) trusts the remote’s recorded hashes. `file` downloads and hashes the files. `none` skips the comparison. |
| `strategy` | `sync-diff` (default) and `sync-purge` mirror whole labels. File filters protect paths outside the selection. `download-all` never deletes. `download-missing` never overwrites. |
| `conflict` | `error` (default) stops the build. `local` keeps local edits and `remote` replaces them. |

For a development build, `projr_build_dev(fetch = FALSE)` skips looking
up and copying remote files. Use `fetch = "if-empty"`, `"if-change"` or
`"always"` to change the cue for every copy source for one run. Pins,
file selections and conflict rules still apply. Omit `fetch` or use
`TRUE` to keep the active profile’s settings, including `cue: never`.
The override leaves direct mappings alone. Scripts and hooks can still
download files.

Before any hook or script runs, the build plans every fetch, downloading
only into a temporary staging folder. It stops on a conflict before
changing any files, then installs the verified files before hashing raw
inputs. A complete, unchanged selection at an exact pin needs no network
access.

Temporary downloads and rollback backups use private `.projr-source-*`
directories under `.projr/staging/` in the checkout or its `projr: true`
cache, outside the version folders. If staging there is unavailable or
on a different filesystem, projr uses a location near the target. A
later transfer there can reclaim interrupted downloads when the checkout
and directory still match and the download lock is free. It leaves older
unmarked directories and rollback backups alone. If a file changes
during a failed install, check the warning for the saved original before
retrying.

For a group containing `a.csv` and `b.csv`, `if-empty` keeps an edited
`a.csv` and fetches a missing `b.csv`. With `if-empty` or `never`, a
build warns and continues if the last fetch of a retained input used
another source or a version outside the configured pin. The check uses
local records only. Manual inputs without history need no confirmation.
A local edit alone does not trigger this warning.

A conflict is a local file edited since the last fetch that the fetch
would overwrite or delete. Fetch records are kept in the Git-ignored
`.projr/source/<label>.json` and stay on that machine. Profile-specific
and templated raw paths keep a record for each label and resolved path
under `.projr/source/versioned/`, so a failed build leaves the previous
version and its fetch record usable. A fresh clone has no record, so
local files that differ from the remote count as conflicts until
resolved. A `LICENSE` that projr writes into a licensed raw folder is
not a local change. In `projr_buildlog()$raw_sources`, compare
`configured_remote` and `requested_version` with the last recorded
`remote` and `version`. Check `fetched`, `skip_reason` and `mismatch` to
see what happened. For a partial group fetch, `written` and `reused`
distinguish the files installed from those retained, and `file_sources`
lists known origins. The build manifest records the hashes of the actual
inputs used.

To store a label under a different name, map ours to theirs in
`content`, under `build.source` or `remotes.<type>.<title>.get`. A
mapping replaces a lower one whole. In a `content` list, a pattern such
as `"raw-survey-*"` selects matching local raw labels with the same
names on the remote. Use exact names on both sides of a mapping.

#### Selecting files within a remote label

A `content` entry can also take only some of the remote label’s files.
Give it a mapping with `from` (the remote’s label; default: ours),
`root` (a folder inside it) and `files` (patterns relative to `root`):

``` yaml
build:
  source:
    preprocessed:
      content:
        raw-preprocessed:
          from: output-processed-data
          root: raw-data-processed
          files: ["**/*.fcs", "!**/qc/**"]
```

- Only files under `root` are fetched, and `root` is removed from their
  paths: `raw-data-processed/batch1/a.fcs` becomes
  `_raw_data/preprocessed/batch1/a.fcs`. Paths below `root` are kept, so
  files are never moved next to each other. `root` can be several
  folders deep.
- In `files`, `*` and `?` match within one folder, `**` matches any
  number of folders (`**/` also matches none), and names starting with
  `.` match. Matching is case-sensitive. A pattern starting with `!`
  excludes, and later patterns override earlier ones. Each including
  pattern must match a file, and `root` must exist, or the fetch stops
  before changing anything.
- Changing `from`, `root`, `files` or the receiving file group changes
  the requested selection, even at the same version. Projr matches
  patterns against recorded source paths after removing `root`. To
  discover missing matches it needs a remote listing unless a verified
  listing for that exact source and version covers the selection. Cached
  objects must also verify before installation. `never` skips both
  discovery and transfer.
- Narrowing the selection leaves excluded files on disk, including with
  `sync-diff` or `sync-purge`. A configured filter on a file group also
  limits which members that group hashes and publishes. Earlier builds
  retain their recorded membership.
- In a licensed folder, projr’s own `LICENSE` is kept and a `LICENSE` at
  the top of the selection is not installed.
- Local, S3, Hugging Face and `project` sources transfer only the
  selected files; GitHub and Zenodo archives are downloaded whole and
  only the selected entries are extracted. For `url` and `zenodo`
  remotes, `root` and `files` apply to the downloaded (and extracted)
  files.
- The fetch record and **Raw-input sources** store the selection, so
  [`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md)
  re-applies it.

A list can mix plain labels, patterns and mappings:

``` yaml
content:
  - raw-survey-*
  - raw-cd4: {from: output, root: cd4}
  - raw-cd8: {from: output, root: cd8}
```

As for other `content` values, a mapping in `build.source` replaces one
in `get` whole, including its selections. For one call, pass `from`,
`root` and `files` to
[`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md)
with a single label; they replace the configured entry for that call.

### Inputs from another projr project

A `project` remote reads another projr project’s outputs. Give exactly
one of `path`, a local checkout relative to this project, or `repo`
(`owner/repo[@branch]`). It is read-only, so it cannot appear in
`build.dest`.

``` yaml
remotes:
  project:
    analysis:
      path: ../AnalysisPrimary
      profile: storeacscytof
      stage: dev

build:
  source:
    analysis:
      content: {raw-data: output}
      cue: if-change
```

With `stage: output` (the default), projr reads the producer’s completed
production builds the way `projr_get_local(path = )` and
`projr_get_github(repo = )` do. It uses the configuration recorded in
the producer’s build log to find its archives, and verifies the files.

With `stage: dev` (local `path` only), projr reads the producer’s dev
build outputs from `projr_path_get(label)` inside the producer. This
uses the producer’s checkout, branch and staging cache. This lets a
chain of projects run end to end without committing anything. `version`
must be `latest`. In the default `mode: copy`, projr computes a snapshot
ID from the copied files and records it with the producer’s version. The
caller is responsible for running the consumer after a successful
producer build.

`profile` (one profile or a list) selects the producer’s configuration
while projr reads it, and requires `path`. Without it, the producer’s
default configuration applies, whatever `PROJR_PROFILE` this build uses.
Production builds also record the producer’s label under **Raw-input
sources**.

#### Reading development outputs in place

If a development report only reads its inputs, set `mode: direct` on the
source and map whole directories. To opt in through a report profile,
set that profile’s `build.source` with all the sources the report needs.
This example configures the local `stage: dev` remote `analysis` above
in `_projr-direct.yml`.

``` yaml
build:
  source:
    project:analysis:
      mode: direct
      content: {raw-data: output}
```

Run the report with `projr_build_dev(profile = "direct")`. For a project
remote, projr resolves the directories at startup using the producer’s
profile. Calls to
[`projr_path_get()`](https://satvilab.github.io/projr/reference/projr_path_get.md)
and
[`projr_path_get_dir()`](https://satvilab.github.io/projr/reference/projr_path_get_dir.md)
use those same paths for the whole report build, including in renderer
sessions. A new build or retry resolves the paths again. `cue: never`
disables the source. With any other cue, projr resolves the producer
paths even if the report has local inputs.

For a `local` remote with `structure: archive`, use `version` to select
the completed build. Projr can bind a directory from an earlier
publication if the requested build reused its payload. Keep that
directory available until the report finishes. This example pins the
`tables` archive at `1.2.3`.

``` yaml
remotes:
  local:
    tables:
      path: ../tables-archive
      structure: archive
build:
  source:
    local:tables:
      mode: direct
      version: 1.2.3
      content: {raw-data: output}
```

For `structure: latest`, leave `path-append-label` enabled so each label
has its own directory. Use `version: latest` to resolve the most recent
completed publication. Schedule any further publication to a `latest`
archive after the report finishes.

Since 0.23.3, the build rechecks each local archive after resolving all
direct inputs. If a publication changed an archive’s generation during
resolution, the build stops before running hooks or scripts.

Start the report after the producer succeeds, for example through a
Slurm `afterok` dependency or
[`projr_comp_run()`](https://satvilab.github.io/projr/reference/projr_comp_clone.md).
Keep the producer files stable until the report finishes, and use the
shared inputs only for reading. Direct mode uses the files in place and
skips input licence generation. For local `archive` and `latest`
remotes, the default `inspect: manifest` checks the payload’s file names
against the recorded manifest. Set `inspect: file` to also hash the
files in place and compare them against the manifest. The build reports
missing input directories and required report directories that cannot be
written before running scripts.

Use `mode: copy` for production builds. If the same report has
development and production builds, select the direct profile only in
development. Use a copy profile for standalone
[`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md)
fetches as well.

### Inputs from a URL or Zenodo

`url` and `zenodo` remotes download files into a raw directory. Like
`project`, they are read-only.

``` yaml
remotes:
  url:
    codebook:
      url: https://example.org/data/codebook.csv
      sha256: 3f2a...        # optional; verifies the download
  zenodo:
    cytof:
      record: 1234567        # an exact version; or concept: <id> for the latest
      files: ["*.fcs", fcs.zip] # optional subset
      extract: true          # unzip ZIP files into the directory
      token: lab             # requires ZENODO_TOKEN_LAB when specified

build:
  source:
    cytof:
      content: [raw-fcs]
      cue: if-change
```

`url` also takes `path`, the file name inside the directory (by default
the URL’s last component). `version` must be `latest`. Downloads land in
staging and are checked against the `sha256` pin or Zenodo’s checksum,
then planned and installed like any other source. Zenodo `files` accepts
exact names and patterns with `*` or `?`. Each entry must match at least
one file, and overlapping entries select each file once. projr records
the Zenodo record ID, or the URL’s `sha256`, as the version. When that
version and file selection are already installed and the local files
still match the record, `if-change` skips the file download. Resolving a
Zenodo record or concept still reads its metadata. An unpinned URL is
downloaded again on each `if-change` check. These remotes keep no
history, so only what the URL or record serves now is available.

Use `draft: <id>` to read files from an unpublished Zenodo deposition.
Set `ZENODO_TOKEN`, or set `token: lab` and provide `ZENODO_TOKEN_LAB`,
with access to the deposition. projr checks each selected file against
the MD5 supplied by Zenodo. The build log records the draft as
`draft:<id>` along with the verified file snapshot. With
`cue: if-change`, projr checks the files again even when the ID is
unchanged. Restore can use that draft only while its files still match
the original build’s manifest.

Zenodo API and file URLs must use HTTPS. projr sends the Zenodo token
only to the configured API host and port. For a published record, projr
downloads files hosted elsewhere anonymously. Authenticated reads follow
HTTPS redirects and drop credentials when the host or port changes.
Draft download links must be under the configured API path, and draft
requests may only redirect within the configured API origin.

The tracked build log omits URL credentials, query strings and fragments
from URL remotes. Restore retrieves archived inputs using the recorded
version and snapshot. Keep expiring or credential-bearing source URLs in
the local configuration when a new build needs them.

Use
[`projr_yml_remote_add_url()`](https://satvilab.github.io/projr/reference/projr_yml_remote_add_url.md),
[`projr_yml_remote_add_zenodo()`](https://satvilab.github.io/projr/reference/projr_yml_remote_add_url.md)
and
[`projr_yml_remote_add_project()`](https://satvilab.github.io/projr/reference/projr_yml_remote_add_url.md)
to register these sources. Select a remote with
[`projr_yml_source_add()`](https://satvilab.github.io/projr/reference/projr_yml_select_remote.md).
For a project remote, `profile` selects the configuration file to edit
and `producer_profile` selects the producer’s profile. This example maps
the producer’s `output` to the consumer’s `raw-data`.

``` r

projr_yml_remote_add_project("analysis", path = "../analysis", stage = "dev")
projr_yml_source_add("analysis", content = c("raw-data" = "output"))
```

### Building several projects in order

A compendium’s `_projr.yml` can list its repositories under `comp.repos`
(repos.list lines, used as written) and the projects to build, in order,
under `comp.projects`:

``` yaml
comp:
  repos:
    - SATVILab/AnalysisPrimary@primary AnalysisPrimary
    - SATVILab/ReportPrimary ReportPrimary
  projects:
    - project: AnalysisPrimary
      profile: storeacscytof
      build: dev
    - ReportPrimary
```

[`projr_comp_clone()`](https://satvilab.github.io/projr/reference/projr_comp_clone.md)
clones them with the `repos` tool.
[`projr_comp_run()`](https://satvilab.github.io/projr/reference/projr_comp_clone.md)
builds each project in a fresh R session started in its directory. Since
0.23.3 it loads that checkout’s own `.Rprofile`, so the project’s
startup settings apply, including renv activation. Install projr in the
library that startup selects. `build` is `dev` (the default), `patch`,
`minor` or `major`, and `profile` selects that project’s projr profiles.
The run stops at the first failure and names the completed projects and
those still to run. A compendium profile can replace `comp.projects`, so
`projr_comp_run(profile = "report-only")` can run a shorter chain. Each
project takes its inputs from its own `build.source`, for example a
`project` remote with `stage: dev`.

Use `projr_init_compendium(repos = ..., projects = ...)` to create or
update these lists. Supply `profile` to edit a named profile. Use
[`projr_init_workspace()`](https://satvilab.github.io/projr/reference/projr_init_workspace.md)
to open the compendium and its repositories as a VS Code multi-root
workspace. An explicit `profile` produces a separate workspace file.
Explicit folders can be used without the `repos` command.

For a manual GitHub Actions build, use `projr_init_gha(badge = TRUE)`.
The generated workflow restores each checkout’s dependencies and runs
development builds. `projr_comp_run(build = "dev", restore = TRUE)`
applies the same override locally. With `restore = TRUE`, the child
loads the calling session’s copy of projr to restore dependencies. The
project’s library order applies during restoration and newly restored
libraries take precedence for the analysis. If the project’s startup
already loaded a different copy of projr, remove that startup call
before restoring. The badge is added to README.Rmd when available.

### Production builds in GitHub Actions

``` r

projr_init_gha("production")
```

Commit the workflow and dispatch **Projr production** from the
repository’s default branch. Choose a patch, minor or major bump and
optionally enter comma-separated projr profiles. The job checks out the
default branch with full history, restores dependencies from the
selected renv lockfile or DESCRIPTION, and passes the checkout root
explicitly to the unattended build. Set `r_version` to choose the
runner’s R version and `projr_ref` to choose the projr version to
install. Use a release tag or commit SHA for repeatable setup.

The workflow serializes production builds and uses the Actions bot
identity. Configure `build.git` and `build.dest` as for a local
production build. Provide raw inputs in the fresh checkout through
`build.source` or a provisioning step before the build. The generated
workflow sets `PROJR_AUTO_INSTALL=false`. Add any packages, system
libraries, or external tools required by your archive backends to the
runner setup. The job’s `GITHUB_TOKEN` allows it to push and publish in
the workflow repository when repository and branch rules permit. For an
archive in a different GitHub repository, set the remote’s `token` to a
credential name such as `archive` and map an Actions secret such as
`PROJR_GITHUB_PAT_ARCHIVE` to `GITHUB_PAT_ARCHIVE` in the production
step. GitHub reserves the `GITHUB_` prefix for its own secrets. See
[GitHub’s Actions secret naming
rules](https://docs.github.com/en/actions/reference/security/secrets#naming-your-secrets).

The generated step includes example mappings for `HF_TOKEN_ARCHIVE`,
`ZENODO_TOKEN_ARCHIVE`, `AWS_ACCESS_KEY_ID`, `AWS_SECRET_ACCESS_KEY` and
`AWS_SESSION_TOKEN`. Enable the mappings your destinations need and
adjust named-token suffixes to match their configured names. Keep
credential values in Actions secrets and use only credential names in
`_projr.yml`.

If Git accepts the build commit but publication fails, retry from the
original publishing checkout with its verified files and
`.projr/pending-publications/`.

``` r

projr_publish_retry(project = "/path/to/publishing/checkout", version = "1.2.3")
```

The retry keeps the original version and sends the remaining
destinations. For local, GitHub and S3 destinations, it can recover an
interrupted write by using the original checkout’s verified rollback
journal and archive claim. Titles that publish to the same archive
finalize it together. Native Hugging Face buckets use the saved receipt
and any pending close plan to resume publication. A bucket’s publication
marker can block readers until the retry completes.

The generated GitHub-hosted job discards its checkout at teardown.
Losing that checkout can leave an archive claim or bucket marker without
the local state required to recover it. For retryable publication, use a
persistent self-hosted runner with a dedicated checkout on persistent
storage. Point the workflow job at that runner and keep the checkout,
verified outputs, and `.projr/pending-publications/` after failure. Run
the retry there on the publishing branch before a fresh checkout or
another build replaces its state. Keep that state private.

If a hosted runner has already disappeared, use the job log and accepted
Git commit to identify the build and inspect the destination before
dispatching another production build. An interruption before the journal
was created or the loss of required local state calls for operator
recovery.

### Isolated reproduction in GitHub Actions

``` r

projr_init_gha("reproduce")
```

Commit the workflow to a repository you control and dispatch **Projr
reproduction** there. Enter a public GitHub `owner/repo` or leave the
repository blank for the workflow repository. Set a branch, version,
commit or archive as needed. With neither version nor commit, the job
replays the latest completed build on the selected branch.

The hosted runner supplies a fresh VM. The workflow in your repository
sets the job’s read-only permissions. The target’s workflow files and
devcontainer configuration are treated as checkout files. Projr prepares
the comparison and fetches verified inputs before executing analysis
code. A read-only GitHub token can fetch the workflow repository and its
archive. Public third-party inputs and package sources are fetched
without credentials.

Within the VM, Bubblewrap supplies a separate filesystem view, process
namespace and network namespace for installation, project startup,
scripts, hooks and renderers. The replay receives the checkout, staged
input and package files, and runner tools. It has an empty home
directory, a restricted environment and runs in a network namespace
isolated from the host. The Linux fixture in
`tests/integration/gha-reproduce.R` exercises this boundary with
Bubblewrap for both renv and DESCRIPTION. Hosted results depend on the
runner supporting the same sandbox options. A renv lockfile pins
dependencies to package sources available through a public repository or
a checked-in renv cellar. Some renv versions also request metadata from
Git-hosted package sources during restore. Such locks can fail offline
even after the source archives have been downloaded. A DESCRIPTION alone
uses unpinned repository packages and staging resolves its version
constraints before replay. Record nonstandard dependencies from
`Remotes` or `Additional_repositories` in a lockfile. Supply system
libraries and tools in the runner setup, and match `r_version` to the
target analysis when needed.

The job prints the comparison by directory and uploads
`projr-comparison.json` with the directory and file statuses. A mismatch
fails the job and still uploads the comparison. The workflow uploads
only the comparison report. The report identifies the code, build and
metadata commits and records `replay_mode: cold` with an empty
`restored_cache` list. Use `projr_reproduce(cache = ...)` for a
cache-assisted replay.

### Devcontainer validation

Use `projr_init_devcontainer(r_version = "lockfile")` to create a
devcontainer for the R version in `renv.lock`. Use
`projr_init_gha("devcontainer")` to validate it in GitHub Actions, or
supply `publish = TRUE` to allow a manual run on the default branch to
publish its image to GHCR. The [SATVILab image
catalogue](https://github.com/SATVILab/devcontainers/releases/tag/r-catalogue-47066115559)
lists the available versions, digests and architectures.

`directories.<label>.source` and a `source` field under `remotes` are no
longer supported. Use `build.source` instead.

GitHub reads check the release for the current asset IDs and reuse
downloaded manifest and version archives. Builds keep these in the
session’s temporary directory. Standalone retrieval uses the user’s
projr cache. Replacing either asset gives it a new ID and triggers a
fresh download. Projr verifies downloaded input files against the
requested snapshot before installing them.

Run
[`projr_source()`](https://satvilab.github.io/projr/reference/projr_source.md)
to fetch outside a build or to resolve a conflict. Its arguments
(`label`, `remote`, `version`, `cue`, `strategy`, `inspect` and
`conflict`) override the configuration, and `cue` defaults to
`if-change`. In an interactive session, a conflict asks whether to keep
the local files, replace them or cancel. Otherwise `conflict` decides.
If two registered remotes publish the same label and `build.source` does
not choose one, name it with `remote`. `version = "current"` restores
this checkout’s recorded build, as
[`projr_restore()`](https://satvilab.github.io/projr/reference/projr_restore.md)
does. Use `cue = "never"` to skip the request before remote discovery.
`cue = "if-empty"` fills missing file group members and skips populated
directories.

For a file group,
`projr_source("files-raw", version = "current", files = "a.csv", conflict = "remote")`
replaces only `a.csv`. The patterns match recorded paths in the
checkout’s manifest. A current restore rejects directory filters,
`from`, `root`, `"download-all"` and `"download-missing"` before
installing files. Development project, URL and Zenodo sources accept
only `"latest"` for both configured and one-off fetches.

``` r

projr::projr_source(label = "raw-survey", conflict = "remote")
```
