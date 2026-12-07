# Scripts and Hooks

Scripts and hooks customize projr’s build process. Scripts control which
documents to render; hooks run custom R code before or after builds.

Both are configured in `_projr.yml` and have separate settings for
production builds
([`projr_build_patch()`](https://satvilab.github.io/projr/reference/projr_build.md),
etc.) and development builds
([`projr_build_dev()`](https://satvilab.github.io/projr/reference/projr_build_dev.md)).

## Build Scripts

Build scripts specify which documents to render and which R and Python
scripts to run.

### Configuration format

List the files you want to run in order under `build.scripts` or
`dev.scripts` in `_projr.yml`. Paths start at the project root.

``` yaml
build:
  scripts:
    - prepare.R
    - analysis.qmd
    - tables.R
    - report.qmd
    - summarize.R

dev:
  scripts:
    - quick-test.qmd
```

### Parallel script groups

Suppose your analysis fits two models and summarises each. Group their
scripts in `_projr.yml` and opt in to two workers on a machine with
enough memory.

``` yaml
settings:
  parallel: {enabled: true, workers: 2}
build:
  scripts:
    - prepare.R
    - parallel:
        - [fit-primary.R, summarise-primary.R]
        - [fit-sensitivity.py, summarise-sensitivity.R]
    - report.qmd
```

Each summary starts when its own fit succeeds and a worker is available.
The report waits for both summaries. With the default `enabled: false`
or with `workers: 1`, the primary fit and summary finish before the
sensitivity fit. A scalar branch is one script. A glob in a branch
expands in the usual order. The same syntax works in `dev.scripts` and
in a named pipeline’s `scripts`. For one development build you can also
pass
`scripts = list(list(parallel = c("fit-primary.R", "fit-sensitivity.py")))`.

Use separate branches for scripts or standalone `.Rmd`/`.qmd` documents
that can run independently. Concurrent workers run in fresh processes
from the checkout root, with the build’s environment, `args_engine`
options, and the selected R libraries or Python interpreter. Standalone
documents rendered in parallel collect their outputs and companion
assets into `docs` (or their routed documentation directory) just like
sequential renders. Documents in different branches of the same parallel
group cannot share a source file or intermediate stem (for example
`report.Rmd` and `report.qmd` in the same directory), whereas the same
basename in different subdirectories is allowed. Pass results between
scripts through files, load the packages each R script needs and set a
seed when a branch needs reproducible random numbers. Keep
Quarto/Bookdown project renders and hooks in their usual serial
positions; a Quarto or Bookdown project must be able to render on one
side of a parallel group.

Two branches can write different files in the same output directory. If
a branch requires exclusive use of a whole output or cache directory,
declare the directory label in a branch mapping, for example
`{scripts: [fit-primary.R, summarise-primary.R], writes: [output-primary]}`.
Projr checks declared directories for collisions before hooks run.
Choose distinct files for any further writes your scripts perform. A
failed script stops its successors. The parent ends its other workers
and their children before build recovery starts. Each script must wait
for any external job it launches. A detached job that discards its
inherited process environment can outlive its originating script and
escape process-tree cleanup.

### Priority

Production builds use this order:

1.  `build.scripts` in `_projr.yml`
2.  Automatic detection

Development builds use this order:

1.  `scripts` argument to
    [`projr_build_dev()`](https://satvilab.github.io/projr/reference/projr_build_dev.md)
2.  `dev.scripts` in `_projr.yml`
3.  `build.scripts` in `_projr.yml`
4.  Automatic detection

When `dev.scripts` is set, it completely replaces `build.scripts` for
dev builds. To include production scripts in dev builds, list them
explicitly under `dev.scripts`.

When a [named pipeline](#named-pipelines) is selected, its scripts
combine with these inline settings and with the `scripts` argument.

### Skip files

Add an `exclude:` item to skip a file or a group of files. For example,
this runs the R scripts in `analysis/` alphabetically, skips
`analysis/scratch.R`, and then renders `report.qmd`.

``` yaml
build:
  scripts:
    - analysis/*.R
    - report.qmd
    - exclude: analysis/scratch.R
```

Each `exclude:` item takes one path or pattern. It applies to the whole
list wherever you place it. If the list contains only exclusions, projr
starts with automatic discovery and skips the matches. The quoted YAML
entry `"!analysis/scratch.R"` also works. For a one-off selection in R,
use a string such as `"!analysis/scratch.R"`.

### Script directories

To name the folders that hold your code, declare a label starting with
`scripts` under `directories`. Then refer to its files as
`@<label>/<path>` in `build.scripts`, `dev.scripts`, hooks, pipeline
scripts and stage `scripts`, `hooks` and `files`. Quote these entries,
because YAML reserves a leading `@`.

``` yaml
directories:
  scripts:
    path: analysis/scripts
  scripts-eda:
    path: eda

build:
  scripts:
    - "@scripts/*.R"
    - exclude: "@scripts/scratch.R"
    - "@scripts-eda/02-eda.R"
  hooks:
    pre: "@scripts/setup.R"
```

Moving the folder then needs one change to its `path`. A reference to an
undeclared `scripts` label is an error. Script directories stay tracked
by Git and are excluded from R package builds by default.
[`projr_ignore_auto()`](https://satvilab.github.io/projr/reference/projr_ignore_auto.md)
ignores rendered outputs and intermediates beside their documents,
including documents the build does not run. Builds never hash, stage,
clear or archive these directories, and automatic script discovery does
not search them.

### Execution order

An inclusion that matches no files causes an error before the build
starts. Use `scripts = character()` in R or `scripts: []` in YAML to
skip rendering and scripts.

With an explicit selection, scripts run in the listed order. Each glob
expands alphabetically. A file matched by overlapping globs runs once.
Here and below, alphabetical order is byte order, so capital letters
sort before lower case (`B.R` before `a.R`) and the order is the same on
every machine. Listing an R or Python script or standalone document
twice runs it twice. Quarto and Bookdown projects can render each
project document only once, so projr reports an error if you explicitly
list one twice. When a Quarto or Bookdown project has selected project
documents, projr renders those documents together at the position of the
last one in the list. In the first example, `tables.R` appears between
two project documents, so it runs before the project renders. R and
Python scripts keep their positions around the project render. The
selected documents stay in the project’s YAML until outputs are
collected (including `post-output` hooks). projr then restores that
YAML, so the README, the build commit and archives hold your file.

![The example runs prepare.R, then tables.R, then renders analysis.qmd
and report.qmd together, then runs
summarize.R.](figures/project-script-order.svg)

The example runs prepare.R, then tables.R, then renders analysis.qmd and
report.qmd together, then runs summarize.R.

With automatic detection, a project renders using its existing YAML,
followed by top-level R (`.R`) and Python (`.py`) scripts in
alphabetical order. Without a project, top-level `.qmd`, `.Rmd`, `.R`,
and `.py` files run alphabetically. Automatic script discovery skips
configured hooks, names starting with `_` (including `__init__.py`), and
`renv_repos.R`. To keep a top-level Python module out of an automatic
build, start its name with `_`, exclude it, or list the scripts to run.

### Python scripts

projr runs each `.py` script or hook from the project root. With
`build.python` configured, it uses the interpreter from the project’s
`.venv`. Otherwise it tries `PROJR_PYTHON`, `settings.python.path`, then
the first working `python3` or `python`. If a build selects a Python
script or hook and projr finds no working Python, it stops before
running any hook or script. Python inherits the build’s environment
variables, such as `PROJR_BUILD_VERSION`. Its output appears in the
console as it runs. A non-zero exit status fails the build, and the
error shows the script name and its standard error. Set up the project
environment before building. See the project Python environments section
in
[`vignette("configuration")`](https://satvilab.github.io/projr/articles/configuration.md)
for a worked example.

``` yaml
build:
  scripts:
    - prepare.py
    - analysis.R
    - report.qmd
```

To change the regular selection, edit `build.scripts` or `dev.scripts`.
For a one-off development build, pass the selection to
[`projr_build_dev()`](https://satvilab.github.io/projr/reference/projr_build_dev.md).
The `projr_yml_hooks_add_*()` functions below configure pre- and
post-build R code.

### Example: separate dev and production scripts

``` yaml
# _projr.yml
build:
  scripts:
    - full-analysis.qmd
    - supplementary.qmd
    - appendix.qmd

dev:
  scripts:
    - quick-test.qmd
```

``` r

projr_build_dev()   # renders quick-test.qmd only
projr_build_patch() # renders all three documents
```

### Example: one-off builds

``` r

projr_build_dev(scripts = "exploratory-analysis.Rmd")
projr_build_dev(scripts = c("reports/*.Rmd", "!reports/draft.Rmd"))
```

## Build Hooks

Hooks run custom R or Python scripts at specific points in the build
process.

### Configuration format

Hooks are plain character vectors organized by stage. File paths are
relative to the project root. Four stage keys are available:

- `pre`: before the build, after raw inputs are fetched.
- `post-output`: after scripts and renders, while outputs are still in
  the build folder and before they are hashed. Use it for hooks that
  change outputs (compress figures, add files): their changes are
  recorded in the manifest, archived and checked by
  [`projr_reproduce()`](https://satvilab.github.io/projr/reference/projr_reproduce.md).
- `post`: after the build is complete, committed and published. Use it
  for notifications and other follow-up work. Changes to outputs here
  are not part of the build.
- `both`: runs in `pre` and `post`.

``` yaml
build:
  hooks:
    pre:
      - hooks/setup.R
      - hooks/download-data.R
    post-output:
      - hooks/compress-figures.R
    post:
      - hooks/notify.R
    both:
      - hooks/log-timestamp.R

dev:
  hooks:
    pre: hooks/dev-setup.R
```

`build.hooks` are ignored in dev builds. `dev.hooks` are ignored in
production builds. Unlike scripts, there is no fallback between them.

### Execution details

Hooks within a stage run in the order listed. R hooks and scripts share
the build’s R process, with a fresh evaluation environment for each
file. Options, loaded packages and objects placed in that process’s
global workspace can be used by later R steps in the same build. Each
Python hook runs in its own Python process. Use files to pass data
between processes.

Where hooks run in the build flow:

    Production build:
      1. Pre-build hooks
      2. Git commit (if configured)
      3. Version bump
      4. Clear output directories
      5. Render scripts
      6. Post-output hooks
      7. Hash outputs, Git commit (if configured)
      8. Distribute to remotes
      9. Post-build hooks

    Development build:
      1. Dev pre-build hooks
      2. Clear output directories
      3. Render scripts
      4. Dev post-output hooks
      5. Dev post-build hooks

What hooks see in a production build:

- `pre` and `post-output` hooks:
  [`projr_version_get()`](https://satvilab.github.io/projr/reference/projr_version_get.md)
  gives the pre-build version until the version bump, then the build
  version. `PROJR_BUILD_VERSION` always holds the version being built.
- `post` hooks: the build is complete, so
  [`projr_version_get()`](https://satvilab.github.io/projr/reference/projr_version_get.md)
  gives the completed build version (for example `0.0.2`), matching
  `PROJR_BUILD_VERSION`.

Like scripts, all hook files are validated before the build starts. A
missing hook file causes an immediate error. A failing `pre` or
`post-output` hook fails the build and restores the project. A failing
`post` hook does not undo the completed build: projr records the build
as successful, then reports the hook’s error.
[`projr_reproduce()`](https://satvilab.github.io/projr/reference/projr_reproduce.md)
runs `pre` and `post-output` hooks but not `post` hooks.

### Managing hooks with R

``` r

projr_yml_hooks_add(path = "hooks/setup.R", stage = "pre")
projr_yml_hooks_add_pre("hooks/check-auth.R")
projr_yml_hooks_add_post("hooks/notify.R")
projr_yml_hooks_add("hooks/compress-figures.R", stage = "post-output")

# Append instead of overwriting
projr_yml_hooks_add("hooks/extra.R", stage = "pre", overwrite = FALSE)

# Remove all hooks
projr_yml_hooks_rm_all()
```

### Example: data preparation hook

``` r

# hooks/prepare-data.R
data_url <- Sys.getenv("DATA_URL")
if (!nzchar(data_url)) stop("DATA_URL not set")

download.file(data_url, destfile = "_raw_data/data.csv")
data <- read.csv("_raw_data/data.csv")
stopifnot(nrow(data) > 0)
message("Data preparation complete")
```

``` yaml
build:
  hooks:
    pre: hooks/prepare-data.R
```

### Example: separate dev and production hooks

``` yaml
build:
  hooks:
    pre: hooks/prod-setup.R

dev:
  hooks:
    pre: hooks/dev-setup.R
```

``` r

# hooks/dev-setup.R
message("Setting up dev environment...")
Sys.setenv(PROJR_OUTPUT_LEVEL = "debug")
```

``` r

# hooks/prod-setup.R
message("Setting up production environment...")
source("hooks/check-auth.R")
source("hooks/prepare-data.R")
```

## Named pipelines

A pipeline names an ordered set of scripts and hooks. Define pipelines
under the top-level `pipelines` key, then select them with
`build.pipeline` for production builds and `dev.pipeline` for
development builds.

``` yaml
pipelines:
  primary:
    scripts:
      - prepare.R
      - analyse.R
      - report.qmd
    hooks:
      pre: hooks/check-inputs.R
      post: hooks/validate-results.R
  sensitivity:
    scripts: [sensitivity.R, sensitivity.qmd]

build:
  pipeline: primary

dev:
  pipeline: primary
```

A pipeline’s `scripts` accept the same entries as `build.scripts`:
paths, glob patterns, `- exclude:` items and quoted `"!path"`
exclusions. Its `hooks` accept `pre`, `post-output`, `post` and `both`.
Rendering, project handling and hook execution work as described above.
Pipeline names cannot contain `:` or `,`.

Development builds use `dev.pipeline`. Without it, they inherit the
scripts from `build.pipeline` and run `dev.hooks`. To run the pipeline
and stage hooks during development, select the pipeline with
`dev.pipeline` or the `pipeline` argument. Remote sources and
destinations, versioning, renv, Git and publication stay under `build`.

### Selecting several pipelines

`pipeline` takes one name or a list. Entries can be glob patterns.

``` yaml
pipelines:
  prepare:
    scripts: [prepare.R]
  model-linear:
    scripts: [model-linear.R]
  model-mixed:
    scripts: [model-mixed.R]
  report:
    scripts: [report.qmd]

build:
  pipeline: [prepare, model-*, report]
```

This runs `prepare.R`, `model-linear.R`, `model-mixed.R` and then
renders `report.qmd`. The entries run in the order given. A glob’s
matches run in their order under `pipelines`. A pipeline matched more
than once runs once, at its first position. Each phase’s hooks combine
in the same order, and a hook named more than once runs once, at its
first position. A name or glob that matches no pipeline stops the build
before any hook, script or file change.

### Switching pipelines for one build

Pass `pipeline` to
[`projr_build()`](https://satvilab.github.io/projr/reference/projr_build.md),
[`projr_build_patch()`](https://satvilab.github.io/projr/reference/projr_build.md),
[`projr_build_minor()`](https://satvilab.github.io/projr/reference/projr_build.md),
[`projr_build_major()`](https://satvilab.github.io/projr/reference/projr_build.md)
or
[`projr_build_dev()`](https://satvilab.github.io/projr/reference/projr_build_dev.md)
to replace the configured selection for that build. The argument also
accepts several names or globs.

``` r

projr_build_patch()                          # runs primary
projr_build_patch(pipeline = "sensitivity")  # runs the sensitivity analysis
projr_build_dev(pipeline = c("primary", "sensitivity"))
```

The console reports the selected pipelines and their scripts, and the
detailed log records their hooks. Read the names, scripts and hooks from
the latest production build with `projr_buildlog()$pipeline`.

### Adding inline scripts and hooks

`scripts` and `hooks` under `build` (or `dev`) combine with the selected
pipelines. Use them for work that should run whichever pipeline is
selected.

``` yaml
pipelines:
  analysis:
    scripts: [prepare.R, analyse.R]
    hooks:
      pre: hooks/check-data.R
      post: hooks/validate-results.R

build:
  scripts: initialise.R
  pipeline: analysis
  hooks:
    pre: hooks/check-build.R
    post: hooks/finish-build.R
```

A production build runs:

1.  Pre-build hooks: `hooks/check-data.R`, then `hooks/check-build.R`.
2.  Scripts: `initialise.R`, `prepare.R`, `analyse.R`.
3.  Post-build hooks: `hooks/validate-results.R`, then
    `hooks/finish-build.R`.

`scripts` appears before `pipeline`, so `initialise.R` runs first.
`hooks` appears after `pipeline`, so the inline hooks run after the
pipeline’s hooks in each phase. Moving `hooks` above `pipeline` would
run `hooks/check-build.R` before `hooks/check-data.R`, and
`hooks/finish-build.R` before `hooks/validate-results.R`. With several
pipelines, the inline entries go before or after the whole group.

A pre-build hook stays in the pre-build phase and a post-build hook
stays in the post-build phase, whatever the key order. A `both` hook
runs in each phase. A hook listed both inline and in a pipeline runs
once.

An explicit empty inline list, such as `scripts: []`, adds nothing and
leaves the pipelines’ scripts in place. Without a selected pipeline,
`scripts: []` still skips rendering and scripts.

Development builds keep their usual inline sources. They combine the
pipelines with `dev.scripts` (or `build.scripts` when `dev.scripts` is
absent) and with `dev.hooks`. They never use `build.hooks`. The
`scripts` argument of
[`projr_build_dev()`](https://satvilab.github.io/projr/reference/projr_build_dev.md)
takes the place of those inline scripts and combines with the pipelines
in the same position. Without a pipeline it replaces `dev.scripts` and
`build.scripts`, as before.

### Turning pipelines off

Set `pipeline: false` or `pipeline: []` to select no pipeline. In
`_projr-local.yml` or a profile, this overrides the `pipeline` set in a
lower-precedence file, because the higher file’s value replaces the
lower one whole. For one build, pass `pipeline = FALSE`. Inline scripts
and hooks, and the `scripts` argument, still run. To run a single script
during development:

``` r

projr_build_dev(scripts = "explore.R", pipeline = FALSE)
```

### How projr reads key order

YAML mappings are formally unordered. Reading key order here is a projr
convention, not a YAML guarantee, so keep `scripts`, `pipeline` and
`hooks` in the same mapping and in the order you want.

projr reads the order from the file with the highest precedence that
sets `pipeline`: `_projr-local.yml`, then the active profiles in order,
then `_projr.yml`. For a development build it looks for `dev.pipeline`
first, then `build.pipeline`. If that mapping does not contain the
inline key, the inline entries run first.

When only the `pipeline` argument selects pipelines and no file sets
`pipeline`, the pipelines’ entries run after the inline entries. When
the argument replaces a configured selection, the configured position
still applies.

A profile’s `pipelines.<name>.scripts` replaces the list from
`_projr.yml` rather than adding to it.

### Dependency-aware stages

If fitting a model takes an hour and rendering its report takes a
minute, give the fitted model its own directory. A change to the report
can then reuse the fit. In this example the project has a restored R
environment with a `renv.lock`, `fit.R` fits the model, and `report.qmd`
reads it.

``` yaml
directories:
  raw-data: {path: _raw_data}
  cache: {path: _tmp}
  cache-fit: {path: _fits}
  docs: {path: docs}
pipelines:
  primary:
    stages:
      fit:
        scripts: fit.R
        inputs: [raw-data]
        files: [R/model.R, parameters.yml]
        outputs: [cache-fit]
      report:
        scripts: report.qmd
        inputs: [cache-fit]
        outputs: [docs]
build:
  pipeline: primary
```

For a small example, put `predictors: [age, baseline]` in
`parameters.yml` and the columns `outcome`, `age` and `baseline` in
`_raw_data/observations.csv`. Define the model in `R/model.R`.

``` r

fit_model <- function(observations, parameters) {
  formula <- stats::reformulate(parameters$predictors, response = "outcome")
  stats::lm(formula, data = observations)
}
```

Load the model definition, read its inputs and save the result in
`fit.R`.

``` r

source("R/model.R")  # defines fit_model()
parameters <- yaml::read_yaml("parameters.yml")
observations <- read.csv(projr::projr_path_get("raw-data", "observations.csv", create = FALSE))
fit <- fit_model(observations, parameters)
saveRDS(fit, projr::projr_path_get("cache-fit", "fit.rds"))
```

In `report.qmd`, read the fit with
`readRDS(projr::projr_path_get("cache-fit", "fit.rds", create = FALSE))`.
Run
[`projr_build_dev()`](https://satvilab.github.io/projr/reference/projr_build_dev.md),
edit the report text and run it again. The second build checks the fit’s
recorded inputs, scripts, parameters and output bytes, then renders the
updated report. Editing `R/model.R` or changing an observation reruns
the fit. Removing or editing the saved fit also reruns it. Use a
persistent cache label for an intermediate you want to reuse after build
cleanup. Reuse requires the expected files to be present for the current
build.

A stage’s script list can include [parallel
groups](#parallel-script-groups). Include every branch’s declared
`writes` label in the stage’s `outputs`.

Each selected stage runs after the stages that produce its input labels.
Declaration order breaks ties between ready stages. Inline scripts and
plain pipelines keep their positions. A stage’s `hooks.pre` and
`hooks.post` surround its scripts and are skipped with the stage.
`hooks.both` runs in each phase. Pipeline and build hooks keep their
existing phases.

A stage owns its entire output directory. Give stages separate,
non-overlapping directories. Place the members of a Quarto or Bookdown
project in a single stage. Document stages render on every build, and
projr collects their documents after all stages have finished. Give the
render stage ownership of `docs` when declaring that output. Raw labels
are inputs. Use a cache or output label for material that another stage
needs during the build.

List every additional file that affects your result under `files`. A
stage that reads the current build version or UUID, the clock, a live
service, unseeded random numbers or other unrecorded state should set
`always-run: true`. R stages need a pinned R environment with
`renv.lock` for reuse. Python stages need `uv.lock`. Stage records are
local to the checkout, build mode and profiles. Use
`projr_build_dev(force_stages = TRUE)` to execute all stages on the next
development build or `projr_build_dev(force_stages = "primary:fit")` to
rerun the fit. The production helpers accept the same argument.
[`projr_reproduce()`](https://satvilab.github.io/projr/reference/projr_reproduce.md)
runs every selected stage afresh.

## Tips

- Use relative paths for portability.
- Keep each hook focused on one task. Use descriptive filenames (e.g.,
  `validate-credentials.R` rather than `hook1.R`).
- Wrap external operations in
  [`tryCatch()`](https://rdrr.io/r/base/conditions.html) so error
  messages are actionable.
- Test hooks outside a build with `source("hooks/my-hook.R")`.

## See Also

- [`?projr_yml_hooks_add`](https://satvilab.github.io/projr/reference/yml-hooks.md) -
  Add hooks programmatically
- [`vignette("configuration")`](https://satvilab.github.io/projr/articles/configuration.md)
  for the script selection and rendering reference.
- [`?projr_build_dev`](https://satvilab.github.io/projr/reference/projr_build_dev.md) -
  Development builds
- [`?projr_build_patch`](https://satvilab.github.io/projr/reference/projr_build.md) -
  Production builds
