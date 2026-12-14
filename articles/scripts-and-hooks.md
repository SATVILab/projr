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

List the files you want to run in order under `build.steps` or
`dev.steps` in `_projr.yml`. Paths start at the project root.

``` yaml
build:
  steps:
    - prepare.R
    - analysis.qmd
    - tables.R
    - report.qmd
    - summarize.R

dev:
  steps:
    - quick-test.qmd
```

### R sessions

By default each R script, hook and standalone R Markdown document starts
a fresh noninteractive R process. Load the packages and source the
helpers each file uses. Call package functions such as
[`projr::projr_path_get()`](https://satvilab.github.io/projr/reference/projr_path_get.md)
with the package name, or use
[`library(projr)`](https://satvilab.github.io/projr/) in the script. The
process inherits the prepared build environment and library paths. Your
console objects and attached packages stay in the console.

Scripts and hooks run in the analysis process’s global environment.
Standalone R Markdown uses that same environment for chunks unless you
pass `envir` through `args_engine`. A helper defined by
`source("helpers.R")` can therefore read objects created in a setup
chunk. The build resets the working directory to the project root before
each step. Document engines retain their own execution directories.

If an existing project relies on objects, options, attached packages or
[`Sys.setenv()`](https://rdrr.io/r/base/Sys.setenv.html) from earlier R
steps, enable sharing explicitly.

``` yaml
settings:
  r:
    session: shared
```

Sequential R steps then share one analysis process across stages. Every
stage runs because a skipped stage could leave the workspace incomplete.
Each parallel branch gets its own process for its sequential R steps,
even with scheduling disabled. All branches start with a copy of the
environment variables and library paths at group entry. They receive no
R objects or attached packages from that workspace. The original R
process resumes after the group and receives no changes from the
branches. Pass results between branches and the main sequence through
files.

Python always starts a new process. In shared mode it inherits
environment changes from earlier R steps in the same sequence, including
changes made before entering a parallel group. It cannot see R objects
or options. Changes in Python do not propagate to later steps.

### Separate analysis library

A fresh R process can still find packages installed for projr. For a
study that runs without projr, install projr and its tools in a separate
library and start R from there. Keep the existing study library intact.
Both libraries should be built for the same R installation.

From the project root, put the path to the **existing** study library in
the Git-ignored `_projr-local.yml`. Relative paths start at the project
root. Projr warns about machine-specific paths in shared or tracked
files.

``` yaml
settings:
  r:
    library: ../study-library
```

For an existing renv project use `library: renv` instead. This selects
the library for the active renv profile, including a profile chosen in
projr configuration. The selected library must already exist. Run the
build from a fresh tooling session. For example, if your normal user
library contains projr, run this command in the project root.

``` sh
Rscript --vanilla -e 'projr::projr_build_dev(project = ".")'
```

The study library must be separate from the calling session’s libraries,
build inputs, outputs and staging. Projr adds ignore rules for a study
library inside the project. Check that its files are untracked before
building. R always searches its system library too, so use an R
installation with only base and recommended packages there.

- R scripts, hooks and documents use the study and system libraries.
  Projr disables renv’s automatic loader in those processes because the
  library is already selected. Other startup code still runs. Check
  startup files for explicit library changes. A package loaded at
  startup from outside the selected libraries stops the worker.
- Keep `knitr` and `rmarkdown` in the study library for R Markdown and
  Quarto documents using knitr. Quarto uses the CLI. Bookdown also needs
  `bookdown`. Documentation and package builds run in private study
  sessions and need `roxygen2` or `pkgbuild` there when selected. The
  package checks report missing study requirements separately. Automatic
  build tool installation never supplies them.
- Explicit [analysis package
  preparation](https://satvilab.github.io/projr/articles/configuration.html#preparing-r-analysis-packages)
  can change the study library. Production snapshots still run by
  default. For a comparison that keeps an existing lockfile unchanged,
  set `build.r-packages.snapshot: false`. Compare the output with a
  direct run and check the observed versions in
  `projr_buildlog()$r_analysis` after a production build. The record
  omits the local library path.

Omit `settings.r.library` for ordinary builds. Use that mode for code
that calls projr helpers unless the study itself already provides a
compatible projr. Isolation keeps the tooling session out of the study
process. It cannot prevent a script from deliberately selecting a
different library.

### Startup files

`settings.r.startup: normal` uses R’s usual site files and chooses a
project or home file separately for `.Renviron` and `.Rprofile`. A
nonempty `R_ENVIRON_USER` or `R_PROFILE_USER` selects that file
explicitly. Empty selectors, including those inherited from
`R --vanilla`, allow normal lookup.

Set `settings.r.startup: exclude-user` to keep site files and use only
the checkout’s `.Renviron` and `.Rprofile` for the two user files. This
replaces explicit user-file paths, skips home fallbacks and retains
project renv activation. It cannot remove settings or environment
variables already inherited from your launching session. Quarto and
Bookdown manage their own rendering processes and may apply additional
startup rules.

### Parallel script groups

Suppose your analysis fits two models and summarises each. Group their
scripts in `_projr.yml` and opt in to two workers on a machine with
enough memory.

``` yaml
settings:
  parallel: {enabled: true, workers: 2}
build:
  steps:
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
expands in the usual order. The same syntax works in `dev.steps` and in
a named pipeline’s `steps`. For one development build you can also pass
`steps = list(list(parallel = c("fit-primary.R", "fit-sensitivity.py")))`.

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
`{steps: [fit-primary.R, summarise-primary.R], writes: [output-primary]}`.
Projr checks declared directories for collisions before hooks run.
Choose distinct files for any further writes your scripts perform. A
failed script stops its successors. The parent ends its other workers
and their children before build recovery starts. Each script must wait
for any external job it launches. A detached job that discards its
inherited process environment can outlive its originating script and
escape process-tree cleanup.

### Choosing worker and thread limits

On a laptop with four available CPUs, try two projr workers and allow
each worker up to two computation threads. Account for memory as well.
If each model already uses four threads, start with one projr worker.
Configure `settings.hashing.cores` separately. Hashing can overlap
another pipeline’s analysis during stage checks.

When an active worker limit or hashing limit exceeds the detected CPU
budget, projr warns and names the limiting source. It keeps your
settings. Detection uses the tightest available limit from the logical
CPU count, process affinity, Linux cgroup quotas and
`SLURM_CPUS_PER_TASK`. Fractional quotas round down to at least one CPU.
Without a usable measurement, projr assumes one CPU. A container may
have a smaller quota than the host.

For a single Slurm process requesting `--ntasks=1 --cpus-per-task=8`,
budget for eight CPUs unless affinity or the container restricts it
further. `SLURM_NTASKS` counts tasks, which can span several nodes. For
example, with four projr workers, set thread limits in the launcher
before starting R.

``` sh
export OMP_NUM_THREADS=2 OPENBLAS_NUM_THREADS=2 MKL_NUM_THREADS=2
Rscript -e 'projr::projr_build_dev(project = ".")'
```

For Apptainer, pass the limits into the image explicitly.

``` sh
apptainer exec --env OMP_NUM_THREADS=2,OPENBLAS_NUM_THREADS=2,MKL_NUM_THREADS=2 \
  analysis.sif Rscript -e 'projr::projr_build_dev(project = ".")'
```

Projr leaves these variables alone. Check each package’s thread and
process settings too. Some packages create their own worker pools
independently of BLAS or OpenMP.

### Priority

Production builds use `build.steps`. Development builds use `dev.steps`
when present and inherit `build.steps` otherwise. If neither applicable
list is set, projr discovers scripts and documents automatically.

A profile replaces each `steps` list it sets in full. You can also
replace the entire sequence for [one
build](#switching-pipelines-for-one-build).

### Skip files

Add an `exclude:` item to skip a file or a group of files. For example,
this runs the R scripts in `analysis/` alphabetically, skips
`analysis/scratch.R`, and then renders `report.qmd`.

``` yaml
build:
  steps:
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
`@<label>/<path>` in `build.steps`, `dev.steps`, hooks, pipeline scripts
and stage `steps`, `hooks` and `files`. Quote these entries, because
YAML reserves a leading `@`.

``` yaml
directories:
  scripts:
    path: analysis/scripts
  scripts-eda:
    path: eda

build:
  steps:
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
starts. Use `steps = character()` in R or `steps: []` in YAML to skip
rendering and scripts.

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
  steps:
    - prepare.py
    - analysis.R
    - report.qmd
```

To change the regular selection, edit `build.steps` or `dev.steps`. For
a one-off development build, pass the selection to
[`projr_build_dev()`](https://satvilab.github.io/projr/reference/projr_build_dev.md).
The `projr_yml_hooks_add_*()` functions below configure pre- and
post-build R code.

### Example: separate dev and production scripts

``` yaml
# _projr.yml
build:
  steps:
    - full-analysis.qmd
    - supplementary.qmd
    - appendix.qmd

dev:
  steps:
    - quick-test.qmd
```

``` r

projr_build_dev()   # renders quick-test.qmd only
projr_build_patch() # renders all three documents
```

### Example: one-off builds

``` r

projr_build_dev(steps = "exploratory-analysis.Rmd")
projr_build_dev(steps = c("reports/*.Rmd", "!reports/draft.Rmd"))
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

Hooks within a stage run in the order listed. The [R session
policy](#r-sessions) applies to hooks as well as scripts. Each Python
hook runs in its own Python process. Use files to pass data between
processes.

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

Define a reusable sequence under `pipelines` and put a `pipeline` entry
where you want that sequence to run. For example, this build prepares
the data, fits the models, summarises them, creates the tables and
figures, then renders the report.

``` yaml
directories:
  docs: {path: docs}
pipelines:
  analysis:
    steps: [clean.R, fit.R]
    hooks:
      pre: hooks/check-inputs.R
  analysis-fast:
    steps: [clean.R]
  publication:
    steps: [tables.R, figures.R]

build:
  steps:
    - prepare.R
    - pipeline: analysis
    - summarise.R
    - pipeline: publication
    - report.qmd
  hooks:
    pre: hooks/setup.R
    post: hooks/notify.R

dev:
  steps:
    - prepare.R
    - pipeline: analysis-fast
```

Only build and dev step lists may select pipelines. Pipeline and stage
lists accept paths, glob patterns, exclusions and parallel groups.
Pipeline names cannot contain `:` or `,`. Keep remote sources and
destinations, versioning, renv, Git and publication under `build`.

### Selecting several pipelines

Each `pipeline` entry expands in place. For example,
`- pipeline: "analysis*"` selects `analysis` and then `analysis-fast` in
their order under `pipelines`. A pipeline selected more than once runs
only at its first match. A name or glob with no matches stops the build
before hooks or scripts run.

Exclusions apply only to the list containing them. Adding
`- exclude: fit.R` beside `- pipeline: analysis` leaves the pipeline’s
`fit.R` in place. To skip it, put the exclusion inside
`pipelines.analysis.steps`. A list with a pipeline and exclusions never
triggers automatic discovery.

### Parallel pipelines

After preparing shared inputs, you can run independent pipelines
together. List the pipeline names inside a single `parallel` entry in
`build.steps` or `dev.steps`. Keep script branches in separate groups.

``` yaml
settings:
  parallel: {enabled: true, workers: 2}
pipelines:
  preparation: {steps: prepare.R}
  immunogenicity: {steps: [antibodies.R, titres.R]}
  safety: {steps: safety.R}
  demographics: {steps: demographics.R}
  reporting: {steps: report.R}
build:
  steps:
    - pipeline: preparation
    - parallel:
        - pipeline: immunogenicity
        - pipeline: safety
        - pipeline: demographics
    - pipeline: reporting
```

Here preparation finishes first. At most two analyses run at a time, and
`titres.R` always follows `antibodies.R`. Reporting waits for all three
analyses to finish successfully. The build collects documents and
publishes results once. A failure stops the group before reporting or
publication.

A pipeline can also contain stages. Put shared producers before the
group and consumers of the results after it. Each branch can use the
results of its own earlier stages. Before running hooks, projr rejects
dependencies between sibling branches, conflicting declared writes and
the same script or document in different branches. Quarto and Bookdown
project documents stay outside parallel groups. Stage hooks run with
their stage. Pipeline hooks retain their build-wide phases and
development inheritance rules.

With scheduling disabled or one worker, branches run in declaration
order. They keep the same isolation and validation rules. Even with a
shared R session, give each branch its inputs through files and write
distinct results. An explicit script group inside a pipeline uses the
same worker limit as the surrounding pipeline group.

### Switching pipelines for one build

Use `steps` on
[`projr_build()`](https://satvilab.github.io/projr/reference/projr_build.md),
a version bump helper or
[`projr_build_dev()`](https://satvilab.github.io/projr/reference/projr_build_dev.md)
to replace the entire configured sequence. To run only named pipelines,
use the `pipeline` shortcut. Supply one argument or the other.

``` r

projr_build_dev(
  steps = list("prepare.R", list(pipeline = "analysis"), "report.qmd")
)
projr_build_patch(pipeline = "analysis")
projr_build_dev(pipeline = c("analysis", "publication"))
projr_build_dev(steps = "explore.R")
projr_build_patch(steps = character())  # snapshot without running steps
```

An empty list skips all pipelines, scripts and documents. Separately
configured build or dev hooks still run. The console reports the
selected pipelines and their scripts. The detailed log records their
hooks. Read the latest production selection with
`projr_buildlog()$pipeline`.

### Hook order

In each phase, projr runs the build or dev hooks first and then the
selected pipelines’ hooks in selection order. Here `hooks/setup.R` runs
before `hooks/check-inputs.R`, even though `hooks` appears below
`steps`. Moving the `hooks` key has no effect. A repeated hook runs once
per phase at its first position. Pipeline hooks support `pre`,
`post-output`, `post` and `both`.

Development builds use `dev.hooks` independently of the step selection.
Remove `dev.steps` from the example to inherit the full production
sequence while skipping production, pipeline and stage hooks. Selecting
a pipeline explicitly in `dev.steps` or with a build argument enables
its pipeline and stage hooks.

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
        steps: fit.R
        raw:
          directories: raw-data
          files: [R/model.R, parameters.yml]
        output: cache-fit
        reuse: true
      report:
        steps: report.qmd
        raw: cache-fit
        output: docs
build:
  steps:
    - pipeline: primary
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

A stage’s `steps` list can include [parallel
groups](#parallel-script-groups). Include every branch’s declared
`writes` label in the stage’s `output`.

Stages run in declaration order. Put `fit` before `report` because
`report` reads `cache-fit`. Reversing them fails before any hook runs,
even if a previous fit is still on disk. Inline scripts and plain
pipelines keep their positions. A stage’s `hooks.pre` and `hooks.post`
surround its scripts and are skipped with the stage. `hooks.both` runs
in each phase. Pipeline and build hooks keep their existing phases.

A stage owns its entire output directory. Give stages separate,
non-overlapping directories. Place the members of a Quarto or Bookdown
project in a single stage. Document stages render on every build, and
projr collects their documents after all stages have finished. Give the
render stage ownership of `docs` when declaring that output. Raw labels
are inputs. Use a cache or output label for material that another stage
needs during the build.

List extra dependencies under `raw.files`. A name matching a group under
top-level `files` selects every member. Otherwise projr looks for a path
or glob relative to the project root. Use `./raw-parameters` to read a
file named `raw-parameters` when a group has that name. Declaring a path
here does not fetch, archive or ignore it. To pass a managed output file
to a later stage, register an output group under top-level `files` and
use its name in the producer’s `output.files` and the consumer’s
`raw.files`.

Every stage runs by default. Set `reuse: true` only when the declared
inputs account for the result and the stage has at least one declared
output. Leave reuse off for work that depends on the clock, unseeded
randomness, a live service or the current build version. With
`clear-output: post`, projr reruns a stage if clearing would remove its
only copy of the result. Use
[`projr_path_get()`](https://satvilab.github.io/projr/reference/projr_path_get.md)
to write staged outputs. R stages need a pinned R environment with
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
