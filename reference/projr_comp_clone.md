# Clone and build the projects of a compendium

A compendium's `_projr.yml` can list the repositories it is made of
under `comp.repos` and the projects to build, in order, under
`comp.projects`:

    comp:
      repos:                          # repos.list lines, verbatim
        - SATVILab/AnalysisPrimary@primary AnalysisPrimary
        - SATVILab/ReportPrimary ReportPrimary
      projects:                       # built in this order
        - project: AnalysisPrimary    # directory relative to the compendium
          profile: storeacscytof      # projr profile(s) for that project
          build: dev                  # dev (default), patch, minor or major
        - ReportPrimary               # default profile, dev build

`projr_comp_clone()` passes `comp.repos` to `repos clone`, so every
option `repos` supports works. It needs the `repos` command-line tool.

`projr_comp_run()` builds each project in a fresh R session started in
its directory, so its own `.Rprofile` (and renv library) applies. Each
project needs projr installed in that library. It calls
[`projr_build_dev()`](https://satvilab.github.io/projr/reference/projr_build_dev.md)
or
[`projr_build()`](https://satvilab.github.io/projr/reference/projr_build.md)
with the project's root as `project`, which authorizes that build
without asking. It stops at the first failure. Projects get their inputs
from their own `build.source`, for example a `project` remote with
`stage: dev` pointing at the previous project.

A compendium profile can replace `comp.repos` or `comp.projects`, so
each entry point (e.g. "build the report only") can be a profile.

## Usage

``` r
projr_comp_clone(profile = NULL)

projr_comp_run(profile = NULL, build = NULL, restore = FALSE)
```

## Arguments

- profile:

  character. Compendium profile(s) to read `comp` from. `NULL` uses the
  usual profile selection.

- build:

  Optional build mode to apply to every project for this run.

- restore:

  Restore each project's `renv.lock`, or install dependencies from
  `DESCRIPTION` when there is no lockfile, before building. With
  `restore = TRUE`, the child uses the calling session's copy of projr
  for restoration and keeps the project's library search order. By
  default the project selects its own copy of projr.

## Value

`projr_comp_clone()` and `projr_comp_run()` invisibly return the cloned
or built project directories.

## Examples

``` r
if (FALSE) { # \dontrun{
# Needs the `repos` tool, Git and network access
projr_comp_clone()
projr_comp_run(profile = "report-primary")
} # }
```
