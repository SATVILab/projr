# Deprecated build script helpers

Use
[`projr_yml_hooks_add()`](https://satvilab.github.io/projr/reference/yml-hooks.md),
[`projr_yml_hooks_add_pre()`](https://satvilab.github.io/projr/reference/yml-hooks.md)
or
[`projr_yml_hooks_add_post()`](https://satvilab.github.io/projr/reference/yml-hooks.md)
to configure production hooks. Set `dev.hooks` in the projr YAML to
configure development hooks. The deprecated add helpers always append
unique paths to `build.hooks`. The legacy `title` and `overwrite`
arguments have no effect when adding hooks. To append with the modern
helpers, pass `overwrite = FALSE`. Their default, `overwrite = TRUE`,
replaces the full list for the phase.

The legacy removal helpers only edit `build.script`. To undo an addition
made by a deprecated add helper, remove the path from `build.hooks` and,
if registered there, `dev.hooks` in the selected YAML file.
[`projr_yml_hooks_rm_all()`](https://satvilab.github.io/projr/reference/yml-hooks.md)
clears all production hooks.

## Usage

``` r
projr_yml_script_add(
  path,
  title,
  stage,
  cue = NULL,
  overwrite = TRUE,
  profile = "default"
)

projr_yml_script_rm(title, path = NULL, profile = "default")

projr_yml_script_rm_all(profile = "default")

projr_yml_script_add_pre(
  path,
  title,
  cue = NULL,
  overwrite = TRUE,
  profile = "default"
)

projr_yml_script_add_post(
  path,
  title,
  cue = NULL,
  overwrite = TRUE,
  profile = "default"
)
```

## Arguments

- path:

  character vector. Paths to scripts relative to the project root, or
  absolute paths.

- title:

  character. Required for compatibility when adding hooks. Identifies an
  entry in `build.script` when removing legacy scripts.

- stage:

  character. Either `"pre"` or `"post"`.

- cue:

  character. `NULL`, `"build"` and `"dev"` also add the path to
  `dev.hooks`. `"patch"`, `"minor"` and `"major"` add production-only
  hooks that run for every production build, regardless of bump level.
  Modern hook helpers register production hooks by phase.

- overwrite:

  logical. Accepted for compatibility when adding hooks.

- profile:

  character. Configuration profile to edit. Defaults to `"default"`.

## Value

Invisibly returns `TRUE` after updating the configuration file.

## Details

The wrappers use the modern hook timing. In production, a `pre` hook
runs before the pre-build Git commit and the version bump. A `post` hook
runs after the build commit and publication. The former documented slot
between the build commit and publication has no direct hook equivalent.
Use
`projr_yml_hooks_add(path, stage = "post-output", overwrite = FALSE)`
for changes that should be included in the build. That phase runs after
scripts and renders, before the outputs are hashed, committed and
published.

## Examples

``` r
local({
  project <- tempfile("projr-example-script-")
  dir.create(project)
  old_wd <- setwd(project)
  on.exit({
    setwd(old_wd)
    unlink(project, recursive = TRUE)
  })
  writeLines("build: {}", "_projr.yml")
  writeLines('message("Preparing")', "prepare.R")
  suppressWarnings(projr_yml_script_add_pre("prepare.R", title = "prepare"))
  projr_yml_check()
})
```
