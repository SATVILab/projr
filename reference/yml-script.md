# Deprecated build script helpers

Use
[`projr_yml_hooks_add()`](https://satvilab.github.io/projr/reference/yml-hooks.md),
[`projr_yml_hooks_add_pre()`](https://satvilab.github.io/projr/reference/yml-hooks.md)
or
[`projr_yml_hooks_add_post()`](https://satvilab.github.io/projr/reference/yml-hooks.md)
to configure production hooks. Set `dev.hooks` in the projr YAML to
configure development hooks. The deprecated add helpers append paths
under `build.hooks` and also under `dev.hooks` when `cue` is `NULL`,
`"build"` or `"dev"`.

`projr_yml_script_rm()` and `projr_yml_script_rm_all()` remove entries
from the legacy `build.script` key. Edit `build.hooks` or `dev.hooks` to
remove individual current hooks, or use
[`projr_yml_hooks_rm_all()`](https://satvilab.github.io/projr/reference/yml-hooks.md)
to remove all production hooks.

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

  character. Legacy title. Used by `projr_yml_script_rm()`.

- stage:

  character. Either `"pre"` or `"post"`.

- cue:

  character. `NULL`, `"build"` and `"dev"` also register a development
  hook. `"patch"`, `"minor"` and `"major"` register a production hook
  for every production build.

- overwrite:

  logical. Retained for compatibility. The add helpers append paths
  without duplicates and preserve existing hooks.

- profile:

  character. Configuration profile to edit. Defaults to `"default"`.

## Value

Invisibly returns `TRUE` after updating the configuration file.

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
