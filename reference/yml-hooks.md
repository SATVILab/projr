# Build hook-related functions

Convenience functions to add or remove hooks to run before or after the
build.

- `projr_yml_hooks_add`: Add hook script(s) to run before or after the
  build.

- `projr_yml_hooks_rm_all`: Remove all hooks.

- `projr_yml_hooks_add_pre`: Add hook(s) to run before the build.

- `projr_yml_hooks_add_post`: Add hook(s) to run after the build.

## Usage

``` r
projr_yml_hooks_add(path, stage, overwrite = TRUE, profile = "default")

projr_yml_hooks_rm_all(profile = "default")

projr_yml_hooks_add_pre(path, overwrite = TRUE, profile = "default")

projr_yml_hooks_add_post(path, overwrite = TRUE, profile = "default")
```

## Arguments

- path:

  character vector. Path(s) to hook scripts, relative to project root
  (if not absolute).

- stage:

  "pre", "post-output", "post", or "both". Whether to run the hook
  before the build ("pre"), after scripts and renders but before outputs
  are hashed ("post-output"), after the build is complete and published
  ("post"), or in "pre" and "post" ("both"). Hooks are stored under
  `build.hooks.<stage>`.

- overwrite:

  logical. Whether to overwrite existing hooks or append to them.
  Default is `TRUE`.

- profile:

  character. Profile to add the hook to. If `"default"` (the default),
  the hook is added to the default profile, which is `_projr.yml`.

## Value

Invisibly returns `TRUE` after updating the configuration file.

## Details

Within a stage (pre- or post-build), hooks are run in the order
specified in `_projr.yml`. They are not run in the same environment as
the build process. The pre-build hooks run after raw inputs are fetched
and immediately before the pre-build Git commit, so the project version
is still the pre-build version (`PROJR_BUILD_VERSION` holds the version
being built). The post-output hooks run after scripts and renders, while
outputs are still in the build folder; their changes are hashed,
committed and archived with the build. The post-build hooks run last,
after the build is committed, pushed and sent to the remotes, with the
project at the completed build version; a failing post-build hook is
reported without undoing the build.

Hooks are stored as simple character vectors in the YAML:


    build:
      hooks:
        pre: ["pre-hook.R"]
        post-output: ["output-hook.R"]
        post: ["post-hook.R"]
        both: ["both-hook.R"]

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-hooks")
dir.create(dir)
old_wd <- setwd(dir)
writeLines(
  c(
    "directories:",
    "  output:",
    "    path: _output"
  ),
  "_projr.yml"
)

projr_yml_hooks_add_pre("check.R")
projr_yml_hooks_add_post("notify.R")
projr_yml_get()$build$hooks
#> $pre
#> [1] "check.R"
#> 
#> $post
#> [1] "notify.R"
#> 
projr_yml_hooks_rm_all()
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
