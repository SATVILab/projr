# Allow projr to write outside a checkout

Setup can create directories named in project configuration, and
restores, raw-input fetches and build clean-ups can write to or clear
them. These operations allow directories in the checkout or the R
session's temporary directory. They also allow visible sibling
directories and their contents when the checkout's parent is neither a
filesystem root nor your home directory or an ancestor of it.
`projr_path_allow()` approves other locations.

Approvals are saved in your projr configuration directory
(`tools::R_user_dir("projr", "config")`), outside every checkout, so a
project's own files cannot grant them. In an interactive session projr
also asks before writing to an unapproved directory and saves a yes for
that checkout and directory.

## Usage

``` r
projr_path_allow(paths = "*", projects = NULL)

projr_path_allow_get()

projr_path_allow_rm(paths = "*", projects = NULL)
```

## Arguments

- paths:

  character. Directories projr may write to and clear, including their
  subdirectories. Use the path to the intended directory. A missing
  directory is allowed, but a broken link or a path where resolving a
  link changes the meaning of `..` is rejected. `"*"` allows any path.

- projects:

  character. Which projr projects the approval covers: `NULL` (default)
  for the current checkout, directories for every project in or below
  them, or `"*"` for all projects.

## Value

`projr_path_allow()` and `projr_path_allow_rm()` invisibly return the
saved approvals. `projr_path_allow_get()` returns them as a data frame
with columns `projects` and `paths`.

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-path-allow")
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

# Keep this example's approvals in the temporary directory
old_config <- Sys.getenv("R_USER_CONFIG_DIR", unset = NA)
Sys.setenv(R_USER_CONFIG_DIR = file.path(tempdir(), "projr-example-config"))

# Let this checkout restore into a shared data directory
projr_path_allow(file.path(tempdir(), "shared"))
projr_path_allow_get()
#>                                   projects                  paths
#> 1 /tmp/RtmpD0By5o/projr-example-path-allow /tmp/RtmpD0By5o/shared
projr_path_allow_rm(file.path(tempdir(), "shared"))

if (is.na(old_config)) {
  Sys.unsetenv("R_USER_CONFIG_DIR")
} else {
  Sys.setenv(R_USER_CONFIG_DIR = old_config)
}
unlink(file.path(tempdir(), "projr-example-config"), recursive = TRUE)
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
