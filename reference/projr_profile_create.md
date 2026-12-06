# Add projr profile file

Creates a new `projr` profile that can override settings in
`_projr.yml`. If the associated file does not exists, it creates a blank
file. The file is ignored from the R build process and, if it is the
`local` profile, from Git as well.

## Usage

``` r
projr_profile_create(profile)
```

## Arguments

- profile:

  character. Name of the profile. If not supplied, then the profile is
  named `default` (and the file `_projr.yml` is created).

## Value

Invisibly returns `TRUE` if the file was created, and `FALSE` if the
file already exists.

## See also

[`projr_profile_create_local()`](https://satvilab.github.io/projr/reference/projr_profile_create_local.md),
[`projr_profile_get()`](https://satvilab.github.io/projr/reference/projr_profile_get.md)

## Examples

``` r
# A minimal project in the temporary directory
dir <- file.path(tempdir(), "projr-example-profile-create")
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

projr_profile_create("test")
file.exists("_projr-test.yml")
#> [1] TRUE
projr_profile_delete("test")
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
