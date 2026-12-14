# Add projr guidance to a research project's AGENTS.md

Run this optional helper after
[`projr_init()`](https://satvilab.github.io/projr/reference/projr_init.md)
or in an existing projr checkout. It creates AGENTS.md at the project
root or adds a managed section covering configuration, development
builds and verification. Rerun it after upgrading projr to refresh just
that section. Keep project instructions outside the markers. The helper
stops if the markers are duplicated, incomplete or reversed.

## Usage

``` r
projr_agentsmd_add_projify()
```

## Value

The path to AGENTS.md, invisibly.

## Examples

``` r
dir <- tempfile()
dir.create(dir)
old_wd <- setwd(dir)
file.create("_projr.yml")
#> [1] TRUE
projr_agentsmd_add_projify()
file.exists("AGENTS.md")
#> [1] TRUE
setwd(old_wd)
unlink(dir, recursive = TRUE)
```
