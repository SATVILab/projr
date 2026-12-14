# Record the R packages needed by an analysis

Create one snapshot using the active analysis library, regardless of the
build selection or snapshot timing. An incomplete result preserves the
last good lockfile and stops the call unless
`settings.r.packages.must-work.snapshot` is false.

## Usage

``` r
projr_packages_snapshot(profile = NULL)
```

## Arguments

- profile:

  Character vector of projr profiles. Defaults to the active selection.

## Value

Invisibly, a list with the tool, status and, on success, relative
lockfile path and SHA-256. Projects without R dependencies are skipped.

## Details

Under `settings.r.packages.tool: auto`, projr prefers renvvv with
`renv3_snapshot()`. If unavailable, it uses renv for an existing renv
project and pak otherwise. Both renv tools record installed versions in
the active renv lockfile or, outside renv, in `.projr/renv.lock`. A pak
lockfile at `.projr/pkg.lock` describes a resolved installation plan.
Snapshotting does not initialize renv or install analysis dependencies.
With `settings.r.library` set to an existing path or `renv`, installed
versions come from the study and system libraries.

## Examples

``` r
if (FALSE) { # \dontrun{
# Writes a lockfile for an analysis and can require network access
projr_packages_snapshot()
} # }
```
