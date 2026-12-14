# Restore or install R analysis packages

`projr_packages_restore()` installs missing packages from the selected
lockfile without scanning the project. `projr_packages_install()`
discovers and installs missing dependencies, including new ones outside
the lockfile. Both operations use the active library and require no
build selection. Set `settings.r.library` to an existing path or `renv`
to target a separate study library or the selected renv profile's
library. These operations can change that library. Projr and its tools
stay in the calling session.

## Usage

``` r
projr_packages_restore(profile = NULL)

projr_packages_install(profile = NULL)
```

## Arguments

- profile:

  Character vector of projr profiles. Defaults to the active selection.

## Value

Invisibly, a list with `tool`, `status` (complete, partial or failed),
affected `packages` and any failure `reason`.

## Details

Under `settings.r.packages.tool: auto`, restore uses renv for an renv
lockfile and pak for a pak lockfile. Install uses renv in an existing
renv project and pak elsewhere. Select `renvvv` explicitly for its
restore or install routines. These commands never initialize renv.

The default `settings.r.packages.restore: missing` leaves existing
versions in place and reports differences. Use `exact` to also replace
mismatched versions. Neither mode removes unrelated packages. An
incomplete operation stops the call unless its
`settings.r.packages.must-work` policy is false. Successful installs can
remain available after an error. Retry to pick up what is still missing.

## Examples

``` r
if (FALSE) { # \dontrun{
# Downloads packages and changes the active R library
projr_packages_restore()
projr_packages_install()
} # }
```
