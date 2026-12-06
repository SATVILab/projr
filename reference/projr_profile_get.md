# Get active projr profile

Get active `projr` profile(s).

## Usage

``` r
projr_profile_get()
```

## Value

Character vector of length equal to number of active profiles.

## Details

Note that `local` and `default` are not returned, but are always active
(if they exist). `local` corresponds to `_projr-local.yml` and `default`
to `_projr.yml`.

## Examples

``` r
projr_profile_get()
#> [1] "default"

# Profiles are selected with an environment variable
old <- Sys.getenv("PROJR_PROFILE", unset = NA)
Sys.setenv(PROJR_PROFILE = "test")
projr_profile_get()
#> [1] "test"
if (is.na(old)) Sys.unsetenv("PROJR_PROFILE") else Sys.setenv(PROJR_PROFILE = old)
```
