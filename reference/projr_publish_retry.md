# Retry publication of a pushed build

Send the remaining archives for a build accepted by Git. Uses the
original build version, run ID and verified local copies of its files.
Keep the original checkout and its `.projr/pending-publications/`
directory. Retry on the publishing branch with its original upstream and
destination settings. projr checks the cached files against the accepted
Git build and skips destinations already marked complete. If a local,
GitHub or S3 publisher was killed on this machine, leave the archive
claim and recovery files in place so the retry can restore the previous
publication before sending the saved build. A retry runs no scripts or
hooks and preserves the checkout version.

## Usage

``` r
projr_publish_retry(project = NULL, version = NULL)
```

## Arguments

- project:

  Character. Root of the original publishing checkout. Pass the root
  explicitly in an unattended session.

- version:

  Character. Build version, with or without a leading v. Supply it when
  this branch has multiple pending publications.

## Value

Invisibly returns TRUE after all destinations have been published.

## Examples

``` r
if (FALSE) { # \dontrun{
# Needs a production build whose publication was interrupted
projr_publish_retry(project = ".", version = "1.2.3")
} # }
```
