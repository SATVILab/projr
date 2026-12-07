# Inspect or remove a checkout's build lock

Preview the exact lock and any recovery snapshots. After confirming that
the build and its child processes have stopped, pass the preview token
to remove that lock. A live local owner or a change to the lock prevents
removal. Recovery snapshots and pending publications stay in the
checkout. Use the archive recovery instructions in
[`vignette("collaboration")`](https://satvilab.github.io/projr/articles/collaboration.md)
for a destination's publication claim.

## Usage

``` r
projr_build_unlock(project = NULL, confirm = NULL)
```

## Arguments

- project:

  Character. The root of an existing projr checkout. Defaults to the
  project containing the working directory for a preview. Supply the
  root explicitly when removing a lock.

- confirm:

  Character. The token from a previous preview. Supplying it confirms
  that the build and its children have stopped.

## Value

Invisibly, the confirmation token on preview, `TRUE` after removal, or
`NULL` if there is no lock or the preview finds an active owner.

## Examples

``` r
if (FALSE) { # \dontrun{
token <- projr_build_unlock(project = ".")
# After checking that the writer has stopped:
projr_build_unlock(project = ".", confirm = token)
} # }
```
