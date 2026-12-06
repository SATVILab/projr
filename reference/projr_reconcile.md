# Reconcile projr bookkeeping after a Git merge

Resolve conflicts in `projr`'s own bookkeeping files (`VERSION`,
`DESCRIPTION`'s `Version` field, `CHANGELOG.md`, `.projr/builds/`,
`.projr/manifests/`, and the projr-managed sections of `.gitignore` and
`.Rbuildignore`) after merging branches.

With `strategy = "merge"`, disjoint production-build histories are
combined: the higher version is kept, each
`.projr/manifests/<label>/versions.csv` is merged and re-sorted through
the manifest-store helpers, and `CHANGELOG.md` is regenerated with
[`projr_changelog()`](https://satvilab.github.io/projr/reference/projr_changelog.md).
If both branches recorded different production builds under the same
version number, `projr_reconcile()` stops without modifying files; use
`strategy = "ours"` or `"theirs"` to keep one branch's bookkeeping and
build fresh on the merged code.

The function validates inputs and repository state before changing any
files, refuses when there are uncommitted changes or conflicts outside
`projr`'s own bookkeeping files, and never commits unless
`commit = TRUE`.

## Usage

``` r
projr_reconcile(
  strategy = c("merge", "ours", "theirs"),
  commit = FALSE,
  msg = NULL
)
```

## Arguments

- strategy:

  Character string: `"merge"` (default), `"ours"`, or `"theirs"`.
  `"merge"` combines disjoint version histories. `"ours"` keeps the
  current branch's (`HEAD`) bookkeeping and `"theirs"` keeps the
  incoming branch's (`MERGE_HEAD`) bookkeeping.

- commit:

  Logical. Whether to create the merge commit after reconciling.
  Defaults to `FALSE`.

- msg:

  Optional character string commit message used when `commit = TRUE`. If
  `NULL` (default), Git's default merge message is used.

## Value

Invisibly returns a character vector of project-relative paths updated
or removed during reconciliation.

## Examples

``` r
if (FALSE) { # \dontrun{
# Needs a Git merge with conflicts in projr's files
projr_reconcile()
projr_reconcile(strategy = "ours")
projr_reconcile(strategy = "merge", commit = TRUE)
} # }
```
