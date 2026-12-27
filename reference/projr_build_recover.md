# Inspect or recover an interrupted production build

Preview the saved build attempt and the files and Git staging that can
be restored. Inspection does not change the checkout. A retry requires a
fresh preview and the exact checkout root.

## Usage

``` r
projr_build_recover(
  project = NULL,
  attempt = NULL,
  confirm = NULL,
  action = "restore"
)
```

## Arguments

- project:

  Character. Checkout root. Omit to inspect the current project.

- attempt:

  Character. Attempt shown by the preview. Select one when several
  attempts remain.

- confirm:

  Character. The token returned by the preview, after checking that the
  writer and its children have stopped.

- action:

  Character. With confirmation, `"restore"` retries outstanding changes.
  Use `"resolve"` after manual resolution to clear the warning without
  changing managed files or Git staging. Both keep the backup.

## Value

Invisibly, a preview with a `confirm` token, a list of previews for
multiple attempts, or `NULL` for none. Confirmation returns `TRUE` after
resolution or `FALSE` if work remains.

## Details

If a lock remains, first inspect it with
[`projr_build_unlock()`](https://satvilab.github.io/projr/reference/projr_build_unlock.md).
Keep later edits and inspect unverified paths manually. Each managed
directory is checked as a unit. Arbitrary script changes and external
effects cannot be reversed. A completed build must be preserved. Use
[`projr_publish_retry()`](https://satvilab.github.io/projr/reference/projr_publish_retry.md)
for pending publication.

If `files.output` selects `stats-*.csv` and a build clears
`stats-model.csv`, recovery checks the missing name against current
declarations and exclusions. A new input conflict invalidates the old
confirmation. Resolve the conflict, preview again and use the new token.

Checking bracket patterns in stage inputs requires a writable R
temporary directory outside the checkout.

## Examples

``` r
if (FALSE) { # \dontrun{
# Needs a recovery snapshot from an interrupted build
preview <- projr_build_recover()
projr_build_recover(project = ".", confirm = preview$confirm)
} # }
```
