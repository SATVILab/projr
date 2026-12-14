---
applyTo: "tests/**/*"
---

# Testing Guidelines for projr

## Purpose & Scope

Testing standards and patterns for the projr package test suite, including test modes, helper functions, and common patterns.

---

## Test Suite Levels

- CRAN runs the fast offline tests. Mark slow tests with `skip_if(.is_test_cran())`.
- LITE runs the core suite, including mocked remotes. Enable it with
  `.test_set_lite()` after `devtools::load_all()`.
- Full mode also includes comprehensive parameter combinations. Clear both
  skip modes before running it. See [test modes](../test-strategy.md#test-modes).

## Debugging Specific Tests

From the repository root, run `testthat::test_local(filter = "^build-hooks$")`
for a file. See [test selection](../test-strategy.md#rerun-specific-tests) for
a single production hook or a repeatable subset including tests skipped in LITE.
Use a literal description for each top-level `test_that()`. A loop that
registers tests can still run when selecting a later case by description.

## Test Guidelines

- Use testthat 3e (Config/testthat/edition: 3)
- Test file naming: `test-{feature}.R` (e.g., `test-manifest.R`)
- Use `test_that()` for each test case with descriptive names
- Use `usethis::with_project()` for tests that need a temporary project environment
- Test edge cases: empty directories, missing files, NULL values

## When Adding New Tests

### Comprehensive Tests
- Add to files named `test-*-comprehensive.R`
- Add `skip_if(.is_test_cran())` AND `skip_if(.is_test_lite())`
- Test all combinations of YML parameters

### Integration Tests
- Add to files named `test-*-integration.R`
- Add `skip_if(.is_test_cran())` only
- Run in lite mode to catch integration issues

### Regular Tests
- No special skip conditions needed
- Should run in all modes
- Focus on essential functionality

### Remote-dependent tests

Use local Git repositories and mocked HTTP responses for ordinary package checks and testthat runs. A dedicated fixture repository can exercise the live release lifecycle using its own scoped Actions token. [Proposed live release fixture](../live-release-fixture.md)

---

## Test Helper Functions

Located in `tests/testthat/helper-*.R`:

- `.test_setup_project()` - Creates complete test project with git, files, configuration
- `.init()` - Minimal initialization (creates directories, VERSION, _projr.yml)
- `.init_full()` - Full initialization for tests
- `.test_content_setup_label()` - Creates test content in project directories. For each label, creates 4 files: `abc.txt`, `.hidden.txt`, `subdir1/def.txt`, `subdir1/subdir2/ghi.txt`
- `.test_setup_project_lit_docs()` - Sets up document engine files (quarto, rmarkdown)

Test helper functions belong in `tests/testthat/helper-*.R`, NOT in `R/` files.

## Common Expect Functions

- `expect_identical()` for exact matches
- `expect_true()` / `expect_false()` for logical values
- `expect_error()` for error conditions

---

## Code Examples

```r
# Correct: Standard test pattern
test_that(".build_manifest_* works", {
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      path_manifest <- .build_manifest_pre(TRUE)
      manifest <- .manifest_read(path_manifest)
      expect_identical(nrow(manifest), 0L)

      label_vec <- c("cache", "raw-data")
      invisible(.test_content_setup_label(label_vec, staged = TRUE))
      path_manifest <- .build_manifest_pre(TRUE)
      manifest <- .manifest_read(path_manifest)
      # raw-data has 4 files (cache not hashed by default)
      expect_identical(nrow(manifest), 4L)
    }
  )
})

# Correct: Comprehensive test with proper skip conditions
test_that("local remote with archive + sync-diff", {
  skip_if(.is_test_cran())
  skip_if(.is_test_lite())
  dir_test <- .test_setup_project(git = TRUE, github = FALSE, set_env_var = TRUE)
  # test implementation
})

# Correct: Remote-dependent test
test_that("git function works with GitHub", {
  skip_if(!nzchar(Sys.getenv("GITHUB_PAT")))
  skip_if(.is_test_cran())
  # test implementation
})

# Incorrect: Missing skip conditions for comprehensive test
test_that("tests all parameter combinations", {
  # Missing skip_if(.is_test_lite())
  # This will slow down development testing
})
```

---

## Testing Local Remotes Comprehensively

When testing local remote functionality, test combinations of YML parameters:

### Structure Options
- `structure = "latest"` - Overwrites files at destination
- `structure = "archive"` - Creates versioned subdirectories

### Send Cue Options
- `send_cue = "always"` - Always creates new remote version
- `send_cue = "if-change"` - Only creates version when content changes
- `send_cue = "never"` - Never sends to remote

### Send Strategy Options
- `send_strategy = "sync-diff"` - Syncs only changed files
- `send_strategy = "sync-purge"` - Removes all files then uploads all
- `send_strategy = "upload-all"` - Uploads all files (may overwrite)
- `send_strategy = "upload-missing"` - Only uploads files not present on remote

### Send Inspect Options
- `send_inspect = "manifest"` - Uses the remote directory history to track versions
- `send_inspect = "file"` - Inspects actual files on remote
- `send_inspect = "none"` - Treats remote as empty

## Git Testing Notes

- Use `.test_setup_project_git_config()` to set test user credentials
- Git operations using `_git` variants may produce warnings for deleted files - use `suppressWarnings()` where appropriate
- `.git_changed_filter()` returns `fs_path` class, not plain character - use `as.character()` or `expect_length()` in tests
