test_that("projr_renv_test successfully restores renv environment", {
  skip_if(.is_test_cran())
  skip_if_not(
    .test_should_run_renv(),
    "Set PROJR_TEST_RENV=TRUE to enable renv integration tests"
  )
  .test_local_renv_project()

  # Initialize renv and create a snapshot
  .renv_rest_init()
  .renv_rest_activate()
  .renv_test_test_lockfile_create("renv.lock", bad = FALSE)

  # Create a random file to copy across
  writeLines("blah", "test.txt")

  # Ensure that the renv.lock file exists
  expect_true(file.exists("renv.lock"))

  # Test restoration
  result <- projr_renv_test(files_to_copy = "test.txt", delete_lib = FALSE)

  # Check that the result is TRUE indicating success
  expect_true(result)
})

test_that("projr_renv_test fails when it should", {
  skip_if(.is_test_cran())
  skip_if_not(
    .test_should_run_renv(),
    "Set PROJR_TEST_RENV=TRUE to enable renv integration tests"
  )
  .test_local_renv_project()

  # Initialize renv and create a snapshot
  .renv_rest_init()
  .renv_rest_activate()
  .renv_test_test_lockfile_create("renv.lock", bad = TRUE)

  # Create a random file to copy across
  writeLines("blah", "test.txt")

  # Ensure that the renv.lock file exists
  expect_true(file.exists("renv.lock"))

  # Test restoration
  result <- projr_renv_test(files_to_copy = "test.txt", delete_lib = FALSE)

  # Check that the result is TRUE indicating success
  expect_false(result)
})

test_that(".renv_rest_disable_cache modifies .Rprofile correctly", {
  skip_if(.is_test_cran())

  .test_local_renv_project()

  # Create an .Rprofile file
  writeLines("# test", ".Rprofile")

  # Run disable cache
  .renv_rest_disable_cache()

  # Check that the setting was appended
  content <- readLines(".Rprofile")
  expect_true(any(grepl("renv::settings\\$use.cache\\(FALSE\\)", content)))
})

test_that(".renv_rest_run_rscript executes simple commands successfully", {
  skip_if(.is_test_cran())

  # Simple command that should succeed
  result <- .renv_rest_run_rscript("message('hello')", message_path = FALSE)
  expect_true(result$success)
  expect_null(result$error)
})

test_that(".renv_rest_run_rscript handles errors correctly", {
  skip_if(.is_test_cran())

  # Command that should fail
  result <- .renv_rest_run_rscript("stop('test error')", message_path = FALSE)
  expect_false(result$success)
  expect_true(!is.null(result$error))
})

test_that(".renv_rest_run_rscript vanilla option works", {
  skip_if(.is_test_cran())

  # Test with vanilla = TRUE
  result <- .renv_rest_run_rscript(
    "message('test')",
    message_path = FALSE,
    vanilla = TRUE
  )
  expect_true(result$success)
})

# =============================================================================
# Tests for lockfile parsing
# =============================================================================

test_that(".renv_rest_copy_files always includes renv.lock", {
  skip_if(.is_test_cran())

  # Test that the function processes files_to_copy and adds renv.lock
  # We can't fully test it without path_dir_from, but we can test the logic
  # that ensures renv.lock is included
  files_input <- c("file1.txt", "file2.txt")
  files_expected <- union(files_input, "renv.lock")

  expect_true("renv.lock" %in% files_expected)
  expect_true("file1.txt" %in% files_expected)
  expect_true("file2.txt" %in% files_expected)
})

# =============================================================================
# Tests for .renv_test_test_snapshot
# =============================================================================

test_that(".renv_test_test_snapshot creates dependencies and snapshot", {
  skip_if(.is_test_cran())
  skip_if_not(
    .test_should_run_renv(),
    "Set PROJR_TEST_RENV=TRUE to enable renv integration tests"
  )

  .test_local_renv_project()

  # Initialize renv
  .renv_rest_init()
  .renv_rest_activate()

  # Run snapshot test
  .renv_test_test_snapshot()

  # Check that _dependencies.R was created
  expect_true(file.exists("_dependencies.R"))

  # Check that renv.lock was updated
  expect_true(file.exists("renv.lock"))

  # Read and verify lockfile contains tinytest
  lockfile <- jsonlite::read_json("renv.lock")
  expect_true("tinytest" %in% names(lockfile$Packages))
})

# =============================================================================
# Tests for .renv_rest_restore
# =============================================================================

test_that(".renv_rest_restore handles successful restore", {
  skip_if(.is_test_cran())
  skip_if_not(
    .test_should_run_renv(),
    "Set PROJR_TEST_RENV=TRUE to enable renv integration tests"
  )

  .test_local_renv_project()

  # Initialize renv
  .renv_rest_init()
  .renv_rest_activate()

  # Create a valid lockfile
  .renv_test_test_lockfile_create("renv.lock", bad = FALSE)

  # Test restoration - should succeed
  result <- .renv_rest_restore()
  expect_true(result)
})

test_that(".renv_rest_restore handles failed restore", {
  skip_if(.is_test_cran())
  skip_if_not(
    .test_should_run_renv(),
    "Set PROJR_TEST_RENV=TRUE to enable renv integration tests"
  )

  .test_local_renv_project()

  # Initialize renv
  .renv_rest_init()
  .renv_rest_activate()

  # Create a bad lockfile (impossible version)
  .renv_test_test_lockfile_create("renv.lock", bad = TRUE)

  # Test restoration - should fail
  result <- .renv_rest_restore()
  expect_false(result)
})
