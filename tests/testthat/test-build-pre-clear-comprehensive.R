# Comprehensive tests for build-pre-clear.R
# Tests all combinations of clear_output parameter and directory types

# Helper to create test content in directories
.create_clear_test_content <- function(label_vec, staged = TRUE) {
  for (label in label_vec) {
    path_dir <- projr_path_get_dir(label, staged = staged)
    file.create(file.path(path_dir, "test1.txt"))
    file.create(file.path(path_dir, "test2.txt"))
    dir.create(file.path(path_dir, "subdir"), showWarnings = FALSE)
    file.create(file.path(path_dir, "subdir", "nested.txt"))
  }
  invisible(TRUE)
}

# Helper to check if directory is cleared
.check_dir_cleared <- function(label, staged = TRUE) {
  path_dir <- projr_path_get_dir(label, staged = staged, create = FALSE)
  if (!dir.exists(path_dir)) {
    return(TRUE) # Cleared (doesn't exist)
  }
  # Directory exists, check if it's empty
  files <- list.files(path_dir, recursive = TRUE, all.files = TRUE, no.. = TRUE)
  length(files) == 0
}

# =============================================================================
# Test .build_clear_pre_output with different clear_output values
# =============================================================================

test_that(".build_clear_pre_output clears nothing when clear_output='never'", {
  skip_if(.is_test_cran())
  skip_if(.is_test_lite())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  withr::local_envvar(PROJR_BUILD_UUID = "test-pre-clear-docs")
  usethis::with_project(
    path = dir_test,
    code = {
      # Create content in output directory
      .create_clear_test_content("output", staged = TRUE)
      .create_clear_test_content("output", staged = FALSE)

      # Call with clear_output = "never"
      result <- .build_clear_pre_output(clear_output = "never")

      # Should return FALSE and not clear anything
      expect_false(result)
      expect_false(.check_dir_cleared("output", staged = TRUE))
      expect_false(.check_dir_cleared("output", staged = FALSE))
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_clear_pre_output clears only staged when clear_output='post'", {
  skip_if(.is_test_cran())
  skip_if(.is_test_lite())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  withr::local_envvar(PROJR_BUILD_UUID = "test-pre-clear-docs")
  usethis::with_project(
    path = dir_test,
    code = {
      # Create content in output directory
      .create_clear_test_content("output", staged = TRUE)
      .create_clear_test_content("output", staged = FALSE)

      # Call with clear_output = "post"
      result <- .build_clear_pre_output(clear_output = "post")

      # Should clear staged directory but not final
      expect_true(result)
      expect_true(.check_dir_cleared("output", staged = TRUE))
      expect_false(.check_dir_cleared("output", staged = FALSE))
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_clear_pre_output clears both staged and final when clear_output='pre'", {
  skip_if(.is_test_cran())
  skip_if(.is_test_lite())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  withr::local_envvar(PROJR_BUILD_UUID = "test-pre-clear-docs")
  usethis::with_project(
    path = dir_test,
    code = {
      # Create content in output directory
      .create_clear_test_content("output", staged = TRUE)
      .create_clear_test_content("output", staged = FALSE)

      # Call with clear_output = "pre"
      result <- .build_clear_pre_output(clear_output = "pre")

      # Should clear both staged and final directories
      expect_true(result)
      expect_true(.check_dir_cleared("output", staged = TRUE))
      expect_true(.check_dir_cleared("output", staged = FALSE))
    },
    quiet = TRUE,
    force = TRUE
  )
})

# =============================================================================
# Test .build_clear_pre_output_label
# =============================================================================

test_that(".build_clear_pre_output_label clears staged directory for all clear_output values", {
  skip_if(.is_test_cran())
  skip_if(.is_test_lite())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  withr::local_envvar(PROJR_BUILD_UUID = "test-pre-clear-docs")
  usethis::with_project(
    path = dir_test,
    code = {
      for (clear_val in c("pre", "post", "never")) {
        # Create content
        .create_clear_test_content("output", staged = TRUE)
        .create_clear_test_content("output", staged = FALSE)

        # Clear
        .build_clear_pre_output_label("output", clear_output = clear_val)

        # Staged should always be cleared
        expect_true(.check_dir_cleared("output", staged = TRUE))

        # Final only cleared for "pre"
        if (clear_val == "pre") {
          expect_true(.check_dir_cleared("output", staged = FALSE))
        } else {
          expect_false(.check_dir_cleared("output", staged = FALSE))
        }
      }
    },
    quiet = TRUE,
    force = TRUE
  )
})

# =============================================================================
# Test .build_clear_pre complete function
# =============================================================================

test_that(".build_clear_pre clears output dirs based on clear_output parameter", {
  skip_if(.is_test_cran())
  skip_if(.is_test_lite())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  withr::local_envvar(PROJR_BUILD_UUID = "test-pre-clear-docs")
  usethis::with_project(
    path = dir_test,
    code = {
      # Create content in output
      .create_clear_test_content("output", staged = TRUE)
      .create_clear_test_content("output", staged = FALSE)

      # Test with clear_output = "pre"
      .build_clear_pre(output_run = TRUE, clear_output = "pre")
      expect_true(.check_dir_cleared("output", staged = TRUE))
      expect_true(.check_dir_cleared("output", staged = FALSE))

      # Recreate content
      .create_clear_test_content("output", staged = TRUE)
      .create_clear_test_content("output", staged = FALSE)

      # Test with clear_output = "post"
      .build_clear_pre(output_run = TRUE, clear_output = "post")
      expect_true(.check_dir_cleared("output", staged = TRUE))
      expect_false(.check_dir_cleared("output", staged = FALSE))

      # Recreate content
      .create_clear_test_content("output", staged = TRUE)
      .create_clear_test_content("output", staged = FALSE)

      # Test with clear_output = "never"
      .build_clear_pre(output_run = TRUE, clear_output = "never")
      # With "never", nothing should be cleared by .build_clear_pre_output
      # but cache version directory might still be cleared
      expect_false(.check_dir_cleared("output", staged = FALSE))
    },
    quiet = TRUE,
    force = TRUE
  )
})

# =============================================================================
# Test .dir_clear_pre_staging
# =============================================================================

test_that(".dir_clear_pre_staging clears cache version directory except 'old'", {
  skip_if(.is_test_cran())
  skip_if(.is_test_lite())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  withr::local_envvar(PROJR_BUILD_UUID = "test-pre-clear-docs")
  usethis::with_project(
    path = dir_test,
    code = {
      # Get cache version path (this creates it)
      cache_version_path <- .dir_get_staging(profile = NULL)

      # Ensure cache_version_path exists
      if (!dir.exists(cache_version_path)) {
        dir.create(cache_version_path, recursive = TRUE)
      }

      # Create content in cache version directory
      dir.create(file.path(cache_version_path, "temp"), showWarnings = FALSE)
      file.create(file.path(cache_version_path, "temp", "file.txt"))

      # Create "old" directory with content (this should be preserved)
      old_dir <- file.path(cache_version_path, "old")
      dir.create(old_dir, showWarnings = FALSE)
      file.create(file.path(old_dir, "preserved.txt"))

      # Verify setup
      expect_true(dir.exists(file.path(cache_version_path, "temp")))
      expect_true(dir.exists(old_dir))
      expect_true(file.exists(file.path(old_dir, "preserved.txt")))

      # Clear - this should preserve "old" directory due to dir_exc = "old"
      .dir_clear_pre_staging()

      # "old" directory should be preserved
      expect_true(dir.exists(old_dir))
      expect_true(file.exists(file.path(old_dir, "preserved.txt")))

      # Other directories should be cleared
      expect_false(dir.exists(file.path(cache_version_path, "temp")))
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".dir_clear_pre_staging preserves 'old' and clears staged docs", {
  skip_if(.is_test_cran())
  skip_if(.is_test_lite())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  withr::local_envvar(PROJR_BUILD_UUID = "test-pre-clear-docs")
  usethis::with_project(
    path = dir_test,
    code = {
      cache_version_path <- .dir_get_staging(profile = NULL)

      for (sub in c("temp", "old", "docs", "docs-extra")) {
        path <- file.path(cache_version_path, sub)
        dir.create(path, recursive = TRUE, showWarnings = FALSE)
        file.create(file.path(path, "file.txt"))
      }

      .dir_clear_pre_staging()

      expect_true(file.exists(file.path(cache_version_path, "old", "file.txt")))
      expect_false(dir.exists(file.path(cache_version_path, "temp")))
      expect_false(dir.exists(file.path(cache_version_path, "docs")))
      expect_false(dir.exists(file.path(cache_version_path, "docs-extra")))
    },
    quiet = TRUE,
    force = TRUE
  )
})

# =============================================================================
# Test with multiple output labels
# =============================================================================

test_that(".build_clear_pre clears all output labels", {
  skip_if(.is_test_cran())
  skip_if(.is_test_lite())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  withr::local_envvar(PROJR_BUILD_UUID = "test-pre-clear-docs")
  usethis::with_project(
    path = dir_test,
    code = {
      # Add a second output directory
      .yml_dir_add_label(
        path = "_output2",
        label = "output2",
        profile = "default"
      )

      # Create content in both output directories
      .create_clear_test_content("output", staged = TRUE)
      .create_clear_test_content("output", staged = FALSE)
      .create_clear_test_content("output2", staged = TRUE)
      .create_clear_test_content("output2", staged = FALSE)

      # Clear with "pre"
      .build_clear_pre(output_run = TRUE, clear_output = "pre")

      # Both should be cleared
      expect_true(.check_dir_cleared("output", staged = TRUE))
      expect_true(.check_dir_cleared("output", staged = FALSE))
      expect_true(.check_dir_cleared("output2", staged = TRUE))
      expect_true(.check_dir_cleared("output2", staged = FALSE))
    },
    quiet = TRUE,
    force = TRUE
  )
})

# =============================================================================
# Test edge cases
# =============================================================================

test_that(".build_clear_pre works with non-existent directories", {
  skip_if(.is_test_cran())
  skip_if(.is_test_lite())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  withr::local_envvar(PROJR_BUILD_UUID = "test-pre-clear-docs")
  usethis::with_project(
    path = dir_test,
    code = {
      # Don't create any output directories
      # Should not error
      expect_silent(.build_clear_pre(output_run = TRUE, clear_output = "pre"))
      expect_silent(.build_clear_pre(output_run = TRUE, clear_output = "post"))
      expect_silent(.build_clear_pre(output_run = TRUE, clear_output = "never"))
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_clear_pre preserves nested directory structure", {
  skip_if(.is_test_cran())
  skip_if(.is_test_lite())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  withr::local_envvar(PROJR_BUILD_UUID = "test-pre-clear-docs")
  usethis::with_project(
    path = dir_test,
    code = {
      # Create deeply nested content
      output_path <- projr_path_get_dir("output", staged = FALSE)
      deep_path <- file.path(output_path, "level1", "level2", "level3")
      dir.create(deep_path, recursive = TRUE)
      file.create(file.path(deep_path, "deep_file.txt"))

      # Clear
      .build_clear_pre(output_run = TRUE, clear_output = "pre")

      # Directory should be cleared (all files removed)
      expect_true(.check_dir_cleared("output", staged = FALSE))
    },
    quiet = TRUE,
    force = TRUE
  )
})

# =============================================================================
# Test interaction with PROJR_CLEAR_OUTPUT environment variable
# =============================================================================

test_that(".build_clear_pre respects clear_output parameter over env var", {
  skip_if(.is_test_cran())
  skip_if(.is_test_lite())

  old_val <- Sys.getenv("PROJR_CLEAR_OUTPUT", unset = "")
  on.exit(
    if (nzchar(old_val)) {
      Sys.setenv(PROJR_CLEAR_OUTPUT = old_val)
    } else {
      Sys.unsetenv("PROJR_CLEAR_OUTPUT")
    }
  )

  # Set env var to "never"
  Sys.setenv(PROJR_CLEAR_OUTPUT = "never")

  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  withr::local_envvar(PROJR_BUILD_UUID = "test-pre-clear-docs")
  usethis::with_project(
    path = dir_test,
    code = {
      # Create content
      .create_clear_test_content("output", staged = TRUE)
      .create_clear_test_content("output", staged = FALSE)

      # But pass "pre" directly - should clear
      .build_clear_pre(output_run = TRUE, clear_output = "pre")

      expect_true(.check_dir_cleared("output", staged = TRUE))
      expect_true(.check_dir_cleared("output", staged = FALSE))
    },
    quiet = TRUE,
    force = TRUE
  )
})

# =============================================================================
# Test that docs and docs-* follow output clearing rules in .build_clear_pre
# =============================================================================

test_that(".build_clear_pre clears docs and docs-* according to clear_output", {
  skip_if(.is_test_cran())
  skip_if(.is_test_lite())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  withr::local_envvar(PROJR_BUILD_UUID = "test-pre-clear-docs")
  usethis::with_project(
    path = dir_test,
    code = {
      .yml_dir_add_label(
        path = "docs-extra",
        label = "docs-extra",
        profile = "default"
      )
      labels <- c("docs", "docs-extra")

      .create_clear_test_content(labels, staged = TRUE)
      .create_clear_test_content(labels, staged = FALSE)
      .build_clear_pre(output_run = TRUE, clear_output = "pre")
      for (label in labels) {
        expect_true(.check_dir_cleared(label, staged = TRUE))
        expect_true(.check_dir_cleared(label, staged = FALSE))
      }

      .create_clear_test_content(labels, staged = TRUE)
      .create_clear_test_content(labels, staged = FALSE)
      .build_clear_pre(output_run = TRUE, clear_output = "post")
      for (label in labels) {
        expect_true(.check_dir_cleared(label, staged = TRUE))
        expect_false(.check_dir_cleared(label, staged = FALSE))
      }

      .create_clear_test_content(labels, staged = FALSE)
      .build_clear_pre(output_run = TRUE, clear_output = "never")
      for (label in labels) {
        expect_false(.check_dir_cleared(label, staged = FALSE))
      }
    },
    quiet = TRUE,
    force = TRUE
  )
})
