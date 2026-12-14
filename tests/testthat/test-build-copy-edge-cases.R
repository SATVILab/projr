# Test edge cases for build copy operations
# These tests verify that .build_copy_to_final handles various edge cases correctly

test_that(".build_copy_to_final handles empty staged directories gracefully", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)

  usethis::with_project(
    path = dir_test,
    code = {
      # Create empty staged directory
      staged_dir <- projr_path_get_dir("output", staged = TRUE)
      final_dir_path <- projr_path_get_dir(
        "output",
        staged = FALSE,
        create = FALSE
      )

      # Remove any existing files
      if (dir.exists(staged_dir)) {
        unlink(file.path(staged_dir, "*"), recursive = TRUE)
      }
      if (dir.exists(final_dir_path)) {
        unlink(final_dir_path, recursive = TRUE)
      }

      # Ensure staged directory exists but is empty
      dir.create(staged_dir, showWarnings = FALSE, recursive = TRUE)
      expect_true(dir.exists(staged_dir))
      expect_equal(length(list.files(staged_dir)), 0)

      # Call .build_copy_to_final - should not fail, should skip empty directory
      result <- .build_copy_to_final(output_run = TRUE)

      # Should return TRUE (success)
      expect_true(result)

      # Final directory should not be created for empty staged directory
      # (or if created, should be empty)
      if (dir.exists(final_dir_path)) {
        expect_equal(length(list.files(final_dir_path)), 0)
      }
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_copy_to_final handles non-existent staged directories gracefully", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)

  usethis::with_project(
    path = dir_test,
    code = {
      # Remove staged directory if it exists
      staged_dir <- projr_path_get_dir("output", staged = TRUE, create = FALSE)
      if (dir.exists(staged_dir)) {
        unlink(staged_dir, recursive = TRUE)
      }

      # Verify staged directory doesn't exist
      expect_false(dir.exists(staged_dir))

      # Call .build_copy_to_final - should not fail
      result <- .build_copy_to_final(output_run = TRUE)

      # Should return TRUE (success) even though nothing was copied
      expect_true(result)
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_copy_to_final successfully copies when files exist", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)

  usethis::with_project(
    path = dir_test,
    code = {
      # Create files in staged directory
      file.create(projr_path_get("output", "test1.txt", staged = TRUE))
      file.create(projr_path_get("output", "test2.txt", staged = TRUE))
      writeLines(
        "content",
        projr_path_get("output", "test1.txt", staged = TRUE)
      )
      writeLines(
        "more content",
        projr_path_get("output", "test2.txt", staged = TRUE)
      )

      staged_dir <- projr_path_get_dir("output", staged = TRUE, create = FALSE)
      final_dir <- projr_path_get_dir("output", staged = FALSE, create = FALSE)

      # Remove final directory to ensure clean state
      if (dir.exists(final_dir)) {
        unlink(final_dir, recursive = TRUE)
      }

      # Verify files exist in staged directory
      expect_true(file.exists(file.path(staged_dir, "test1.txt")))
      expect_true(file.exists(file.path(staged_dir, "test2.txt")))

      # Call .build_copy_to_final
      # browser()
      # debugonce(.dir_move_no_exc)
      result <- suppressMessages(.build_copy_to_final(output_run = TRUE))

      # Should return TRUE
      expect_true(result)

      # Files should now be in final directory

      expect_true(dir.exists(final_dir))
      expect_true(file.exists(file.path(final_dir, "test1.txt")))
      expect_true(file.exists(file.path(final_dir, "test2.txt")))

      # Verify content was preserved
      expect_equal(readLines(file.path(final_dir, "test1.txt")), "content")
      expect_equal(
        readLines(file.path(final_dir, "test2.txt")),
        "more content"
      )
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_copy_to_final shows informative messages when copying", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)

  usethis::with_project(
    path = dir_test,
    code = {
      # Create a file in staged directory
      file.create(projr_path_get("output", "test.txt", staged = TRUE))

      # Capture messages
      messages <- capture.output(
        {
          result <- .build_copy_to_final(output_run = TRUE)
        },
        type = "message"
      )

      # Should have informative message about copying
      expect_true(any(grepl("Copied.*output", messages)))
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_copy_to_final returns FALSE for dev builds", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)

  usethis::with_project(
    path = dir_test,
    code = {
      # Create files in staged directory
      file.create(projr_path_get("output", "test.txt", staged = TRUE))

      # For dev builds (output_run = FALSE), should return FALSE without copying
      result <- .build_copy_to_final(output_run = FALSE)

      # Should return FALSE for dev builds
      expect_false(result)

      # Files should remain in staged directory
      staged_dir <- projr_path_get_dir("output", staged = TRUE, create = FALSE)
      expect_true(file.exists(file.path(staged_dir, "test.txt")))
    },
    quiet = TRUE,
    force = TRUE
  )
})
