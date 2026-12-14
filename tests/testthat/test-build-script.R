test_that(".script_run errors when file doesn't exist", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      # Test with non-existent file
      expect_error(
        .script_run("non-existent-script.R"),
        "does not exist"
      )
    }
  )
})

test_that(".script_run executes script in isolated environment", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      # Create a test script that sets variables
      cat("test_var <- 'isolated'; test_num <- 42", file = "test-script.R")

      # Ensure variables don't exist in global env
      if (exists("test_var", inherits = FALSE)) {
        rm(test_var)
      }
      if (exists("test_num", inherits = FALSE)) {
        rm(test_num)
      }

      # Run script
      .script_run("test-script.R")

      # Variables should NOT be in global environment
      expect_false(exists("test_var", inherits = FALSE))
      expect_false(exists("test_num", inherits = FALSE))

      # Clean up
      unlink("test-script.R")
    }
  )
})

test_that(".script_run returns invisible NULL", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      # Create a simple script
      cat("x <- 1", file = "simple.R")

      # Run and check return value
      result <- .script_run("simple.R")
      expect_null(result)

      # Clean up
      unlink("simple.R")
    }
  )
})
