test_that(".init_prompt_readme writes the README from the metadata", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .dir_get_tmp_random_path()
  if (dir.exists(dir_test)) {
    unlink(dir_test, recursive = TRUE)
  }
  .dir_create(dir_test)
  .test_set()
  withr::defer(.test_unset())
  withr::defer(unlink(dir_test, recursive = TRUE))

  usethis::with_project(
    path = dir_test,
    code = {
      .init_yml_std(TRUE)
      nm_list_metadata <- list(
        pkg = "mytestpackage",
        first = "Test",
        last = "User",
        email = "test@example.com",
        title = "My Test Project"
      )

      # Call .init_prompt_readme
      nm_list_readme <- .init_prompt_readme(nm_list_metadata)

      # Verify README.md exists
      expect_true(file.exists("README.md"))

      # Read README content
      readme <- readLines("README.md", warn = FALSE)

      # The setupmjr-style README, with the metadata as defaults
      expect_identical(readme[[1]], "# My Test Project")
      expect_true(
        "This repository [describe what this repository contains and why]" %in%
          readme
      )
      expect_true("- Test User: test@example.com" %in% readme)
      expect_false(any(grepl("\\{\\{", readme)))

      # Check that answer_readme is numeric, not a list
      expect_true(is.numeric(nm_list_readme$answer_readme))
      expect_false(is.list(nm_list_readme$answer_readme))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that(".init_prompt_readme_create returns numeric not list", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .dir_get_tmp_random_path()
  if (dir.exists(dir_test)) {
    unlink(dir_test, recursive = TRUE)
  }
  .dir_create(dir_test)
  .test_set()
  withr::defer(.test_unset())
  withr::defer(unlink(dir_test, recursive = TRUE))

  usethis::with_project(
    path = dir_test,
    code = {
      # Call .init_prompt_readme_create in fresh directory
      result <- .init_prompt_readme_create()

      # Should return numeric, not list
      expect_true(is.numeric(result))
      expect_false(is.list(result))
      expect_equal(length(result), 1)

      # Should return 2 in test mode (markdown)
      expect_equal(result, 2)
    },
    force = TRUE,
    quiet = TRUE
  )
})
