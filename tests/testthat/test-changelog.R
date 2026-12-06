test_that("the generated changelog can be rebuilt from versioned records", {
  skip_if(.is_test_select())
  project <- .test_setup_project(git = FALSE, set_env_var = FALSE)
  usethis::with_project(
    project,
    {
      writeLines("Historical changelog", "CHANGELOG.md")
      expect_identical(
        projr_changelog(regenerate = TRUE),
        "Historical changelog"
      )
      dir.create(".projr/legacy", recursive = TRUE)
      expect_true(file.rename("CHANGELOG.md", ".projr/legacy/CHANGELOG.md"))
      for (version in c("2.0.0", "1.9.0", "1.10.0")) {
        .buildlog_add(
          msg = paste("Release", version),
          bump_component = "patch",
          version_run_on_list = list(desc = list(success = version)),
          total_time = 1
        )
      }

      generated <- projr_changelog()
      expect_false(file.exists("CHANGELOG.md"))
      expect_match(tail(generated, 1), "[.]projr/legacy/CHANGELOG.md")
      expect_identical(
        grep("^  - Release", generated, value = TRUE),
        paste("  - Release", c("2.0.0", "1.10.0", "1.9.0"))
      )

      writeLines(c("<<<<<<< HEAD", "=======", ">>>>>>> branch"), "CHANGELOG.md")
      expect_identical(projr_changelog(regenerate = TRUE), generated)
      expect_identical(readLines("CHANGELOG.md"), generated)
      expect_identical(
        readLines(".projr/legacy/CHANGELOG.md"),
        "Historical changelog"
      )
    },
    force = TRUE,
    quiet = TRUE
  )
})
