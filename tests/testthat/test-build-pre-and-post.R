# Tests for R/build-pre_and_post.R functions

# =============================================================================
# .build_renv_snapshot tests
# =============================================================================

test_that(".build_renv_snapshot returns FALSE when output_run is FALSE", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      result <- .build_renv_snapshot(output_run = FALSE)
      expect_false(result)
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_renv_snapshot returns FALSE in test environment", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      result <- .build_renv_snapshot(output_run = TRUE)
      expect_false(result)
    },
    quiet = TRUE,
    force = TRUE
  )
})

# =============================================================================
# .build_git_check tests
# =============================================================================

test_that(".build_git_check returns FALSE when output_run is FALSE", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      result <- .build_git_check(output_run = FALSE)
      expect_false(result)
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_git_check returns FALSE when git commit is FALSE in YAML", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = TRUE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      .init()
      projr_yml_git_set(commit = FALSE)
      result <- .build_git_check(output_run = TRUE)
      expect_false(result)
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_git_check returns TRUE when git commit is TRUE in YAML", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = TRUE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      .init()
      projr_yml_git_set(commit = TRUE)
      result <- .build_git_check(output_run = TRUE)
      expect_true(result)
    },
    quiet = TRUE,
    force = TRUE
  )
})

# =============================================================================
# .build_git_commit_get_msg tests
# =============================================================================

test_that(".build_git_commit_get_msg returns pre-build message for pre stage", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      .init()
      result <- .build_git_commit_get_msg(msg = "test message", stage = "pre")
      expect_identical(result, "Snapshot pre-build")
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_git_commit_get_msg returns post-build message for post stage", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      .init()
      projr_version_set("1.2.3")
      result <- .build_git_commit_get_msg(msg = "test message", stage = "post")
      expect_match(result, "Build v1.2.3: test message")
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_git_commit_get_msg handles empty message for post stage", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      .init()
      projr_version_set("0.0.1")
      result <- .build_git_commit_get_msg(msg = "", stage = "post")
      expect_match(result, "Build v0.0.1:")
    },
    quiet = TRUE,
    force = TRUE
  )
})

# =============================================================================
# .build_git_commit tests
# =============================================================================

test_that(".build_git_commit returns FALSE when output_run is FALSE", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = TRUE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      result <- .build_git_commit(
        output_run = FALSE,
        bump_component = "patch",
        version_run_on_list = NULL,
        stage = "pre",
        msg = "test"
      )
      expect_false(result)
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_git_commit returns FALSE when git commit is disabled", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = TRUE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      .init()
      projr_yml_git_set(commit = FALSE)
      result <- .build_git_commit(
        output_run = TRUE,
        bump_component = "patch",
        version_run_on_list = NULL,
        stage = "pre",
        msg = "test"
      )
      expect_false(result)
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_git_commit errors when git repo missing but commits requested", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      .init()
      projr_yml_git_set(commit = TRUE)
      expect_error(
        .build_git_commit(
          output_run = TRUE,
          bump_component = "patch",
          version_run_on_list = NULL,
          stage = "pre",
          msg = "test"
        ),
        "Git commits requested but no Git directory found"
      )
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_git_commit works with valid git repo", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = TRUE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      .init()
      .test_setup_project_git_config()
      projr_yml_git_set(commit = TRUE)

      # Create a file to commit
      writeLines("test content", "test.txt")

      withr::local_envvar(c(PROJR_OUTPUT_LEVEL = "std"))
      expect_message(
        .build_git_commit(
          output_run = TRUE,
          bump_component = "patch",
          version_run_on_list = NULL,
          stage = "pre",
          msg = "test"
        ),
        "Created Git commit for the pre stage"
      )
    },
    quiet = TRUE,
    force = TRUE
  )
})

# =============================================================================
# .build_git_push tests
# =============================================================================

test_that(".build_git_push returns FALSE when output_run is FALSE", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = TRUE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      result <- .build_git_push(output_run = FALSE)
      expect_false(result)
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_git_push returns FALSE when git push is disabled in YAML", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = TRUE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      .init()
      projr_yml_git_set(push = FALSE)
      result <- .build_git_push(output_run = TRUE)
      expect_false(result)
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_git_push errors when no git repo exists", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      .init()
      projr_yml_git_set(commit = TRUE, push = TRUE)
      expect_error(
        .build_git_push(output_run = TRUE),
        "No git repository detected but needed based on settings"
      )
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_git_push requires an upstream to accept the build", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = TRUE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      .init()
      .test_setup_project_git_config()
      projr_yml_git_set(push = TRUE)

      expect_error(
        .build_git_push(output_run = TRUE),
        "No upstream remote detected"
      )
    },
    quiet = TRUE,
    force = TRUE
  )
})
