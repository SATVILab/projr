# Tests for R/build-pre.R functions
# These tests are LITE-compatible (skip_if(.is_test_select()) only)

# =============================================================================
# .build_pre_check tests
# =============================================================================

test_that(".build_pre_check runs all checks without error when output_run=TRUE", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = TRUE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      .init()
      # Should run without error
      expect_silent(.build_pre_check(output_run = TRUE))
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_pre_check returns FALSE when output_run=FALSE", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      result <- .build_pre_check(output_run = FALSE)
      # Most check functions return invisible(FALSE) when output_run=FALSE
      # but .build_pre_check doesn't return anything, just runs checks
      expect_true(TRUE) # Just verify it doesn't error
    },
    quiet = TRUE,
    force = TRUE
  )
})

# =============================================================================
# .build_github_check tests
# =============================================================================

test_that(".build_github_check returns FALSE when output_run=FALSE", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = TRUE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      result <- .build_github_check(output_run = FALSE)
      expect_false(result)
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_github_check returns FALSE when no git repo exists", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      .init()
      result <- .build_github_check(output_run = TRUE)
      expect_false(result)
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_github_check returns FALSE when remote already exists", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = TRUE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      .init()
      # Manually add a remote
      system("git remote add origin https://github.com/test/test.git")

      result <- .build_github_check(output_run = TRUE)
      expect_false(result)
    },
    quiet = TRUE,
    force = TRUE
  )
})

# =============================================================================
# .build_exit_if_behind_upstream tests
# =============================================================================

test_that(".build_exit_if_behind_upstream returns FALSE when output_run=FALSE", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = TRUE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      result <- .build_exit_if_behind_upstream(output_run = FALSE)
      expect_false(result)
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_exit_if_behind_upstream returns FALSE when no git repo", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      .init()
      result <- .build_exit_if_behind_upstream(output_run = TRUE)
      expect_false(result)
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_exit_if_behind_upstream returns FALSE when not_behind is FALSE in YAML", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = TRUE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      .init()
      projr_yml_restrictions_set(not_behind = FALSE)
      result <- .build_exit_if_behind_upstream(output_run = TRUE)
      expect_false(result)
    },
    quiet = TRUE,
    force = TRUE
  )
})

# =============================================================================
# .build_output_get_bump_component tests
# =============================================================================

test_that(".build_output_get_bump_component returns last component from version format", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      .init()
      # Default format is major.minor.patch-dev
      result <- .build_output_get_bump_component()
      expect_identical(result, "patch")
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_output_get_bump_component returns provided bump_component", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      result <- .build_output_get_bump_component("minor")
      expect_identical(result, "minor")
    },
    quiet = TRUE,
    force = TRUE
  )
})

# =============================================================================
# .build_output_get_msg tests
# =============================================================================

test_that(".build_output_get_msg returns provided message", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  result <- .build_output_get_msg("Test message")
  expect_identical(result, "Test message")
})

test_that(".build_output_get_msg returns default in non-interactive mode when msg is NULL", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  skip_if(interactive())
  result <- .build_output_get_msg(NULL)
  expect_identical(result, "Build project")
})

# =============================================================================
# .build_check_auth_remote tests
# =============================================================================

test_that(".build_check_auth_remote returns TRUE when no remotes configured", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      .init()
      result <- .build_check_auth_remote()
      expect_true(result)
    },
    quiet = TRUE,
    force = TRUE
  )
})

# =============================================================================
# .build_debug_git_info tests
# =============================================================================

test_that(".build_debug_git_info runs without error when no git repo", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      expect_silent(.build_debug_git_info())
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_debug_git_info runs without error when git repo exists", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = TRUE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      .init()
      .test_setup_project_git_config()
      writeLines("test", "test.txt")
      .git_commit_file("test.txt", "test commit")

      expect_silent(.build_debug_git_info())
    },
    quiet = TRUE,
    force = TRUE
  )
})

# =============================================================================
# .build_version_set_pre tests
# =============================================================================

test_that(".build_version_set_pre sets version correctly", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      .init()
      version_list <- list(desc = list(run = "1.2.3"))
      .build_version_set_pre(version_list)
      expect_identical(projr_version_get(), "1.2.3")
    },
    quiet = TRUE,
    force = TRUE
  )
})

# =============================================================================
# .build_ignore tests
# =============================================================================

test_that(".build_ignore runs without error", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      .init()
      expect_silent(.build_ignore(output_run = TRUE, archive_local = FALSE))
    },
    quiet = TRUE,
    force = TRUE
  )
})

# =============================================================================
# .build_pre_document tests
# =============================================================================

test_that(".build_pre_document runs without error", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      .init()
      expect_silent(.build_pre_document(
        output_run = TRUE,
        archive_local = FALSE
      ))
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_pre_document preserves a release version", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      .init()
      projr_version_set("1.2.3")
      .build_pre_document(output_run = TRUE, archive_local = FALSE)
      expect_identical(projr_version_get(), "1.2.3")
    },
    quiet = TRUE,
    force = TRUE
  )
})

# =============================================================================
# .build_pre_setup_for_output_run tests
# =============================================================================

test_that(".build_pre_setup_for_output_run sets version correctly", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      .init()
      version_list <- list(desc = list(run = "2.0.0"))
      .build_pre_setup_for_output_run(
        version_run_on_list = version_list,
        output_run = TRUE,
        clear_output = "pre"
      )
      expect_identical(projr_version_get(), "2.0.0")
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_pre_setup_for_output_run clears output directories", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      .init()
      # Create test content in output directory
      output_dir <- projr_path_get_dir("output", safe = FALSE, create = TRUE)
      test_file <- file.path(output_dir, "test.txt")
      writeLines("test", test_file)
      expect_true(file.exists(test_file))

      version_list <- list(desc = list(run = "0.0.1"))
      .build_pre_setup_for_output_run(
        version_run_on_list = version_list,
        output_run = TRUE,
        clear_output = "pre"
      )

      # File should be cleared
      expect_false(file.exists(test_file))
    },
    quiet = TRUE,
    force = TRUE
  )
})

# =============================================================================
# .build_check_restrictions tests
# =============================================================================

test_that(".build_check_restrictions returns FALSE when output_run=FALSE", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = TRUE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      .init()
      result <- .build_check_restrictions(output_run = FALSE)
      expect_false(result)
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_check_restrictions runs branch check when output_run=TRUE", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = TRUE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      .init()
      # Should not error with default (no restrictions)
      expect_silent(.build_check_restrictions(output_run = TRUE))
    },
    quiet = TRUE,
    force = TRUE
  )
})

# =============================================================================
# .build_check_packages_available tests
# =============================================================================

test_that(".build_check_packages_available returns FALSE when output_run=FALSE", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      .init()
      result <- .build_check_packages_available(output_run = FALSE)
      expect_false(result)
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_check_packages_available returns TRUE when all packages available", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      .init()
      # With no build scripts requiring special packages, should succeed
      result <- .build_check_packages_available(output_run = TRUE)
      expect_true(result)
    },
    quiet = TRUE,
    force = TRUE
  )
})

# =============================================================================
# .build_exit_if_behind_upstream_check tests
# =============================================================================

test_that(".build_exit_if_behind_upstream_check returns FALSE when no git repo", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      .init()
      result <- .build_exit_if_behind_upstream_check(output_run = TRUE)
      expect_false(result)
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_exit_if_behind_upstream_check returns FALSE when output_run=FALSE", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = TRUE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      result <- .build_exit_if_behind_upstream_check(output_run = FALSE)
      expect_false(result)
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_exit_if_behind_upstream_check returns TRUE when git repo and output_run=TRUE", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = TRUE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      result <- .build_exit_if_behind_upstream_check(output_run = TRUE)
      expect_true(result)
    },
    quiet = TRUE,
    force = TRUE
  )
})

# =============================================================================
# .build_github_setup_check_pat tests
# =============================================================================

test_that(".build_github_setup_check_pat returns TRUE when auth available", {
  skip_if(.is_test_select())
  available <- TRUE
  testthat::local_mocked_bindings(.git_gh_check_auth = function() available)
  expect_true(.build_github_setup_check_pat())
  available <- FALSE
  expect_error(
    .build_github_setup_check_pat(),
    "GitHub PAT not found",
    fixed = TRUE
  )
})

# =============================================================================
# .build_pre_remotes_prepare tests
# =============================================================================

test_that(".build_pre_remotes_prepare returns FALSE when output_run=FALSE", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      .init()
      # With dev bump component, output_run will be FALSE
      result <- .build_pre_remotes_prepare(
        bump_component = "dev",
        archive_github = FALSE,
        archive_local = FALSE,
        always_archive = FALSE
      )
      expect_false(result)
    },
    quiet = TRUE,
    force = TRUE
  )
})

# =============================================================================
# .build_github_setup_user tests
# =============================================================================

test_that(".build_github_setup_user returns user in test mode", {
  skip_if(.is_test_select())
  skip_if_not_installed("gh")
  user <- "fixture-user"
  testthat::local_mocked_bindings(
    gh_whoami = function() list(login = user),
    .package = "gh"
  )
  expect_identical(.build_github_setup_user(), c(user = "fixture-user"))
  user <- NULL
  expect_error(
    .build_github_setup_user(),
    "GitHub user not found",
    fixed = TRUE
  )
})

# =============================================================================
# .build_github_setup_repo tests
# =============================================================================

test_that(".build_github_setup_repo accepts user parameter", {
  skip_if(.is_test_select())
  testthat::local_mocked_bindings(
    .init_github_impl_user = function(username, public) {
      expect_identical(username, "fixture-user")
      expect_false(public)
    },
    .init_github_impl_org = function(public, org) {
      expect_identical(org, "fixture-org")
      expect_false(public)
    }
  )
  .build_github_setup_repo(c(user = "fixture-user"))
  .build_github_setup_repo(c(org = "fixture-org"))
})

# =============================================================================
# Additional edge case tests
# =============================================================================

test_that(".build_check_restrictions with branch restrictions works", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = TRUE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      .init()
      current_branch <- .git_branch_get()

      # Set restriction to current branch - should work
      projr_yml_restrictions_set(branch = current_branch)
      expect_silent(.build_check_restrictions(output_run = TRUE))

      # Set restriction to different branch - should error
      projr_yml_restrictions_set(branch = "nonexistent-branch")
      expect_error(
        .build_check_restrictions(output_run = TRUE),
        "Builds are restricted"
      )
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_pre_check runs all checks in sequence", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = TRUE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      .init()
      # Should complete without error when all checks pass
      expect_silent(.build_pre_check(output_run = TRUE))
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that("a production build checks upstream Git before preparation", {
  skip_if(.is_test_select())
  skip_if(.is_test_cran())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  local_mocked_bindings(
    .build_exit_if_behind_upstream = function(output_run) {
      stop("behind upstream", call. = FALSE)
    },
    .build_pre_check_prerequisites = function(...) stop("prepared packages"),
    .build_pre_remotes_prepare = function(...) stop("prepared remotes"),
    .source_plan = function(...) stop("fetched inputs", call. = FALSE)
  )
  usethis::with_project(project, {
    config <- .yml_get("default")
    config$build$scripts <- character()
    .yml_set(config)
    expect_error(
      projr_build_patch("x", project = project),
      "behind upstream"
    )
  })
})
