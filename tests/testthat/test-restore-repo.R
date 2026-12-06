# Dedicated Tests for projr_restore_repo() and projr_restore_repo_wd()
#
# This file tests repository restoration functionality:
# - projr_restore_repo(): Clones a GitHub repository and restores its content
# - projr_restore_repo_wd(): Convenience wrapper that clones into current directory
#
# Tests focus on:
# - Parameter validation for all inputs
# - Error handling for invalid inputs
# - Integration with .git_clone() and projr_source()
# - Edge cases and failure scenarios

# =============================================================================
# Parameter Validation Tests for projr_restore_repo
# =============================================================================

test_that("projr_restore_repo validates repo parameter correctly", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())

  # NULL repo
  expect_error(
    projr_restore_repo(repo = NULL),
    "repo must be given"
  )

  # Non-character repo
  expect_error(
    projr_restore_repo(repo = 123),
    "repo must be a non-empty string"
  )

  # Empty vector
  expect_error(
    projr_restore_repo(repo = character(0)),
    "repo must be a non-empty string"
  )

  # Multiple values
  expect_error(
    projr_restore_repo(repo = c("repo1", "repo2")),
    "repo must be a non-empty string"
  )

  # Empty string
  expect_error(
    projr_restore_repo(repo = ""),
    "repo must be a non-empty string"
  )
})

test_that("projr_restore_repo validates path parameter correctly", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())

  # Non-character path (when not NULL)
  expect_error(
    projr_restore_repo(repo = "test/repo", path = 123),
    "path must be a non-empty string"
  )

  # Multiple values
  expect_error(
    projr_restore_repo(repo = "test/repo", path = c("path1", "path2")),
    "path must be a non-empty string"
  )

  # Empty string
  expect_error(
    projr_restore_repo(repo = "test/repo", path = ""),
    "path must be a non-empty string"
  )
})

test_that("projr_restore_repo validates label parameter correctly", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())

  # Non-character label
  expect_error(
    projr_restore_repo(repo = "test/repo", label = 123),
    "label must be a non-empty character vector"
  )

  # Empty vector
  expect_error(
    projr_restore_repo(repo = "test/repo", label = character(0)),
    "label must be a non-empty character vector"
  )
})

test_that("projr_restore_repo validates remote parameter correctly", {
  skip_if(.is_test_select())
  expect_error(
    projr_restore_repo(repo = "test/repo", remote = 123),
    "remote must be a non-empty string"
  )
  expect_error(
    projr_restore_repo(repo = "test/repo", remote = c("a", "b")),
    "remote must be a non-empty string"
  )
})

test_that("projr_restore_repo validates version parameter before cloning", {
  skip_if(.is_test_select())
  cloned <- FALSE
  testthat::local_mocked_bindings(
    .git_clone = function(...) {
      cloned <<- TRUE
      stop("should not clone")
    }
  )
  expect_error(
    projr_restore_repo(repo = "test/repo", version = 123),
    "version must be a non-empty string"
  )
  expect_error(
    projr_restore_repo(repo = "test/repo", version = ""),
    "version must be a non-empty string"
  )
  expect_error(
    projr_restore_repo(repo = "test/repo", version = c("0.1.0", "0.2.0")),
    "version must be a non-empty string"
  )
  expect_error(
    projr_restore_repo(repo = "test/repo", version = "not-a-version"),
    "version must be latest, current or an x, x.y or x.y.z version"
  )
  expect_error(
    projr_restore_repo_wd(repo = "test/repo", version = "not-a-version"),
    "version must be latest, current or an x, x.y or x.y.z version"
  )
  expect_false(cloned)
})

test_that("repo restoration clones into the requested path and forwards selections", {
  skip_if(.is_test_select())
  skip_if_not_installed("gert")
  remote <- .test_setup_project()
  parent <- withr::local_tempdir()
  expect_error(projr_restore_repo_wd(NULL), "repo must be given")
  labels <- c("raw-data", "output")
  received <- NULL
  testthat::local_mocked_bindings(
    .git_clone = function(repo, path) {
      stopifnot(repo == "fixture/project")
      gert::git_clone(remote, path)
    },
    projr_source = function(label, remote, version, cue, conflict) {
      expect_true(file.exists("_projr.yml"))
      received <<- list(
        label,
        remote,
        version,
        cue,
        conflict,
        normalizePath(".")
      )
      invisible(TRUE)
    }
  )
  withr::with_dir(parent, {
    expect_true(projr_restore_repo(
      "fixture/project",
      "one",
      labels,
      remote = "local:archive",
      version = "0.1.0"
    ))
    expect_identical(
      received,
      list(
        labels,
        "local:archive",
        "0.1.0",
        "always",
        "error",
        normalizePath("one")
      )
    )
    dir.create("two")
    withr::with_dir("two", {
      expect_true(projr_restore_repo_wd(
        "fixture/project",
        remote = "archive",
        version = "0.2.0"
      ))
      expect_identical(
        received,
        list(NULL, "archive", "0.2.0", "always", "error", normalizePath("."))
      )
    })
  })
})

test_that("repo restoration reports failures and restores the working directory", {
  skip_if(.is_test_select())
  parent <- withr::local_tempdir()
  testthat::local_mocked_bindings(
    .git_clone = function(repo, path) {
      if (repo == "fixture/missing") stop("repository missing")
    },
    projr_source = function(...) stop("restore failed")
  )
  withr::with_dir(parent, {
    expect_false(projr_restore_repo("fixture/missing"))
    dir.create("clone")
    expect_false(projr_restore_repo("fixture/project", "clone"))
    expect_identical(normalizePath("."), normalizePath(parent))
  })
})

test_that("short GitHub clone names use the authenticated owner", {
  skip_if(.is_test_select())
  skip_if_not_installed("gh")
  user <- "fixture"
  testthat::local_mocked_bindings(
    gh_whoami = function() list(login = user),
    .package = "gh"
  )
  testthat::local_mocked_bindings(
    .auth_check_github = function(...) TRUE,
    .git_system_get = function() "git",
    .git_clone_git = function(repo, path) c(repo, path)
  )
  expect_identical(
    .git_clone("project", "clone"),
    c("fixture/project", "clone")
  )
  user <- NULL
  expect_error(.git_clone("project"), "GitHub user not found", fixed = TRUE)
})

test_that("projr_restore_repo restores exact version, earlier unchanged snapshot, and fails cleanly on missing version", {
  skip_if(.is_test_select())
  skip_if_not_installed("gert")
  .test_local_github_releases("archive", repo = "fixture/project")

  producer <- .test_setup_project(git = TRUE, rm_engine = TRUE)
  withr::with_dir(producer, {
    config <- .yml_get("default")
    config$directories[["raw-static"]] <- list(path = "_raw_static")
    config$remotes <- list(
      github = list(
        archive = list(repo = "fixture/project", tag = "archive")
      )
    )
    config$build$dest <- "archive"
    config$build$scripts <- character()
    config$build$git <- list(commit = TRUE, push = FALSE)
    .yml_set(config)

    fs::dir_create(c("_raw_data", "_raw_static"))
    writeLines("raw-v1", "_raw_data/data.txt")
    writeLines("static-v1", "_raw_static/fixed.txt")
    projr_build_patch("First release", project = producer)

    # Change only raw-data in v0.0.2; raw-static stays unchanged (supplied by v0.0.1 snapshot)
    writeLines("raw-v2", "_raw_data/data.txt")
    projr_build_patch("Second release", project = producer)
  })

  parent <- withr::local_tempdir()
  testthat::local_mocked_bindings(
    .git_clone = function(repo, path) {
      stopifnot(repo == "fixture/project")
      gert::git_clone(producer, path)
    }
  )

  withr::with_dir(parent, {
    # Exact earlier version 0.0.1
    expect_true(projr_restore_repo(
      "fixture/project",
      path = "clone-v1",
      remote = "github:archive",
      version = "0.0.1"
    ))
    expect_identical(readLines("clone-v1/_raw_data/data.txt"), "raw-v1")
    expect_identical(readLines("clone-v1/_raw_static/fixed.txt"), "static-v1")

    # Exact later version 0.0.2 where raw-static is unchanged (supplied by 0.0.1 snapshot)
    dir.create("clone-v2")
    withr::with_dir("clone-v2", {
      expect_true(projr_restore_repo_wd(
        "fixture/project",
        remote = "github:archive",
        version = "0.0.2"
      ))
      expect_identical(readLines("_raw_data/data.txt"), "raw-v2")
      expect_identical(readLines("_raw_static/fixed.txt"), "static-v1")
    })

    # Missing version: clear error message, returns FALSE, no partial install
    msgs <- character()
    res <- withCallingHandlers(
      projr_restore_repo(
        "fixture/project",
        path = "clone-missing",
        remote = "github:archive",
        version = "9.9.9"
      ),
      message = function(m) {
        msgs <<- c(msgs, conditionMessage(m))
        invokeRestart("muffleMessage")
      }
    )
    expect_false(res)
    expect_true(any(grepl(
      "9\\.9\\.9|not found|No matching|Error in projr_restore_repo",
      msgs
    )))
    expect_false(file.exists("clone-missing/_raw_data/data.txt"))
    expect_false(file.exists("clone-missing/_raw_static/fixed.txt"))
  })
})
