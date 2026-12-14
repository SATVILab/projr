test_that("profile.renv parsing and precedence work", {
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      withr::local_envvar(c(
        PROJR_PROFILE = NA,
        PROJR_RUN_CONFIG = NA,
        RENV_PROFILE = NA
      ))
      yml <- .yml_get_default_raw()
      yml$profile <- list(renv = "analysis")
      yaml::write_yaml(yml, "_projr.yml")

      # Default file sets profile.renv
      info <- .profile_renv_resolve()
      expect_identical(info$profile, "analysis")
      expect_match(info$source, "_projr.yml")
      expect_true(info$configured)

      # Null entry in _projr-local.yml falls through to _projr.yml
      writeLines("profile: {renv: ~}", "_projr-local.yml")
      info <- .profile_renv_resolve()
      expect_identical(info$profile, "analysis")
      expect_match(info$source, "_projr.yml")

      # _projr-local.yml overrides _projr.yml
      writeLines("profile: {renv: local-env}", "_projr-local.yml")
      info <- .profile_renv_resolve()
      expect_identical(info$profile, "local-env")
      expect_match(info$source, "_projr-local.yml")
      expect_true(info$configured)

      # RENV_PROFILE overrides both files
      withr::with_envvar(c(RENV_PROFILE = "env-prof"), {
        info <- .profile_renv_resolve()
        expect_identical(info$profile, "env-prof")
        expect_identical(info$source, "RENV_PROFILE")
      })

      # Explicit "default" in _projr-local.yml overrides _projr.yml
      writeLines("profile: {renv: default}", "_projr-local.yml")
      info <- .profile_renv_resolve()
      expect_identical(info$profile, "default")
      expect_match(info$source, "_projr-local.yml")
    }
  )
})

test_that("profile.renv validates before modifying files and scopes child R sessions", {
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      withr::local_envvar(c(
        PROJR_PROFILE = NA,
        PROJR_RUN_CONFIG = NA,
        RENV_PROFILE = "caller-profile",
        RENV_PATHS_LIBRARY = NA,
        RENV_PATHS_LIBRARY_ROOT = NA,
        RENV_PATHS_RENV = NA
      ))
      local_mocked_bindings(project = function(...) NULL, .package = "renv")

      # Non-renv project with RENV_PROFILE set in env still skips renv
      writeLines(
        c(
          "directories: {cache: {path: _tmp}, output: {path: _output}}",
          "build: {steps: [], git: false}"
        ),
        "_projr.yml"
      )
      expect_true(projr_build_dev(project = dir_test))
      expect_identical(Sys.getenv("RENV_PROFILE"), "caller-profile")

      # Configured profile.renv with no lockfile or activation fails before modifying files
      writeLines(
        c(
          "profile: {renv: missing}",
          "directories: {cache: {path: _tmp}, output: {path: _output}}",
          "build: {steps: [], git: false}"
        ),
        "_projr.yml"
      )
      unlink(".gitignore")
      withr::with_envvar(c(RENV_PROFILE = NA), {
        expect_error(
          projr_build_dev(project = dir_test),
          "renv profile 'missing'.*has no lockfile"
        )
        expect_identical(
          Sys.getenv("RENV_PROFILE", unset = NA_character_),
          NA_character_
        )
      })
      expect_false(file.exists(".gitignore"))
      expect_identical(Sys.getenv("RENV_PROFILE"), "caller-profile")

      # Valid renv profile sets RENV_PROFILE and library in child callr session
      # and restores caller session on exit
      fs::dir_create(file.path("renv", "profiles", "analysis"))
      profile_lib <- withr::with_envvar(
        c(RENV_PROFILE = "analysis"),
        renv::paths$library(project = dir_test)
      )
      fs::dir_create(profile_lib)
      writeLines("{}", file.path("renv", "profiles", "analysis", "renv.lock"))
      writeLines(
        c(
          "profile: {renv: analysis}",
          "directories: {cache: {path: _tmp}, output: {path: _output}}",
          "build: {steps: [check.R], git: false}"
        ),
        "_projr.yml"
      )
      writeLines(
        c(
          'out <- file.path(projr::projr_path_get_dir("output"), "env.txt")',
          'writeLines(c(Sys.getenv("RENV_PROFILE"), .libPaths()[1]), out)'
        ),
        "check.R"
      )
      before_libs <- .libPaths()
      withr::with_envvar(c(RENV_PROFILE = NA), {
        expect_true(projr_build_dev(project = dir_test))
        expect_identical(
          Sys.getenv("RENV_PROFILE", unset = NA_character_),
          NA_character_
        )
        expect_identical(.libPaths(), before_libs)
      })
      recorded <- readLines(file.path(
        projr_path_get_dir("output", staged = TRUE),
        "env.txt"
      ))
      expect_identical(recorded[[1]], "analysis")
      expect_identical(
        normalizePath(recorded[[2]], winslash = "/"),
        normalizePath(profile_lib, winslash = "/")
      )
    }
  )
})

test_that("production build snapshots profile.renv lockfile and projr_reproduce restores it", {
  skip_if(.is_test_lite())
  skip_if(.is_test_cran())
  skip_if_not_installed("renv")

  dir_test <- withr::local_tempdir()
  withr::local_envvar(c(
    PROJR_PROFILE = NA,
    PROJR_RUN_CONFIG = NA,
    RENV_PROFILE = "caller-before",
    RENV_PATHS_LIBRARY = NA,
    RENV_PATHS_LIBRARY_ROOT = NA,
    RENV_PATHS_RENV = NA,
    GIT_AUTHOR_NAME = "Test User",
    GIT_AUTHOR_EMAIL = "test@example.com",
    GIT_COMMITTER_NAME = "Test User",
    GIT_COMMITTER_EMAIL = "test@example.com"
  ))
  usethis::with_project(
    path = dir_test,
    force = TRUE,
    quiet = TRUE,
    code = {
      before_libs <- .libPaths()
      writeLines(
        c(
          "profile: research",
          "directories:",
          "  raw-data: {path: _raw_data}",
          "  cache: {path: _tmp}",
          "  output: {path: _output}",
          "  docs: {path: docs}",
          "build:",
          "  steps: [analysis.R]",
          "  r-packages: {snapshot: true}",
          "  readme: false",
          "  git: {commit: true, add-untracked: true, push: false}"
        ),
        "_projr.yml"
      )
      writeLines("profile: {renv: analysis}", "_projr-research.yml")
      .git_init()
      # Initialize a real renv profile ("analysis") with no root renv.lock
      withr::with_envvar(c(RENV_PROFILE = NA), {
        renv::activate(project = dir_test, profile = "analysis")
      })
      # Let the fresh clone restore renv itself from a local package source.
      profile_lib <- withr::with_envvar(
        c(RENV_PROFILE = "analysis"),
        renv::paths$library(project = dir_test)
      )
      description <- .project_write_path(
        file.path(profile_lib, "renv", "DESCRIPTION"),
        root = dir_test
      )
      # Restore can rewrite metadata. Dereference links and drop read-only modes.
      source_root <- withr::local_tempdir()
      stopifnot(file.copy(
        dirname(description),
        source_root,
        recursive = TRUE,
        copy.mode = FALSE
      ))
      Sys.chmod(description, "0600")
      desc::desc_set(
        RemoteType = "local",
        RemoteUrl = file.path(source_root, "renv"),
        file = description
      )
      profile_dir <- file.path(dir_test, "renv", "profiles", "analysis")
      expect_true(dir.exists(profile_dir))
      expect_false(file.exists(file.path(dir_test, "renv.lock")))
      writeLines(
        c(
          'dir.create("_output", recursive = TRUE, showWarnings = FALSE)',
          'writeLines(Sys.getenv("RENV_PROFILE"), file.path("_output", "prof.txt"))'
        ),
        "analysis.R"
      )
      # Commit initial project files
      .git_commit_all("Initial setup", add_untracked = TRUE)

      # Run a real production build with renv snapshotting enabled
      withr::local_envvar(c(R_PKG_TEST_IN_PROGRESS = NA))
      withr::with_envvar(c(RENV_PROFILE = NA), {
        expect_true(projr_build_patch(
          msg = "Profile build",
          project = dir_test
        ))
        expect_identical(
          Sys.getenv("RENV_PROFILE", unset = NA_character_),
          NA_character_
        )
        expect_identical(.libPaths(), before_libs)
      })

      profile_lock <- file.path(profile_dir, "renv.lock")
      expect_true(file.exists(profile_lock))
      expect_false(file.exists(file.path(dir_test, "renv.lock")))
      expect_identical(
        readLines(file.path(dir_test, "_output", "prof.txt")),
        "analysis"
      )
      record <- projr_buildlog()
      expect_identical(record$profile, "research")
      expect_identical(record$renv_profile, "analysis")

      # Reproduce from the committed repo; caller RENV_PROFILE must stay unchanged
      replay_dir <- withr::local_tempdir()
      result <- projr_reproduce(
        repo = dir_test,
        version = record$version,
        path = replay_dir
      )
      expect_true(result$exact)
      expect_identical(result$dependencies$method, "renv")
      expect_true(result$dependencies$pinned)
      expect_identical(result$dependencies$renv_profile, "analysis")
      locked <- renv::lockfile_read(profile_lock)$Packages$renv
      packages <- result$dependencies$packages
      expect_identical(
        packages$version[packages$package == "renv"],
        locked$Version
      )
      expect_identical(
        readLines(file.path(replay_dir, "_output", "prof.txt")),
        "analysis"
      )
      expect_identical(Sys.getenv("RENV_PROFILE"), "caller-before")
    }
  )
})
