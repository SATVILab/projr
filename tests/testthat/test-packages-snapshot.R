.snapshot_project <- function(env = parent.frame()) {
  root <- normalizePath(
    withr::local_tempdir(.local_envir = env),
    winslash = "/"
  )
  withr::local_dir(root, .local_envir = env)
  withr::local_envvar(
    c(
      R_PKG_TEST_IN_PROGRESS = NA,
      PROJR_PROFILE = NA,
      PROJR_RUN_CONFIG = NA,
      RENV_PROFILE = NA,
      RENV_PROJECT = NA,
      RENV_PATHS_LOCKFILE = NA,
      RENV_PATHS_ROOT = file.path(tempdir(), "build-snapshot-cache")
    ),
    .local_envir = env
  )
  writeLines("build: {git: false, steps: []}", "_projr.yml")
  root
}

test_that("optional renvvv is offered once in interactive preparation only", {
  .snapshot_project()
  withr::local_envvar(c(PROJR_AUTO_INSTALL = NA))
  library <- withr::local_tempdir()
  fs::dir_create(file.path(library, "renvvv", "Meta"))
  writeLines(
    c("Package: renvvv", "Version: 0.12.0"),
    file.path(library, "renvvv", "DESCRIPTION")
  )
  info <- file.path(library, "renvvv", "Meta", "nsInfo.rds")
  saveRDS(list(exports = "renv3_restore"), info)
  prompts <- character()
  accept <- interactive <- FALSE
  local_mocked_bindings(
    .packages_snapshot_tools = function() library,
    .is_interactive_and_not_test = function() interactive,
    .build_install_ask = function(message) {
      prompts <<- c(prompts, message)
      accept
    },
    .packages_snapshot_install = function() {
      saveRDS(list(exports = "renv3_snapshot"), info)
    }
  )
  expect_false(.packages_renvvv_available())
  expect_true(.build_check_packages_available(TRUE, list()))
  expect_length(prompts, 0)
  expect_identical(.packages_snapshot()$tool, "pak")
  interactive <- TRUE
  expect_true(projr_build_check_packages()$available)
  expect_false(.build_check_packages_available(FALSE, list()))
  expect_length(prompts, 0)
  expect_true(.build_check_packages_available(TRUE, list()))
  expect_false(.packages_renvvv_available())
  expect_match(prompts[1], "Otherwise use pak")
  writeLines("{}", "renv.lock")
  expect_identical(.packages_snapshot_fallback(), "renv")
  accept <- TRUE
  expect_true(.build_check_packages_available(TRUE, list()))
  expect_match(prompts[2], "Otherwise use renv")
  expect_true(.packages_renvvv_available())
  expect_true(.build_check_packages_available(TRUE, list()))
  unlink(info)
  writeLines("build: {git: false, r-packages: {snapshot: false}}", "_projr.yml")
  expect_true(.build_check_packages_available(TRUE, list()))
  expect_length(prompts, 2)
})

test_that("omitting or enabling snapshot gives each tool the same failure policy", {
  .snapshot_project()
  local_mocked_bindings(
    .packages_renvvv_available = function() FALSE,
    .packages_dependencies = function(...) stop("offline metadata")
  )
  for (tool in c("renv", "renvvv", "pak")) {
    for (enabled in list(NULL, TRUE, FALSE)) {
      for (policy in list("auto", TRUE, FALSE)) {
        yaml::write_yaml(
          list(
            build = if (is.null(enabled)) {
              list(git = FALSE)
            } else {
              list(`r-packages` = list(snapshot = enabled))
            },
            settings = list(
              r = list(
                packages = list(
                  tool = tool,
                  `must-work` = list(snapshot = policy)
                )
              )
            )
          ),
          "_projr.yml"
        )
        for (phase in c("pre", "post")) {
          if (isFALSE(enabled)) {
            expect_false(.build_renv_snapshot(TRUE, phase))
          } else if (isTRUE(policy)) {
            expect_error(
              .build_renv_snapshot(TRUE, phase),
              paste("snapshot", phase, "failed")
            )
          } else {
            expect_warning(
              .build_renv_snapshot(TRUE, phase),
              paste("snapshot", phase, "failed")
            )
          }
        }
      }
    }
  }
  expect_false(.build_renv_snapshot(FALSE))
  writeLines("build: {renv: true}", "_projr.yml")
  expect_error(projr_yml_check(), "renv")
})

test_that("native renv prechecks, standalone timing and partial preparation protect pins", {
  skip_if(.is_test_cran())
  root <- .snapshot_project()
  writeLines(
    c(
      "build: {git: false, r-packages: {snapshot: false}}",
      "settings: {r: {packages: {tool: renv, snapshot: post}}}"
    ),
    "_projr.yml"
  )
  dir.create("renv")
  file.create("renv/activate.R")
  writeLines("digest::digest('x')", "analysis.R")
  expect_false(.build_renv_snapshot(TRUE))
  result <- projr_packages_snapshot()
  expect_identical(result$lockfile, "renv.lock")
  expect_true("digest" %in% names(renv::lockfile_read("renv.lock")$Packages))
  before <- .pub_file_bytes("renv.lock")
  writeLines("library(projrAbsentSnapshotFixture)", "analysis.R")
  expect_error(projr_packages_snapshot(), "projrAbsentSnapshotFixture")
  writeLines(
    c(
      "build: {git: false}",
      "settings: {r: {packages: {tool: renv, snapshot: post}}}"
    ),
    "_projr.yml"
  )
  expect_warning(
    .build_renv_snapshot(TRUE, "pre"),
    "projrAbsentSnapshotFixture"
  )
  expect_warning(
    .build_renv_snapshot(TRUE, "post"),
    "projrAbsentSnapshotFixture"
  )
  expect_identical(.pub_file_bytes("renv.lock"), before)
  writeLines(
    c("Package: localfixture", "Version: 1.0", "Imports: digest"),
    "DESCRIPTION"
  )
  renv::settings$snapshot.type("explicit", project = root)
  expect_true("digest" %in% .packages_dependencies(root, TRUE))
  unlink("DESCRIPTION")
  expect_error(projr_packages_snapshot(), "requires DESCRIPTION")
  expect_error(projr_packages_install(), "requires DESCRIPTION")
  expect_identical(.pub_file_bytes("renv.lock"), before)
  renv::settings$snapshot.type("custom", project = root)
  withr::local_options(list(renv.snapshot.filter = function(project) {
    "projrAbsentSnapshotFixture"
  }))
  expect_warning(.build_renv_snapshot(TRUE), "projrAbsentSnapshotFixture")
  renv::settings$snapshot.type("all", project = root)
  expect_null(.packages_dependencies(root, TRUE))
  restore <- .build_user_start()
  on.exit(restore())
  run <- .build_user_state$current
  run$r_packages$restore <- list(status = "partial")
  expect_false(.build_renv_snapshot(TRUE, "post"))
  expect_match(run$r_packages$snapshot$post$reason, "Preserving intended pins")
  expect_identical(.pub_file_bytes("renv.lock"), before)
})

test_that("a partial or invalid renvvv result cannot publish or silently select pak", {
  .snapshot_project()
  dir.create(".projr")
  writeLines("previous", ".projr/renv.lock")
  outcome <- "partial"
  local_mocked_bindings(
    .packages_renvvv_available = function() TRUE,
    .packages_dependencies = function(...) stop("duplicate scan"),
    .packages_snapshot_renv = function(candidate, ...) {
      if (outcome == "error") {
        stop("credential token=private")
      }
      writeLines("{}", candidate)
      list(
        status = outcome,
        omitted = c(unavailable = "missing"),
        unresolved = list(DESCRIPTION = "abc >= 2"),
        snapshot_error = "https://example.org/secret"
      )
    }
  )
  result <- .packages_snapshot()
  expect_identical(result$status, "partial")
  expect_identical(result$tool, "renvvv")
  expect_identical(result$omitted, "unavailable")
  expect_identical(result$unresolved$DESCRIPTION, "abc >= 2")
  expect_false(grepl("secret", result$reason))
  for (outcome in c("failed", "error", "complete")) {
    result <- .packages_snapshot()
    expect_identical(result$status, "failed")
    expect_false(grepl("private|secret", result$reason))
    expect_null(result$lockfile)
  }
  expect_identical(
    list.files(".projr", all.files = TRUE, no.. = TRUE),
    "renv.lock"
  )
  expect_identical(readLines(".projr/renv.lock"), "previous")
})

test_that("replay verifies the successful phase when both managed lockfiles exist", {
  root <- .snapshot_project()
  dir.create(".projr")
  for (path in c(".projr/pkg.lock", ".projr/renv.lock")) {
    writeLines(path, path)
  }
  for (path in c(".projr/pkg.lock", ".projr/renv.lock")) {
    record <- list(
      status = "complete",
      lockfile = path,
      sha256 = .environment_lock_hash(path)
    )
    failure <- list(status = "failed")
    expect_identical(
      .reproduce_lockfile(NULL, list(pre = record, post = failure)),
      file.path(root, path)
    )
    expect_identical(
      .reproduce_lockfile(NULL, list(post = record)),
      file.path(root, path)
    )
    writeLines("stale", path)
    expect_error(.reproduce_lockfile(NULL, list(pre = record)), "SHA-256")
    expect_error(
      .reproduce_lockfile(NULL, list(post = failure)),
      "no complete R snapshot"
    )
  }
  expect_identical(
    .reproduce_lockfile("study"),
    "renv/profiles/study/renv.lock"
  )
})

test_that("ordinary renvvv builds keep .projr locks, history, Git staging and rollback", {
  skip_if(.is_test_cran())
  skip_if_not(.packages_renvvv_available())
  skip_if_not(nzchar(Sys.which("git")))
  root <- .snapshot_project()
  writeLines(
    "build: {git: {commit: true, push: false, add-untracked: false}, steps: []}",
    "_projr.yml"
  )
  writeLines("digest::digest('x')", "analysis.R")
  .git_init()
  .git_commit_all("Initial files", add_untracked = TRUE)
  lock <- ".projr/renv.lock"
  for (i in 1:2) {
    expect_true(projr_build_patch(project = root))
    record <- projr_buildlog()$r_packages$snapshot
    expect_identical(record$pre$status, "complete")
    expect_identical(record$post$lockfile, lock)
    expect_identical(record$post$tool, "renvvv")
    expect_identical(.reproduce_lockfile(NULL, record), file.path(root, lock))
    expect_false(.packages_managed())
    expect_false(dir.exists("renv"))
    expect_identical(.git_tracked_paths(lock), lock)
    expect_identical(Sys.getenv("RENV_PATHS_LOCKFILE", NA), NA_character_)
  }
  before <- .pub_file_bytes(lock)
  index <- .git_index_entries(lock)
  writeLines("jsonlite::toJSON(1)", "analysis.R")
  local_mocked_bindings(.build_pre_hooks_run = function(...) {
    stop("hook failed")
  })
  expect_error(projr_build_patch(project = root), "hook failed")
  expect_identical(.pub_file_bytes(lock), before)
  expect_identical(.git_index_entries(lock), index)
  writeLines(
    c("digest::digest(1)", "library(projrAbsentSnapshotFixture)"),
    "analysis.R"
  )
  expect_error(projr_packages_snapshot(), "projrAbsentSnapshotFixture")
  expect_identical(.pub_file_bytes(lock), before)
})

test_that("no dependencies skip pak and missing pak preserves the previous plan", {
  .snapshot_project()
  writeLines("settings: {r: {packages: {tool: pak}}}", "_projr.yml")
  local_mocked_bindings(.packages_snapshot_tools = function() .Library)
  skip_if(length(find.package("pak", lib.loc = .Library, quiet = TRUE)))
  expect_identical(projr_packages_snapshot()$status, "skipped")
  fs::dir_create(".projr")
  writeLines("old pins", ".projr/pkg.lock")
  writeLines("digest::digest(1)", "analysis.R")
  expect_error(projr_packages_snapshot(), "Install pak")
  expect_identical(readLines(".projr/pkg.lock"), "old pins")
})

test_that("a successful pre snapshot survives a failed post snapshot in the build record", {
  skip_if(.is_test_cran())
  root <- .snapshot_project()
  writeLines(
    c(
      "build: {git: false, steps: []}",
      "settings: {r: {packages: {tool: renv}}}"
    ),
    "_projr.yml"
  )
  writeLines("digest::digest(1)", "analysis.R")
  local_mocked_bindings(.build_pre_hooks_run = function(...) {
    writeLines("library(projrAbsentSnapshotFixture)", "analysis.R")
  })
  expect_warning(
    expect_true(projr_build_patch(project = root)),
    "snapshot post failed.*projrAbsentSnapshotFixture"
  )
  snapshot <- projr_buildlog()$r_packages$snapshot
  expect_identical(snapshot$pre$status, "complete")
  expect_identical(snapshot$post$status, "failed")
  expect_null(snapshot$post$lockfile)
  expect_identical(
    .reproduce_lockfile(NULL, snapshot),
    file.path(root, ".projr/renv.lock")
  )
})

test_that("renv cannot rewrite linked project metadata during package preparation", {
  skip_on_os("windows")
  root <- withr::local_tempdir()
  withr::local_dir(root)
  withr::local_envvar(c(RENV_PATHS_RENV = NA))
  writeLines("settings: {r: {packages: {tool: renv}}}", "_projr.yml")
  writeLines(
    c("Package: fixture", "Version: 1.0", "Imports: digest"),
    "DESCRIPTION"
  )
  dir.create("renv")
  target <- withr::local_tempfile()
  writeLines("original", target)
  for (path in c(".Rbuildignore", "renv/activate.R")) {
    expect_true(file.symlink(target, path))
    expect_error(projr_packages_snapshot(), "outside the project|link")
    if (path == "renv/activate.R") {
      expect_error(.packages_renv_paths(root), "outside the project|link")
    }
    expect_identical(readLines(target), "original")
    unlink(path)
  }
})

test_that("a modified pre-build lock cannot be recorded as reproducible", {
  root <- .snapshot_project()
  writeLines(
    c(
      "build: {steps: [edit.R], git: false}",
      "settings: {r: {packages: {tool: renv, snapshot: pre}}}"
    ),
    "_projr.yml"
  )
  writeLines(
    c(
      "digest::digest(1)",
      "cat('\\n', file = '.projr/renv.lock', append = TRUE)"
    ),
    "edit.R"
  )
  expect_warning(projr_build_patch(project = root), "lockfile changed")
  snapshot <- projr_buildlog()$r_packages$snapshot
  expect_identical(snapshot$pre$status, "failed")
  expect_null(.packages_snapshot_success(snapshot))
})

test_that("an R snapshot leaves the configured Python environment alone", {
  skip_if(.is_test_cran())
  skip_on_os("windows")
  skip_if_not(nzchar(Sys.which("python3")))
  root <- .snapshot_project()
  env <- withr::local_tempdir()
  made <- processx::run(
    "python3",
    c("-m", "venv", "--without-pip", env),
    error_on_status = FALSE
  )
  skip_if(made$status != 0L, "Python venv is unavailable")
  python <- file.path(env, "bin", "python3")
  withr::local_envvar(c(
    RENV_PYTHON = python,
    PIP_NO_INDEX = "1",
    PIP_DISABLE_PIP_VERSION_CHECK = "1"
  ))
  writeLines("settings: {r: {packages: {tool: renv}}}", "_projr.yml")
  dir.create("renv")
  file.create("renv/activate.R")
  writeLines("library(digest)", "analysis.R")
  writeLines("example==1.0", "requirements.txt")
  expect_identical(projr_packages_snapshot()$status, "complete")
  expect_identical(readLines("requirements.txt"), "example==1.0")
  expect_identical(Sys.getenv("RENV_PYTHON"), python)
})

test_that("a credential-bearing repository URL cannot replace a good snapshot", {
  .snapshot_project()
  withr::local_envvar(c(RENV_CONFIG_REPOS_OVERRIDE = NA))
  writeLines("settings: {r: {packages: {tool: renv}}}", "_projr.yml")
  writeLines("library(digest)", "analysis.R")
  result <- projr_packages_snapshot()
  before <- .pub_file_bytes(result$lockfile)
  withr::local_options(list(
    repos = c(CRAN = "https://example.test/x?token=privateMarker")
  ))
  condition <- expect_error(
    projr_packages_snapshot(),
    "URL contains credentials"
  )
  expect_false(grepl("privateMarker", conditionMessage(condition)))
  expect_identical(.pub_file_bytes(result$lockfile), before)
})
