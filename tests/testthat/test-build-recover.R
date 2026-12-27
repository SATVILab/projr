.recover_fixture <- function(git = FALSE, env = parent.frame()) {
  project <- withr::local_tempdir(.local_envir = env)
  # Recovery journals bind to the real checkout even when TMPDIR is a symlink.
  project <- as.character(fs::path_real(project))
  withr::local_dir(project, .local_envir = env)
  withr::local_envvar(
    c(
      R_USER_CONFIG_DIR = withr::local_tempdir(.local_envir = env),
      PROJR_GIT_USE_GERT = "false",
      CI = NA
    ),
    .local_envir = env
  )
  yaml::write_yaml(
    list(
      directories = list(output = list(path = "reports")),
      build = list(
        git = if (git) list(commit = TRUE, push = FALSE) else FALSE,
        steps = list("run.R"),
        "clear-output" = "pre"
      )
    ),
    "_projr.yml"
  )
  writeLines("0.0.1", "VERSION")
  dir.create("reports")
  writeLines("old", "reports/data")
  writeLines(
    'writeLines("new", projr::projr_path_get("output", "data"))',
    "run.R"
  )
  writeLines("original", "CITATION.cff")
  if (git) {
    processx::run("git", "init")
    processx::run("git", c("config", "--local", "user.name", "projr test"))
    processx::run(
      "git",
      c("config", "--local", "user.email", "projr@example.org")
    )
  }
  .build_project_approve(project)
  project
}

# Stop the writer itself, without running its handlers or staging a second build.
.recover_interrupt <- function(project, point) {
  child <- callr::r_bg(
    function(package, project, point) {
      if (file.exists(file.path(package, "R", "build-lock.R"))) {
        pkgload::load_all(package, quiet = TRUE, compile = FALSE)
      } else {
        library("projr", lib.loc = dirname(package))
      }
      setwd(project)
      pause <- function(...) {
        file.create("paused")
        repeat {
          Sys.sleep(0.1)
        }
      }
      if (point == "snapshot") {
        testthat::local_mocked_bindings(
          .build_recovery_copy_dir = pause,
          .package = "projr"
        )
      } else if (point == "outputs") {
        testthat::local_mocked_bindings(
          .build_post_document = pause,
          .package = "projr"
        )
      } else if (point == "commit") {
        testthat::local_mocked_bindings(
          .recovery_complete = pause,
          .package = "projr"
        )
      } else if (point == "staged") {
        commit <- projr:::.git_commit_staged_git
        testthat::local_mocked_bindings(
          .git_commit_staged_git = function(msg, ...) {
            if (startsWith(msg, "Build v")) {
              pause()
            }
            commit(msg, ...)
          },
          .package = "projr"
        )
      } else if (point == "complete") {
        testthat::local_mocked_bindings(
          .build_recovery_cleanup = pause,
          .package = "projr"
        )
      } else if (point == "rollback") {
        testthat::local_mocked_bindings(
          .build_post_document = function(...) {
            unlink("CITATION.cff")
            dir.create("CITATION.cff")
            writeLines("keep", "CITATION.cff/private")
            stop("planned failure")
          },
          .package = "projr"
        )
        tryCatch(
          projr::projr_build_patch(project = project),
          error = function(e) {
            stopifnot(conditionMessage(e) == "planned failure")
          }
        )
        return(TRUE)
      }
      projr::projr_build_patch(project = project)
    },
    args = list(getNamespaceInfo(asNamespace("projr"), "path"), project, point),
    supervise = TRUE
  )
  withr::defer(if (child$is_alive()) child$kill())
  if (point == "rollback") {
    child$wait(45000)
    expect_true(child$get_result())
    return(invisible(NULL))
  }
  deadline <- Sys.time() + 45
  while (!file.exists("paused") && child$is_alive() && Sys.time() < deadline) {
    Sys.sleep(0.05)
  }
  if (!file.exists("paused")) {
    stop(child$read_error())
  }
  expect_true(child$kill())
  child$wait(5000)
  expect_false(child$is_alive())
  preview <- suppressMessages(projr_build_recover())
  expect_null(preview$confirm)
  token <- suppressMessages(projr_build_unlock(project))
  expect_true(suppressMessages(projr_build_unlock(project, token)))
  expect_true(file.exists(file.path(preview$dir, "progress.json")))
}

test_that("an unfinished snapshot is identified without claiming it can be restored", {
  skip_if(.is_test_cran())
  project <- .recover_fixture()
  .recover_interrupt(project, "snapshot")
  plan <- suppressMessages(projr_build_recover())
  expect_identical(plan$outcome, "incomplete snapshot")
  expect_identical(plan$version, "0.0.2")
  expect_error(
    projr_build_recover(project, confirm = plan$confirm),
    "pre-completion"
  )
  expect_true(projr_build_recover(
    project,
    confirm = plan$confirm,
    action = "resolve"
  ))
  expect_identical(readLines("reports/data"), "old")
  expect_null(projr_build_recover())
})

test_that("preview is read-only, retries recheck the claim and preserve later edits", {
  skip_if(.is_test_cran())
  project <- .recover_fixture()
  .recover_interrupt(project, "outputs")
  expect_identical(readLines("reports/data"), "new")
  before <- .stage_directory(project)
  plan <- suppressMessages(projr_build_recover())
  expect_identical(.stage_directory(project), before)
  expect_true(all(c("reports", "VERSION") %in% plan$restore))
  expect_error(projr_build_recover(confirm = plan$confirm), "project")
  release <- .build_lock_acquire()
  expect_message(active <- projr_build_recover(), "projr_build_unlock")
  expect_null(active$confirm)
  expect_error(
    projr_build_recover(project, confirm = plan$confirm),
    class = "projr_build_locked"
  )
  release()
  writeLines("later", "reports/data")
  expect_error(
    projr_build_recover(project, confirm = plan$confirm),
    "changed since preview"
  )
  expect_identical(projr_version_get(), "0.0.2")
  edited <- suppressMessages(projr_build_recover())
  expect_match(edited$blocked$reports, "edited")
  expect_false(projr_build_recover(project, confirm = edited$confirm))
  expect_identical(projr_version_get(), "0.0.1")
  expect_identical(readLines("reports/data"), "later")
  writeLines("modified after restore", "CITATION.cff")
  writeLines("new", "reports/data")
  retry <- suppressMessages(projr_build_recover())
  expect_true(projr_build_recover(project, confirm = retry$confirm))
  expect_identical(readLines("reports/data"), "old")
  expect_identical(readLines("CITATION.cff"), "modified after restore")
  expect_null(projr_build_recover())
})

test_that("Git HEAD and the staged record identify a commit predating snapshot cleanup", {
  skip_if(.is_test_cran())
  skip_if(Sys.which("git") == "")
  project <- .recover_fixture(git = TRUE)
  .recover_interrupt(project, "commit")
  plan <- suppressMessages(projr_build_recover())
  expect_identical(plan$outcome, "committed")
  expect_error(
    projr_build_recover(project, confirm = plan$confirm),
    "pre-completion"
  )
  expect_identical(
    trimws(processx::run("git", c("show", "HEAD:VERSION"))$stdout),
    "v0.0.2"
  )
  expect_identical(readLines("reports/data"), "new")
  expect_silent(.build_recovery_guard(project, TRUE))
})

test_that("an interrupted final commit restores only matching index entries", {
  skip_if(.is_test_cran())
  skip_if(Sys.which("git") == "")
  project <- .recover_fixture(git = TRUE)
  .recover_interrupt(project, "staged")
  plan <- suppressMessages(projr_build_recover())
  expect_identical(plan$outcome, "interrupted")
  expect_true("VERSION" %in% plan$index$paths)
  writeLines("later", "VERSION")
  processx::run("git", c("add", "--", "VERSION"))
  expect_error(
    projr_build_recover(project, confirm = plan$confirm),
    "changed since preview"
  )
  edited <- suppressMessages(projr_build_recover())
  expect_identical(edited$index$edited, "VERSION")
  expect_false(projr_build_recover(project, confirm = edited$confirm))
  expect_identical(
    trimws(processx::run("git", c("show", ":VERSION"))$stdout),
    "later"
  )
  expect_identical(
    trimws(processx::run("git", c("diff", "--cached", "--name-only"))$stdout),
    "VERSION"
  )
  expect_identical(readLines("reports/data"), "old")
})

test_that("the completion point with Git disabled also prevents restoration", {
  skip_if(.is_test_cran())
  project <- .recover_fixture()
  .recover_interrupt(project, "complete")
  plan <- suppressMessages(projr_build_recover())
  expect_identical(plan$outcome, "complete")
  expect_error(
    projr_build_recover(project, confirm = plan$confirm),
    "pre-completion"
  )
  expect_identical(projr_version_get(), "0.0.2")
  expect_identical(readLines("reports/data"), "new")
})

test_that("partial rollback blocks scheduled production and allows a repair and retry", {
  skip_if(.is_test_cran())
  project <- .recover_fixture()
  .recover_interrupt(project, "rollback")
  plan <- suppressMessages(projr_build_recover())
  expect_identical(plan$phase, "incomplete rollback")
  expect_match(plan$blocked[["CITATION.cff"]], "regular file")
  expect_false(projr_build_recover(project, confirm = plan$confirm))
  expect_identical(readLines("CITATION.cff/private"), "keep")
  before <- .stage_directory(project)
  expect_error(projr_build_patch(), "Unresolved build recovery")
  expect_error(
    projr_build_patch(project = project),
    "CITATION.cff.*projr_build_recover"
  )
  expect_identical(.stage_directory(project), before)
  expect_warning(
    expect_true(projr_build_dev(project = project, steps = character())),
    "Unresolved build recovery"
  )
  fs::file_move("CITATION.cff", "aside")
  writeLines("edited", "reports/data")
  retry <- suppressMessages(projr_build_recover())
  expect_true(projr_build_recover(project, confirm = retry$confirm))
  expect_identical(readLines("CITATION.cff"), "original")
  expect_identical(readLines("reports/data"), "edited")
  expect_null(projr_build_recover())
  expect_true(projr_build_patch(project = project))
})

test_that("continuing once leaves the backup and blocks rollback over a newer build", {
  skip_if(.is_test_cran())
  project <- .recover_fixture()
  .recover_interrupt(project, "rollback")
  fs::file_move("CITATION.cff", "aside")
  local_mocked_bindings(.build_is_interactive = function() TRUE)
  allow <- FALSE
  prompts <- character()
  withr::local_options(askYesNo = function(msg, default, ...) {
    prompts <<- c(prompts, msg)
    expect_false(default)
    allow
  })
  expect_error(projr_build_patch(project = project), "cancelled")
  expect_match(prompts, "CITATION.cff.*Backup|Backup.*CITATION.cff")
  allow <- TRUE
  expect_true(projr_build_patch(project = project))
  expect_length(prompts, 2L)
  plan <- suppressMessages(projr_build_recover())
  expect_identical(plan$outcome, "unknown")
  expect_true(file.exists(file.path(plan$dir, "state.rds")))
  expect_error(
    projr_build_recover(project, confirm = plan$confirm),
    "pre-completion"
  )
  expect_identical(readLines("reports/data"), "new")
  expect_true(projr_build_recover(
    project,
    confirm = plan$confirm,
    action = "resolve"
  ))
  expect_true(file.exists(file.path(plan$dir, "state.rds")))
  expect_null(projr_build_recover())
})

.recover_save <- function(
  version = "0.0.2",
  changes = writeLines(version, "VERSION")
) {
  release <- .build_lock_acquire()
  on.exit(release())
  withr::local_envvar(PROJR_BUILD_UUID = uuid::UUIDgenerate())
  .build_recovery_start(version = version)
  force(changes)
  .recovery_checkpoint("outputs collected")
  key <- paste0("run-", Sys.getenv("PROJR_BUILD_UUID"))
  rm(list = key, envir = .recovery_state)
  Sys.getenv("PROJR_BUILD_LOCK")
}

test_that("recovery preserves late edits to ambiguous Unix filenames", {
  skip_on_os("windows")
  project <- .recover_fixture()
  .recover_save(changes = {
    writeLines("new", "reports/data")
    writeLines("second", "reports/.\\data")
  })
  writeLines("later edit", "reports/.\\data")
  preview <- suppressMessages(projr_build_recover())
  expect_match(preview$blocked$reports, "backslash")
  expect_false(suppressMessages(projr_build_recover(
    project,
    confirm = preview$confirm
  )))
  expect_identical(readLines("reports/.\\data"), "later edit")
  expect_identical(readLines("reports/data"), "new")
})

test_that("backslashes block snapshots and automatic rollback before replacing files", {
  skip_on_os("windows")
  project <- .recover_fixture()
  dir.create("reports/sub")
  writeLines("one", "reports/sub/data")
  writeLines("two", "reports/sub\\data")
  expect_error(.build_recovery_start(project, "0.0.2"), "backslash")
  expect_error(.build_recovery_signature("reports", "raw"), "backslash")
  expect_identical(readLines("reports/sub\\data"), "two")
  unlink("reports/sub\\data")
  .build_recovery_start(project, "0.0.2")
  writeLines("later", "reports/sub\\data")
  expect_message(expect_false(.build_recovery_restore()), "backslash")
  expect_identical(readLines("reports/sub\\data"), "later")
  expect_identical(readLines("reports/sub/data"), "one")
})

test_that("choosing and acknowledging one attempt leaves the other unresolved", {
  project <- .recover_fixture()
  first <- .recover_save()
  second <- .recover_save("0.0.3")
  both <- suppressMessages(projr_build_recover())
  expect_length(both, 2L)
  selected <- suppressMessages(projr_build_recover(attempt = first))
  expect_identical(selected$attempt, first)
  expect_error(
    projr_build_recover(project, confirm = selected$confirm),
    "one attempt"
  )
  expect_error(
    projr_build_recover(project, second, selected$confirm),
    "changed since preview"
  )
  expect_true(projr_build_recover(
    project,
    first,
    selected$confirm,
    action = "resolve"
  ))
  other <- suppressMessages(projr_build_recover())
  expect_identical(other$attempt, second)
  expect_true(projr_build_recover(project, second, other$confirm))
  expect_identical(readLines("VERSION"), "0.0.2")
  expect_null(projr_build_recover())
})

test_that("damaged and untrusted journals cannot authorize overwrites", {
  project <- .recover_fixture()
  .recover_save()
  plan <- suppressMessages(projr_build_recover())
  saved <- .recovery_read(project, plan$dir)
  outside <- withr::local_tempfile()
  writeLines("untouched", outside)
  saved$paths[[paste0("../", basename(outside))]] <- list(
    kind = "metadata",
    before = "absent"
  )
  writeLines("original", "private")
  saved$paths$private <- list(
    kind = "metadata",
    before = "absent",
    observed = .recovery_stamp(project, "private", list(kind = "metadata"))
  )
  .recovery_write(saved)
  expect_error(
    projr_build_recover(project, confirm = plan$confirm),
    "changed since preview"
  )
  unsafe <- suppressMessages(projr_build_recover())
  expect_match(unsafe$blocked$private, "unknown metadata")
  expect_false(projr_build_recover(project, confirm = unsafe$confirm))
  expect_identical(readLines(outside), "untouched")
  expect_identical(readLines("private"), "original")
  writeLines("damaged", file.path(plan$dir, "state.rds"))
  damaged <- suppressMessages(projr_build_recover())
  expect_identical(damaged$outcome, "unknown")
  expect_error(
    projr_build_recover(project, confirm = damaged$confirm),
    "pre-completion"
  )
  expect_error(projr_build_patch(project = project), "changed snapshot")
  expect_true(projr_build_recover(
    project,
    confirm = damaged$confirm,
    action = "resolve"
  ))
})

test_that("a late commit error preserves a successful commit and the working files", {
  skip_if(.is_test_cran())
  skip_if(Sys.which("git") == "")
  project <- .recover_fixture(git = TRUE)
  commit <- .build_post_commit_git
  local_mocked_bindings(.build_post_commit_git = function(...) {
    commit(...)
    stop("interrupted after commit")
  })
  expect_message(
    expect_error(
      projr_build_patch(project = project),
      "interrupted after commit"
    ),
    "commit may have landed"
  )
  expect_identical(projr_version_get(), "0.0.2")
  expect_identical(readLines("reports/data"), "new")
  expect_identical(suppressMessages(projr_build_recover())$outcome, "committed")
})

test_that("retry verifies a declared output file and leaves completed paths alone", {
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  config$files <- list(output = "result.csv")
  yaml::write_yaml(config, "_projr.yml")
  writeLines("original", "result.csv")
  .recover_save(changes = {
    writeLines("failed", "result.csv")
    writeLines("0.0.2", "VERSION")
  })
  plan <- suppressMessages(projr_build_recover())
  backup <- file.path(plan$dir, "file-1")
  writeLines("damaged", backup)
  damaged <- suppressMessages(projr_build_recover())
  expect_match(damaged$blocked[["result.csv"]], "backup")
  expect_false(projr_build_recover(project, confirm = damaged$confirm))
  expect_identical(readLines("result.csv"), "failed")
  expect_identical(readLines("VERSION"), "0.0.1")
  writeLines("original", backup)
  writeLines("0.0.2", "VERSION")
  retry <- suppressMessages(projr_build_recover())
  expect_identical(retry$restore, "result.csv")
  expect_true(projr_build_recover(project, confirm = retry$confirm))
  expect_identical(readLines("result.csv"), "original")
  expect_identical(readLines("VERSION"), "0.0.2")
})

test_that("recovery checks cleared files against current output and raw patterns", {
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  config$files <- list(output = "stats-*.csv")
  yaml::write_yaml(config, "_projr.yml")
  target <- "stats-model.csv"
  bytes <- charToRaw("original,bytes\r\n1,12\r\n")
  writeBin(bytes, target)
  .recover_save(changes = .build_files_clear(.build_files_outputs()))
  expect_false(file.exists(target))

  plan <- suppressMessages(projr_build_recover())
  expect_identical(plan$restore, target)
  expect_false(file.exists(target))

  changed <- config
  changed$files <- NULL
  yaml::write_yaml(changed, "_projr.yml")
  removed <- suppressMessages(projr_build_recover())
  expect_match(removed$blocked[[target]], "no longer a declared output")
  expect_false(suppressMessages(projr_build_recover(
    project,
    confirm = removed$confirm
  )))
  expect_false(file.exists(target))

  changed <- config
  changed$files$raw <- "*.csv"
  yaml::write_yaml(changed, "_projr.yml")
  protected <- suppressMessages(projr_build_recover())
  expect_match(protected$blocked[[target]], "overlaps raw input")
  expect_false(file.exists(target))

  yaml::write_yaml(config, "_projr.yml")
  retry <- suppressMessages(projr_build_recover())
  expect_true(projr_build_recover(project, confirm = retry$confirm))
  expect_identical(readBin(target, "raw", n = 100), bytes)
})

test_that("blocked output files cannot be recovered through a containing directory", {
  project <- .recover_fixture()
  writeLines(c("Package: test", "Version: 0.0.1"), "DESCRIPTION")
  dir.create("data")
  config <- yaml::read_yaml("_projr.yml")
  config$files <- list(output = c("data/stats-*.csv", "reports/stats-*.csv"))
  yaml::write_yaml(config, "_projr.yml")
  targets <- c("data/stats-model.csv", "reports/stats-model.csv")
  for (target in targets) {
    writeLines("old", target)
  }
  .recover_save(changes = .build_files_clear(.build_files_outputs()))

  config$files <- list(raw = "data/stats-*.csv")
  yaml::write_yaml(config, "_projr.yml")
  plan <- suppressMessages(projr_build_recover())
  expect_match(plan$blocked[[targets[1]]], "raw input")
  expect_match(plan$blocked[[targets[2]]], "no longer a declared output")
  expect_true(all(c("data", "reports") %in% names(plan$blocked)))
  expect_false(any(c("data", "reports") %in% plan$restore))
  expect_false(suppressMessages(projr_build_recover(
    project,
    confirm = plan$confirm
  )))
  expect_false(any(file.exists(targets)))
})

test_that("live raw matches still protect a cleared output with different case", {
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  config$files <- list(output = "stats-*.csv")
  yaml::write_yaml(config, "_projr.yml")
  target <- "stats-model.csv"
  writeLines("old", target)
  .recover_save(changes = .build_files_clear(.build_files_outputs()))
  config$files$raw <- "STATS-*.CSV"
  yaml::write_yaml(config, "_projr.yml")
  writeLines("raw", toupper(target))
  plan <- suppressMessages(projr_build_recover())
  expect_match(plan$blocked[[target]], "overlaps raw input")
  expect_false(suppressMessages(projr_build_recover(
    project,
    confirm = plan$confirm
  )))
  expect_identical(readLines(toupper(target)), "raw")
})

test_that("recovery respects directories pruned from output wildcard discovery", {
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  target <- "analysis.R/stats-model.csv"
  dir.create("analysis.R")
  config$files <- list(output = target)
  yaml::write_yaml(config, "_projr.yml")
  writeLines("old", target)
  .recover_save(changes = .build_files_clear(.build_files_outputs()))
  config$files$output <- "**/*.csv"
  yaml::write_yaml(config, "_projr.yml")
  plan <- suppressMessages(projr_build_recover())
  expect_match(plan$blocked[[target]], "no longer a declared output")
  expect_false(suppressMessages(projr_build_recover(
    project,
    confirm = plan$confirm
  )))
  expect_false(file.exists(target))
})

test_that("recovery validates cleared wildcard matches against other declarations", {
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  config$files <- list(output = c("stats/*.csv", "stats-*.csv"))
  yaml::write_yaml(config, "_projr.yml")
  dir.create("stats")
  writeLines("old", "stats/model.csv")
  target <- "stats-model.csv"
  writeLines("old", target)
  .recover_save(changes = {
    .build_files_clear(.build_files_outputs())
    unlink("stats", recursive = TRUE)
  })

  config$files$raw <- "stats"
  config$files$output2 <- "stats-model.csv/input.txt"
  yaml::write_yaml(config, "_projr.yml")
  plan <- suppressMessages(projr_build_recover())
  expect_match(plan$blocked[["stats/model.csv"]], "parent")
  expect_match(plan$blocked[[target]], "parent")
  expect_false(suppressMessages(projr_build_recover(
    project,
    confirm = plan$confirm
  )))
  expect_false(any(file.exists(c("stats", target))))

  config$files$output2 <- NULL
  config$directories$output$path <- target
  yaml::write_yaml(config, "_projr.yml")
  plan <- suppressMessages(projr_build_recover())
  expect_match(plan$blocked[[target]], "conflicts with directory")
  expect_false(suppressMessages(projr_build_recover(
    project,
    confirm = plan$confirm
  )))
  expect_false(file.exists(target))

  config$directories$output$path <- "reports"
  yaml::write_yaml(config, "_projr.yml")
  writeLines("live", "stats-MODEL.csv")
  plan <- suppressMessages(projr_build_recover())
  expect_true(target %in% names(plan$blocked))
  expect_false(suppressMessages(projr_build_recover(
    project,
    confirm = plan$confirm
  )))
  expect_identical(readLines("stats-MODEL.csv"), "live")
  expect_true(projr_yml_check())
})

test_that("a blocked directory keeps its checkpoint until all outputs can retry", {
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  config$files <- list(output = "reports/*.csv")
  yaml::write_yaml(config, "_projr.yml")
  targets <- c("reports/one.csv", "reports/two.csv")
  for (target in targets) {
    writeLines("original", target)
  }
  .recover_save(changes = {
    .build_files_clear(.build_files_outputs())
    writeLines("failed", "reports/data")
  })
  config$files$output <- "reports/one*.csv"
  yaml::write_yaml(config, "_projr.yml")
  plan <- suppressMessages(projr_build_recover())
  expect_false(any(c("reports", targets) %in% plan$restore))
  expect_false(suppressMessages(projr_build_recover(
    project,
    confirm = plan$confirm
  )))
  expect_false(any(file.exists(targets)))
  expect_identical(readLines("reports/data"), "failed")

  config$files$output <- "reports/*.csv"
  yaml::write_yaml(config, "_projr.yml")
  retry <- suppressMessages(projr_build_recover())
  expect_true(suppressMessages(projr_build_recover(
    project,
    confirm = retry$confirm
  )))
  expect_identical(readLines("reports/data"), "old")
  for (target in targets) {
    expect_identical(readLines(target), "original")
  }
})

test_that("a cleared wildcard output cannot replace a configured directory's parent", {
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  config$files <- list(output = "result-*")
  yaml::write_yaml(config, "_projr.yml")
  writeLines("old", "result-model")
  .recover_save(changes = .build_files_clear(.build_files_outputs()))

  config$directories$output$path <- "result-model/tables"
  yaml::write_yaml(config, "_projr.yml")
  plan <- suppressMessages(projr_build_recover())
  expect_match(
    plan$blocked[["result-model"]],
    "conflicts with directory output"
  )
  expect_false(suppressMessages(projr_build_recover(
    project,
    confirm = plan$confirm
  )))
  expect_false(file.exists("result-model"))
  projr_path_get_dir("output", staged = FALSE, create = TRUE)
  expect_true(dir.exists("result-model/tables"))
})

test_that("an obstructed parent invalidates recovery before any files change", {
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  config$files <- list(output = "stats/**/*.csv")
  yaml::write_yaml(config, "_projr.yml")
  target <- "stats/sub/model.csv"
  dir.create(dirname(target), recursive = TRUE)
  writeLines("old", target)
  .recover_save(changes = {
    unlink("stats", recursive = TRUE)
    writeLines("0.0.2", "VERSION")
  })
  plan <- suppressMessages(projr_build_recover())
  expect_setequal(plan$restore, c(target, "VERSION"))

  writeLines("later", "stats")
  blocked <- suppressMessages(projr_build_recover())
  expect_match(blocked$blocked[[target]], "blocks a destination directory")
  expect_error(
    projr_build_recover(project, confirm = plan$confirm),
    "changed since preview"
  )
  expect_identical(readLines("VERSION"), "0.0.2")
  expect_identical(readLines("stats"), "later")

  unlink("stats")
  retry <- suppressMessages(projr_build_recover())
  expect_true(suppressMessages(projr_build_recover(
    project,
    confirm = retry$confirm
  )))
  expect_identical(readLines(target), "old")
  expect_identical(readLines("VERSION"), "0.0.1")
})

test_that("recovery checks selected stage inputs and owners before confirming", {
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  config$files <- list(output = "stats-mod*.csv")
  yaml::write_yaml(config, "_projr.yml")
  target <- "stats-model.csv"
  writeLines("original", target)
  .recover_save(changes = .build_files_clear(.build_files_outputs()))
  plan <- suppressMessages(projr_build_recover())

  writeLines("settings", "stats-settings.csv")
  config$build$steps <- list(list(pipeline = "study"))
  stages <- list(prepare = list(steps = "run.R"), fit = list(steps = "run.R"))
  for (pattern in c(target, "stats-*.csv", "stats-[ms]*.csv")) {
    stages$fit$raw <- list(files = pattern)
    config$pipelines <- list(study = list(stages = stages))
    yaml::write_yaml(config, "_projr.yml")
    before <- .stage_directory(project)
    blocked <- suppressMessages(projr_build_recover())
    expect_identical(.stage_directory(project), before)
    expect_match(blocked$blocked[[target]], "Stage input")
    expect_error(
      projr_build_recover(project, confirm = plan$confirm),
      "changed since preview"
    )
    expect_false(file.exists(target))
  }

  config$files$output2 <- "stats-*.csv"
  stages$fit$raw <- NULL
  stages$prepare$output <- list(files = "output")
  stages$fit$output <- list(files = "output2")
  config$pipelines$study$stages <- stages
  yaml::write_yaml(config, "_projr.yml")
  blocked <- suppressMessages(projr_build_recover())
  expect_match(blocked$blocked[[target]], "Overlapping stage output")
  expect_error(
    projr_build_recover(project, confirm = plan$confirm),
    "changed since preview"
  )
  expect_false(file.exists(target))

  # Consuming a produced group by name is a valid dependency.
  config$pipelines$study$stages$fit <- list(
    steps = "run.R",
    raw = list(files = "output")
  )
  yaml::write_yaml(config, "_projr.yml")
  retry <- suppressMessages(projr_build_recover())
  expect_true(suppressMessages(projr_build_recover(
    project,
    confirm = retry$confirm
  )))
  expect_identical(readLines(target), "original")
})

test_that("cleared outputs cannot obstruct a selected local destination", {
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  config$files <- list(output = "stats-*.csv")
  yaml::write_yaml(config, "_projr.yml")
  target <- "stats-model.csv"
  writeLines("old", target)
  .recover_save(changes = .build_files_clear(.build_files_outputs()))
  plan <- suppressMessages(projr_build_recover())

  config$remotes <- list(
    local = list(share = list(path = file.path(target, "store")))
  )
  config$build$dest <- "share"
  yaml::write_yaml(config, "_projr.yml")
  blocked <- suppressMessages(projr_build_recover())
  expect_match(
    blocked$blocked[[target]],
    "Local archive .* overlaps a declared file"
  )
  expect_error(
    projr_build_recover(project, confirm = plan$confirm),
    "changed since preview"
  )
  expect_false(file.exists(target))

  config$remotes$local$share$path <- "store"
  yaml::write_yaml(config, "_projr.yml")
  retry <- suppressMessages(projr_build_recover())
  expect_true(suppressMessages(projr_build_recover(
    project,
    confirm = retry$confirm
  )))
  expect_false(file.exists("store"))
  expect_identical(readLines(target), "old")
})

test_that("recovery leaves a newly reserved package data directory free", {
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  config$files <- list(output = "dat*")
  yaml::write_yaml(config, "_projr.yml")
  writeLines("old", "data")
  .recover_save(changes = .build_files_clear(.build_files_outputs()))
  writeLines(c("Package: test", "Version: 0.0.1"), "DESCRIPTION")
  plan <- suppressMessages(projr_build_recover())
  expect_match(plan$blocked$data, "package data directory")
  expect_false(suppressMessages(projr_build_recover(
    project,
    confirm = plan$confirm
  )))
  expect_false(file.exists("data"))
})

test_that("a live stage glob can claim a case variant of a cleared output", {
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  config$files <- list(output = "stats-mod*.csv")
  yaml::write_yaml(config, "_projr.yml")
  target <- "stats-model.csv"
  writeLines("old", target)
  .recover_save(changes = .build_files_clear(.build_files_outputs()))
  plan <- suppressMessages(projr_build_recover())

  writeLines("live", toupper(target))
  skip_if(file.exists(target), "requires distinct case variants")
  config$build$steps <- list(list(pipeline = "study"))
  fit <- list(steps = "run.R", raw = list(files = "STATS-*.CSV"))
  config$pipelines <- list(study = list(stages = list(fit = fit)))
  yaml::write_yaml(config, "_projr.yml")
  blocked <- suppressMessages(projr_build_recover())
  expect_match(blocked$blocked[[target]], "Stage input")
  expect_error(
    projr_build_recover(project, confirm = plan$confirm),
    "changed since preview"
  )
  expect_false(file.exists(target))
  expect_identical(readLines(toupper(target)), "live")
})

test_that("stage globs through directory links protect cleared outputs", {
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  config$files <- list(output = "actual/stats-*[1].csv")
  yaml::write_yaml(config, "_projr.yml")
  target <- "actual/stats-model[1].csv"
  dir.create("actual")
  writeLines("old", target)
  .recover_save(changes = .build_files_clear(.build_files_outputs()))
  plan <- suppressMessages(projr_build_recover())

  skip_if_not(suppressWarnings(file.symlink("actual", "params")))
  withr::defer(fs::link_delete("params"))
  writeLines("settings", "actual/stats-model1.csv")
  config$build$steps <- list(list(pipeline = "study"))
  for (pattern in c(
    "params/*.csv",
    "params*/*.csv",
    "params/stats-model[1].csv"
  )) {
    fit <- list(steps = "run.R", raw = list(files = pattern))
    config$pipelines <- list(study = list(stages = list(fit = fit)))
    yaml::write_yaml(config, "_projr.yml")
    blocked <- suppressMessages(projr_build_recover())
    expect_match(blocked$blocked[[target]], "Stage input")
    expect_error(
      projr_build_recover(project, confirm = plan$confirm),
      "changed since preview"
    )
    expect_false(file.exists(target))
  }
})

test_that("recovery checks reserved names only for selected local payloads", {
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  config$files <- list(output = "manifests/stats-mod*.csv")
  yaml::write_yaml(config, "_projr.yml")
  target <- "manifests/stats-model.csv"
  dir.create("manifests")
  writeLines("old", target)
  .recover_save(changes = .build_files_clear(.build_files_outputs()))
  plan <- suppressMessages(projr_build_recover())

  flat <- list(path = "flat", structure = "latest", `path-append-label` = FALSE)
  config$remotes <- list(local = list(flat = flat))
  config$build$dest <- list(flat = list(content = "files-output"))
  yaml::write_yaml(config, "_projr.yml")
  blocked <- suppressMessages(projr_build_recover())
  expect_match(blocked$blocked[[target]], "flat reserves these paths")
  expect_error(
    projr_build_recover(project, confirm = plan$confirm),
    "changed since preview"
  )
  expect_false(file.exists(target))

  config$build$dest$flat$content <- "output"
  yaml::write_yaml(config, "_projr.yml")
  retry <- suppressMessages(projr_build_recover())
  expect_true(suppressMessages(projr_build_recover(
    project,
    confirm = retry$confirm
  )))
  expect_identical(readLines(target), "old")
  expect_false(file.exists("flat"))
})

test_that("dangling stage input links cannot claim a restored output", {
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  config$files <- list(output = "actual/stats-*.csv")
  yaml::write_yaml(config, "_projr.yml")
  target <- "actual/stats-model.csv"
  dir.create("actual")
  writeLines("old", target)
  .recover_save(changes = .build_files_clear(.build_files_outputs()))
  plan <- suppressMessages(projr_build_recover())

  dir.create("params")
  skip_if_not(suppressWarnings(file.symlink(
    "../actual/stats-model.csv",
    "params/stats.csv"
  )))
  writeLines("settings", "params/settings.csv")
  config$build$steps <- list(list(pipeline = "study"))
  for (pattern in c("params/stats.csv", "params/*.csv")) {
    fit <- list(steps = "run.R", raw = list(files = pattern))
    config$pipelines <- list(study = list(stages = list(fit = fit)))
    yaml::write_yaml(config, "_projr.yml")
    blocked <- suppressMessages(projr_build_recover())
    expect_match(blocked$blocked[[target]], "Stage input")
    expect_error(
      projr_build_recover(project, confirm = plan$confirm),
      "changed since preview"
    )
    expect_false(file.exists(target))
  }
  fs::link_delete("params/stats.csv")
  expect_true(file.symlink("other", "params/stats.csv"))
  expect_true(file.symlink("stats.csv", "params/other"))
  withr::defer(fs::link_delete(c("params/stats.csv", "params/other")))
  loop <- suppressMessages(projr_build_recover())
  expect_match(loop$blocked[[target]], "symbolic links")
  expect_false(file.exists(target))
})

test_that("recovery follows missing input directories through chained links", {
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  config$files <- list(output = "actual/sub/stats-*.csv")
  yaml::write_yaml(config, "_projr.yml")
  target <- "actual/sub/stats-model.csv"
  dir.create(dirname(target), recursive = TRUE)
  writeLines("old", target)
  .recover_save(changes = unlink("actual", recursive = TRUE))
  plan <- suppressMessages(projr_build_recover())
  expect_true(target %in% plan$restore)

  skip_if_not(suppressWarnings(file.symlink("actual", "alias")))
  withr::defer(fs::link_delete("alias"))
  expect_true(file.symlink("alias", "inputs"))
  withr::defer(fs::link_delete("inputs"))
  config$directories[["raw-data"]] <- list(path = "inputs/sub")
  yaml::write_yaml(config, "_projr.yml")
  blocked <- suppressMessages(projr_build_recover())
  expect_match(blocked$blocked[[target]], "raw input raw-data")
  expect_error(
    projr_build_recover(project, confirm = plan$confirm),
    "changed since preview"
  )
  expect_false(file.exists("actual"))

  config$directories[["raw-data"]] <- NULL
  config$build$steps <- list(list(pipeline = "study"))
  for (pattern in c("inputs/sub/*.csv", "inp*/sub/*.csv")) {
    fit <- list(steps = "run.R", raw = list(files = pattern))
    config$pipelines <- list(study = list(stages = list(fit = fit)))
    yaml::write_yaml(config, "_projr.yml")
    blocked <- suppressMessages(projr_build_recover())
    expect_match(blocked$blocked[[target]], "Stage input")
    expect_false(file.exists("actual"))
  }

  fs::link_delete("alias")
  expect_true(file.symlink("elsewhere", "alias"))
  retry <- suppressMessages(projr_build_recover())
  expect_true(suppressMessages(projr_build_recover(
    project,
    confirm = retry$confirm
  )))
  expect_identical(readLines(target), "old")
  expect_true(fs::link_exists("inputs"))
  expect_false(file.exists("elsewhere"))
})

test_that("dangling cache and docs links protect cleared directory contents", {
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  config$files <- list(output = "actual/stats-mod*.csv")
  yaml::write_yaml(config, "_projr.yml")
  target <- "actual/stats-model.csv"
  dir.create("actual")
  writeLines("old", target)
  .recover_save(changes = unlink("actual", recursive = TRUE))
  plan <- suppressMessages(projr_build_recover())
  skip_if_not(suppressWarnings(file.symlink("actual", "inputs")))
  withr::defer(fs::link_delete("inputs"))
  for (label in c("cache", "docs")) {
    config$directories[[label]] <- list(path = "inputs")
    yaml::write_yaml(config, "_projr.yml")
    blocked <- suppressMessages(projr_build_recover())
    expect_true(target %in% names(blocked$blocked))
    expect_error(
      projr_build_recover(project, confirm = plan$confirm),
      "changed since preview"
    )
    expect_false(file.exists("actual"))
    config$directories[[label]] <- NULL
  }
})

test_that("a dangling study library cannot claim a cleared output", {
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  pattern <- "actual/stats-*.csv"
  config$files <- list(output = pattern)
  yaml::write_yaml(config, "_projr.yml")
  target <- "actual/stats-model.csv"
  dir.create("actual")
  writeLines("old", target)
  .recover_save(changes = unlink("actual", recursive = TRUE))
  plan <- suppressMessages(projr_build_recover())
  expect_identical(plan$restore, target)

  skip_if_not(suppressWarnings(file.symlink("actual", "library")))
  withr::defer(fs::link_delete("library"))
  writeLines("settings: {r: {library: library}}", "_projr-local.yml")
  expect_true(projr_yml_check())
  expect_blocked <- function(reason) {
    blocked <- suppressMessages(projr_build_recover())
    expect_match(blocked$blocked[[target]], reason)
    expect_error(
      projr_build_recover(project, confirm = plan$confirm),
      "changed since preview"
    )
    expect_false(file.exists("actual"))
  }

  expect_blocked("no longer a declared output")
  config$files$output <- target
  yaml::write_yaml(config, "_projr.yml")
  expect_blocked("settings.r.library")

  config$files$output <- pattern
  fs::link_delete("library")
  dir.create("other")
  expect_true(file.symlink("other", "library"))
  yaml::write_yaml(config, "_projr.yml")
  retry <- suppressMessages(projr_build_recover())
  expect_true(suppressMessages(projr_build_recover(
    project,
    confirm = retry$confirm
  )))
  expect_identical(readLines(target), "old")
  expect_identical(projr_path_get_files("files-output"), target)
})

test_that("dangling scripts and hooks cannot become recovered outputs", {
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  config$files <- list(output = "stats-mod*.csv")
  yaml::write_yaml(config, "_projr.yml")
  target <- "stats-model.csv"
  writeLines("old", target)
  .recover_save(changes = .build_files_clear(.build_files_outputs()))
  plan <- suppressMessages(projr_build_recover())
  skip_if_not(suppressWarnings(file.symlink(target, "alias.R")))
  withr::defer(fs::link_delete("alias.R"))
  for (mode in c("build", "dev")) {
    for (field in c("steps", "hooks")) {
      changed <- config
      changed[[mode]][[field]] <- if (field == "hooks") {
        list(pre = "alias.R")
      } else if (mode == "build") {
        "*.R"
      } else {
        "alias.R"
      }
      yaml::write_yaml(changed, "_projr.yml")
      blocked <- suppressMessages(projr_build_recover())
      expect_match(blocked$blocked[[target]], "script or hook")
      expect_error(
        projr_build_recover(project, confirm = plan$confirm),
        "changed since preview"
      )
      expect_false(file.exists(target))
    }
  }
  dir.create("code")
  writeLines("print(1)", "code/step1.R")
  expect_true(file.symlink(file.path("..", target), "code/step[1].R"))
  withr::defer(fs::link_delete("code/step[1].R"))
  config$build$steps <- "code/step[1].R"
  yaml::write_yaml(config, "_projr.yml")
  blocked <- suppressMessages(projr_build_recover())
  expect_match(blocked$blocked[[target]], "script or hook")
  expect_error(
    projr_build_recover(project, confirm = plan$confirm),
    "changed since preview"
  )
  expect_false(file.exists(target))

  config$build$steps <- list(list(pipeline = "study"))
  fit <- list(steps = "run.R", hooks = list(pre = "alias.R"))
  config$pipelines <- list(study = list(stages = list(fit = fit)))
  yaml::write_yaml(config, "_projr.yml")
  blocked <- suppressMessages(projr_build_recover())
  expect_match(blocked$blocked[[target]], "script or hook")
  expect_false(file.exists(target))
})

test_that("recovery matches bracketed stage inputs like Sys.glob", {
  project <- .recover_fixture()
  target <- "stats-model.csv"
  writeLines("old", target)
  writeLines("settings", "stats-a.csv")
  config <- yaml::read_yaml("_projr.yml")
  config$files <- list(output = "stats-mod*.csv")
  yaml::write_yaml(config, "_projr.yml")
  patterns <- c(
    "stats-[a-zA-Z0-9-_].csv",
    "stats-[[=a=]].csv",
    "stats-[[.a.]].csv",
    "stats-[am]*.csv",
    "stats-[[:alpha:]]*.csv"
  )
  matches <- vapply(
    patterns,
    function(pattern) target %in% Sys.glob(pattern),
    logical(1)
  )
  .recover_save(changes = .build_files_clear(.build_files_outputs()))
  config$build$steps <- list(list(pipeline = "study"))
  for (pattern in patterns) {
    fit <- list(steps = "run.R", raw = list(files = pattern))
    config$pipelines <- list(study = list(stages = list(fit = fit)))
    yaml::write_yaml(config, "_projr.yml")
    before <- .stage_directory(project)
    plan <- suppressMessages(projr_build_recover())
    expect_identical(getwd(), project)
    expect_identical(.stage_directory(project), before)
    expect_identical(
      target %in% plan$restore,
      !matches[[pattern]],
      info = pattern
    )
    if (matches[[pattern]]) expect_match(plan$blocked[[target]], "Stage input")
  }
})

test_that("a stage glob with literal brackets protects a cleared output", {
  skip_on_os("windows")
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  config$files <- list(output = "stats-mod*.csv")
  yaml::write_yaml(config, "_projr.yml")
  target <- "stats-model[1].csv"
  pattern <- "stats-*[[]*[]].csv"
  writeLines("old", target)
  expect_true(.path_get(target) %in% .stage_files(pattern, "fit", glob = TRUE))
  .recover_save(changes = .build_files_clear(.build_files_outputs()))
  plan <- suppressMessages(projr_build_recover())
  writeLines("settings", "stats-settings[1].csv")
  config$build$steps <- list(list(pipeline = "study"))
  fit <- list(steps = "run.R", raw = list(files = pattern))
  config$pipelines <- list(study = list(stages = list(fit = fit)))
  yaml::write_yaml(config, "_projr.yml")
  blocked <- suppressMessages(projr_build_recover())
  expect_match(blocked$blocked[[target]], "Stage input")
  expect_error(
    projr_build_recover(project, confirm = plan$confirm),
    "changed since preview"
  )
  expect_false(file.exists(target))
})

test_that("recovery checks development inputs and separates build and dev owners", {
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  config$files <- list(output = "stats-mod*.csv")
  yaml::write_yaml(config, "_projr.yml")
  target <- "stats-model.csv"
  writeLines("old", target)
  .recover_save(changes = .build_files_clear(.build_files_outputs()))
  plan <- suppressMessages(projr_build_recover())
  writeLines("settings", "stats-settings.csv")
  config$dev <- list(steps = list(list(pipeline = "study")))
  fit <- list(steps = "run.R", raw = list(files = "stats-*.csv"))
  config$pipelines <- list(study = list(stages = list(fit = fit)))
  yaml::write_yaml(config, "_projr.yml")
  blocked <- suppressMessages(projr_build_recover())
  expect_match(blocked$blocked[[target]], "Stage input")
  expect_error(
    projr_build_recover(project, confirm = plan$confirm),
    "changed since preview"
  )

  config$files$output2 <- "stats-*.csv"
  first <- list(steps = "run.R", output = list(files = "output"))
  second <- list(steps = "run.R", output = list(files = "output2"))
  config$pipelines$study$stages <- list(first = first, second = second)
  yaml::write_yaml(config, "_projr.yml")
  blocked <- suppressMessages(projr_build_recover())
  expect_match(blocked$blocked[[target]], "Overlapping stage output")
  expect_false(file.exists(target))

  config$build$steps <- list(list(pipeline = "production"))
  config$pipelines$production <- list(stages = list(first = first))
  config$pipelines$study$stages <- list(second = second)
  yaml::write_yaml(config, "_projr.yml")
  retry <- suppressMessages(projr_build_recover())
  expect_true(suppressMessages(projr_build_recover(
    project,
    confirm = retry$confirm
  )))
  expect_identical(readLines(target), "old")
})

test_that("explicit document globs protect missing outputs while broad globs skip them", {
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  config$files <- list(output = "stats-mod*")
  yaml::write_yaml(config, "_projr.yml")
  targets <- c("stats-model.md", "stats-model.tex")
  for (target in targets) {
    writeLines("old", target)
  }
  .recover_save(changes = .build_files_clear(.build_files_outputs()))
  plan <- suppressMessages(projr_build_recover())
  config$directories$docs <- list(path = "docs")
  for (ext in c("md", "tex")) {
    writeLines("settings", paste0("stats-settings.", ext))
  }
  config$build$steps <- "stats-*.md"
  config$dev <- list(steps = "stats-*.tex")
  yaml::write_yaml(config, "_projr.yml")
  blocked <- suppressMessages(projr_build_recover())
  expect_true(all(targets %in% names(blocked$blocked)))
  expect_error(
    projr_build_recover(project, confirm = plan$confirm),
    "changed since preview"
  )
  expect_false(any(file.exists(targets)))

  # Configured documents stay protected from output globs even when excluded.
  config$build$steps <- c("stats-*.md", "!stats-model.md")
  yaml::write_yaml(config, "_projr.yml")
  blocked <- suppressMessages(projr_build_recover())
  expect_true(targets[[1]] %in% names(blocked$blocked))

  config$files$output <- targets
  yaml::write_yaml(config, "_projr.yml")
  literal <- suppressMessages(projr_build_recover())
  expect_identical(literal$restore, targets[[1]])
  expect_match(literal$blocked[[targets[[2]]]], "script or hook")
  config$dev$steps <- c("stats-*.tex", "!stats-mod*.tex")
  yaml::write_yaml(config, "_projr.yml")
  excluded <- suppressMessages(projr_build_recover())
  expect_setequal(excluded$restore, targets)

  config$files$output <- "stats-mod*"
  config$build$steps <- "stats-*"
  config$dev <- NULL
  yaml::write_yaml(config, "_projr.yml")
  retry <- suppressMessages(projr_build_recover())
  expect_true(suppressMessages(projr_build_recover(
    project,
    confirm = retry$confirm
  )))
  expect_setequal(projr_path_get_files("files-output"), targets)
})

test_that("unselected stage inputs only block recovery inside managed outputs", {
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  config$files <- list(output = c("reports/stats-*.csv", "scratch/stats-*.csv"))
  yaml::write_yaml(config, "_projr.yml")
  dir.create("scratch")
  writeLines("outside", "scratch/stats-model.csv")
  target <- "reports/stats-model.csv"
  writeLines("old", target)
  .recover_save(changes = .build_files_clear(.build_files_outputs()))
  plan <- suppressMessages(projr_build_recover())

  dir.create("controls")
  writeLines("settings", "controls/stats-settings.csv")
  fit <- list(steps = "run.R", raw = list(files = "*/stats-*.csv"))
  config$pipelines <- list(study = list(stages = list(fit = fit)))
  yaml::write_yaml(config, "_projr.yml")
  expect_true(projr_yml_check())
  blocked <- suppressMessages(projr_build_recover())
  expect_true(all(c("reports", target) %in% names(blocked$blocked)))
  expect_identical(blocked$restore, "scratch/stats-model.csv")
  expect_error(
    projr_build_recover(project, confirm = plan$confirm),
    "changed since preview"
  )
  expect_false(file.exists(target))

  config$pipelines$study$stages$fit$raw$files <- "controls/*.csv"
  yaml::write_yaml(config, "_projr.yml")
  retry <- suppressMessages(projr_build_recover())
  expect_true(suppressMessages(projr_build_recover(
    project,
    confirm = retry$confirm
  )))
  expect_identical(readLines(target), "old")
  expect_true(projr_yml_check())
})

test_that("a stage bracket pattern does not claim a literal bracket directory", {
  skip_on_os("windows")
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  config$files <- list(output = "models[1]/stats-mod*.csv")
  pattern <- "models[1]/stats-*.csv"
  fit <- list(steps = "run.R", raw = list(files = pattern))
  config$build$steps <- list(list(pipeline = "study"))
  config$pipelines <- list(study = list(stages = list(fit = fit)))
  yaml::write_yaml(config, "_projr.yml")
  target <- "models[1]/stats-model.csv"
  dir.create("models[1]")
  dir.create("models1")
  writeLines("old", target)
  writeLines("settings", "models1/stats-settings.csv")
  expect_identical(
    basename(.stage_files(pattern, "fit", glob = TRUE)),
    "stats-settings.csv"
  )
  .recover_save(changes = .build_files_clear(.build_files_outputs()))
  plan <- suppressMessages(projr_build_recover())
  expect_identical(plan$restore, target)
  expect_true(suppressMessages(projr_build_recover(
    project,
    confirm = plan$confirm
  )))
  expect_identical(readLines(target), "old")
})

test_that("automatic discovery protects missing literal outputs unless excluded", {
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  config$directories$docs <- list(path = "docs")
  targets <- paste0("stats-model.", c("R", "py", "qmd", "Rmd", "ipynb"))
  config$files <- list(output = targets)
  yaml::write_yaml(config, "_projr.yml")
  for (target in targets) {
    writeLines("old", target)
  }
  .recover_save(changes = .build_files_clear(.build_files_outputs()))
  plan <- suppressMessages(projr_build_recover())
  config$build$steps <- NULL
  yaml::write_yaml(config, "_projr.yml")
  blocked <- suppressMessages(projr_build_recover())
  for (target in targets) {
    expect_match(blocked$blocked[[target]], "script or hook")
  }
  expect_error(
    projr_build_recover(project, confirm = plan$confirm),
    "changed since preview"
  )
  expect_false(any(file.exists(targets)))

  config$build$steps <- "!stats-*"
  yaml::write_yaml(config, "_projr.yml")
  retry <- suppressMessages(projr_build_recover())
  expect_true(suppressMessages(projr_build_recover(
    project,
    confirm = retry$confirm
  )))
  for (target in targets) {
    expect_identical(readLines(target), "old")
  }
})

test_that("recovery keeps excluded document paths through directory links", {
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  config$directories$docs <- list(path = "docs")
  config$files <- list(output = "actual/stats-*.md")
  target <- "actual/stats-model.md"
  dir.create("actual")
  writeLines("# Results", target)
  writeLines("# Other", "actual/info.md")
  skip_if_not(suppressWarnings(file.symlink("actual", "alias")))
  withr::defer(fs::link_delete("alias"))
  config$build$steps <- c("run.R", "alias/*.md", "!alias/stats-model.md")
  yaml::write_yaml(config, "_projr.yml")
  expect_identical(projr_path_get_files("files-output"), target)
  .recover_save(changes = .build_files_clear(.build_files_outputs()))
  plan <- suppressMessages(projr_build_recover())
  expect_identical(plan$restore, target)
  config$build$steps <- c("run.R", "alias/*.md", paste0("!", target))
  yaml::write_yaml(config, "_projr.yml")
  expect_true(suppressMessages(projr_build_recover(
    project,
    confirm = plan$confirm
  )))
  expect_identical(readLines(target), "# Results")
})

test_that("automatic Quarto projects protect nested inputs and honor exclusions", {
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  targets <- c("chapters/stats-model.md", "chapters/stats-model.qmd")
  config$files <- list(output = c("chapters/stats-*.md", targets[2]))
  dir.create("chapters")
  for (target in targets) {
    writeLines("# Results", target)
  }
  yaml::write_yaml(config, "_projr.yml")
  .recover_save(changes = .build_files_clear(.build_files_outputs()))
  plan <- suppressMessages(projr_build_recover())
  config$build$steps <- NULL
  config$directories$docs <- list(path = "docs")
  yaml::write_yaml(config, "_projr.yml")
  writeLines("# Home", "index.qmd")
  writeLines("# Intro", "chapters/intro.md")
  website <- list(project = list(type = "website"))
  patterns <- c("index.qmd", "chapters/*.md", "chapters/*.qmd")
  for (render in list(NULL, patterns, c("index.qmd", "chapters/**/*"))) {
    website$project$render <- render
    yaml::write_yaml(website, "_quarto.yml")
    blocked <- suppressMessages(projr_build_recover())
    expect_true(all(targets %in% names(blocked$blocked)))
    expect_error(
      projr_build_recover(project, confirm = plan$confirm),
      "changed since preview"
    )
    expect_false(any(file.exists(targets)))
    expect_false(dir.exists(".quarto"))
  }
  website$project$render <- c(patterns, "!chapters/stats-*.md")
  yaml::write_yaml(website, "_quarto.yml")
  config$build$steps <- "!chapters/stats-*.qmd"
  yaml::write_yaml(config, "_projr.yml")
  retry <- suppressMessages(projr_build_recover())
  expect_setequal(retry$restore, targets)
  expect_true(suppressMessages(projr_build_recover(
    project,
    confirm = retry$confirm
  )))
})

test_that("a Quarto marker alone protects cleared project inputs until excluded", {
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  target <- "chapters/nested/model.qmd"
  config$files <- list(output = target)
  config$directories$docs <- list(path = "docs")
  yaml::write_yaml(config, "_projr.yml")
  dir.create(dirname(target), recursive = TRUE)
  writeLines("# Results", target)
  .recover_save(changes = .build_files_clear(.build_files_outputs()))
  unlink("chapters", recursive = TRUE)
  plan <- suppressMessages(projr_build_recover())
  expect_identical(plan$restore, target)
  config$build$steps <- c("run.R", "@quarto-project")
  for (render in list(NULL, target, "chapters", "chapters/**/*.qmd")) {
    if (!is.null(render)) {
      config[["quarto-project"]] <- list(
        project = list(type = "website", render = list(render))
      )
    }
    yaml::write_yaml(config, "_projr.yml")
    blocked <- suppressMessages(projr_build_recover())
    expect_match(blocked$blocked[[target]], "script or hook")
    expect_error(
      projr_build_recover(project, confirm = plan$confirm),
      "changed since preview"
    )
    expect_false(dir.exists("chapters"))
    expect_false(file.exists("_quarto.yml"))
  }
  config$build$steps <- c(config$build$steps, paste0("!", target))
  yaml::write_yaml(config, "_projr.yml")
  retry <- suppressMessages(projr_build_recover())
  expect_identical(retry$restore, target)
  expect_true(suppressMessages(projr_build_recover(
    project,
    confirm = retry$confirm
  )))
  expect_identical(readLines(target), "# Results")
})

test_that("automatic Bookdown discovery protects cleared chapters and honors exclusions", {
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  targets <- c("chapters/stats-model.md", "chapters/stats-model.Rmd")
  config$files <- list(output = c("chapters/stats-*.md", targets[2]))
  dir.create("chapters")
  for (target in targets) {
    writeLines("# Results", target)
  }
  yaml::write_yaml(config, "_projr.yml")
  .recover_save(changes = .build_files_clear(.build_files_outputs()))
  plan <- suppressMessages(projr_build_recover())
  config$build$steps <- NULL
  config$directories$docs <- list(path = "docs")
  yaml::write_yaml(config, "_projr.yml")
  writeLines("# Home", "index.Rmd")
  book <- list(include_md = TRUE, rmd_subdir = TRUE)
  yaml::write_yaml(book, "_bookdown.yml")
  blocked <- suppressMessages(projr_build_recover())
  expect_true(all(targets %in% names(blocked$blocked)))
  expect_error(
    projr_build_recover(project, confirm = plan$confirm),
    "changed since preview"
  )
  expect_false(any(file.exists(targets)))

  book$rmd_files <- list(html = "index.Rmd")
  book$rmd_subdir <- "chapters"
  book$include_md <- FALSE
  yaml::write_yaml(book, "_bookdown.yml")
  partial <- suppressMessages(projr_build_recover())
  expect_identical(partial$restore, targets[1])
  expect_match(partial$blocked[[targets[2]]], "script or hook")
  config$build$steps <- "!chapters/*.Rmd"
  yaml::write_yaml(config, "_projr.yml")
  retry <- suppressMessages(projr_build_recover())
  expect_setequal(retry$restore, targets)
  expect_true(suppressMessages(projr_build_recover(
    project,
    confirm = retry$confirm
  )))
})

test_that("automatic root documents remain protected outside Quarto render selection", {
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  target <- "stats-model.qmd"
  config$files <- list(output = target)
  yaml::write_yaml(config, "_projr.yml")
  writeLines("# Results", target)
  .recover_save(changes = .build_files_clear(.build_files_outputs()))
  plan <- suppressMessages(projr_build_recover())
  config$build$steps <- NULL
  config$directories$docs <- list(path = "docs")
  yaml::write_yaml(config, "_projr.yml")
  writeLines("# Home", "index.qmd")
  writeLines("project: {type: website, render: [index.qmd]}", "_quarto.yml")
  blocked <- suppressMessages(projr_build_recover())
  expect_match(blocked$blocked[[target]], "script or hook")
  expect_error(
    projr_build_recover(project, confirm = plan$confirm),
    "changed since preview"
  )
  expect_false(file.exists(target))
})

test_that("automatic Quarto discovery protects root and nested Markdown outputs", {
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  targets <- c("stats-model.md", "chapters/stats-model.md")
  config$files <- list(output = c("stats-*.md", "chapters/stats-*.md"))
  dir.create("chapters")
  for (target in targets) {
    writeLines("# Results", target)
  }
  yaml::write_yaml(config, "_projr.yml")
  .recover_save(changes = .build_files_clear(.build_files_outputs()))
  plan <- suppressMessages(projr_build_recover())
  expect_setequal(plan$restore, targets)
  config$build$steps <- NULL
  config$directories$docs <- list(path = "docs")
  yaml::write_yaml(config, "_projr.yml")
  writeLines("# Home", "index.qmd")
  for (render in list(
    NULL,
    c("index.qmd", "*.md"),
    c("index.qmd", "chapters")
  )) {
    website <- list(type = "website")
    website$render <- render
    yaml::write_yaml(list(project = website), "_quarto.yml")
    blocked <- suppressMessages(projr_build_recover())
    expect_true(targets[2] %in% names(blocked$blocked))
    if (!"chapters" %in% render) {
      expect_true(targets[1] %in% names(blocked$blocked))
    }
    expect_error(
      projr_build_recover(project, confirm = plan$confirm),
      "changed since preview"
    )
    expect_false(any(file.exists(targets)))
  }
})

test_that("explicit Quarto chapters protect retained book inputs during recovery", {
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  config$files <- list(output = "stats-*.md")
  config$directories$docs <- list(path = "docs")
  config$build$steps <- "index.qmd"
  writeLines("# Index", "index.qmd")
  yaml::write_yaml(config, "_projr.yml")
  target <- "stats-model.md"
  other <- "stats-other.md"
  for (file in c(target, other)) {
    writeLines("# Results", file)
  }
  original <- list(
    project = list(type = "book"),
    book = list(chapters = list("index.qmd", other))
  )
  yaml::write_yaml(original, "_quarto.yml")
  .recover_save(changes = .build_files_clear(.build_files_outputs()))
  plan <- suppressMessages(projr_build_recover())
  expect_setequal(plan$restore, c(target, other))

  for (role in c("references", "appendices")) {
    changed <- original
    changed$book[[role]] <- if (role == "appendices") list(target) else target
    yaml::write_yaml(changed, "_quarto.yml")
    blocked <- suppressMessages(projr_build_recover())
    expect_identical(blocked$restore, other)
    expect_match(blocked$blocked[[target]], "script or hook")
    expect_error(
      projr_build_recover(project, confirm = plan$confirm),
      "changed since preview"
    )
    expect_false(any(file.exists(c(target, other))))
  }

  config$build$steps <- c("index.qmd", paste0("!", target))
  yaml::write_yaml(config, "_projr.yml")
  retry <- suppressMessages(projr_build_recover())
  expect_setequal(retry$restore, c(target, other))
  expect_true(suppressMessages(projr_build_recover(
    project,
    confirm = retry$confirm
  )))
  expect_identical(readLines(target), "# Results")
})

test_that("a combined book exclusion applies only to retained inputs", {
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  target <- "stats-model.md"
  config$files <- list(output = "stats-*.md")
  config$directories$docs <- list(path = "docs")
  config$build$steps <- list(
    "index.qmd",
    list(pipeline = "results"),
    paste0("!", target)
  )
  config$pipelines <- list(results = list(steps = "results.qmd"))
  yaml::write_yaml(config, "_projr.yml")
  writeLines("# Home", "index.qmd")
  writeLines("# Results", "results.qmd")
  writeLines("# Old", target)
  writeLines(
    c(
      "project: {type: book}",
      "book: {chapters: [index.qmd, results.qmd], appendices: [stats-model.md]}"
    ),
    "_quarto.yml"
  )
  .recover_save(changes = .build_files_clear(.build_files_outputs()))
  before <- .stage_directory(project)
  plan <- suppressMessages(projr_build_recover())
  expect_identical(.stage_directory(project), before)
  expect_identical(plan$restore, target)
  expect_false(file.exists(target))

  changed <- config
  changed$files$output <- target
  changed$pipelines$results$steps <- c("results.qmd", target)
  yaml::write_yaml(changed, "_projr.yml")
  blocked <- suppressMessages(projr_build_recover())
  expect_match(blocked$blocked[[target]], "script or hook")
  expect_error(
    projr_build_recover(project, confirm = plan$confirm),
    "changed since preview"
  )
  expect_false(file.exists(target))

  yaml::write_yaml(config, "_projr.yml")
  expect_true(suppressMessages(projr_build_recover(
    project,
    confirm = plan$confirm
  )))
  expect_identical(readLines(target), "# Old")
})

test_that("repeated inline matches do not extend a book across a pipeline", {
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  target <- "stats-model.md"
  config$files <- list(output = target)
  config$directories$docs <- list(path = "docs")
  config$build$steps <- list("index.qmd", list(pipeline = "extra"), "*")
  config$pipelines <- list(extra = list(steps = c("*.md", paste0("!", target))))
  yaml::write_yaml(config, "_projr.yml")
  writeLines("# Index", "index.qmd")
  writeLines("# Notes", "notes.md")
  writeLines("# Old", target)
  writeLines(
    c("project: {type: book}", "book:", "  chapters: [index.qmd]"),
    "_quarto.yml"
  )
  .recover_save(changes = .build_files_clear(.build_files_outputs()))
  plan <- suppressMessages(projr_build_recover())
  expect_identical(plan$restore, target)
  cat("  appendices: [stats-model.md]\n", file = "_quarto.yml", append = TRUE)

  for (steps in list(
    config$build$steps,
    list("*.qmd", list(pipeline = "extra"), "index.qmd", "run.R")
  )) {
    config$build$steps <- steps
    yaml::write_yaml(config, "_projr.yml")
    blocked <- suppressMessages(projr_build_recover())
    expect_match(blocked$blocked[[target]], "script or hook")
    expect_error(
      projr_build_recover(project, confirm = plan$confirm),
      "changed since preview"
    )
    expect_false(file.exists(target))
  }
})

test_that("linked project chapters protect outputs with a different extension", {
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  config$files <- list(output = "stats-*.csv")
  target <- "stats-model.csv"
  writeLines("old", target)
  yaml::write_yaml(config, "_projr.yml")
  .recover_save(changes = .build_files_clear(.build_files_outputs()))
  plan <- suppressMessages(projr_build_recover())
  expect_identical(plan$restore, target)
  dir.create("chapters")
  config$directories$docs <- list(path = "docs")
  for (bookdown in c(FALSE, TRUE)) {
    index <- if (bookdown) "index.Rmd" else "index.qmd"
    chapter <- if (bookdown) "chapters/results.Rmd" else "chapters/results.md"
    path <- if (bookdown) "_bookdown.yml" else "_quarto.yml"
    writeLines("# Home", index)
    skip_if_not(suppressWarnings(file.symlink(
      file.path("..", target),
      chapter
    )))
    files <- c(index, chapter)
    settings <- if (bookdown) {
      list(rmd_files = files)
    } else {
      list(project = list(type = "website", render = files))
    }
    yaml::write_yaml(settings, path)
    config$build$steps <- NULL
    yaml::write_yaml(config, "_projr.yml")
    blocked <- suppressMessages(projr_build_recover())
    expect_match(blocked$blocked[[target]], "script or hook")
    expect_error(
      projr_build_recover(project, confirm = plan$confirm),
      "changed since preview"
    )
    expect_false(file.exists(target))
    # Directory discovery also sees a dangling chapter link.
    discovery <- if (bookdown) {
      list(rmd_subdir = TRUE)
    } else {
      list(project = list(type = "website", render = c(index, "chapters/*.md")))
    }
    yaml::write_yaml(discovery, path)
    discovered <- suppressMessages(projr_build_recover())
    expect_match(discovered$blocked[[target]], "script or hook")
    config$build$steps <- paste0("!", chapter)
    yaml::write_yaml(config, "_projr.yml")
    retry <- suppressMessages(projr_build_recover())
    expect_identical(retry$restore, target)
    fs::link_delete(chapter)
    unlink(c(path, index))
  }
})

test_that("an interrupted publication is independent of checkout rollback", {
  project <- .recover_fixture()
  pending <- file.path(".projr", "pending-publications", uuid::UUIDgenerate())
  fs::dir_create(pending)
  receipt <- file.path(pending, "publication.json")
  writeLines("{}", receipt)
  expect_message(expect_null(projr_build_recover()), "projr_publish_retry")
  expect_silent(.build_recovery_guard(project, TRUE))
  expect_identical(readLines(receipt), "{}")
})

test_that("a file restored with its directory needs only one confirmation", {
  project <- .recover_fixture()
  config <- yaml::read_yaml("_projr.yml")
  config$files <- list(output = "reports/data")
  yaml::write_yaml(config, "_projr.yml")
  .recover_save(changes = writeLines("failed", "reports/data"))
  plan <- suppressMessages(projr_build_recover())
  expect_true(all(c("reports", "reports/data") %in% plan$restore))
  expect_true(projr_build_recover(project, confirm = plan$confirm))
  expect_identical(readLines("reports/data"), "old")
  expect_silent(.build_recovery_guard(project, TRUE))
})

test_that("declaring raw files after a snapshot protects package data on retry", {
  project <- .recover_fixture()
  writeLines(c("Package: test", "Version: 0.0.1"), "DESCRIPTION")
  dir.create("data")
  writeLines("old", "data/input.txt")
  .recover_save(changes = writeLines("new", "data/input.txt"))
  before <- suppressMessages(projr_build_recover())
  expect_true("data" %in% before$restore)
  config <- yaml::read_yaml("_projr.yml")
  config$files <- list(raw = "data/input.txt")
  yaml::write_yaml(config, "_projr.yml")
  projr_yml_check()
  after <- suppressMessages(projr_build_recover())
  expect_match(after$blocked$data, "raw input.*data/input.txt")
  expect_error(
    projr_build_recover(project, confirm = before$confirm),
    "changed since preview"
  )
  expect_false(projr_build_recover(project, confirm = after$confirm))
  expect_identical(readLines("data/input.txt"), "new")
})

test_that("unreadable evidence blocks only its own recovery and warns in development", {
  skip_on_os("windows")
  project <- .recover_fixture()
  .recover_save()
  plan <- suppressMessages(projr_build_recover())
  path <- file.path(plan$dir, "state.rds")
  Sys.chmod(path, "0000")
  withr::defer(Sys.chmod(path, "0600"))
  if (file.access(path, 4L) == 0L) {
    hash <- .recovery_hash
    local_mocked_bindings(.recovery_hash = function(file) {
      if (identical(file, path)) {
        stop("permission denied")
      }
      hash(file)
    })
  }
  current <- suppressMessages(projr_build_recover())
  expect_identical(current$outcome, "unknown")
  expect_error(
    projr_build_recover(project, confirm = current$confirm),
    "read access"
  )
  expect_error(
    projr_build_recover(project, confirm = plan$confirm),
    "changed since preview"
  )
  expect_warning(
    .build_recovery_guard(project, FALSE),
    "Unresolved build recovery"
  )
  expect_error(
    .build_recovery_guard(project, TRUE),
    "Unresolved build recovery"
  )
  expect_identical(readLines("VERSION"), "0.0.2")
  .recover_save("0.0.3")
  both <- suppressMessages(projr_build_recover())
  expect_setequal(
    vapply(both, `[[`, "", "outcome"),
    c("unknown", "interrupted")
  )
})

test_that("restoring package data leaves raw file group members in place", {
  project <- .recover_fixture()
  writeLines(c("Package: test", "Version: 0.0.1"), "DESCRIPTION")
  dir.create("data")
  writeLines("old input", "data/input.txt")
  writeLines("old output", "data/result.txt")
  config <- yaml::read_yaml("_projr.yml")
  config$files <- list(raw = "data/input.txt")
  yaml::write_yaml(config, "_projr.yml")
  .recover_save(changes = {
    writeLines("new input", "data/input.txt")
    writeLines("failed", "data/result.txt")
  })
  plan <- suppressMessages(projr_build_recover())
  expect_true("data" %in% plan$restore)
  expect_true(projr_build_recover(project, confirm = plan$confirm))
  expect_identical(readLines("data/input.txt"), "new input")
  expect_identical(readLines("data/result.txt"), "old output")
})
