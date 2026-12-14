.test_cas_build_store <- function(path) {
  inputs <- withr::local_tempdir()
  writeLines("original input", file.path(inputs, "archive.txt"))
  .cas_store_publish(path, c(raw = inputs), "v1.0.0")
}

.test_cas_build_expect_input <- function(path, snapshot) {
  restore <- withr::local_tempdir()
  .cas_store_read(path, snapshot, "raw", restore)
  expect_identical(
    readLines(file.path(restore, "archive.txt")),
    "original input"
  )
}

test_that("writable build output stays separate from a local CAS store", {
  project <- withr::local_tempdir()
  withr::local_dir(project)
  store <- "workspace/cas"
  snapshot <- .test_cas_build_store(store)
  writeLines("writeLines('ran', 'hook-marker')", "hook.R")
  writeLines("writeLines('ran', 'script-marker')", "report.R")
  steps <- list(steps = "report.R", hooks = list(pre = "hook.R"))
  config <- list(build = c(list(git = FALSE), steps), dev = steps)

  for (output in c("workspace", store, file.path(store, "objects"))) {
    config$directories <- list(output = list(path = output))
    yaml::write_yaml(config, "_projr.yml")
    for (clear in c("never", "pre", "post")) {
      expect_error(
        projr_build_dev(project = project, clear_output = clear),
        "CAS store at .* overlaps"
      )
    }
    expect_false(any(file.exists(c("hook-marker", "script-marker"))))
    .test_cas_build_expect_input(store, snapshot)
  }

  expect_error(projr_build_patch(project = project), "CAS store at .* overlaps")
  expect_false(any(file.exists(c("hook-marker", "script-marker", "VERSION"))))

  config$directories$output$path <- "workspace/results"
  yaml::write_yaml(config, "_projr.yml")
  expect_true(projr_build_dev(project = project))
  expect_true(all(file.exists(c("hook-marker", "script-marker"))))
  .test_cas_build_expect_input(store, snapshot)
})

test_that("the active staging directory stays separate from a local CAS store", {
  project <- withr::local_tempdir()
  withr::local_dir(project)
  writeLines("directories: {cache: {path: scratch, projr: true}}", "_projr.yml")
  store <- projr_path_get_staging_dir()
  snapshot <- .test_cas_build_store(store)
  writeLines("writeLines('ran', 'hook-marker')", "hook.R")
  writeLines("writeLines('ran', 'script-marker')", "report.R")
  yaml::write_yaml(
    list(
      directories = list(
        cache = list(path = "scratch", projr = TRUE),
        output = list(path = "results")
      ),
      build = list(git = FALSE),
      dev = list(steps = "report.R", hooks = list(pre = "hook.R"))
    ),
    "_projr.yml"
  )

  expect_error(
    projr_build_dev(project = project),
    "overlaps the build staging directory"
  )
  expect_false(any(file.exists(c("hook-marker", "script-marker"))))
  .test_cas_build_expect_input(store, snapshot)

  sibling <- "scratch/cas"
  fs::file_move(store, sibling)
  expect_true(projr_build_dev(project = project))
  .test_cas_build_expect_input(sibling, snapshot)

  unlink(c(store, "script-marker"), recursive = TRUE)
  writeLines(
    "stopifnot(file.rename('scratch/cas', projr::projr_path_get_staging_dir()))",
    "hook.R"
  )
  expect_error(
    projr_build_dev(project = project),
    "overlaps the directory selected for clearing"
  )
  expect_false(file.exists("script-marker"))
  .test_cas_build_expect_input(store, snapshot)
})

test_that("cleanup skips an old build directory containing a local CAS store", {
  project <- withr::local_tempdir()
  withr::local_dir(project)
  writeLines("directories: {cache: {path: scratch, projr: true}}", "_projr.yml")
  root <- dirname(projr_path_get_staging_dir())
  store <- file.path(root, "v9.0.0")
  snapshot <- .test_cas_build_store(store)
  stale <- file.path(root, "v8.0.0")
  yaml::write_yaml(
    list(
      directories = list(cache = list(path = "scratch", projr = TRUE)),
      build = list(git = FALSE, steps = list()),
      dev = list("clear-old-builds" = TRUE)
    ),
    "_projr.yml"
  )

  fs::dir_create(stale)
  expect_true(projr_build_dev(project = project))
  expect_false(dir.exists(stale))
  .test_cas_build_expect_input(store, snapshot)

  fs::dir_create(stale)
  expect_true(projr_build_patch(project = project))
  expect_false(dir.exists(stale))
  .test_cas_build_expect_input(store, snapshot)
})

test_that("old-stage cleanup keeps unreadable directories and finishes the build", {
  skip_if(Sys.info()[["sysname"]] != "Linux")
  project <- withr::local_tempdir()
  withr::local_dir(project)
  blocked <- ".projr/staging/v0.0.0/locked"
  stale <- ".projr/staging/v0.0.1"
  fs::dir_create(c(blocked, stale))
  writeLines("previous bytes", file.path(blocked, "data"))
  withr::defer(if (dir.exists(blocked)) Sys.chmod(blocked, "0700"))
  Sys.chmod(blocked, "0000")
  skip_if(file.access(blocked, 5L) == 0L, "Cannot restrict directory access")

  yaml::write_yaml(
    list(
      build = list(git = FALSE, steps = list(), hooks = list(post = "post.R"))
    ),
    "_projr.yml"
  )
  writeLines("0.0.1", "VERSION")
  writeLines("writeLines('ran', 'post-marker')", "post.R")
  expect_true(projr_build_patch(project = project, clear_output = "never"))
  expect_identical(projr_version_get(), "0.0.2")
  expect_true(file.exists("post-marker"))
  expect_false(dir.exists(stale))
  Sys.chmod(blocked, "0700")
  expect_identical(readLines(file.path(blocked, "data")), "previous bytes")
})

test_that("a moved CAS store blocks only its own output recovery", {
  skip_if(Sys.which("git") == "")
  project <- withr::local_tempdir()
  withr::local_dir(project)
  withr::local_envvar(PROJR_GIT_USE_GERT = "false")
  snapshot <- .test_cas_build_store("archive")
  fs::dir_create(c("results", "independent"))
  writeLines("old result", "results/prior.txt")
  writeLines("independent result", "independent/prior.txt")
  writeLines("0.0.1", "VERSION")
  writeLines(
    "stopifnot(file.rename('archive', 'results/archive'))",
    "hook.R"
  )
  writeLines(
    c(
      "writeLines('new result', projr::projr_path_get('output', 'report.txt'))",
      "writeLines('failed build', 'results/prior.txt')",
      "writeLines('failed build', 'independent/prior.txt')"
    ),
    "report.R"
  )
  yaml::write_yaml(
    list(
      directories = list(
        output = list(path = "results"),
        `output-independent` = list(path = "independent")
      ),
      build = list(
        git = list(commit = TRUE, push = FALSE, `add-untracked` = FALSE),
        steps = "report.R",
        hooks = list(pre = "hook.R")
      )
    ),
    "_projr.yml"
  )
  git <- function(...) trimws(processx::run("git", c(...))$stdout)
  git("init", "--quiet")
  git("add", "--", "_projr.yml", "VERSION", "hook.R", "report.R")
  git("commit", "--quiet", "-m", "Initial")
  version_index <- git("ls-files", "--stage", "--", "VERSION")
  version_before <- readLines("VERSION")

  expect_message(
    expect_error(
      projr_build_patch(project = project, clear_output = "never"),
      "CAS store at .* overlaps the final output directory"
    ),
    "Recovery snapshot kept at"
  )
  expect_identical(readLines("VERSION"), version_before)
  expect_identical(git("ls-files", "--stage", "--", "VERSION"), version_index)
  expect_identical(readLines("independent/prior.txt"), "independent result")
  expect_identical(readLines("results/prior.txt"), "failed build")
  expect_false(file.exists("results/report.txt"))
  .test_cas_build_expect_input("results/archive", snapshot)

  recovery <- list.dirs(".projr/recovery", recursive = FALSE)
  expect_length(recovery, 1L)
  state <- readRDS(file.path(recovery, "state.rds"))
  result <- Filter(
    function(entry) basename(entry$path) == "results",
    state$dirs
  )
  expect_identical(
    readLines(file.path(result[[1L]]$copy, "prior.txt")),
    "old result"
  )

  fs::file_move("results/archive", "archive")
  expect_error(projr_build_patch(project = project), "projr_build_recover")
  preview <- suppressMessages(projr_build_recover())
  expect_true(projr_build_recover(
    project,
    confirm = preview$confirm,
    action = "resolve"
  ))
  writeLines("invisible(NULL)", "hook.R")
  expect_true(projr_build_patch(project = project, clear_output = "never"))
  expect_identical(projr_version_get(), "0.0.2")
  expect_identical(readLines("results/report.txt"), "new result")
  .test_cas_build_expect_input("archive", snapshot)
  expect_identical(list.dirs(".projr/recovery", recursive = FALSE), recovery)
})

test_that("an unreadable output blocks only its own recovery", {
  project <- withr::local_tempdir()
  withr::local_dir(project)
  fs::dir_create(c("results", "independent"))
  writeLines("old result", "results/prior.txt")
  writeLines("independent result", "independent/prior.txt")
  writeLines("0.0.1", "VERSION")
  changelog <- charToRaw("Earlier notes\r\n")
  writeBin(changelog, "CHANGELOG.md")
  locked <- "results/locked"
  withr::defer(if (dir.exists(locked)) Sys.chmod(locked, "0700"))
  probe <- tempfile(tmpdir = project)
  fs::dir_create(probe)
  Sys.chmod(probe, "0000")
  enforce_permissions <- tryCatch(
    {
      fs::dir_ls(probe)
      FALSE
    },
    EACCES = function(e) TRUE,
    EPERM = function(e) TRUE
  )
  Sys.chmod(probe, "0700")
  fs::dir_delete(probe)
  if (!enforce_permissions) {
    scan <- .path_find_cas_overlap
    local_mocked_bindings(.path_find_cas_overlap = function(path, fail = TRUE) {
      if (fail && dir.exists(file.path(path, "locked"))) {
        stop(errorCondition(
          "[EACCES] Failed to search results/locked: permission denied",
          class = c("EACCES", "fs_error")
        ))
      }
      scan(path, fail = fail)
    })
  }
  yaml::write_yaml(
    list(
      directories = list(
        output = list(path = "results"),
        `output-independent` = list(path = "independent")
      ),
      build = list(
        git = FALSE,
        `r-packages` = list(snapshot = FALSE),
        steps = "report.R"
      )
    ),
    "_projr.yml"
  )
  writeLines(
    c(
      "writeLines('failed build', 'results/prior.txt')",
      "writeLines('failed build', 'independent/prior.txt')",
      "writeLines('failed history', 'CHANGELOG.md')",
      "writeLines('failed citation', 'CITATION.cff')",
      "dir.create('results/locked')",
      "writeLines('keep partial data', 'results/locked/data.txt')",
      if (enforce_permissions) "Sys.chmod('results/locked', '0000')",
      "stop('planned failure')"
    ),
    "report.R"
  )

  expect_message(
    expect_error(projr_build_patch(project = project), "planned failure"),
    "\\[(EACCES|EPERM)\\].*results/locked"
  )
  expect_identical(readLines("VERSION"), "0.0.1")
  expect_identical(.pub_file_bytes("CHANGELOG.md"), changelog)
  expect_false(file.exists("CITATION.cff"))
  expect_identical(readLines("independent/prior.txt"), "independent result")
  expect_identical(readLines("results/prior.txt"), "failed build")
  recovery <- list.dirs(".projr/recovery", recursive = FALSE)
  expect_length(recovery, 1L)
  state <- readRDS(file.path(recovery, "state.rds"))
  entry <- Filter(function(entry) basename(entry$path) == "results", state$dirs)
  expect_identical(
    readLines(file.path(entry[[1L]]$copy, "prior.txt")),
    "old result"
  )

  Sys.chmod(locked, "0700")
  expect_identical(
    readLines(file.path(locked, "data.txt")),
    "keep partial data"
  )
  unlink(locked, recursive = TRUE)
  preview <- suppressMessages(projr_build_recover())
  expect_true(projr_build_recover(
    project,
    confirm = preview$confirm,
    action = "resolve"
  ))
  writeLines("writeLines('retry result', 'results/prior.txt')", "report.R")
  expect_true(projr_build_patch(project = project))
  expect_identical(projr_version_get(), "0.0.2")
  expect_identical(readLines("results/prior.txt"), "retry result")
  expect_identical(list.dirs(".projr/recovery", recursive = FALSE), recovery)
})
