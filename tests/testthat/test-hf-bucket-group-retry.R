test_that("two bucket titles finish the original grouped publication after partial payload and close", {
  skip_if(.is_test_select())
  skip_if(.is_test_cran())
  skip_if(Sys.which("git") == "")
  skip_if_not(
    exists(".dest_send_groups", mode = "function"),
    "Requires grouped publication from #1275"
  )
  fake <- .test_hf_fake()
  project <- .test_hf_project(list(
    repo = "ns/data",
    "repo-type" = "bucket",
    prefix = "study",
    structure = "latest"
  ))
  config <- yaml::read_yaml("_projr.yml")
  config$directories$"raw-extra" <- list(path = "_raw_extra")
  config$remotes$hf$alias <- config$remotes$hf$hub
  config$build$git <- TRUE
  config$build$dest <- list(
    hub = list(content = "raw-data"),
    alias = list(content = "raw-extra")
  )
  yaml::write_yaml(config, "_projr.yml")
  dir.create("_raw_extra")
  writeLines("old input", "_raw_data/a.txt")
  writeLines("old extra", "_raw_extra/a.txt")
  withr::local_envvar(c(
    GIT_AUTHOR_NAME = "projr test",
    GIT_COMMITTER_NAME = "projr test",
    GIT_AUTHOR_EMAIL = "fixture@example.org",
    GIT_COMMITTER_EMAIL = "fixture@example.org"
  ))
  origin <- withr::local_tempdir()
  git <- function(...) processx::run("git", c(...))
  git("init", "--quiet", "--bare", "-b", "main", origin)
  git("init", "--quiet", "-b", "main")
  git("remote", "add", "origin", origin)
  git("add", ".")
  git("commit", "--quiet", "-m", "fixture")
  git("push", "-u", "origin", "main")

  lock <- "study/.projr/publish.json"
  generation <- "study/.projr/generation"
  version <- "study/VERSION"
  history <- "study/BUILD-history.csv"
  commits_for <- function(path, op = "add") {
    sum(vapply(
      fake$commits(),
      function(call) {
        any(vapply(
          call$args$operations,
          function(operation) {
            identical(operation$path_in_repo, path) &&
              identical(operation$op, op)
          },
          TRUE
        ))
      },
      TRUE
    ))
  }
  projr_build_patch(project = project)
  expect_identical(commits_for(lock), 1L)
  expect_identical(commits_for(generation), 1L)
  old <- lapply(c(version, generation, history), fake$read)
  writeLines("new input", "_raw_data/a.txt")
  writeLines("new extra", "_raw_extra/a.txt")
  file.create("_raw_extra/empty.txt")

  phase <- "payload"
  fake$hook <- function(command, args) {
    if (command != "commit") {
      return()
    }
    keys <- vapply(args$operations, `[[`, "", "path_in_repo")
    if (phase == "payload" && any(startsWith(keys, "study/raw-extra/"))) {
      expect_identical(fake$read("study/raw-data/a.txt"), "new input")
      fake$commit(args$operations[1L])
      stop("interrupted second title payload")
    }
    if (phase == "close" && history %in% keys) {
      fake$commit(args$operations)
      stop("interrupted grouped metadata close")
    }
  }
  expect_error(
    projr_build_patch(project = project),
    "interrupted second title payload"
  )
  expect_identical(lapply(c(version, generation, history), fake$read), old)
  expect_true(lock %in% fake$files())
  expect_error(
    projr_get("hf", remote = "hub", label = "raw-data"),
    "publish.json"
  )
  pending <- list.dirs(
    .pub_pending_root(),
    recursive = FALSE,
    full.names = TRUE
  )
  expect_length(pending, 1L)
  receipt <- .pub_pending_read(pending)
  expect_setequal(
    vapply(receipt$destinations, `[[`, "", "key"),
    c("hf:hub", "hf:alias")
  )

  # Content edited after the build must not replace the frozen payload.
  writeLines("scratch edit", "_raw_data/a.txt")
  phase <- "close"
  expect_error(
    projr_publish_retry(project = project),
    "interrupted grouped metadata close"
  )
  expect_true(lock %in% fake$files())
  expect_identical(lapply(c(version, generation), fake$read), old[1:2])
  expect_false(identical(fake$read(history), old[[3L]]))
  marker <- jsonlite::fromJSON(paste(fake$read(lock), collapse = "\n"))
  expect_identical(marker$run_id, receipt$id)
  expect_true(file.exists(file.path(pending, marker$attempt_id, "close.json")))
  expect_false(any(vapply(
    .pub_pending_read(pending)$destinations,
    `[[`,
    TRUE,
    "done"
  )))

  phase <- "done"
  expect_true(projr_publish_retry(project = project))
  expect_false(lock %in% fake$files())
  expect_false(dir.exists(pending))
  expect_identical(fake$read(generation), marker$attempt_id)
  expect_identical(commits_for(generation), 2L)
  expect_identical(commits_for(lock, "delete"), 2L)
  expect_identical(
    .pub_version_line(fake$read(version), "Project")$version,
    "0.0.3"
  )
  builds <- utils::read.csv(text = paste(fake$read(history), collapse = "\n"))
  expect_identical(sum(builds$run_id == receipt$id), 1L)
  dirs <- utils::read.csv(
    text = paste(fake$read("study/VERSION-history.csv"), collapse = "\n")
  )
  expect_setequal(
    dirs$directory[
      dirs$run_id == receipt$id & dirs$availability == "available"
    ],
    c("raw-data", "raw-extra")
  )
  unlink(c("_raw_data", "_raw_extra"), recursive = TRUE)
  projr_restore(c("raw-data", "raw-extra"), destination = "hf:hub")
  expect_identical(readLines("_raw_data/a.txt"), "new input")
  expect_identical(readLines("_raw_extra/a.txt"), "new extra")
  expect_equal(file.size("_raw_extra/empty.txt"), 0)
})
