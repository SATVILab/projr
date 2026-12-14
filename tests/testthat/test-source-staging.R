.test_stage_project <- function(cache = NULL) {
  project <- withr::local_tempdir(.local_envir = parent.frame())
  withr::local_dir(project, .local_envir = parent.frame())
  directories <- list(`raw-data` = list(path = "inputs"))
  if (!is.null(cache)) {
    directories$cache <- list(path = cache, projr = TRUE)
  }
  yaml::write_yaml(list(directories = directories), "_projr.yml")
  dir.create("inputs")
}

test_that("source transfers prefer private staging outside version folders", {
  .test_stage_project()
  stage <- .source_stage_dir("inputs")
  expect_identical(
    .test_path_real(dirname(stage)),
    .test_path_real(".projr/staging")
  )
  expect_match(basename(stage), "^[.]projr-source-")
  expect_true(.is_same_filesystem(stage, "inputs"))
})

test_that("a configured build cache is preferred only on the target device", {
  cache <- withr::local_tempdir()
  .test_stage_project(cache)
  path <- "inputs/missing/raw"
  stage <- .source_stage_dir(path)
  expect_identical(
    .test_path_real(dirname(stage)),
    .test_path_real(file.path(cache, ".projr/staging"))
  )
  expect_false(dir.exists(path))
  local_mocked_bindings(.is_same_filesystem = function(...) FALSE)
  expect_identical(
    dirname(.source_stage_dir(path)),
    file.path(getwd(), "inputs")
  )
})

test_that("unusable or linked build staging leaves transfers beside their target", {
  .test_stage_project("cache")
  fs::dir_create("cache")
  writeLines("keep", "cache/.projr")
  expect_identical(dirname(.source_stage_dir("inputs")), getwd())
  expect_identical(readLines("cache/.projr"), "keep")
  skip_on_os("windows")
  unlink("cache/.projr")
  other <- withr::local_tempdir()
  expect_true(file.symlink(other, "cache/.projr"))
  expect_identical(dirname(.source_stage_dir("inputs")), getwd())
  expect_length(list.files(other, all.files = TRUE, no.. = TRUE), 0L)
})

test_that("only the originating checkout can reclaim an interrupted download", {
  skip_if(.is_test_cran())
  .test_stage_project()
  ready <- file.path(getwd(), "ready")
  child <- callr::r_bg(
    function(package, project, ready) {
      if (file.exists(file.path(package, "R", "source-staging.R"))) {
        pkgload::load_all(package, compile = FALSE, quiet = TRUE)
      } else {
        library("projr", lib.loc = dirname(package))
      }
      setwd(project)
      stage <- projr:::.source_stage_dir("inputs")
      claim <- projr:::.source_download_claim(stage)
      writeLines("partial download", file.path(stage, "data"))
      writeLines(stage, ready)
      repeat {
        Sys.sleep(0.1)
      }
    },
    args = list(getNamespaceInfo(asNamespace("projr"), "path"), getwd(), ready),
    supervise = TRUE
  )
  withr::defer(if (child$is_alive()) child$kill())
  deadline <- Sys.time() + 30
  while (!file.exists(ready) && child$is_alive() && Sys.time() < deadline) {
    Sys.sleep(0.05)
  }
  if (!file.exists(ready)) {
    stop("Child did not reach the download: ", child$read_error())
  }
  stage <- readLines(ready)
  parent <- dirname(stage)
  .source_stages_reclaim(parent)
  expect_identical(readLines(file.path(stage, "data")), "partial download")
  expect_true(child$kill())
  child$wait(5000)
  expect_false(child$is_alive())

  other <- withr::local_tempdir()
  file.copy("_projr.yml", other)
  withr::with_dir(other, .source_stages_reclaim(parent))
  expect_true(dir.exists(stage))
  lock <- file.path(stage, ".active")
  saved <- file.path(stage, "original-lock")
  expect_true(file.rename(lock, saved))
  expect_true(file.create(lock))
  .source_stages_reclaim(parent)
  expect_true(dir.exists(stage))
  unlink(lock)
  expect_true(file.rename(saved, lock))
  backup <- .source_stage_dir("inputs")
  writeLines("original", file.path(backup, "data"))
  copied <- .source_stage_dir("inputs")
  expect_true(all(file.copy(
    file.path(stage, c(".download", ".active")),
    copied
  )))
  .source_stages_reclaim(parent)
  expect_false(dir.exists(stage))
  expect_identical(readLines(file.path(backup, "data")), "original")
  expect_true(dir.exists(copied))
})

test_that("cleaning a plan leaves replaced staging paths alone", {
  .test_stage_project()
  dir <- .source_stage_dir("inputs")
  claim <- .source_download_claim(dir)
  .source_stages_reclaim(dirname(dir))
  expect_true(dir.exists(dir))
  filelock::unlock(claim$guard)
  expect_true(file.rename(dir, paste0(dir, "-retained")))
  dir.create(dir)
  writeLines("someone else's data", file.path(dir, "user"))
  .source_stages_release(stats::setNames(list(claim), dir))
  expect_identical(readLines(file.path(dir, "user")), "someone else's data")
})

test_that("copying a producer file group only writes to the consumer", {
  .test_stage_project()
  dir.create("producer")
  writeLines("files: {output: result.csv}", "producer/_projr.yml")
  writeLines("result", "producer/result.csv")
  config <- .yml_get("default")
  config$remotes$project$analysis <- list(path = "producer", stage = "dev")
  config$build$source$analysis$content <- list(`raw-data` = "files-output")
  .yml_set(config)

  expect_true(projr_source())
  expect_identical(readLines("inputs/result.csv"), "result")
  expect_false(dir.exists("producer/.projr"))
  expect_length(list.files(".projr/staging", all.files = TRUE, no.. = TRUE), 0L)
})
