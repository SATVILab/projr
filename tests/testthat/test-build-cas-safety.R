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
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  withr::local_dir(project)
  store <- "workspace/cas"
  snapshot <- .test_cas_build_store(store)
  writeLines("writeLines('ran', 'hook-marker')", "hook.R")
  writeLines("writeLines('ran', 'script-marker')", "report.R")
  steps <- list(scripts = "report.R", hooks = list(pre = "hook.R"))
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
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  withr::local_dir(project)
  store <- "scratch/projr/dev"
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
      dev = list(scripts = "report.R", hooks = list(pre = "hook.R"))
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
    "stopifnot(file.rename('scratch/cas', 'scratch/projr/dev'))",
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
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  withr::local_dir(project)
  store <- "scratch/projr/v9.0.0"
  snapshot <- .test_cas_build_store(store)
  stale <- "scratch/projr/v8.0.0"
  yaml::write_yaml(
    list(
      directories = list(cache = list(path = "scratch", projr = TRUE)),
      build = list(git = FALSE, scripts = list()),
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

test_that("final output and recovery leave a store moved by a hook intact", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  withr::local_dir(project)
  snapshot <- .test_cas_build_store("archive")
  writeLines("stopifnot(file.rename('archive', 'results'))", "hook.R")
  writeLines(
    "writeLines('new result', projr::projr_path_get('output', 'report.txt'))",
    "report.R"
  )
  yaml::write_yaml(
    list(
      directories = list(output = list(path = "results")),
      build = list(
        git = FALSE,
        scripts = "report.R",
        hooks = list(pre = "hook.R")
      )
    ),
    "_projr.yml"
  )

  expect_error(
    projr_build_patch(project = project),
    "CAS store at .* overlaps the final output directory"
  )
  expect_false(file.exists("results/report.txt"))
  .test_cas_build_expect_input("results", snapshot)
})
