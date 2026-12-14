test_that("an ordinary cache cannot be nested in disposable staging", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  path <- ".projr/staging/v1.0.0/my-data"
  fs::dir_create(path)
  file <- file.path(path, "precious")
  writeLines("keep", file)
  writeLines("1.2.3", "VERSION")
  writeLines(
    c(
      "directories:",
      "  cache-data: {path: .projr/staging/v1.0.0/my-data}",
      "build: {git: false, scripts: []}"
    ),
    "_projr.yml"
  )
  expect_error(projr_yml_check(), "cache-data.*staging")
  expect_error(projr_build_patch(project = root), "cache-data.*staging")
  expect_error(.build_clear_old_output(), "cache-data.*staging")
  expect_identical(readLines(file), "keep")
})

test_that("staging nested deeper under an archived cache blocks publication and restore", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines(
    c(
      "directories:",
      "  cache-shared: {path: scratch, hash: true}",
      "remotes: {local: {archive: {path: archive}}}",
      "build: {git: false, scripts: [], dest: {archive: {content: [cache-shared]}}}"
    ),
    "_projr.yml"
  )
  dir.create("scratch")
  writeLines("payload", "scratch/ok.txt")
  expect_true(projr_build_patch(project = root))
  cfg <- yaml::read_yaml("_projr.yml")
  cfg$directories[["cache-stage"]] <- list(path = "scratch/tmp", projr = TRUE)
  yaml::write_yaml(cfg, "_projr.yml")
  other <- "scratch/tmp/.projr/staging/another-checkout/v0.0.1/output"
  fs::dir_create(other)
  file <- file.path(other, "private.txt")
  writeLines("private", file)
  expect_error(projr_build_patch(project = root), "cache-shared.*staging")
  expect_error(
    projr_restore("cache-shared", "0.0.1", "archive", clear = TRUE),
    "cache-shared.*staging"
  )
  expect_identical(readLines(file), "private")

  # The checkout owning this staging need not be in the active profile.
  cfg$directories[["cache-stage"]] <- NULL
  yaml::write_yaml(cfg, "_projr.yml")
  expect_error(
    .manifest_hash_label("cache-shared", TRUE),
    "nested build staging"
  )
  expect_error(
    projr_restore("cache-shared", "0.0.1", "archive", clear = TRUE),
    "nested build staging"
  )
  expect_identical(readLines(file), "private")
})

test_that("direct CAS publication excludes all checkouts' staging from a cache", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines(
    c(
      "directories:",
      "  cache: {path: scratch, projr: true, hash: true}",
      "  output: {path: results}",
      "remotes:",
      "  local:",
      "    archive: {path: archive, structure: cas, manifest-style: tree}",
      "build: {git: false, scripts: [], dest: {archive: {content: [cache]}}}"
    ),
    "_projr.yml"
  )
  other <- "scratch/.projr/staging/another-checkout/v0.0.1/output"
  fs::dir_create(other)
  writeLines("private", file.path(other, "private.txt"))
  writeLines("payload", "scratch/ok.txt")
  expect_true(projr_build_patch(project = root))
  .cas_store_read("archive", .cas_store_select("archive"), "cache", "inspect")
  expect_identical(
    list.files("inspect", recursive = TRUE, all.files = TRUE),
    "ok.txt"
  )
  expect_identical(readLines("inspect/ok.txt"), "payload")
  expect_identical(readLines(file.path(other, "private.txt")), "private")
})

test_that("named data arguments cannot save a flag as an extra dataset", {
  project <- withr::local_tempdir()
  withr::local_dir(project)
  writeLines("build: {git: false}", "_projr.yml")
  item <- 42
  flag <- FALSE
  expect_error(projr_use_data(item, safe = flag), "unnamed")
  expect_false(dir.exists(".projr"))
})
