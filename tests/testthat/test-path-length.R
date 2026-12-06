test_that("long paths are checked only on Windows without long-path support", {
  skip_if(.is_test_select())
  withr::local_envvar(PROJR_CHECK_PATH_LENGTH = NA)
  file <- file.path(withr::local_tempdir(), strrep("a", 200), strrep("b", 60))
  local_mocked_bindings(.is_windows = function() FALSE)
  expect_true(.path_assert_length(file))

  local_mocked_bindings(
    .is_windows = function() TRUE,
    .path_long_registry = function() FALSE
  )
  expect_error(.path_assert_length(file), "path limit.*LongPathsEnabled")
  expect_true(.path_assert_length(file.path(withr::local_tempdir(), "a")))
  # The folder holding a file has a lower limit.
  folder <- file.path(withr::local_tempdir(), strrep("c", 248), "x")
  expect_error(.path_assert_length(folder), "path limit")

  withr::local_envvar(PROJR_CHECK_PATH_LENGTH = "false")
  expect_true(.path_assert_length(file))
  withr::local_envvar(PROJR_CHECK_PATH_LENGTH = NA)
  local_mocked_bindings(.path_long_registry = function() TRUE)
  expect_identical(.path_long_ok(), getRversion() >= "4.2.0")
})

test_that("staging folders have short names", {
  skip_if(.is_test_select())
  dir <- withr::local_tempdir()
  path <- .dir_create_private(".projr-get-", dir)
  expect_true(dir.exists(path))
  expect_match(basename(path), "^[.]projr-get-[0-9a-f]{8}$")
})

test_that("an over-long ZIP extraction stops before writing", {
  skip_if(.is_test_select())
  dir <- withr::local_tempdir()
  writeLines("x", file.path(dir, "a.txt"))
  zip <- file.path(dir, "a.zip")
  withr::with_dir(dir, utils::zip(zip, "a.txt", flags = "-q"))
  out <- file.path(dir, strrep("d", 250))
  local_mocked_bindings(.path_long_ok = function() FALSE)
  expect_error(.unzip_remote(zip, out), "path limit")
  expect_false(dir.exists(out))
})

test_that("restore and source stop before downloading over-long paths", {
  skip_if(.is_test_select())
  skip_if(.is_test_lite())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  usethis::with_project(
    project,
    {
      yml <- .yml_get("default")
      yml$build <- list(git = FALSE, scripts = list())
      .yml_set(yml, "default")
      subdir <- strrep("e", 50)
      filename <- strrep("f", 30)
      writeLines("first", projr_path_get("raw-data", subdir, filename))
      projr_build_patch("Publish inputs", archive_local = TRUE)
      unlink(projr_path_get_dir("raw-data", safe = FALSE), recursive = TRUE)
      # The archived fixture fits on Windows. Restore into a longer path.
      yml <- .yml_get("default")
      yml$directories[["raw-data"]]$path <- strrep("g", 185L - nchar(getwd()))
      .yml_set(yml, "default")
      deep <- file.path(
        projr_path_get_dir("raw-data", safe = FALSE, create = FALSE),
        subdir,
        filename
      )

      local_mocked_bindings(
        .path_long_ok = function() FALSE,
        .get_install = function(...) stop("downloaded")
      )
      expect_error(projr_restore("raw-data"), "path limit")
      expect_error(
        projr_source("raw-data", remote = "local:archive"),
        "path limit"
      )
      expect_false(file.exists(deep))
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that("an over-long directory copy stops before writing", {
  skip_if(.is_test_select())
  from <- withr::local_tempdir()
  writeLines("x", file.path(from, "a.txt"))
  to <- file.path(withr::local_tempdir(), strrep("g", 250))
  local_mocked_bindings(.path_long_ok = function() FALSE)
  expect_error(.dir_copy_exact(from, to), "path limit")
  expect_false(dir.exists(to))
})

test_that("a build stops before including over-long paths", {
  skip_if(.is_test_select())
  skip_if(.is_test_lite())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  usethis::with_project(
    project,
    {
      yml <- .yml_get("default")
      yml$directories[["output-bundle"]] <- list(
        path = "bundle",
        include = "raw-data"
      )
      yml$build$scripts <- list()
      .yml_set(yml, "default")
      raw <- projr_path_get_dir("raw-data", format = "absolute")
      # The input fits, but the build staging path adds more directory names.
      subdir <- strrep("h", 50)
      filename <- strrep("i", 250L - nchar(raw) - 52L)
      writeLines("input", projr_path_get("raw-data", subdir, filename))
      local_mocked_bindings(.path_long_ok = function() FALSE)
      expect_error(projr_build_dev(), "path limit")
      dev <- projr_path_get_dir("output-bundle", safe = TRUE, create = FALSE)
      expect_false(file.exists(file.path(dev, "raw-data", subdir, filename)))
    },
    quiet = TRUE,
    force = TRUE
  )
})
