test_that("the size limit defaults to 20 GB and can be changed or removed", {
  skip_if(.is_test_select())
  withr::local_envvar(PROJR_MAX_DOWNLOAD_SIZE = NA)
  expect_identical(.size_limit(), 20 * 1024^3)
  withr::local_envvar(PROJR_MAX_DOWNLOAD_SIZE = "50GB")
  expect_identical(.size_limit(), 50 * 1024^3)
  withr::local_envvar(PROJR_MAX_DOWNLOAD_SIZE = "1.5 mb")
  expect_identical(.size_limit(), 1.5 * 1024^2)
  withr::local_envvar(PROJR_MAX_DOWNLOAD_SIZE = "100")
  expect_identical(.size_limit(), 100)
  withr::local_envvar(PROJR_MAX_DOWNLOAD_SIZE = "none")
  expect_identical(.size_limit(), Inf)
  withr::local_envvar(PROJR_MAX_DOWNLOAD_SIZE = "lots")
  expect_error(.size_limit(), "PROJR_MAX_DOWNLOAD_SIZE")
})

test_that("a ZIP archive over the limit is not unpacked", {
  skip_if(.is_test_select())
  dir <- withr::local_tempdir()
  writeLines(strrep("x", 5000), file.path(dir, "big.txt"))
  writeLines("v", file.path(dir, "VERSION"))
  zip <- file.path(dir, "a.zip")
  withr::with_dir(dir, utils::zip(zip, c("big.txt", "VERSION"), flags = "-q"))

  withr::local_envvar(PROJR_MAX_DOWNLOAD_SIZE = "1KB")
  expect_error(.size_check_zip(zip), "size limit.*PROJR_MAX_DOWNLOAD_SIZE")
  # Only the members to be unpacked count.
  expect_true(.size_check_zip(zip, "VERSION"))
  withr::local_envvar(PROJR_MAX_DOWNLOAD_SIZE = "none")
  expect_true(.size_check_zip(zip))
})

test_that("a download over the limit stops with a message naming the setting", {
  skip_if(.is_test_select())
  dir <- withr::local_tempdir()
  source <- file.path(dir, "source.bin")
  writeBin(as.raw(rep(1L, 5000)), source)
  url <- paste0("file://", normalizePath(source, winslash = "/"))
  if (!startsWith(url, "file:///")) {
    url <- sub("^file://", "file:///", url)
  }

  withr::local_envvar(PROJR_MAX_DOWNLOAD_SIZE = "1KB")
  expect_error(
    .download_file(url, file.path(dir, "dest.bin")),
    "download of dest[.]bin.*size limit.*PROJR_MAX_DOWNLOAD_SIZE"
  )
  withr::local_envvar(PROJR_MAX_DOWNLOAD_SIZE = "10KB")
  .download_file(url, file.path(dir, "dest.bin"))
  expect_identical(file.size(file.path(dir, "dest.bin")), 5000)
})

test_that("whole remote ZIPs validate all member names even without a size limit", {
  skip_if(.is_test_select())
  withr::local_envvar(PROJR_MAX_DOWNLOAD_SIZE = "none")
  destination <- withr::local_tempdir()
  members <- c("valid", "./unexpected")
  local_mocked_bindings(
    unzip = function(zipfile, list = FALSE, ...) {
      if (!list) {
        stop("unexpected extraction")
      }
      data.frame(Name = members, Length = 1)
    },
    .package = "utils"
  )
  expect_error(.unzip_remote("payload.zip", destination), "Unsafe path")
  members <- c("nested/", "nested")
  expect_error(.unzip_remote("payload.zip", destination), "Duplicate member")
})

test_that("whole remote ZIPs extract nested files and respect destination links", {
  skip_if(.is_test_select())
  dir <- withr::local_tempdir()
  archive <- file.path(dir, "archive.zip")
  input <- file.path(dir, "input")
  dest <- file.path(dir, "out")
  fs::dir_create(file.path(input, "nested"))
  writeLines("data", file.path(input, "nested", "result.txt"))
  withr::with_dir(input, utils::zip(archive, "nested", flags = "-rq"))
  .unzip_remote(archive, dest)
  expect_identical(readLines(file.path(dest, "nested", "result.txt")), "data")

  skip_on_os("windows")
  held <- file.path(dest, "nested", "result.txt")
  unlink(held)
  fs::link_create(file.path(dir, "missing"), held)
  expect_error(.unzip_remote(archive, dest), "through the link")
  fs::dir_delete(file.path(dest, "nested"))
  fs::link_create(input, file.path(dest, "nested"))
  expect_error(.unzip_remote(archive, dest), "through the link")
})

test_that("GitHub version lookup checks the size of its ZIP member", {
  skip_if(.is_test_select())
  dir <- withr::local_tempdir()
  zip <- file.path(dir, "VERSION.zip")
  writeLines("Project: 1.0.0", file.path(dir, "VERSION"))
  withr::with_dir(dir, utils::zip(zip, "VERSION", flags = "-q"))
  local_mocked_bindings(.get_github_metadata = function(...) zip)
  withr::local_options(projr.github.token_name = "original")
  source <- list(type = "github", assets = "VERSION.zip", token = "archive")
  withr::local_envvar(PROJR_MAX_DOWNLOAD_SIZE = "10")
  expect_error(.get_archive_version(source, dir), "size limit")
  expect_identical(getOption("projr.github.token_name"), "original")
  withr::local_envvar(PROJR_MAX_DOWNLOAD_SIZE = "100")
  expect_identical(.get_archive_version(source, dir), "v1.0.0")
  expect_identical(getOption("projr.github.token_name"), "original")
})

test_that("libcurl versions with a build suffix are compared by their numbers", {
  skip_if(.is_test_select())
  expect_true(.curl_version_at_least("8.4.0", "8.14.1-DEV"))
  expect_true(.curl_version_at_least("8.4.0", "8.4.0"))
  expect_false(.curl_version_at_least("8.4.0", "8.3.0"))
  expect_false(.curl_version_at_least("8.4.0", "unknown"))
  expect_type(.curl_version_at_least("8.4.0"), "logical")
})
