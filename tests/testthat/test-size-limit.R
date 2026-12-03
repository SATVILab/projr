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
    "size limit.*PROJR_MAX_DOWNLOAD_SIZE"
  )
  withr::local_envvar(PROJR_MAX_DOWNLOAD_SIZE = "10KB")
  .download_file(url, file.path(dir, "dest.bin"))
  expect_identical(file.size(file.path(dir, "dest.bin")), 5000)
})
