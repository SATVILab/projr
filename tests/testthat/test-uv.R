test_that("uv release assets match each supported platform", {
  expect_identical(
    .uv_asset("Linux", "x86_64"),
    "uv-x86_64-unknown-linux-gnu.tar.gz"
  )
  expect_identical(
    .uv_asset("Linux", "aarch64"),
    "uv-aarch64-unknown-linux-gnu.tar.gz"
  )
  expect_identical(
    .uv_asset("Darwin", "arm64"),
    "uv-aarch64-apple-darwin.tar.gz"
  )
  expect_identical(
    .uv_asset("Darwin", "x86_64"),
    "uv-x86_64-apple-darwin.tar.gz"
  )
  expect_identical(
    .uv_asset("Windows", "x86-64"),
    "uv-x86_64-pc-windows-msvc.zip"
  )
  expect_identical(
    .uv_asset("Windows", "AMD64"),
    "uv-x86_64-pc-windows-msvc.zip"
  )
  expect_error(.uv_asset("SunOS", "sparc"), class = "projr_uv_unavailable")
  expect_error(.uv_asset("Linux", "ppc64le"), class = "projr_uv_unavailable")
})

test_that("uv release URLs use projr's pinned release unless a version is set", {
  withr::local_envvar(PROJR_UV_VERSION = NA)
  expect_identical(
    .uv_release_url("uv-x.tar.gz"),
    paste0(
      "https://github.com/astral-sh/uv/releases/download/",
      .uv_pinned_version,
      "/uv-x.tar.gz"
    )
  )
  expect_error(
    .uv_release_url("uv-x.tar.gz", "folder/tag"),
    "one uv release tag"
  )
  withr::local_envvar(PROJR_UV_VERSION = "0.13.12")
  expect_identical(
    .uv_release_url("uv-x.tar.gz"),
    "https://github.com/astral-sh/uv/releases/download/0.13.12/uv-x.tar.gz"
  )
})

test_that("every platform projr installs uv for has a pinned checksum", {
  assets <- c(
    .uv_asset("Linux", "x86_64"),
    .uv_asset("Linux", "aarch64"),
    .uv_asset("Darwin", "x86_64"),
    .uv_asset("Darwin", "arm64"),
    .uv_asset("Windows", "x86-64"),
    .uv_asset("Windows", "arm64")
  )
  expect_setequal(names(.uv_pinned_sha256), assets)
  expect_true(all(grepl("^[0-9a-f]{64}$", .uv_pinned_sha256)))
})

test_that("uv archives must match their expected checksum", {
  dir <- withr::local_tempdir()
  archive <- file.path(dir, "uv-x.tar.gz")
  writeBin(charToRaw("archive bytes"), archive)
  hash <- digest::digest(file = archive, algo = "sha256")
  checksum <- file.path(dir, "uv-x.tar.gz.sha256")

  writeLines(paste0(hash, "  uv-x.tar.gz"), checksum)
  expect_identical(.uv_checksum_read(checksum), hash)
  writeLines(paste0(toupper(hash), " *uv-x.tar.gz"), checksum)
  expect_identical(.uv_checksum_read(checksum), hash)
  expect_true(.uv_verify(archive, hash, "uv-x.tar.gz"))

  expect_error(
    .uv_verify(archive, strrep("0", 64), "uv-x.tar.gz"),
    "does not match",
    class = "projr_uv_unavailable"
  )
  writeLines("not a checksum", checksum)
  expect_error(
    .uv_verify(archive, .uv_checksum_read(checksum), "uv-x.tar.gz"),
    class = "projr_uv_unavailable"
  )
})

test_that("the pinned release is checked against projr's own checksum", {
  withr::local_envvar(PROJR_UV_VERSION = NA)
  local_mocked_bindings(
    .uv_asset = function() "uv-x86_64-unknown-linux-gnu.tar.gz",
    .uv_download = function(url, dest) {
      if (grepl("[.]sha256$", url)) {
        stop("should not fetch a checksum")
      }
      writeBin(charToRaw("tampered"), dest)
    }
  )
  expect_error(.uv_install(), "does not match", class = "projr_uv_unavailable")
})

test_that("a PROJR_UV that does not run uv is an error", {
  withr::local_envvar(PROJR_UV = file.path(withr::local_tempdir(), "missing"))
  expect_error(.uv_find(), "PROJR_UV", class = "projr_uv_unavailable")
})

test_that("uv is looked for in PROJR_UV, the PATH, the installer locations and projr's cache", {
  withr::local_envvar(PROJR_UV = "/configured/uv")
  candidates <- .uv_candidates()
  expect_identical(candidates[[1]], "/configured/uv")
  expect_identical(candidates[[length(candidates)]], .uv_managed_path())
  expect_true(any(grepl("[.]local/bin/uv", candidates)))
})

test_that("a missing uv is installed only when allowed", {
  installed <- FALSE
  local_mocked_bindings(
    .uv_find = function() NULL,
    .uv_install = function() {
      installed <<- TRUE
      "/cache/uv"
    }
  )
  withr::local_envvar(PROJR_AUTO_INSTALL = NA)
  expect_error(
    .uv_ensure("publish to Hugging Face"),
    "publish to Hugging Face",
    class = "projr_uv_unavailable"
  )
  expect_false(installed)

  withr::local_envvar(PROJR_AUTO_INSTALL = "TRUE")
  expect_identical(.uv_ensure(), "/cache/uv")
  expect_true(installed)
})

test_that("a uv that is found is used without installing", {
  local_mocked_bindings(
    .uv_find = function() "/found/uv",
    .uv_install = function() stop("should not install")
  )
  withr::local_envvar(PROJR_AUTO_INSTALL = "TRUE")
  expect_identical(.uv_ensure(), "/found/uv")
})

test_that("projr_uv_install downloads, verifies and runs uv", {
  skip_if(.is_test_cran())
  skip_if_not(
    .is_env_var_true("PROJR_TEST_UV_INSTALL"),
    "Set PROJR_TEST_UV_INSTALL=TRUE to download uv from GitHub"
  )
  withr::local_envvar(R_USER_CACHE_DIR = withr::local_tempdir())
  path <- projr_uv_install()
  expect_identical(path, .uv_managed_path())
  expect_match(.uv_version(path), "^uv [0-9]")
  expect_identical(
    list.files(.uv_managed_dir(), all.files = TRUE, no.. = TRUE),
    .uv_exe_name()
  )
  # A second call keeps the installed copy.
  mtime <- file.mtime(path)
  expect_identical(projr_uv_install(), path)
  expect_identical(file.mtime(path), mtime)
})

test_that("a failed uv replacement preserves the installed executable", {
  skip_if(.is_test_select())
  skip_if(Sys.which("zip") == "")
  root <- withr::local_tempdir()
  withr::local_dir(root)
  cache <- file.path(root, "bin")
  dir.create(cache)
  writeLines("new", .uv_exe_name())
  utils::zip("fixture.zip", .uv_exe_name(), flags = "-q")
  fixture <- file.path(root, "fixture.zip")
  installed <- file.path(cache, .uv_exe_name())
  writeLines("old", installed)
  withr::local_envvar(PROJR_UV_VERSION = "fixture")
  local_mocked_bindings(
    .uv_asset = function() "uv-fixture.zip",
    .uv_managed_dir = function() cache,
    .uv_managed_path = function() installed,
    .uv_version = function(path) NULL,
    .uv_download = function(url, dest) {
      if (endsWith(url, ".sha256")) {
        writeLines(digest::digest(file = fixture, algo = "sha256"), dest)
      } else {
        file.copy(fixture, dest)
      }
    }
  )
  expect_error(projr_uv_install(overwrite = TRUE), "does not run")
  expect_identical(readLines(installed), "old")
  expect_identical(
    list.files(cache, all.files = TRUE, no.. = TRUE),
    .uv_exe_name()
  )
})
