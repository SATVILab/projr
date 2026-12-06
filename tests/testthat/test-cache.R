test_that("projr_cache_clear() removes projr's user cache", {
  skip_if(.is_test_select())
  withr::local_envvar(R_USER_CACHE_DIR = withr::local_tempdir())
  root <- tools::R_user_dir("projr", "cache")
  dir.create(file.path(root, "github", "release"), recursive = TRUE)
  dir.create(file.path(root, "uv"), recursive = TRUE)

  expect_error(projr_cache_clear("other"))
  expect_identical(
    projr_cache_clear("github"),
    file.path(root, "github")
  )
  expect_false(dir.exists(file.path(root, "github")))
  expect_true(dir.exists(file.path(root, "uv")))

  projr_cache_clear()
  expect_false(dir.exists(root))
  expect_identical(projr_cache_clear(), character())
})

test_that("the GitHub metadata cache drops old and surplus entries", {
  skip_if(.is_test_select())
  root <- withr::local_tempdir()
  release <- file.path(root, "release")
  dir.create(release)
  stale <- file.path(release, "1-VERSION.zip")
  file.create(stale, paste0(stale, ".sha256"))
  Sys.setFileTime(stale, Sys.time() - 40 * 24 * 60 * 60)
  recent <- file.path(release, paste0(2:5, "-manifest.zip"))
  file.create(recent)
  for (i in seq_along(recent)) {
    Sys.setFileTime(recent[[i]], Sys.time() - i * 60)
  }
  # An entry being downloaded is left alone.
  staging <- file.path(release, "download-abc")
  dir.create(staging)
  file.create(file.path(staging, "manifest.zip"))

  .get_github_cache_prune(root, keep = recent[[4]], max_entries = 2L)
  expect_false(file.exists(stale))
  expect_false(file.exists(paste0(stale, ".sha256")))
  # The two most recent, and the entry just written, remain.
  expect_identical(file.exists(recent), c(TRUE, TRUE, FALSE, TRUE))
  expect_true(file.exists(file.path(staging, "manifest.zip")))

  # Emptied release directories are removed.
  empty <- file.path(root, "empty")
  dir.create(empty)
  .get_github_cache_prune(root)
  expect_false(dir.exists(empty))
})

test_that("projr's uv runs keep uv's files under projr's cache", {
  skip_if(.is_test_select())
  withr::local_envvar(
    R_USER_CACHE_DIR = withr::local_tempdir(),
    UV_CACHE_DIR = NA,
    UV_PYTHON_INSTALL_DIR = NA
  )
  env <- .uv_env()
  expect_identical(
    env,
    c(
      UV_CACHE_DIR = file.path(.uv_managed_dir(), "cache"),
      UV_PYTHON_INSTALL_DIR = file.path(.uv_managed_dir(), "python")
    )
  )
  # A non-interactive first use announces where uv's files go.
  expect_message(.uv_env_consent("test"), "projr_cache_clear")
  dir.create(env[["UV_CACHE_DIR"]], recursive = TRUE)
  dir.create(env[["UV_PYTHON_INSTALL_DIR"]], recursive = TRUE)
  expect_silent(.uv_env_consent("test"))

  # The user's own settings are kept.
  withr::local_envvar(UV_CACHE_DIR = "/elsewhere")
  expect_identical(names(.uv_env()), "UV_PYTHON_INSTALL_DIR")
})
