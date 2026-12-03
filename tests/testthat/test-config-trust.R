# Configuration values cannot run code or reach other credentials.

test_that("token names are plain identifiers", {
  skip_if(.is_test_select())
  key <- "remotes.github.archive"
  expect_no_error(.yml_check_remote_token_name("lab-bot_2.0", key))
  for (name in c("x@evil.example/", "a b", "a/b", "-a", "a\nb")) {
    expect_error(.yml_check_remote_token_name(name, key), "plain name")
  }
  expect_error(
    .auth_get_github_pat_find_gitcreds(name = "x@evil.example/"),
    "Invalid token name"
  )
})

test_that("project YAML never evaluates !expr", {
  skip_if(.is_test_select())
  withr::local_options(yaml.eval.expr = TRUE)
  dir <- withr::local_tempdir()
  marker <- file.path(dir, "evaluated")
  path <- file.path(dir, "_projr.yml")
  writeLines(
    paste0("directories: !expr file.create('", marker, "')"),
    path
  )
  withr::local_dir(dir)
  try(.yml_get_default_raw(), silent = TRUE)
  expect_false(file.exists(marker))
})

test_that("project environment files cannot redirect API credentials", {
  skip_if(.is_test_select())
  root <- withr::local_tempdir()
  writeLines("{}", file.path(root, "_projr.yml"))
  endpoints <- c("GITHUB_API_URL", "PROJR_ZENODO_API", "HF_ENDPOINT")
  withr::local_envvar(c(
    GITHUB_API_URL = NA,
    PROJR_ZENODO_API = NA,
    HF_ENDPOINT = NA,
    PROJR_TEST_SETTING = NA
  ))
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines(
      c(paste0(endpoints, "=https://project.invalid"), "PROJR_TEST_SETTING=ok"),
      "_environment"
    )
    projr_env_set()
    expect_identical(Sys.getenv("PROJR_TEST_SETTING"), "ok")
    expect_true(all(Sys.getenv(endpoints) == ""))
  })
})

test_that("all profile file operations require a single valid name", {
  skip_if(.is_test_select())
  dir <- withr::local_tempdir()
  writeLines("{}", file.path(dir, "_projr.yml"))
  usethis::with_project(dir, quiet = TRUE, force = TRUE, {
    expect_error(projr_yml_get("group/a"), "profile")
    expect_error(projr_profile_delete("group/a"), "profile")
    withr::local_envvar(PROJR_PROFILE = "group/a")
    expect_error(projr_yml_get(), "profile")
  })
})

test_that("project environment files leave build controls to the caller", {
  skip_if(.is_test_select())
  for (key in c(
    "PROJR_BUILD_LOG",
    "PROJR_RUN_CONFIG",
    "PROJR_MAX_DOWNLOAD_SIZE",
    "PROJR_UV_VERSION"
  )) {
    withr::local_envvar(stats::setNames(NA_character_, key))
    expect_false(.env_var_set_line(paste0(key, "=fixture")))
    expect_identical(Sys.getenv(key, unset = NA), NA_character_)
  }
})

test_that("project metadata writes stay inside the selected checkout", {
  skip_if(.is_test_select())
  skip_on_os("windows")
  root <- withr::local_tempdir()
  outside <- withr::local_tempdir()
  writeLines("{}", file.path(root, "_projr.yml"))
  original <- file.path(outside, "metadata")
  writeLines("original", original)
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    fs::link_create(original, "VERSION")
    expect_error(projr_version_set("1.0.0"), "outside the project")
    fs::link_create(original, "_projr-research.yml")
    expect_error(.yml_set(list(), "research"), "outside the project")
    fs::link_create(outside, ".projr")
    expect_error(.build_lock_acquire(), "link")
    expect_error(projr_build_dev(project = root), "link")
    expect_identical(readLines(original), "original")
    expect_identical(
      list.files(outside, all.files = TRUE, no.. = TRUE),
      "metadata"
    )
  })
})

test_that("writing a version cannot change another hard-linked file", {
  skip_if(.is_test_select())
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines("{}", "_projr.yml")
  other <- file.path(withr::local_tempdir(), "original")
  writeLines("0.1.0", other)
  skip_if_not(
    suppressWarnings(file.link(other, "VERSION")),
    "hard links unavailable"
  )
  expect_error(projr_version_set("2.0.0"), "hard-linked")
  expect_identical(readLines(other), "0.1.0")
})
