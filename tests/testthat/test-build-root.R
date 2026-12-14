test_that("build folders live in .projr unless a cache sets projr: true", {
  skip_if(.is_test_select())
  project <- normalizePath(withr::local_tempdir(), winslash = "/")
  withr::local_dir(project)
  config <- list(
    directories = list(
      cache = list(path = "_tmp"),
      "cache-big" = list(path = "scratch"),
      output = list(path = "_output")
    )
  )
  yaml::write_yaml(config, "_projr.yml")
  writeLines("1.2.0-1", "VERSION")

  # By default, build folders sit directly under .projr/.
  expect_identical(.dir_get_build_root(NULL), ".projr")
  expect_identical(
    projr_path_get_cache_build_dir("output", profile = NULL),
    ".projr/v1.2.0-1/output"
  )
  expect_no_error(.yml_dir_check(NULL))

  # One cache directory can keep them under <cache>/projr/.
  config$directories$`cache-big`$projr <- TRUE
  yaml::write_yaml(config, "_projr.yml")
  expect_no_error(.yml_dir_check(NULL))
  expect_identical(.dir_get_build_root(NULL), "scratch/projr")
  expect_identical(
    projr_path_get_cache_build_dir("output", profile = NULL),
    "scratch/projr/v1.2.0-1/output"
  )

  # Only on cache labels, only once, and only as a flag.
  config$directories$cache$projr <- TRUE
  yaml::write_yaml(config, "_projr.yml")
  expect_error(.yml_dir_check(NULL), "Only one cache directory")
  config$directories$cache$projr <- NULL
  config$directories$`cache-big`$projr <- NULL
  config$directories$output$projr <- TRUE
  yaml::write_yaml(config, "_projr.yml")
  expect_error(.yml_dir_check(NULL), "only allowed on cache directories")
  config$directories$output$projr <- NULL
  config$directories$`cache-big`$projr <- "yes"
  yaml::write_yaml(config, "_projr.yml")
  expect_error(.yml_dir_check(NULL))
})

test_that("clearing old builds in .projr keeps project state", {
  skip_if(.is_test_select())
  project <- normalizePath(withr::local_tempdir(), winslash = "/")
  withr::local_dir(project)
  yaml::write_yaml(
    list(directories = list(output = list(path = "_output"))),
    "_projr.yml"
  )
  writeLines("1.2.0-1", "VERSION")
  state <- file.path(
    ".projr",
    c("config", "manifests", "logs", "source", "builds", "legacy", "v1-notes")
  )
  builds <- file.path(".projr", c("v1.0.0", "v1.1.0-1", "dev", "v1.2.0-1"))
  fs::dir_create(c(state, builds))
  writeLines("log", file.path(".projr", "BUILDLOG.md"))

  for (directory in file.path(".projr", c("builds", "legacy"))) {
    expect_error(.dir_clear_build(directory), "overlapping project state")
  }

  .build_clear_old_dev()
  expect_true(all(dir.exists(state)))
  expect_true(file.exists(file.path(".projr", "BUILDLOG.md")))
  expect_identical(dir.exists(builds), c(FALSE, FALSE, FALSE, TRUE))

  .build_clear_old_output()
  expect_true(all(dir.exists(state)))
  expect_true(file.exists(file.path(".projr", "BUILDLOG.md")))
  expect_false(dir.exists(file.path(".projr", "v1.2.0-1")))
})

test_that("Git ignores build folders in .projr", {
  withr::local_dir(withr::local_tempdir())
  yaml::write_yaml(list(directories = list()), "_projr.yml")
  rules <- NULL
  local_mocked_bindings(
    .ignore_auto_file_git = function(x) rules <<- x,
    .ignore_auto_dir_rbuild = function(x) invisible(NULL)
  )
  .ignore_project_state()
  expect_true("/.projr/v*/" %in% rules)
  expect_true("/.projr/dev/" %in% rules)
})

test_that("refreshing Git ignores keeps legacy .projr/dev outputs ignored", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  withr::local_dir(project)
  gert::git_init(project)
  yaml::write_yaml(list(directories = list()), "_projr.yml")
  legacy <- ".projr/dev/output/private.csv"
  fs::dir_create(dirname(legacy))
  writeLines("secret", legacy)

  projr_ignore_auto()
  status <- gert::git_status()
  expect_false(any(status$file == legacy))
})
