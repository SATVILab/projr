test_that("clear_output comes from the argument, the environment, then config", {
  skip_if(.is_test_select())
  withr::local_dir(withr::local_tempdir())
  writeLines("0.0.1", "VERSION")
  withr::local_envvar(PROJR_CLEAR_OUTPUT = NA)
  yaml::write_yaml(list(directories = list()), "_projr.yml")
  expect_identical(.build_get_clear_output(NULL), "never")

  yaml::write_yaml(
    list(directories = list(), build = list("clear-output" = "post")),
    "_projr.yml"
  )
  expect_true(projr_yml_check())
  expect_identical(.build_get_clear_output(NULL), "post")
  withr::with_envvar(
    c(PROJR_CLEAR_OUTPUT = "pre"),
    expect_identical(.build_get_clear_output(NULL), "pre")
  )
  withr::with_envvar(
    c(PROJR_CLEAR_OUTPUT = "pre"),
    expect_identical(.build_get_clear_output("never"), "never")
  )

  yaml::write_yaml(
    list(directories = list(), build = list("clear-output" = "always")),
    "_projr.yml"
  )
  expect_error(
    projr_yml_check(),
    "build.clear-output",
    class = "projr_config_error"
  )
})

test_that("development builds keep earlier build folders by default", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  withr::local_dir(project)
  yaml::write_yaml(
    list(
      directories = list(output = list(path = "_output")),
      build = list(git = FALSE, scripts = list())
    ),
    "_projr.yml"
  )
  writeLines("0.0.1", "VERSION")
  .build_project_approve(project)
  fs::dir_create(".projr/v0.0.0")
  projr_build_dev(project = project)
  expect_true(dir.exists(".projr/v0.0.0"))

  config <- yaml::read_yaml("_projr.yml")
  config$dev <- list("clear-old-builds" = TRUE)
  yaml::write_yaml(config, "_projr.yml")
  projr_build_dev(project = project)
  expect_false(dir.exists(".projr/v0.0.0"))

  config$dev[["clear-old-builds"]] <- "yes"
  yaml::write_yaml(config, "_projr.yml")
  expect_error(projr_yml_check(), "dev.clear-old-builds")
})

test_that("a development build on a released version moves to its successor", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  withr::local_dir(project)
  yaml::write_yaml(
    list(
      directories = list(output = list(path = "_output")),
      build = list(git = FALSE, scripts = list())
    ),
    "_projr.yml"
  )
  writeLines("0.0.1", "VERSION")
  .build_project_approve(project)

  # A version that was never built is left alone.
  projr_build_dev(project = project)
  expect_identical(projr_version_get(), "0.0.1")

  projr_build_patch(msg = "Release", project = project)
  expect_identical(projr_version_get(), "0.0.2-1")
  # As in a fresh clone of the build commit, or after a reset.
  projr_version_set("0.0.2")
  projr_build_dev(project = project)
  expect_identical(projr_version_get(), "0.0.2-1")
  # Once on the development version, it is not changed again.
  projr_build_dev(project = project)
  expect_identical(projr_version_get(), "0.0.2-1")
})

test_that("version-format lives under settings, and the old location still works", {
  skip_if(.is_test_select())
  withr::local_dir(withr::local_tempdir())
  writeLines("0.0.1", "VERSION")
  yaml::write_yaml(
    list(
      directories = list(),
      metadata = list("version-format" = "major.minor-dev")
    ),
    "_projr.yml"
  )
  expect_identical(.yml_metadata_get_version_format(NULL), "major.minor-dev")
  expect_true(projr_yml_check())

  # Setting it writes settings.version-format and drops the old key.
  .yml_metadata_set_version_format("major.minor.patch-dev", NULL)
  config <- yaml::read_yaml("_projr.yml")
  expect_identical(config$settings[["version-format"]], "major.minor.patch-dev")
  expect_null(config$metadata)
  expect_true(projr_yml_check())

  config$settings[["version-format"]] <- "not-a-format"
  yaml::write_yaml(config, "_projr.yml")
  expect_error(projr_yml_check(), class = "projr_config_error")

  config$settings[["version-format"]] <- "major.minor.patch-dev"
  config$metadata <- list("version-format" = "major.minor-dev")
  yaml::write_yaml(config, "_projr.yml")
  expect_error(projr_yml_check(), "disagree")
})
