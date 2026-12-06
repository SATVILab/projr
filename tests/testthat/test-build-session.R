test_that("a build shares R state across its steps and keeps it out of the caller", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  withr::local_envvar(c(PROJR_PROFILE = NA, PROJR_TEST_SCRIPT_ENV = "caller"))
  withr::local_options(projr.test.script.option = "caller")
  rlang::local_bindings(projr_test_script_object = "caller", .env = globalenv())

  writeLines(
    c(
      "directories: {cache: {path: cache/@uuid}}",
      "build: {git: false, renv: never, scripts: analysis.R}",
      "dev: {hooks: {pre: pre.R, post: post.R}}"
    ),
    file.path(project, "_projr.yml")
  )
  writeLines(
    "dev: {clear-old-builds: false}",
    file.path(project, "_projr-audit.yml")
  )
  dir.create(file.path(project, "library"))
  writeLines(
    'projr_test_script_object <- "worker"',
    file.path(project, "helper.R")
  )
  writeLines(
    c(
      'source("helper.R")',
      'options(projr.test.script.option = "worker")',
      'Sys.setenv(PROJR_TEST_SCRIPT_ENV = "worker")',
      '.libPaths("library")',
      'setwd("library")'
    ),
    file.path(project, "pre.R")
  )
  writeLines(
    c(
      'stopifnot(projr_test_script_object == "worker")',
      'stopifnot(getOption("projr.test.script.option") == "worker")',
      'stopifnot(Sys.getenv("PROJR_TEST_SCRIPT_ENV") == "worker")',
      'stopifnot(Sys.getenv("PROJR_PROFILE") == "audit")',
      'stopifnot(basename(.libPaths()[1L]) == "library")',
      'writeLines(as.character(Sys.getpid()), "analysis-pid")'
    ),
    file.path(project, "analysis.R")
  )
  writeLines(
    c(
      'stopifnot(readLines("analysis-pid") == as.character(Sys.getpid()))',
      'stopifnot(nzchar(Sys.getenv("PROJR_BUILD_FINISHED")))'
    ),
    file.path(project, "post.R")
  )
  writeLines('stop("script failed")', file.path(project, "fail.R"))
  scripts <- "analysis.R"
  if (nzchar(.python_find(c("python3", "python")))) {
    writeLines(
      c("import os", "assert os.environ['PROJR_TEST_SCRIPT_ENV'] == 'worker'"),
      file.path(project, "check.py")
    )
    scripts <- c(scripts, "check.py")
  }
  wd <- getwd()
  libraries <- .libPaths()
  expect_true(projr_build_dev(
    project = project,
    profile = "audit",
    scripts = scripts
  ))
  expect_false(
    as.integer(readLines(file.path(project, "analysis-pid"))) == Sys.getpid()
  )
  expect_error(
    projr_build_dev(project = project, profile = "audit", scripts = "fail.R"),
    "script failed"
  )
  expect_identical(getwd(), wd)
  expect_identical(.libPaths(), libraries)
  expect_identical(getOption("projr.test.script.option"), "caller")
  expect_identical(Sys.getenv("PROJR_TEST_SCRIPT_ENV"), "caller")
  expect_identical(globalenv()$projr_test_script_object, "caller")
  expect_identical(
    Sys.getenv("PROJR_PROFILE", unset = NA_character_),
    NA_character_
  )
  expect_false(file.exists(file.path(project, ".projr/build.lock")))
})

test_that("read-only UUID paths leave the session options alone", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  withr::local_dir(project)
  withr::local_options(projr.session_uuid = NULL)
  writeLines("directories: {cache: {path: cache/@uuid}}", "_projr.yml")
  path <- projr_path_get_dir("cache", create = FALSE)
  expect_identical(projr_path_get_dir("cache", create = FALSE), path)
  expect_null(getOption("projr.session_uuid"))
  expect_false(dir.exists(path))
})
