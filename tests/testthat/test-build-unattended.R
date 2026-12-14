test_that("IDE hints do not enable prompts in steps or post hooks", {
  skip_if_not(nzchar(Sys.which("python3")))
  withr::local_dir(withr::local_tempdir())
  withr::local_envvar(c(
    PROJR_PYTHON = Sys.which("python3"),
    RSTUDIO = "1",
    POSITRON = "1",
    GIT_TERMINAL_PROMPT = "1",
    GIT_ASKPASS = "ide-helper",
    STUDY_TEST_VALUE = "expected"
  ))
  writeLines(
    c(
      "settings: {parallel: {enabled: true, workers: 2}}",
      "build:",
      "  git: false",
      "  steps: [first.R, check.py, {parallel: [other.R, again.py]}]",
      "  hooks: {pre: pre.R, post-output: collect.R, post: after.R}"
    ),
    "_projr.yml"
  )
  for (name in c("first.R", "other.R", "pre.R", "collect.R", "after.R")) {
    writeLines(
      c(
        'stopifnot(!interactive(), Sys.getenv("GIT_TERMINAL_PROMPT") == "0")',
        'stopifnot(!nzchar(Sys.getenv("GIT_ASKPASS")))',
        'stopifnot(Sys.getenv("STUDY_TEST_VALUE") == "expected")',
        sprintf("file.create('%s.done')", name)
      ),
      name
    )
  }
  for (name in c("check.py", "again.py")) {
    writeLines(
      c(
        "import os, sys",
        "assert os.getenv('STUDY_TEST_VALUE') == 'expected'",
        "assert sys.stdin is None or sys.stdin.read(1) == ''",
        sprintf("open('%s.done', 'w').close()", name)
      ),
      name
    )
  }
  expect_true(projr_build_patch("Noninteractive", project = getwd()))
  expect_length(list.files(pattern = "[.]done$"), 7L)
  expect_identical(Sys.getenv("GIT_TERMINAL_PROMPT"), "1")
  expect_identical(Sys.getenv("GIT_ASKPASS"), "ide-helper")
})

test_that("a missing analysis dependency names the step and never retries it", {
  withr::local_dir(withr::local_tempdir())
  withr::local_envvar(c(PROJR_AUTO_INSTALL = "TRUE", GIT_TERMINAL_PROMPT = NA))
  writeLines("build: {git: false, steps: fail.R}", "_projr.yml")
  writeLines(
    c(
      "cat('x', file = 'attempts', append = TRUE)",
      "library(ProjrUnavailableFixture)"
    ),
    "fail.R"
  )
  expect_error(
    projr_build_dev(project = getwd()),
    "fail.R.*install.packages.*ProjrUnavailableFixture"
  )
  expect_identical(readChar("attempts", 1L), "x")
  expect_equal(file.size("attempts"), 1)
  expect_true(is.na(Sys.getenv("GIT_TERMINAL_PROMPT", unset = NA)))
})

test_that("missing Python modules explain how to prepare the selected environment", {
  skip_if_not(nzchar(Sys.which("python3")))
  withr::local_dir(withr::local_tempdir())
  withr::local_envvar(c(PROJR_PYTHON = Sys.which("python3")))
  writeLines("import ProjrUnavailableFixture", "fail.py")
  writeLines("pass", "ok.py")
  for (steps in c("fail.py", "[{parallel: [fail.py, ok.py]}]")) {
    writeLines(
      c(
        "settings: {parallel: {enabled: true, workers: 2}}",
        paste("build: {git: false, steps:", steps, "}")
      ),
      "_projr.yml"
    )
    expect_error(
      projr_build_dev(project = getwd()),
      "selected Python environment"
    )
  }
})
