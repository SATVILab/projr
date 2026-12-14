test_that("a first preview needs no approval and creates no project or user files", {
  root <- withr::local_tempdir()
  user <- withr::local_tempdir()
  withr::local_envvar(c(
    R_USER_CONFIG_DIR = user,
    XDG_CONFIG_HOME = user,
    PROJR_BUILD_VERSION = "before"
  ))
  withr::local_options(askYesNo = function(...) stop("unexpected prompt"))
  old <- getwd()
  expect_output(
    result <- withVisible(projr_build_plan("dev", project = root)),
    "Create _projr.yml"
  )
  expect_false(result$visible)
  expect_identical(result$value$proposed, "v0.0.0-1")
  expect_output(p <- projr_build_plan(project = root), "v0.0.1")
  expect_false(p$git$commit)
  expect_identical(p$clear_output, "never")
  expect_identical(Sys.getenv("PROJR_BUILD_VERSION"), "before")
  expect_identical(getwd(), old)
  for (dir in c(root, user)) {
    expect_length(list.files(dir, all.files = TRUE, no.. = TRUE), 0L)
  }
})

test_that("profiles, output policies and publication agree with the selected build", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines(
    c(
      "settings: {version-format: major.minor-dev}",
      "directories: {output: {path: results}, docs: {path: reports}}",
      "files: {output-public: 'table*.csv'}",
      "remotes: {local: {archive: {path: releases, structure: latest}}}",
      "build:",
      "  steps: [run.R]",
      "  git: false",
      "  hooks: {pre: pre.R}",
      "  dest: {archive: {content: files-output-public, strategy: sync-purge}}"
    ),
    "_projr.yml"
  )
  writeLines(
    c(
      "profile: {quarto: journal}",
      "build: {clear-output: post, docs-collect: false}"
    ),
    "_projr-paper.yml"
  )
  writeLines("old", "table.csv")
  writeLines("file.create('ran')", "pre.R")
  writeLines("writeLines('new', 'table.csv')", "run.R")
  expect_output(p <- projr_build_plan(profile = "paper"), "sync-purge")
  expect_identical(p$proposed, "v0.1")
  expect_equal(p$profiles$quarto, "journal")
  expect_equal(p$hooks$pre, "pre.R")
  expect_identical(p$directories$output$clear, "post")
  expect_identical(p$directories$docs$clear, "never")
  expect_identical(p$files[["files-output-public"]]$present, "table.csv")
  expect_false(file.exists("releases"))
  expect_false(file.exists("ran"))
  expect_identical(readLines("table.csv"), "old")
  expect_false(file.exists("_projr-local.yml"))
  projr_profile_create_local()
  capture.output(after <- projr_build_plan(profile = "paper"))
  fields <- c("profiles", "directories", "files", "destinations")
  expect_identical(p[fields], after[fields])
  expect_output(
    dev <- projr_build_plan(
      "dev",
      profile = "paper",
      clear_output = "pre",
      clear_staging = FALSE
    ),
    "overwrite"
  )
  expect_identical(dev$clear_output, "never")
  expect_false(dev$clear_staging)
  expect_length(dev$destinations, 0)
  expect_identical(dev$selection, "build.steps")
  expect_length(dev$hooks$pre, 0L)
  expect_true(projr_build(msg = "test plan", project = root, profile = "paper"))
  expect_identical(.version_get_v(), p$proposed)
  expect_identical(readLines("releases/files-output-public/table.csv"), "new")
})

test_that("a plan neither starts project tools nor contacts a remote", {
  withr::local_dir(withr::local_tempdir())
  writeLines(
    c(
      "settings: {python: {path: ./unsafe}, r: {session: shared}}",
      "directories: {raw-data: {path: inputs}, output: {path: results}}",
      "remotes: {local: {research: {path: offline}}}",
      "build:",
      "  git: false",
      "  source: {research: {content: raw-data}}",
      "  steps: [{pipeline: fit}]",
      "pipelines:",
      "  fit: {stages: {model: {steps: fit.py, raw: raw-data, output: output, reuse: true}}}"
    ),
    "_projr.yml"
  )
  writeLines("stop('startup')", ".Rprofile")
  writeLines("raise Exception('unplanned')", "fit.py")
  writeLines(c("#!/bin/sh", "touch unsafe-ran"), "unsafe")
  Sys.chmod("unsafe", "0700")
  local_mocked_bindings(
    .source_plan = function(...) stop("fetching"),
    .r_interpreter = function(...) stop("running R"),
    .build_quarto_project_inspect = function(...) stop("running Quarto")
  )
  expect_output(
    p <- suppressWarnings(projr_build_plan("dev")),
    "shared R session"
  )
  expect_match(p$sources[["raw-data"]]$action, "empty")
  dir.create("inputs")
  writeLines("data", "inputs/x.csv")
  expect_output(suppressWarnings(projr_build_plan("dev")), "Skip fetch")
  expect_output(
    suppressWarnings(projr_build_plan("dev", fetch = FALSE)),
    "Skip lookup"
  )
  expect_output(
    suppressWarnings(projr_build_plan("dev", force_stages = TRUE)),
    "forced"
  )
  expect_false(file.exists("unsafe-ran"))
  expect_false(dir.exists(".projr"))
  writeLines("settings: {hashing: {cores: 0}}", "_projr.yml")
  expect_error(projr_build_plan(), "cores")
})
