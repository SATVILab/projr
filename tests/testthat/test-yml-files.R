test_that("file groups retain names, order and project-relative paths", {
  skip_if(.is_test_select())
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines(
    c(
      "files:",
      "  raw: [{survey: survey.csv}, metadata/codebook.csv]",
      "  output:",
      "    paths: {result: results.csv, plot: figures/model.png}"
    ),
    "_projr.yml"
  )

  expect_true(projr_yml_check())
  expect_identical(
    projr_path_get_files("files-raw"),
    c(survey = "survey.csv", "metadata/codebook.csv")
  )
  fs::dir_create("analysis/nested")
  withr::local_dir("analysis/nested")
  expect_identical(
    projr_path_get_files("files-output"),
    c(result = "../../results.csv", plot = "../../figures/model.png")
  )
  expect_identical(
    projr_path_get_files("files-output", "absolute"),
    c(
      result = file.path(.path_get(), "results.csv"),
      plot = file.path(.path_get(), "figures/model.png")
    )
  )
})

test_that("file-group validation protects managed paths and physical directories", {
  skip_if(.is_test_select())
  withr::local_dir(withr::local_tempdir())
  write_config <- function(lines) writeLines(lines, "_projr.yml")

  write_config(c("files:", "  raw: {survey: survey.csv}"))
  expect_error(projr_yml_check(), "survey.*paths:")
  write_config(c("files:", "  raw: [{x: survey.csv}, {x: codebook.csv}]"))
  expect_error(projr_yml_check(), "Duplicate file name")
  write_config(c("files:", "  raw-p1: a.csv", "  raw_p1: b.csv"))
  expect_error(projr_yml_check(), "distinct labels")
  for (path in c("../outside.csv", "/survey.csv", ".projr/x", "VERSION")) {
    write_config(c("files:", paste("  raw:", path)))
    expect_error(projr_yml_check(), "Unsafe or reserved file path")
  }

  write_config(c("files:", "  raw: x", "  output: x/y.csv"))
  expect_error(projr_yml_check(), "parent of another")
  write_config(c("files:", "  raw: x.csv", "  output: X.csv"))
  expect_error(projr_yml_check(), "differ only in case")
  write_config(c("files:", "  raw: x.csv", "  output: x.csv"))
  expect_error(projr_yml_check(), "both raw and output")
  writeLines("print(1)", "analysis.R")
  write_config(c("files:", "  raw: analysis.R"))
  expect_error(projr_yml_check(), "also a build script or hook")
  unlink("analysis.R")
  write_config(c(
    "files:",
    "  raw: data/survey.csv",
    "directories:",
    "  raw-data: {path: data}",
    "  docs: {path: '.'}"
  ))
  expect_error(projr_yml_check(), "root directory")
  write_config(c(
    "files:",
    "  raw: data/survey.csv",
    "directories:",
    "  raw-data: {path: data}",
    "  docs: {path: docs}"
  ))
  expect_true(projr_yml_check())

  for (directory in c("output", "cache", "docs")) {
    write_config(c(
      "files:",
      "  raw: data/survey.csv",
      "directories:",
      paste0("  ", directory, ": {path: data}")
    ))
    expect_error(
      projr_yml_check(),
      paste("conflicts with directory", directory)
    )
  }
  write_config(c(
    "files:",
    "  output: data/results.csv",
    "directories:",
    "  raw-data: {path: data}"
  ))
  expect_error(projr_yml_check(), "conflicts with directory raw-data")
})

test_that("file ignores follow the active and inactive profiles", {
  skip_if(.is_test_select())
  withr::local_dir(withr::local_tempdir())
  withr::local_envvar(PROJR_PROFILE = "active")
  writeLines(
    c(
      "files:",
      "  raw: {paths: {a: survey.csv, b: notes.csv}}",
      "  raw-shared: {paths: shared.csv, ignore: false}"
    ),
    "_projr.yml"
  )
  writeLines(
    c(
      "files:",
      "  raw: {paths: {a: new.csv}}",
      "  output: {paths: [report.csv, shared.csv]}"
    ),
    "_projr-active.yml"
  )
  writeLines(
    c(
      "files:",
      "  output: {paths: dormant.csv, ignore-even-if-inactive: false}",
      "  output-keep: 'figures/[final].csv'"
    ),
    "_projr-dormant.yml"
  )
  writeLines("Package: example", "DESCRIPTION")
  writeLines("user-rule", ".gitignore")
  writeLines("user-rule", ".Rbuildignore")

  expect_identical(projr_path_get_files("files-raw"), c(a = "new.csv"))
  projr_ignore_auto()
  expect_true(all(
    c(
      "user-rule",
      "/survey.csv",
      "/new.csv",
      "/shared.csv",
      "/figures/\\[final\\].csv"
    ) %in%
      readLines(".gitignore")
  ))
  expect_false("/dormant.csv" %in% readLines(".gitignore"))
  expect_true("^figures/\\[final\\]\\.csv$" %in% readLines(".Rbuildignore"))
  unlink("_projr-dormant.yml")
  projr_ignore_auto()
  expect_false(any(grepl("final", readLines(".gitignore"), fixed = TRUE)))
})

test_that("file-group shorthand merges paths and policies across profiles", {
  skip_if(.is_test_select())
  withr::local_dir(withr::local_tempdir())
  withr::local_envvar(PROJR_PROFILE = "active")

  writeLines("files: {raw: survey.csv}", "_projr.yml")
  writeLines("files: {raw: {missing: warn}}", "_projr-active.yml")
  expect_true(projr_yml_check())
  expect_identical(projr_path_get_files("files-raw"), "survey.csv")
  expect_warning(.build_files_check_missing("raw", TRUE), "survey[.]csv")

  writeLines(
    "files: {raw: {paths: survey.csv, missing: ignore, ignore-git: false}}",
    "_projr.yml"
  )
  writeLines("files: {raw: replacement.csv}", "_projr-active.yml")
  expect_true(projr_yml_check())
  expect_identical(projr_path_get_files("files-raw"), "replacement.csv")
  expect_silent(.build_files_check_missing("raw", TRUE))
  expect_false("/replacement.csv" %in% .ignore_files_rules("git", TRUE))
})

test_that("file-group rules enforce directory classes including nested directories", {
  skip_if(.is_test_select())
  withr::local_dir(withr::local_tempdir())
  base_dirs <- c(
    "directories:",
    "  scripts: {path: analysis}",
    "  docs: {path: analysis/reports}",
    "  output: {path: analysis/results}",
    "  raw-data: {path: data}",
    "  cache: {path: _cache}"
  )
  check_pair <- function(raw_path = NULL, output_path = NULL) {
    lines <- c(
      base_dirs,
      "files:",
      if (!is.null(raw_path)) paste0("  raw: ", raw_path),
      if (!is.null(output_path)) paste0("  output: ", output_path)
    )
    writeLines(lines, "_projr.yml")
    projr_yml_check()
  }

  # scripts*, raw* (raw only), output* (output only), and elsewhere in checkout
  expect_true(check_pair(
    raw_path = "analysis/in.csv",
    output_path = "analysis/out.csv"
  ))
  expect_true(check_pair(
    raw_path = "data/in.csv",
    output_path = "analysis/results/out.csv"
  ))
  expect_true(check_pair(
    raw_path = "elsewhere/in.csv",
    output_path = "elsewhere/out.csv"
  ))

  # Rejected combinations, including docs/output nested inside scripts*
  expect_error(
    check_pair(raw_path = "analysis/reports/in.csv"),
    "conflicts with directory docs"
  )
  expect_error(
    check_pair(output_path = "analysis/reports/out.csv"),
    "conflicts with directory docs"
  )
  expect_error(
    check_pair(raw_path = "analysis/results/in.csv"),
    "conflicts with directory output"
  )
  expect_error(
    check_pair(output_path = "data/out.csv"),
    "conflicts with directory raw-data"
  )
  expect_error(
    check_pair(raw_path = "_cache/in.csv"),
    "conflicts with directory cache"
  )
  expect_error(
    check_pair(output_path = "_cache/out.csv"),
    "conflicts with directory cache"
  )
})
