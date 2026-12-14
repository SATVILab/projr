.test_current_files <- function(structure) {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines(
    c(
      "files: {raw: [a.csv, b.csv]}",
      "directories: {raw-more: {path: inputs}}",
      sprintf(
        "remotes: {local: {archive: {path: archive, structure: %s}}}",
        structure
      ),
      "settings: {cache-content: true}",
      "build: {git: false, dest: archive, scripts: []}"
    ),
    "_projr.yml"
  )
  dir.create("inputs")
  writeLines("other", "inputs/c.csv")
  writeLines("a", "a.csv")
  writeLines("b", "b.csv")
  projr_build_patch(project = root)
  record <- .source_record_path("files-raw")
  fs::dir_create(dirname(record))
  writeLines("{}", record)
  history <- readBin(record, "raw", 100L)
  edit <- as.raw(c(255, 0, 13, 10))
  writeBin(edit, "b.csv")
  writeLines("changed", "a.csv")
  writeLines("changed", "inputs/c.csv")
  expect_true(file.rename("archive", "offline"))
  expect_true(projr_source(
    "files-raw",
    version = "current",
    cue = "never",
    conflict = "remote"
  ))
  expect_identical(readLines("a.csv"), "changed")
  expect_identical(readBin("b.csv", "raw", 100L), edit)
  expect_identical(readBin(record, "raw", 100L), history)
  expect_true(projr_source(
    version = "current",
    cue = "if-empty",
    conflict = "remote"
  ))
  expect_identical(readLines("inputs/c.csv"), "changed")
  expect_error(
    projr_source("files-raw", version = "current", files = "missing.csv"),
    "matches nothing"
  )
  expect_error(
    projr_source("files-raw", version = "current", root = "nested"),
    "cannot remap"
  )
  expect_error(
    projr_source("raw-more", version = "current", files = "c.csv"),
    "file group"
  )
  expect_error(
    projr_source(
      "raw-more",
      version = "current",
      strategy = "download-missing"
    ),
    "cannot apply"
  )
  expect_true(file.rename("offline", "archive"))
  expect_error(
    projr_source("files-raw", version = "current", files = "a.csv"),
    "differ"
  )
  expect_identical(readLines("a.csv"), "changed")
  projr_source(
    "files-raw",
    version = "current",
    files = "a.csv",
    conflict = "remote"
  )
  expect_identical(readLines("a.csv"), "a")
  expect_identical(readBin("b.csv", "raw", 100L), edit)
  expect_identical(readBin(record, "raw", 100L), history)

  # The cache must honour the same selection when the archive is unavailable.
  expect_true(file.rename("archive", "offline"))
  unlink("a.csv")
  projr_source("files-raw", version = "current", files = c("*.csv", "!b.csv"))
  expect_identical(readLines("a.csv"), "a")
  expect_identical(readBin("b.csv", "raw", 100L), edit)
  expect_true(file.rename("offline", "archive"))
  unlink("a.csv")
  projr_source(version = "current", cue = "if-empty", conflict = "remote")
  expect_identical(readLines("a.csv"), "a")
  expect_identical(readBin("b.csv", "raw", 100L), edit)
  expect_identical(readLines("inputs/c.csv"), "changed")

  projr_source("files-raw", version = "current", conflict = "remote")
  expect_identical(readLines("b.csv"), "b")
  expect_identical(readBin(record, "raw", 100L), history)
}

test_that("current restores only selected or missing files and keeps fetch history", {
  .test_current_files("archive")
})

test_that("current installs selected files from verified CAS trees", {
  .test_current_files("cas")
})

test_that("effective source versions are checked before local or remote reads", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines(
    c(
      "directories: {raw-data: {path: inputs}}",
      "remotes:",
      "  project: {analysis: {path: ../producer, stage: dev}}",
      "  url: {data: {url: https://example.org/a.csv}}",
      "  zenodo: {survey: {record: 1}}"
    ),
    "_projr.yml"
  )
  local_mocked_bindings(
    .source_hashes = function(...) stop("read local files"),
    .get_resolve = function(...) stop("contacted remote")
  )
  expect_true(projr_source(cue = "never"))
  for (remote in c("analysis", "data", "survey")) {
    expect_error(
      projr_source(remote = remote, version = "1.0.0"),
      "version must be latest"
    )
    config <- .yml_get("default")
    config$build$source <- stats::setNames(list(list(version = "1")), remote)
    .yml_set(config)
    expect_error(.yml_build_check_source(NULL), "version must be latest")
    expect_error(projr_source(), "version must be latest")
    type <- switch(
      remote,
      analysis = "project",
      data = "url",
      survey = "zenodo"
    )
    config$build$source <- NULL
    config$remotes[[type]][[remote]]$get <- list(version = "1.2")
    .yml_set(config)
    expect_error(.yml_build_check_dest(NULL), "version must be latest")
    expect_error(projr_source(remote = remote), "version must be latest")
    config$remotes[[type]][[remote]]$get <- NULL
    .yml_set(config)
  }

  writeLines(
    c(
      "remotes: {project: {analysis: {stage: output}}}",
      "build: {source: {analysis: {version: '1.2'}}}"
    ),
    "_projr-production.yml"
  )
  expect_true(.yml_build_check_source("production"))
})

test_that("current if-empty chooses the archive after skipping populated inputs", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines(
    c(
      "files: {raw: [a.csv, b.csv]}",
      "directories: {raw-more: {path: inputs}}",
      "remotes:",
      "  local:",
      "    groups: {path: groups, content: [files-raw]}",
      "    others: {path: others, content: [raw-more]}",
      "build: {git: false, dest: [groups, others], scripts: []}"
    ),
    "_projr.yml"
  )
  dir.create("inputs")
  writeLines("other", "inputs/c.csv")
  writeLines("a", "a.csv")
  writeLines("b", "b.csv")
  projr_build_patch(project = root)
  writeLines("edited", "b.csv")
  writeLines("edited", "inputs/c.csv")
  for (remote in list("groups", NULL)) {
    unlink("a.csv")
    expect_true(projr_source(
      remote = remote,
      version = "current",
      cue = "if-empty"
    ))
    expect_identical(readLines("a.csv"), "a")
    expect_identical(readLines("b.csv"), "edited")
    expect_identical(readLines("inputs/c.csv"), "edited")
  }
})
