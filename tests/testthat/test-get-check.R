test_that("projr_get_check distinguishes availability from byte verification and reports file issues", {
  base <- withr::local_tempdir()
  project <- file.path(base, "producer")
  fs::dir_create(file.path(project, "inputs"))
  writeLines(
    c(
      "directories:",
      "  raw-data: {path: inputs}",
      "remotes:",
      "  local:",
      "    archive: {path: archive}"
    ),
    file.path(project, "_projr.yml")
  )
  writeLines("v0.1.0", file.path(project, "VERSION"))
  archived <- file.path(project, "archive", "raw-data", "v0.1.0")
  fs::dir_create(archived)
  f1 <- file.path(archived, "a.txt")
  f2 <- file.path(archived, "b.txt")
  writeLines("alpha", f1)
  writeLines("beta", f2)
  h1 <- paste0("md5:", unname(tools::md5sum(f1)))
  h2 <- paste0("md5:", unname(tools::md5sum(f2)))
  rows <- data.frame(
    label = "raw-data",
    version = "v0.1.0",
    hash = c(h1, h2),
    fn = c("a.txt", "b.txt"),
    stringsAsFactors = FALSE
  )
  .manifest_store_write(
    rows,
    file.path(project, ".projr", "manifests"),
    legacy_path = NULL
  )
  .manifest_store_write(
    rows,
    file.path(project, "archive", "manifests"),
    legacy_path = NULL
  )
  builds <- fs::dir_create(file.path(project, ".projr", "builds"))
  jsonlite::write_json(
    list(
      version = "v0.1.0",
      yml = list(directories = list(`raw-data` = list(path = "inputs")))
    ),
    file.path(builds, "v0.1.0.json"),
    auto_unbox = TRUE
  )

  # Availability check does not claim byte verification and writes nothing.
  out_dir <- file.path(base, "consumer")
  fs::dir_create(out_dir)
  withr::local_dir(out_dir)
  avail <- projr_get_check("local", path = project, label = "raw-data")
  expect_true(avail$ok)
  expect_false(avail$verify)
  expect_identical(avail$version, "v0.1.0")
  expect_identical(avail$directories$label, "raw-data")
  expect_true(avail$directories$manifest)
  expect_true(avail$directories$available)
  expect_false(avail$directories$verified)
  expect_identical(avail$directories$status, "available")
  expect_identical(nrow(avail$issues), 0L)
  expect_identical(
    list.files(out_dir, all.files = TRUE, no.. = TRUE),
    character()
  )

  # Full verification checks bytes and marks verified = TRUE.
  ver <- projr_get_check(
    "local",
    path = project,
    label = "raw-data",
    verify = TRUE
  )
  expect_true(ver$ok)
  expect_true(ver$directories$verified)
  expect_identical(ver$directories$status, "verified")
  expect_identical(nrow(ver$issues), 0L)

  # Hash mismatch: verify = FALSE still sees listed files; verify = TRUE flags a.txt.
  writeLines("corrupted", f1)
  avail_corrupt <- projr_get_check("local", path = project, label = "raw-data")
  expect_true(avail_corrupt$ok)
  expect_false(avail_corrupt$directories$verified)

  ver_corrupt <- projr_get_check(
    "local",
    path = project,
    label = "raw-data",
    verify = TRUE
  )
  expect_false(ver_corrupt$ok)
  expect_false(ver_corrupt$directories$verified)
  expect_identical(ver_corrupt$directories$status, "verification_failed")
  expect_identical(ver_corrupt$issues$file, "a.txt")
  expect_identical(ver_corrupt$issues$issue, "hash_mismatch")
  expect_identical(ver_corrupt$issues$expected, h1)
  expect_false(identical(ver_corrupt$issues$actual, h1))

  # Missing file is identified by path.
  unlink(f2)
  ver_missing <- projr_get_check(
    "local",
    path = project,
    label = "raw-data",
    verify = TRUE
  )
  expect_false(ver_missing$ok)
  expect_true("missing_file" %in% ver_missing$issues$issue)
  expect_true(
    "b.txt" %in%
      ver_missing$issues$file[ver_missing$issues$issue == "missing_file"]
  )

  # Missing recorded hash is identified by path.
  writeLines("alpha", f1)
  writeLines("beta", f2)
  rows_no_hash <- rows
  rows_no_hash$hash[rows_no_hash$fn == "b.txt"] <- ""
  unlink(file.path(project, ".projr", "manifests"), recursive = TRUE)
  unlink(file.path(project, "archive", "manifests"), recursive = TRUE)
  .manifest_store_write(
    rows_no_hash,
    file.path(project, ".projr", "manifests"),
    legacy_path = NULL
  )
  .manifest_store_write(
    rows_no_hash,
    file.path(project, "archive", "manifests"),
    legacy_path = NULL
  )

  ver_no_hash <- projr_get_check(
    "local",
    path = project,
    label = "raw-data",
    verify = TRUE
  )
  expect_false(ver_no_hash$ok)
  expect_identical(ver_no_hash$issues$file, "b.txt")
  expect_identical(ver_no_hash$issues$issue, "missing_hash")

  # Unreachable path returns a structured failure without throwing.
  missing_res <- projr_get_check(
    "local",
    path = file.path(base, "does-not-exist"),
    label = "raw-data"
  )
  expect_false(missing_res$ok)
  expect_identical(missing_res$directories$status, "error")
})

test_that("projr_restore_check reports GitHub archive availability and stays read-only", {
  skip_if_not_installed("gert")
  .test_local_github_releases("archive")
  project <- .test_setup_project(rm_engine = TRUE)
  clone <- file.path(withr::local_tempdir(), "clone")
  usethis::with_project(project, {
    yml <- .yml_get("default")
    yml$directories <- list(
      "raw-data" = list(path = "_raw_data"),
      "raw-blank" = list(path = "_raw_blank"),
      output = list(path = "_output"),
      cache = list(path = "_tmp")
    )
    yml$build <- list(
      steps = list(),
      git = list(commit = TRUE, push = FALSE)
    )
    .yml_set(yml, "default")
    writeLines("original", projr_path_get("raw-data", "data.txt"))
    fs::dir_create(projr_path_get_dir("raw-blank", staged = FALSE))
    projr_build_patch("First build", archive_github = TRUE)
    gert::git_clone(project, clone)
  })

  usethis::with_project(clone, {
    # Clone has no local _raw_data yet; restore check must stay read-only.
    expect_false(file.exists("_raw_data/data.txt"))
    res_avail <- projr_restore_check()
    expect_true(res_avail$ok)
    expect_setequal(res_avail$directories$label, c("raw-data", "raw-blank"))
    expect_true(all(res_avail$directories$manifest))
    expect_true(all(res_avail$directories$available))
    expect_false(any(res_avail$directories$verified))
    expect_true(all(res_avail$directories$status == "available"))
    expect_false(file.exists("_raw_data/data.txt"))

    # Even with local edits, verify = TRUE must not touch local inputs.
    fs::dir_create("_raw_data")
    writeLines("local-edit", "_raw_data/data.txt")
    res_ver <- projr_restore_check(verify = TRUE)
    expect_true(res_ver$ok)
    expect_true(all(res_ver$directories$verified))
    expect_true(all(res_ver$directories$status == "verified"))
    expect_identical(readLines("_raw_data/data.txt"), "local-edit")
  })
})

test_that("verification reads only recorded project group members and rejects selected links", {
  project <- withr::local_tempdir()
  withr::local_dir(project)
  fs::dir_create("unrelated")
  writeLines("a", "a.csv")
  if (!suppressWarnings(file.symlink("../a.csv", "unrelated/link"))) {
    skip("no symlinks")
  }
  writeLines(
    c("files: {raw: a.csv}", "build: {git: false, steps: []}"),
    "_projr.yml"
  )
  expect_true(projr_build_patch(project = project))
  check <- function() {
    projr_get_check("local", path = project, label = "files-raw", verify = TRUE)
  }
  expect_true(check()$ok)
  file.rename("a.csv", "original.csv")
  expect_true(file.symlink("original.csv", "a.csv"))
  expect_false(tryCatch(check()$ok, error = function(e) FALSE))
})

test_that("verification reports missing, extra and changed files in the same comparison", {
  root <- withr::local_tempdir()
  writeLines("expected", file.path(root, "ok"))
  writeLines("edited", file.path(root, "changed"))
  writeLines("surplus", file.path(root, "extra"))
  hash <- unname(tools::md5sum(file.path(root, "ok")))
  expected <- c(ok = hash, missing = hash, changed = hash)
  issues <- do.call(rbind, .check_compare_dir(root, expected, list(), "raw"))
  expect_identical(issues$file, c("missing", "extra", "changed"))
  expect_identical(
    issues$issue,
    c("missing_file", "extra_file", "hash_mismatch")
  )
  expect_identical(issues$expected, c(hash, NA_character_, hash))
  expect_identical(
    issues$actual,
    c(
      NA_character_,
      NA_character_,
      unname(tools::md5sum(file.path(root, "changed")))
    )
  )
})

test_that("losing the listed directory before hashing cannot verify a snapshot", {
  root <- withr::local_tempdir()
  writeLines("expected", file.path(root, "file"))
  listed <- .hash_dir_files(root)
  expected <- .restore_build_hashes(root, list())
  unlink(root, recursive = TRUE)
  expect_error(
    .check_compare_dir(root, expected, list(), "output", files = listed),
    "changed during verification of output"
  )
})

test_that("verification keeps a hash mismatch when the other source lacks the file", {
  project <- withr::local_tempdir()
  withr::local_dir(project)
  writeLines(
    c(
      "files: {raw: a.csv}",
      "remotes: {local: {archive: {path: archive}}}",
      "build: {git: false, dest: archive, steps: []}"
    ),
    "_projr.yml"
  )
  writeLines("original", "a.csv")
  expect_true(projr_build_patch(project = project))
  check <- function() {
    projr_get_check("local", path = project, label = "files-raw", verify = TRUE)
  }
  writeLines("edited", "a.csv")
  expect_true(check()$ok)

  archived <- "archive/files-raw/v0.0.1/a.csv"
  unlink(archived)
  checkout <- check()
  expect_identical(checkout$issues$issue, "hash_mismatch")
  expect_identical(checkout$issues$actual, unname(.hash_file("a.csv")))
  expect_match(checkout$directories$archive, "^project:")

  expect_true(file.rename("a.csv", archived))
  fallback <- check()
  expect_identical(fallback$issues, checkout$issues)
  expect_match(fallback$directories$archive, "^local:")
})

test_that("an empty exact version does not mask changed bytes in a matching version", {
  project <- withr::local_tempdir()
  withr::local_dir(project)
  writeLines(
    c(
      "directories: {raw-data: {path: inputs}}",
      "remotes: {local: {archive: {path: archive}}}"
    ),
    "_projr.yml"
  )
  versions <- c("v0.1.0", "v0.1.1")
  writeLines(versions[2], "VERSION")
  fs::dir_create(c("inputs", file.path("archive/raw-data", versions)))
  older <- "archive/raw-data/v0.1.0/a.txt"
  writeLines("original", older)
  rows <- data.frame(
    label = "raw-data",
    version = versions,
    hash = unname(.hash_file(older)),
    fn = "a.txt"
  )
  for (root in c(".projr", "archive")) {
    .manifest_store_write(
      rows,
      file.path(root, "manifests"),
      legacy_path = NULL
    )
  }
  check <- function() {
    projr_get_check("local", path = project, label = "raw-data", verify = TRUE)
  }
  writeLines("edited", older)
  failed <- check()
  expect_identical(failed$issues$issue, "hash_mismatch")
  expect_identical(failed$issues$actual, unname(.hash_file(older)))
  writeLines("original", older)
  expect_true(check()$ok)
})
