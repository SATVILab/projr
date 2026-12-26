test_that("S3 and HF list shared payload roots without metadata and keep download keys", {
  workspace <- withr::local_tempdir()
  bytes <- charToRaw("result")
  snap <- list(
    files = c(a.txt = digest::digest(bytes, algo = "md5", serialize = FALSE))
  )
  listing <- function(remote) {
    expect_identical(as.character(remote), if (nzchar(prefix)) prefix else ".")
    c("VERSION", "manifests/x/versions.csv", "a.txt", extra)
  }
  copy <- function(keys, targets) {
    expect_identical(
      keys,
      paste0(if (nzchar(prefix)) paste0(prefix, "/"), c("a.txt", extra))
    )
    for (path in targets) {
      writeBin(bytes, path)
    }
  }
  local_mocked_bindings(
    .s3_list_rel = listing,
    .hf_list_rel = listing,
    .s3_get_files = function(key, files, dest) {
      expect_identical(key, prefix)
      copy(
        vapply(files, function(file) .s3_key(key, file), "", USE.NAMES = FALSE),
        file.path(dest, files)
      )
    },
    .hf_get_many = copy,
    .hf_check_not_publishing = function(root) {
      if (locked) stop("active publication")
    }
  )
  for (kind in c("s3", "hf")) {
    for (prefix in c("", "study")) {
      source <- list(
        root = if (nzchar(prefix)) prefix else NULL,
        append = FALSE,
        structure = "latest"
      )
      check <- function(verify) {
        .check_remote_files_payload(
          source,
          "output",
          "v1.0.0",
          snap,
          workspace,
          list(),
          verify,
          kind
        )
      }
      dest <- withr::local_tempdir()
      install <- function() {
        get_label <- if (kind == "s3") .get_s3_label else .get_hf_label
        get_label(source, "output", "v1.0.0", snap, dest, list())
      }
      extra <- character()
      locked <- FALSE
      expect_true(check(FALSE)$ok)
      expect_true(check(TRUE)$ok)
      expect_true(install())
      expect_identical(readBin(file.path(dest, "a.txt"), "raw", 10L), bytes)
      extra <- "extra.txt"
      expect_false(check(FALSE)$ok)
      expect_false(check(TRUE)$ok)
      expect_false(install())
      if (kind == "hf") {
        locked <- TRUE
        expect_error(check(FALSE), "active publication")
        expect_error(install(), "active publication")
      }
    }
  }
  expect_null(attr(
    .get_listing_root("output", list(append = TRUE, structure = "latest")),
    "label_at_root"
  ))
})

test_that("S3 and HF try each payload location once and discard verification copies", {
  workspace <- withr::local_tempdir()
  contents <- function() list.files(workspace, all.files = TRUE, no.. = TRUE)
  bytes <- charToRaw("result")
  snap <- list(
    files = c(a.txt = digest::digest(bytes, algo = "md5", serialize = FALSE)),
    versions = c("1.0.2", "v1.0.1", "v1.0.0")
  )
  listing <- function(remote) {
    expect_length(contents(), 0L)
    listed <<- c(listed, remote)
    "a.txt"
  }
  download <- function(keys, targets) {
    downloaded <<- c(downloaded, dirname(keys))
    valid <- dirname(keys) == "study/output/v1.0.1"
    writeBin(if (valid) bytes else charToRaw("changed"), targets)
    if (interrupted) stop("interrupted download")
  }
  local_mocked_bindings(
    .s3_list_rel = listing,
    .hf_list_rel = listing,
    .hf_check_not_publishing = function(root) NULL,
    .s3_get_files = function(key, files, dest) {
      download(file.path(key, files), file.path(dest, files))
    },
    .hf_get_many = download
  )
  for (kind in c("s3", "hf")) {
    get_label <- if (kind == "s3") .get_s3_label else .get_hf_label
    for (layout in c("latest", "archive")) {
      source <- list(root = "study", append = TRUE, structure = layout)
      archive <- layout == "archive"
      expected <- if (archive) {
        file.path("study/output", c("v1.0.2", "v1.0.1"))
      } else {
        "study/output"
      }
      check <- function() {
        .check_remote_files_payload(
          source,
          "output",
          "v1.0.2",
          snap,
          workspace,
          list(),
          TRUE,
          kind
        )
      }
      listed <- downloaded <- character()
      interrupted <- TRUE
      expect_error(check(), "interrupted download")
      expect_length(contents(), 0L)

      listed <- downloaded <- character()
      interrupted <- FALSE
      result <- check()
      expect_identical(result$verified, archive)
      if (!archive) {
        expect_identical(result$status, "verification_failed")
      }
      expect_identical(listed, expected)
      expect_identical(downloaded, expected)
      expect_length(contents(), 0L)

      listed <- downloaded <- character()
      expect_identical(
        get_label(source, "output", "v1.0.2", snap, workspace, list()),
        archive
      )
      expect_identical(listed, expected)
      expect_identical(downloaded, expected)
      if (archive) {
        file <- file.path(workspace, "a.txt")
        expect_identical(readBin(file, "raw", 10L), bytes)
        unlink(file)
      }
      expect_length(contents(), 0L)
    }
  }
})
