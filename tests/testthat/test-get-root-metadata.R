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
