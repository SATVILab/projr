test_that("two GitHub tree exports keep historical bytes and require a trusted locator", {
  skip_if(.is_test_select())
  skip_if(
    .Platform$OS.type == "windows" && getRversion() < "4.2",
    "Windows R < 4.2 has a 260-character path limit"
  )
  skip_if_not_installed("zip", "3.0.0")
  .test_local_github_releases("share")
  root <- withr::local_tempdir()
  scratch <- withr::local_tempdir()
  inputs <- file.path(root, "raw-data")
  fs::dir_create(file.path(inputs, "empty"))
  writeLines("first", file.path(inputs, "data"))
  # A historical definition cannot choose where a GitHub PAT is sent.
  target <- list(
    id = "share",
    repo = "fixture/project",
    api_url = "https://other.invalid"
  )
  first <- .cas_github_store(target, "share", scratch, root, write = TRUE)
  first_id <- .cas_store_publish(first$store, c("raw-data" = inputs), "v1.0.0")
  finish <- first$publish(first_id)
  expect_false(file.exists(.cas_gh_locator(root, "share")))
  finish()
  original <- readBin(.cas_gh_locator(root, "share"), "raw", n = 65536L)
  writeLines("second", file.path(inputs, "data"))
  second <- .cas_github_store(target, "share", scratch, root, write = TRUE)
  second_id <- .cas_store_publish(
    second$store,
    c("raw-data" = inputs),
    "v1.0.1"
  )
  second$publish(second_id)()
  expect_false(identical(first_id, second_id))
  old <- .cas_github_store(target, "share", scratch, root, snapshot = first_id)
  destination <- file.path(scratch, "restored")
  .cas_store_read(old$store, first_id, "raw-data", destination)
  expect_equal(readLines(file.path(destination, "data")), "first")
  expect_true(dir.exists(file.path(destination, "empty")))
  expect_identical(
    readBin(.cas_gh_locator(root, "share", first_id), "raw", n = 65536L),
    original
  )
  expect_error(
    .cas_github_store(target, "share", scratch, withr::local_tempdir()),
    "without a trusted"
  )
  expect_error(
    .cas_github_store(
      list(id = "other", repo = "fixture/project"),
      "share",
      scratch,
      root
    ),
    "binding"
  )
})

test_that("GitHub CAS refuses damaged ZIPs, missing members and unsafe members", {
  skip_if(.is_test_select())
  skip_if_not_installed("zip", "3.0.0")
  tmp <- withr::local_tempdir()
  source <- fs::dir_create(file.path(tmp, "input"))
  writeLines("data", file.path(source, "file"))
  store <- fs::dir_create(file.path(tmp, "store"))
  id <- .cas_store_publish(store, c(raw = source), "v1.0.0")
  export <- .cas_gh_export(store, "share", tmp)
  bad <- export$reference
  bad$hash <- strrep("0", 64)
  expect_error(
    .cas_gh_import(export$archive, bad, file.path(tmp, "bad-digest")),
    "digest"
  )
  bad <- export$reference
  names(bad$snapshots) <- strrep("a", 64)
  expect_error(
    .cas_gh_import(export$archive, bad, file.path(tmp, "wrong-snapshots")),
    "snapshot locator"
  )
  expect_false(dir.exists(file.path(tmp, "wrong-snapshots")))
  unexpected <- file.path(tmp, "extra.zip")
  zip::zipr(unexpected, "file", root = source)
  bad$length <- file.size(unexpected)
  bad$hash <- .cas_hash_file(unexpected)
  expect_error(
    .cas_gh_import(unexpected, bad, file.path(tmp, "unsafe")),
    "member"
  )
  data <- fs::dir_ls(file.path(store, "objects"), recurse = TRUE, type = "file")
  writeLines("fake", data)
  expect_error(.cas_gh_export(store, "share", tmp), "Corrupt CAS file object")
  fs::file_delete(data)
  if (.Platform$OS.type == "unix") {
    expect_true(file.symlink(file.path(source, "file"), data))
    expect_error(
      .cas_gh_manifest(store, as.character(fs::path_rel(data, store))),
      "not a regular file"
    )
    fs::file_delete(data)
  }
  expect_error(.cas_gh_export(store, "share", tmp), "Missing CAS file")
  expect_false(file.exists(file.path(store, "cas-export.json")))
})

test_that("GitHub CAS reuses the verified preflight ZIP and checks the frozen base on commit", {
  skip_if(.is_test_select())
  .test_skip_if_long_windows_path()
  skip_if_not_installed("zip", "3.0.0")
  .test_local_github_releases("share")
  project <- withr::local_tempdir()
  workspace <- withr::local_tempdir()
  source <- fs::dir_create(file.path(project, "raw"))
  writeLines("data", file.path(source, "example"))
  target <- list(id = "share", repo = "fixture/project")
  initial <- .cas_github_store(
    target,
    "share",
    workspace,
    project,
    write = TRUE
  )
  id <- .cas_store_publish(initial$store, c(raw = source), "1.0.0")
  initial$publish(id)()
  download <- .cas_gh_download
  transfers <- 0L
  local_mocked_bindings(
    .config_run = function(...) list(path = file.path(workspace, "run.rds")),
    .cas_gh_download = function(...) {
      transfers <<- transfers + 1L
      download(...)
    }
  )
  preflight <- .cas_github_store(target, "share", workspace, project)
  expect_identical(.cas_store_select(preflight$store, "1.0.0"), id)
  next_build <- .cas_github_store(
    target,
    "share",
    workspace,
    project,
    write = TRUE
  )
  expect_equal(transfers, 1L)
  second_id <- .cas_store_publish(next_build$store, c(raw = source), "1.0.1")
  finish <- next_build$publish(second_id)
  expect_equal(transfers, 2L)
  writeLines("changed outside build", .cas_gh_locator(project, "share"))
  expect_error(finish(), "base locator changed")
  expect_false(file.exists(.cas_gh_locator(project, "share", second_id)))
})

test_that("the transfer obeys the trusted size before installing the ZIP", {
  skip_if(.is_test_select())
  file <- withr::local_tempfile()
  target <- withr::local_tempfile()
  bytes <- as.raw(seq_len(128L))
  writeBin(bytes, file)
  path <- normalizePath(file, winslash = "/")
  url <- paste0(
    if (startsWith(path, "/")) "file://" else "file:///",
    utils::URLencode(path)
  )
  .gh_request("GET", url, dest_file = target, max_bytes = length(bytes))
  expect_identical(readBin(target, "raw", n = 256L), bytes)
  unlink(target)
  expect_error(suppressWarnings(.gh_request(
    "GET",
    url,
    dest_file = target,
    max_bytes = 16L
  )))
  expect_true(!file.exists(target) || file.size(target) <= 16L)
})
