# Paths supplied by remotes and manifests must stay inside their directory.

test_that(".path_rel_is_safe rejects paths that escape their directory", {
  skip_if(.is_test_select())
  safe <- c("a.csv", "sub/b.txt", "a..b", ".hidden", "x/.y/z", "a\nb")
  unsafe <- c(
    "",
    NA,
    "/etc/passwd",
    "C:/x",
    "..",
    "../x",
    "a/../../x",
    "./a",
    "a/./b",
    "a\\b",
    "a//b",
    "a/"
  )
  expect_true(all(.path_rel_is_safe(safe, windows = FALSE)))
  expect_true(all(.path_rel_is_safe(setdiff(safe, "a\nb"), windows = TRUE)))
  expect_false(any(.path_rel_is_safe(
    c(
      "a\nb",
      "data:extra",
      "sub/aux.txt",
      "result./file",
      "sub/nul ",
      "com1/x"
    ),
    windows = TRUE
  )))
  expect_false(any(.path_rel_is_safe(unsafe)))
  expect_error(.path_join_remote("d", c("ok", "../x")), "Unsafe path")
  expect_identical(.path_join_remote("d", "sub/b"), file.path("d", "sub/b"))
})

test_that("manifests with escaping filenames are refused", {
  skip_if(.is_test_select())
  dir <- withr::local_tempdir()

  legacy <- file.path(dir, "manifest.csv")
  utils::write.csv(
    data.frame(
      label = c("output", "output"),
      fn = c("", "../../victim"),
      version = "v0.0.1",
      hash = c("", strrep("a", 32))
    ),
    legacy,
    row.names = FALSE
  )
  expect_error(.manifest_read(legacy), "Unsafe filename")

  csv <- file.path(withr::local_tempdir(), "files.csv")
  utils::write.csv(
    data.frame(fn = "../../victim", hash = strrep("a", 32)),
    csv,
    row.names = FALSE
  )
  snapshot <- digest::digest(file = csv, algo = "sha256")
  fs::dir_create(file.path(dir, "store", "output"))
  file.copy(
    csv,
    file.path(dir, "store", "output", paste0("files-", snapshot, ".csv"))
  )
  index <- data.frame(
    label = "output",
    version = "v0.0.1",
    directory_version = "v0.0.1",
    snapshot = snapshot
  )
  expect_error(
    .manifest_store_expand(index, file.path(dir, "store")),
    "Unsafe filename"
  )
})

test_that("local remotes never delete outside the remote", {
  skip_if(.is_test_select())
  dir <- withr::local_tempdir()
  remote <- file.path(dir, "archive", "output")
  fs::dir_create(remote)
  victim <- file.path(dir, "victim.txt")
  writeLines("keep", victim)

  expect_error(
    .remote_file_rm_local("../../victim.txt", remote),
    "Unsafe path"
  )
  expect_true(file.exists(victim))

  skip_on_os("windows")
  outside <- file.path(dir, "outside")
  fs::dir_create(outside)
  writeLines("keep", file.path(outside, "keep.txt"))
  fs::link_create(outside, file.path(remote, "linked"))
  expect_error(
    .remote_file_rm_local("linked/keep.txt", remote),
    "through the link"
  )
  linked_remote <- file.path(dir, "archive", "docs")
  fs::link_create(outside, linked_remote)
  expect_error(.remote_final_empty_local(linked_remote), "through the link")
  expect_true(file.exists(file.path(outside, "keep.txt")))
})

test_that("remote listings cannot write outside the download directory", {
  skip_if(.is_test_select())
  dir <- withr::local_tempdir()
  dest <- file.path(dir, "dest")
  fs::dir_create(dest)
  local_mocked_bindings(
    .remote_file_ls_s3 = function(remote) "../escaped.txt",
    .s3_get = function(key, path) writeLines("x", path)
  )
  expect_error(.remote_file_get_all_s3("prefix", dest), "Unsafe path")
  expect_false(file.exists(file.path(dir, "escaped.txt")))

  target <- list(
    token = NULL,
    files = data.frame(
      url = "https://example.invalid/f",
      path = "../escaped.txt",
      algo = NA,
      hash = NA
    )
  )
  local_mocked_bindings(.download_file = function(url, dest, token) {
    writeLines("x", dest)
  })
  expect_error(.download_fetch(target, dest, FALSE), "Unsafe path")
  expect_false(file.exists(file.path(dir, "escaped.txt")))
})

test_that("fetch planning protects project state and both mapped label names", {
  skip_if(.is_test_select())
  root <- withr::local_tempdir()
  writeLines("directories: {}", file.path(root, "_projr.yml"))
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    source <- list(content = "raw-data")
    local_mocked_bindings(projr_path_get_dir = function(...) {
      file.path(root, ".git", "objects")
    })
    expect_error(.source_check_paths(list(source)), "protected directory")
    source$from <- c(`raw-data` = "sub/name")
    expect_error(.source_check_paths(list(source)), "distinct directory name")
    expect_error(.source_record_path("sub/name"), "distinct directory name")
  })
})

test_that("local storage and fetch records reject linked parents and leaves", {
  skip_if(.is_test_select())
  skip_on_os("windows")
  root <- withr::local_tempdir()
  writeLines("directories: {}", file.path(root, "_projr.yml"))
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    fs::dir_create(c("archive", "payload", ".projr", "outside"))
    writeLines("keep", "outside/held")
    writeLines("data", "payload/data")
    fs::link_create(fs::path_abs("outside/held"), "archive/data")
    expect_error(
      .remote_file_add_local("data", "payload", "archive"),
      "through the link"
    )
    expect_error(
      .remote_file_get_local("archive", "data", "payload"),
      "through the link"
    )
    expect_identical(readLines("outside/held"), "keep")
    fs::link_create(fs::path_abs("outside"), ".projr/source")
    expect_error(.source_record_path("raw-data"), "through the link")
    fs::link_create(fs::path_abs("outside"), "archive/raw-data")
    expect_error(
      .manifest_store_write(
        .empty_tbl_get_manifest("raw-data", "v1"),
        "archive",
        NULL
      ),
      "through the link"
    )
    expect_identical(list.files("outside"), "held")
  })
})

test_that("release metadata must identify the requested local filename", {
  skip_if(.is_test_select())
  dest <- file.path(withr::local_tempdir(), "download")
  expect_error(
    .remote_file_get_all_github_httr(
      "owner/repo",
      "tag",
      "VERSION.zip",
      dest,
      asset = list(id = 1, name = "different.zip")
    ),
    "metadata names a different file"
  )
  expect_error(
    .remote_file_get_all_github_httr(
      "owner/repo",
      "tag",
      "sub/payload",
      dest,
      asset = list(id = 1, name = "sub/payload")
    ),
    "asset filename"
  )
  expect_false(dir.exists(dest))
})

test_that("single-file GitHub reads validate paths and clear staging on failure", {
  skip_if(.is_test_select())
  dest <- withr::local_tempdir()
  stage <- file.path(withr::local_tempdir(), "stage")
  local_mocked_bindings(
    .remote_check_exists = function(...) TRUE,
    .dir_create_tmp_random = function() {
      dir.create(stage)
      stage
    },
    .remote_file_get_all_github = function(...) stop("download interrupted")
  )
  remote <- list(tag = "archive", fn = "data.zip")
  expect_error(
    .remote_file_get_github(remote, "../outside", dest),
    "Unsafe path"
  )
  expect_false(dir.exists(stage))
  expect_error(
    .remote_file_get_github(remote, "data.csv", dest),
    "download interrupted"
  )
  expect_false(dir.exists(stage))
})
