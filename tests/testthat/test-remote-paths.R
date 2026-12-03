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
  expect_true(all(.path_rel_is_safe(safe)))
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
