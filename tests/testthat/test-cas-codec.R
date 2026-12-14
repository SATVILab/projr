test_that("tree-v1 metadata has the same identities as projcli", {
  # Golden IDs from projcli's Rust DirectoryTree and TreeSnapshot constructors.
  empty <- "77ce21c1abf5ec80393f45fd16f4c119519bc33195852aff16b578f5fff8c07d"
  file <- "dbada8e50433646218ab917906cb7d5402e83c34fcd9c2ef6fd9069d04fbb494"
  root <- "150912c7051c5b26f7bb05125ff1534a4729f98368ad9fe74e60176fb7a229ad"
  snapshot <- "6983f6da612c0922f02e406fb3e053308a6088d450dcb5d6366bae42fa3f9486"
  expect_identical(.cas_identity(.cas_tree(list())), empty)
  children <- list(
    list(name = "\u00e9.csv", kind = "file", hash = file),
    list(hash = empty, kind = "tree", name = "empty")
  )
  tree <- .cas_tree(children)
  expect_identical(.cas_identity(tree), root)
  expect_identical(.cas_tree(rev(children)), tree)
  ref <- .cas_snapshot(
    "v1.2.3",
    list(list(label = "raw", tree = root)),
    "2026-12-02T12:00:00.123456789+02:00"
  )
  expect_identical(ref$created_at, "2026-12-02T10:00:00.123456789Z")
  expect_identical(.cas_identity(ref), snapshot)
  readable <- as.character(jsonlite::toJSON(
    ref,
    auto_unbox = TRUE,
    pretty = TRUE
  ))
  expect_identical(.cas_decode(charToRaw(readable), "snapshot", snapshot), ref)
  expect_identical(
    .cas_date("2026-12-02T10:00:00.1Z"),
    "2026-12-02T10:00:00.100Z"
  )
  expect_error(.cas_date("2026-02-30T01:02:03Z"), "date")
  expect_error(.cas_date("2026-02-01T00:00:00Z\n"), "date")
  expect_identical(.cas_date("0999-01-01T00:00:00Z"), "0999-01-01T00:00:00Z")
})

test_that("CAS rejects unsafe metadata and alias children", {
  hash <- strrep("a", 64L)
  entry <- function(name) list(kind = "file", name = name, hash = hash)
  for (name in c("/", "../escape", "\\host", "a:b", "NUL.txt", "p.", "a\n")) {
    expect_error(.cas_tree(list(entry(name))), "CAS")
  }
  for (pair in list(c("a", "A"), c("e\u0301", "\u00e9"), c("\u00df", "ss"))) {
    expect_error(.cas_tree(lapply(pair, entry)), "duplicate")
  }
  expect_error(.cas_tree(list(c(entry("x"), name = "y"))), "fields")
  expect_error(
    .cas_tree(list(list(kind = "link", name = "x", hash = hash))),
    "kind"
  )
  expect_error(.cas_key("file", paste0(hash, "\n")), "object ID")
  record <- .cas_tree(list())
  json <- rawToChar(.cas_encode(record))
  for (bad in c(r"(blake3\u0000extra)", r"(blake3\ud800)")) {
    wire <- charToRaw(sub("blake3", bad, json, fixed = TRUE))
    expect_error(
      .cas_decode(wire, "tree", .cas_identity(record)),
      "Unicode escape"
    )
  }
  # A literal backslash followed by the characters u0000 is printable metadata.
  literal <- .cas_snapshot(r"(v\u0000)", list())
  expect_identical(
    .cas_decode(.cas_encode(literal), "snapshot", .cas_identity(literal)),
    literal
  )
  expect_error(.cas_decode(.cas_encode(record), "tree", hash), "identity")
  id <- .cas_identity(record)
  record$entries <- jsonlite::parse_json("{}")
  expect_error(.cas_decode(.cas_encode(record), "tree", id), "entry list")
})

test_that("CAS stage preserves empty directories, reuses fetched objects and verifies copies", {
  base <- withr::local_tempdir()
  store <- file.path(base, "store")
  source <- file.path(base, "inputs")
  fs::dir_create(file.path(source, "empty"))
  fs::dir_create(file.path(source, "nested"))
  file <- file.path(source, "a.txt")
  writeBin(charToRaw("same\n"), file)
  file.copy(file, file.path(source, "nested", "b.txt"))
  file.copy(file, file.path(source, "nested.txt"))
  put <- function(key, path) {
    target <- file.path(store, key)
    fs::dir_create(dirname(target))
    if (!file.exists(target)) fs::file_copy(path, target)
  }
  gets <- character()
  get <- function(key) {
    gets <<- c(gets, key)
    file.path(store, key)
  }
  root <- .cas_tree_ingest(source, put)
  first <- .cas_snapshot_write("v1", c(raw = root), put)
  second <- .cas_snapshot_write("v2", c(raw = root), put)
  expect_false(identical(first, second))
  expect_identical(.cas_snapshot_read(first, get)$directories[[1L]]$tree, root)
  stage <- file.path(base, "stage")
  digest <- .cas_hash_file(file)
  expect_identical(
    .cas_tree_checkout(root, stage, get),
    c("a.txt" = digest, "nested.txt" = digest, "nested/b.txt" = digest)
  )
  expect_equal(sum(startsWith(gets, "objects/")), 1L)
  expect_true(dir.exists(file.path(stage, "empty")))
  expect_identical(readLines(file.path(stage, "nested", "b.txt")), "same")
  object <- file.path(store, .cas_key("file", digest))
  writeBin(charToRaw("damage"), object)
  expect_error(
    .cas_tree_checkout(root, file.path(base, "broken"), get),
    "Corrupt CAS file"
  )
  expect_identical(readLines(file.path(stage, "a.txt")), "same")
  if (.Platform$OS.type == "unix") {
    expect_true(file.symlink(file, file.path(source, "link")))
    expect_error(.cas_tree_ingest(source, put), "link")
  }
})

test_that("a directory prefetch groups verified sibling keys", {
  base <- withr::local_tempdir()
  source <- fs::dir_create(file.path(base, "input"))
  writeLines("a", file.path(source, "first"))
  writeLines("b", file.path(source, "second"))
  writeLines("a", file.path(source, "again"))
  access <- .cas_store_access(file.path(base, "store"))
  root <- .cas_tree_ingest(source, access$put)
  fetched <- list()
  .cas_tree_checkout(
    root,
    file.path(base, "out"),
    access$get,
    prefetch = function(keys) fetched[[length(fetched) + 1L]] <<- keys
  )
  expect_length(fetched, 1L)
  expect_setequal(
    fetched[[1L]],
    .cas_key(
      "file",
      vapply(
        file.path(source, c("first", "second")),
        .cas_hash_file,
        "",
        USE.NAMES = FALSE
      )
    )
  )
})

test_that("CAS copy-and-hash writes a new verified copy in one pass", {
  dir <- withr::local_tempdir()
  for (size in c(0, 1, 65536, 65537, 200000)) {
    source <- file.path(dir, paste0("source-", size, "-é"))
    writeBin(as.raw(seq_len(size) %% 251), source)
    copy <- file.path(dir, paste0("copy-", size, "-ü"))
    digests <- .cas_copy_hash(source, copy, sha256 = TRUE)
    expect_identical(
      unname(digests),
      c(
        .hash_file_batch(source, "cpp", "blake3"),
        .hash_file_batch(source, "cpp", "sha256")
      )
    )
    expect_identical(
      .cas_hash_file(source),
      digest::digest(file = source, algo = "blake3")
    )
    expect_identical(
      readBin(copy, "raw", size + 1),
      readBin(source, "raw", size + 1)
    )
  }
  expect_true(is.na(.cas_copy_hash(source, file.path(dir, "plain"))[[
    "sha256"
  ]]))
  # Existing destinations, including dangling links, are never replaced.
  before <- readBin(copy, "raw", 200001)
  expect_error(.cas_copy_hash(file.path(dir, "plain"), copy), "already exists")
  expect_identical(readBin(copy, "raw", 200001), before)
  if (.Platform$OS.type != "windows") {
    file.symlink(file.path(dir, "elsewhere"), file.path(dir, "link"))
    expect_error(
      .cas_copy_hash(source, file.path(dir, "link")),
      "already exists"
    )
    expect_false(file.exists(file.path(dir, "elsewhere")))
  }
  # A failed read removes the partial destination.
  expect_error(.cas_copy_hash(dir, file.path(dir, "partial")), "Could not read")
  expect_false(file.exists(file.path(dir, "partial")))
  expect_error(.cas_copy_hash(file.path(dir, "missing"), file.path(dir, "new")))
  expect_false(file.exists(file.path(dir, "new")))
  expect_identical(
    .hex_base64(.hash_file_batch(source, "cpp", "sha256")),
    as.character(jsonlite::base64_enc(
      digest::digest(file = source, algo = "sha256", raw = TRUE)
    ))
  )
})

test_that("an interrupted copy preserves a replacement at its destination", {
  skip_if(.is_test_cran())
  skip_on_os("windows")
  dir <- withr::local_tempdir()
  source <- file.path(dir, "stream")
  target <- file.path(dir, "input")
  saved <- file.path(dir, "saved")
  writeLines("new work", saved)
  # Hold the copy at a read until the second writer has replaced its file.
  stream <- fifo(source, open = "w+b")
  withr::defer(close(stream))
  child <- callr::r_bg(
    function(package, source, target) {
      if (file.exists(file.path(package, "R", "cas-codec.R"))) {
        pkgload::load_all(package, compile = FALSE, quiet = TRUE)
      } else {
        library("projr", lib.loc = dirname(package))
      }
      setTimeLimit(elapsed = 0.5)
      tryCatch(projr:::.cas_copy_hash(source, target), error = conditionMessage)
    },
    list(getNamespaceInfo(asNamespace("projr"), "path"), source, target),
    supervise = TRUE
  )
  withr::defer(if (child$is_alive()) child$kill())
  deadline <- Sys.time() + 30
  while (!file.exists(target) && child$is_alive() && Sys.time() < deadline) {
    Sys.sleep(0.02)
  }
  if (!file.exists(target)) {
    stop("Copy did not start: ", child$read_error())
  }
  expect_true(file.rename(saved, target))
  while (child$is_alive() && Sys.time() < deadline) {
    writeBin(as.raw(1), stream)
    child$wait(20)
  }
  expect_match(child$get_result(), "time limit")
  expect_identical(readLines(target), "new work")
})
