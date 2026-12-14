.test_recovery_copy_tree <- function(root) {
  fs::dir_create(c(
    root,
    file.path(root, "empty_dir"),
    file.path(root, "nested", "sub"),
    file.path(root, "nested", "empty_nested"),
    file.path(root, ".dotdir")
  ))
  writeLines(c("alpha", "beta"), file.path(root, "top.txt"))
  writeLines("hidden", file.path(root, ".hidden.txt"))
  writeLines("dotdir", file.path(root, ".dotdir", "inside.txt"))
  if (.Platform$OS.type != "windows" || getRversion() >= "4.2") {
    writeLines("accented", file.path(root, "caf\u00e9.txt"))
  }
  writeBin(as.raw(0:255), file.path(root, "nested", "sub", "deep.bin"))
  file.create(file.path(root, "empty.txt"))
  if (.Platform$OS.type != "windows") {
    script <- file.path(root, "run.sh")
    writeLines("#!/bin/sh", script)
    Sys.chmod(script, "0755")
    fs::link_create("top.txt", file.path(root, "link_file"))
    fs::link_create("nested", file.path(root, "link_dir"))
  }
  root
}

.test_recovery_tree_snapshot <- function(root) {
  entries <- fs::dir_info(root, all = TRUE, recurse = TRUE)
  rel <- as.character(fs::path_rel(entries$path, root))
  ord <- order(rel)
  entries <- entries[ord, , drop = FALSE]
  rel <- rel[ord]
  type <- as.character(entries$type)
  is_file <- type == "file"
  is_link <- type == "symlink"
  bytes <- lapply(
    stats::setNames(as.character(entries$path[is_file]), rel[is_file]),
    function(p) readBin(p, "raw", n = file.info(p)$size)
  )
  links <- if (any(is_link)) {
    stats::setNames(
      as.character(fs::link_path(entries$path[is_link])),
      rel[is_link]
    )
  } else {
    stats::setNames(character(), character())
  }
  perms <- if (.Platform$OS.type != "windows" && any(is_file)) {
    stats::setNames(
      as.character(entries$permissions[is_file]),
      rel[is_file]
    )
  } else {
    NULL
  }
  list(rel = rel, type = type, bytes = bytes, links = links, perms = perms)
}

test_that("recovery signatures retain the original relative names on a mixed tree", {
  withr::local_dir(withr::local_tempdir())
  src <- .test_recovery_copy_tree("my outputs")
  if (.Platform$OS.type != "windows") {
    file.create(file.path(src, "C:"))
  }
  local_mocked_bindings(.stage_digest = function(x) x$names)
  for (path in c(src, file.path(getwd(), src), paste0(src, "/"))) {
    entries <- fs::dir_ls(path, all = TRUE, recurse = TRUE)
    entries <- sort(as.character(entries), method = "radix")
    expect_identical(
      .stage_directory(path, "blake3", "cpp", 1L, recovery = TRUE),
      as.character(fs::path_rel(entries, path))
    )
  }
})

test_that(".build_recovery_copy_dir matches fs::dir_copy on a mixed tree", {
  tmp <- withr::local_tempdir()
  src <- .test_recovery_copy_tree(file.path(tmp, "src"))
  dst_copy <- file.path(tmp, "dst_copy")
  dst_fs <- file.path(tmp, "dst_fs")

  .build_recovery_copy_dir(src, dst_copy)
  fs::dir_copy(src, dst_fs)

  expect_identical(
    .test_recovery_tree_snapshot(dst_copy),
    .test_recovery_tree_snapshot(dst_fs)
  )
})

test_that(".build_recovery_copy_dir isolates snapshot from in-place writes", {
  tmp <- withr::local_tempdir()
  src <- file.path(tmp, "src")
  snap <- file.path(tmp, "snap")
  fs::dir_create(src)

  original <- as.raw(rep(0:255, length.out = 65536L))
  src_file <- file.path(src, "data.bin")
  writeBin(original, src_file)

  .build_recovery_copy_dir(src, snap)
  snap_file <- file.path(snap, "data.bin")

  # Overwrite bytes in place at offset 0 without replacing the inode.
  con <- file(src_file, open = "r+b")
  tryCatch(
    {
      seek(con, where = 0, origin = "start")
      writeBin(as.raw(rep(255L, 4096L)), con)
    },
    finally = close(con)
  )

  # Append bytes in place.
  con_app <- file(src_file, open = "ab")
  tryCatch(
    writeBin(as.raw(c(1L, 2L, 3L, 4L)), con_app),
    finally = close(con_app)
  )

  expect_identical(
    readBin(snap_file, "raw", n = file.info(snap_file)$size),
    original
  )
  expect_false(identical(
    readBin(src_file, "raw", n = file.info(src_file)$size),
    original
  ))
})

test_that(".build_recovery_copy_dir fallback path matches fs::dir_copy", {
  tmp <- withr::local_tempdir()
  src <- .test_recovery_copy_tree(file.path(tmp, "src"))
  dst_fallback <- file.path(tmp, "dst_fallback")
  dst_fs <- file.path(tmp, "dst_fs")

  local_mocked_bindings(file_clone_cpp = function(from, to) FALSE)
  .build_recovery_copy_dir(src, dst_fallback)
  fs::dir_copy(src, dst_fs)

  expect_identical(
    .test_recovery_tree_snapshot(dst_fallback),
    .test_recovery_tree_snapshot(dst_fs)
  )
})

test_that("file_clone_cpp does not overwrite an existing destination", {
  tmp <- withr::local_tempdir()
  src <- file.path(tmp, "src.txt")
  dst <- file.path(tmp, "dst.txt")
  writeLines("source", src)
  writeLines("existing", dst)

  expect_false(file_clone_cpp(src, dst))
  expect_identical(readLines(dst), "existing")
})
