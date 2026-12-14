test_that("threaded C++ hashing matches sequential across algorithms, sizes and Unicode paths", {
  root <- withr::local_tempdir()
  files <- file.path(
    root,
    c(
      "empty.bin",
      "small.txt",
      "over-buffer.bin",
      "two-mb.bin",
      paste0("caf", intToUtf8(233L), ".bin")
    )
  )
  file.create(files[1L])
  writeBin(charToRaw("small payload\n"), files[2L])
  writeBin(rep(as.raw(0:255), 400L), files[3L])
  writeBin(rep(as.raw(0:255), 8192L), files[4L])
  writeBin(rep(as.raw(255:0), 280L), files[5L])

  paths <- stats::setNames(
    files[c(4L, 1L, 5L, 3L, 2L, 4L)],
    c("two_mb", "empty", "unicode", "over_buf", "small", "repeat")
  )

  for (algorithm in c("blake3", "sha256", "md5")) {
    seq_cpp <- hash_files_cpp(unname(paths), algorithm, 1L)
    par_cpp <- hash_files_cpp(unname(paths), algorithm, 2L)
    expect_identical(par_cpp, seq_cpp)

    seq_hash <- .hash_file(
      paths,
      engine = "cpp",
      cores = 1L,
      algorithm = algorithm
    )
    par_hash <- .hash_file(
      paths,
      engine = "cpp",
      cores = 2L,
      algorithm = algorithm
    )
    expect_identical(par_hash, seq_hash)
    expect_identical(names(par_hash), names(paths))

    rev_paths <- rev(paths)
    expect_identical(
      .hash_file(rev_paths, engine = "cpp", cores = 2L, algorithm = algorithm),
      rev(seq_hash)
    )
  }
})

test_that("threaded C++ hashing reports the lowest failing index identically to sequential", {
  root <- withr::local_tempdir()
  f1 <- file.path(root, "first.bin")
  f2 <- file.path(root, "third.bin")
  missing_mid <- file.path(root, "missing-middle.bin")
  missing_end <- file.path(root, "missing-end.bin")
  writeBin(rep(as.raw(0:255), 2048L), f1)
  writeBin(charToRaw("ok"), f2)

  paths <- c(f1, missing_mid, f2, missing_end)
  for (algorithm in c("blake3", "sha256", "md5")) {
    seq_err <- tryCatch(
      hash_files_cpp(paths, algorithm, 1L),
      error = conditionMessage
    )
    par_err <- tryCatch(
      hash_files_cpp(paths, algorithm, 2L),
      error = conditionMessage
    )
    expect_identical(par_err, seq_err)
    expect_true(grepl("missing-middle[.]bin", par_err))
  }

  na_seq <- tryCatch(
    hash_files_cpp(c(f1, NA_character_, f2), "blake3", 1L),
    error = conditionMessage
  )
  na_par <- tryCatch(
    hash_files_cpp(c(f1, NA_character_, f2), "blake3", 2L),
    error = conditionMessage
  )
  expect_identical(na_par, na_seq)
  expect_identical(na_par, "Could not hash file: NA")
})

test_that("cpp hashing with multiple cores does not spawn R worker processes", {
  root <- withr::local_tempdir()
  files <- file.path(root, c("a.txt", "b.txt", "c.txt", "d.txt"))
  for (i in seq_along(files)) {
    writeLines(paste("file", i), files[i])
  }

  expected <- .hash_file(
    files,
    engine = "cpp",
    cores = 1L,
    algorithm = "blake3"
  )

  testthat::local_mocked_bindings(
    .hash_file_parallel = function(...) {
      stop("process-based hashing should not be called for cpp engine")
    }
  )

  expect_identical(
    .hash_file(files, engine = "cpp", cores = 2L, algorithm = "blake3"),
    expected
  )
  expect_error(
    .hash_file(files, engine = "legacy", cores = 2L, algorithm = "blake3"),
    "process-based hashing should not be called"
  )
})

test_that("hash and copy encoders preserve known 16 and 32 byte digests", {
  source <- withr::local_tempfile()
  copy <- withr::local_tempfile()
  writeBin(charToRaw("abc"), source)
  expect_identical(
    hash_files_cpp(source, "md5", 1L),
    "900150983cd24fb0d6963f7d28e17f72"
  )
  expected <- c(
    "6437b3ac38465133ffb63b75273a8db548c558465d79db03fd359c6cd5bd9d85",
    "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
  )
  expect_identical(
    unname(.cas_copy_hash(source, copy, sha256 = TRUE)),
    expected
  )
  expect_identical(readBin(copy, "raw", 4L), charToRaw("abc"))
})
