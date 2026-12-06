test_that("projr_hash_dir works", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # test hashing empty directory
      path_dir_empty <- file.path(tempdir(), "abc")
      .dir_rm(path_dir_empty)
      dir.create(path_dir_empty)
      hash_tbl <- .hash_dir(path_dir_empty)
      expect_identical(nrow(hash_tbl), 0L)
      # test hashing empty directory with a sub-directory
      dir.create(file.path(path_dir_empty, "def"))
      hash_tbl <- .hash_dir(path_dir_empty)
      expect_identical(nrow(hash_tbl), 0L)

      # test hashing non-empty directories
      path_dir <- .test_content_setup_dir()
      hash_tbl <- .hash_dir(path_dir)
      expect_identical(nrow(hash_tbl), 4L)
      expect_identical(length(unique(hash_tbl$hash)), 1L)
    }
  )
})

test_that(".hash_file works with single file", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Create a test file
      test_file <- file.path(tempdir(), "test_hash_file.txt")
      writeLines("test content", test_file)

      # Hash the file
      hash_result <- .hash_file(test_file)

      # Verify it returns a character vector of length 1
      expect_true(is.character(hash_result))
      expect_identical(length(hash_result), 1L)
      expect_identical(
        hash_result,
        stats::setNames(
          paste0(
            "blake3:",
            digest::digest(file = test_file, algo = "blake3", serialize = FALSE)
          ),
          test_file
        )
      )

      # Verify same content produces same hash
      hash_result2 <- .hash_file(test_file)
      expect_identical(hash_result, hash_result2)

      # Verify different content produces different hash
      writeLines("different content", test_file)
      hash_result3 <- .hash_file(test_file)
      expect_false(identical(hash_result, hash_result3))

      # Clean up
      unlink(test_file)
    }
  )
})

test_that(".hash_file works with multiple files", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Create multiple test files
      temp_dir <- file.path(tempdir(), "hash_test_multi")
      dir.create(temp_dir, showWarnings = FALSE)

      file1 <- file.path(temp_dir, "file1.txt")
      file2 <- file.path(temp_dir, "file2.txt")
      file3 <- file.path(temp_dir, "file3.txt")

      writeLines("content A", file1)
      writeLines("content B", file2)
      writeLines("content A", file3) # Same as file1

      # Hash all files
      hash_result <- .hash_file(c(file1, file2, file3))

      # Verify results
      expect_true(is.character(hash_result))
      expect_identical(length(hash_result), 3L)
      expected_multi <- vapply(
        c(file1, file2, file3),
        function(p) {
          paste0(
            "blake3:",
            digest::digest(file = p, algo = "blake3", serialize = FALSE)
          )
        },
        character(1)
      )
      expect_identical(hash_result, expected_multi)

      # file1 and file3 should have same hash (same content) - use unname() to ignore path names
      expect_identical(unname(hash_result[1]), unname(hash_result[3]))

      # file2 should have different hash
      expect_false(identical(unname(hash_result[1]), unname(hash_result[2])))

      # Clean up
      unlink(temp_dir, recursive = TRUE)
    }
  )
})

test_that(".hash_file works with different file types", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      temp_dir <- file.path(tempdir(), "hash_test_types")
      dir.create(temp_dir, showWarnings = FALSE)

      # Empty file
      empty_file <- file.path(temp_dir, "empty.txt")
      file.create(empty_file)
      hash_empty <- .hash_file(empty_file)
      expect_true(is.character(hash_empty))
      expect_identical(length(hash_empty), 1L)

      # Binary-like content
      binary_file <- file.path(temp_dir, "binary.dat")
      writeBin(as.raw(1:100), binary_file)
      hash_binary <- .hash_file(binary_file)
      expect_true(is.character(hash_binary))
      expect_identical(length(hash_binary), 1L)

      # Large text file
      large_file <- file.path(temp_dir, "large.txt")
      writeLines(rep("line of text", 1000), large_file)
      hash_large <- .hash_file(large_file)
      expect_true(is.character(hash_large))
      expect_identical(length(hash_large), 1L)

      # All should have different hashes
      expect_false(identical(unname(hash_empty), unname(hash_binary)))
      expect_false(identical(unname(hash_empty), unname(hash_large)))
      expect_false(identical(unname(hash_binary), unname(hash_large)))

      # Clean up
      unlink(temp_dir, recursive = TRUE)
    }
  )
})

test_that(".hash_dir works with nested directories", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Use test helper to create nested structure
      path_dir <- .test_content_setup_dir(dir_sub_lvl = 2)

      # Hash the directory
      hash_tbl <- .hash_dir(path_dir)

      # Verify structure
      expect_true(is.data.frame(hash_tbl))
      expect_identical(nrow(hash_tbl), 4L)
      expect_true(all(c("fn", "version", "hash") %in% names(hash_tbl)))

      # Verify paths are relative
      expect_true(all(!grepl("^/", hash_tbl$fn)))
      expect_true(all(!grepl(path_dir, hash_tbl$fn, fixed = TRUE)))

      # Verify files from different levels are included
      expect_true(any(grepl("/", hash_tbl$fn))) # Has nested files
      expect_true(any(!grepl("/", hash_tbl$fn))) # Has top-level files

      # Clean up
      unlink(path_dir, recursive = TRUE)
    }
  )
})

test_that(".hash_dir works with dir_exc parameter", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Create directory with subdirs
      path_dir <- file.path(tempdir(), "hash_test_exc")
      dir.create(path_dir, showWarnings = FALSE)
      dir.create(file.path(path_dir, "keep"))
      dir.create(file.path(path_dir, "exclude"))

      writeLines("keep me", file.path(path_dir, "keep", "file1.txt"))
      writeLines("exclude me", file.path(path_dir, "exclude", "file2.txt"))
      writeLines("top level", file.path(path_dir, "file3.txt"))

      # Hash without exclusion
      hash_tbl_all <- .hash_dir(path_dir)
      expect_identical(nrow(hash_tbl_all), 3L)

      # Hash with exclusion
      hash_tbl_exc <- .hash_dir(path_dir, dir_exc = "exclude")
      expect_identical(nrow(hash_tbl_exc), 2L)
      expect_false(any(grepl("exclude", hash_tbl_exc$fn)))
      expect_true(any(grepl("keep", hash_tbl_exc$fn)))

      # Clean up
      unlink(path_dir, recursive = TRUE)
    }
  )
})

test_that(".hash_dir includes hidden files", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Create directory with hidden file
      path_dir <- file.path(tempdir(), "hash_test_hidden")
      dir.create(path_dir, showWarnings = FALSE)

      writeLines("visible", file.path(path_dir, "visible.txt"))
      writeLines("hidden", file.path(path_dir, ".hidden.txt"))

      # Hash the directory
      hash_tbl <- .hash_dir(path_dir)

      # Verify hidden file is included
      expect_identical(nrow(hash_tbl), 2L)
      expect_true(any(grepl("^\\.hidden", hash_tbl$fn)))

      # Clean up
      unlink(path_dir, recursive = TRUE)
    }
  )
})

test_that(".hash_dir sets correct version", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Set specific version
      projr_version_set("1.2.3")

      # Create test directory
      path_dir <- file.path(tempdir(), "hash_test_version")
      dir.create(path_dir, showWarnings = FALSE)
      writeLines("test", file.path(path_dir, "file.txt"))

      # Hash with default version (current)
      hash_tbl_default <- .hash_dir(path_dir)
      expect_identical(unique(hash_tbl_default$version), "v1.2.3")

      # Hash with custom version
      hash_tbl_custom <- .hash_dir(path_dir, version = "2.0.0")
      expect_identical(unique(hash_tbl_custom$version), "v2.0.0")

      # Clean up
      unlink(path_dir, recursive = TRUE)
    }
  )
})

test_that(".change_get_hash detects added files", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  # Create hash tables
  hash_pre <- data.frame(
    fn = character(0),
    version = character(0),
    hash = character(0),
    stringsAsFactors = FALSE
  )

  hash_post <- data.frame(
    fn = c("file1.txt", "file2.txt"),
    version = c("v1.0.0", "v1.0.0"),
    hash = c("hash1", "hash2"),
    stringsAsFactors = FALSE
  )

  # Compare
  result <- .change_get_hash(hash_pre, hash_post)

  expect_identical(
    result,
    list(
      fn_dest_extra = character(0),
      fn_same = character(0),
      fn_diff = character(0),
      fn_source_extra = c("file1.txt", "file2.txt")
    )
  )
})

test_that(".change_get_hash detects removed files", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  # Create hash tables
  hash_pre <- data.frame(
    fn = c("file1.txt", "file2.txt"),
    version = c("v1.0.0", "v1.0.0"),
    hash = c("hash1", "hash2"),
    stringsAsFactors = FALSE
  )

  hash_post <- data.frame(
    fn = character(0),
    version = character(0),
    hash = character(0),
    stringsAsFactors = FALSE
  )

  # Compare
  result <- .change_get_hash(hash_pre, hash_post)

  expect_identical(
    result,
    list(
      fn_dest_extra = c("file1.txt", "file2.txt"),
      fn_same = character(0),
      fn_diff = character(0),
      fn_source_extra = character(0)
    )
  )
})

test_that(".change_get_hash detects unchanged files", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  # Create identical hash tables
  hash_pre <- data.frame(
    fn = c("file1.txt", "file2.txt"),
    version = c("v1.0.0", "v1.0.0"),
    hash = c("hash1", "hash2"),
    stringsAsFactors = FALSE
  )

  hash_post <- data.frame(
    fn = c("file1.txt", "file2.txt"),
    version = c("v1.0.0", "v1.0.0"),
    hash = c("hash1", "hash2"),
    stringsAsFactors = FALSE
  )

  # Compare
  result <- .change_get_hash(hash_pre, hash_post)

  expect_identical(
    result,
    list(
      fn_dest_extra = character(0),
      fn_same = c("file1.txt", "file2.txt"),
      fn_diff = character(0),
      fn_source_extra = character(0)
    )
  )
})

test_that(".change_get_hash detects modified files", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  # Create hash tables with same files but different hashes
  hash_pre <- data.frame(
    fn = c("file1.txt", "file2.txt"),
    version = c("v1.0.0", "v1.0.0"),
    hash = c("hash1", "hash2"),
    stringsAsFactors = FALSE
  )

  hash_post <- data.frame(
    fn = c("file1.txt", "file2.txt"),
    version = c("v1.0.0", "v1.0.0"),
    hash = c("hash1_modified", "hash2_modified"),
    stringsAsFactors = FALSE
  )

  # Compare
  result <- .change_get_hash(hash_pre, hash_post)

  expect_identical(
    result,
    list(
      fn_dest_extra = character(0),
      fn_same = character(0),
      fn_diff = c("file1.txt", "file2.txt"),
      fn_source_extra = character(0)
    )
  )
})

test_that(".change_get_hash handles mixed changes", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  # Create hash tables with various changes
  hash_pre <- data.frame(
    fn = c("unchanged.txt", "modified.txt", "removed.txt"),
    version = c("v1.0.0", "v1.0.0", "v1.0.0"),
    hash = c("hash_u", "hash_m_old", "hash_r"),
    stringsAsFactors = FALSE
  )

  hash_post <- data.frame(
    fn = c("unchanged.txt", "modified.txt", "added.txt"),
    version = c("v1.0.0", "v1.0.0", "v1.0.0"),
    hash = c("hash_u", "hash_m_new", "hash_a"),
    stringsAsFactors = FALSE
  )

  # Compare
  result <- .change_get_hash(hash_pre, hash_post)

  expect_identical(
    result,
    list(
      fn_dest_extra = "removed.txt",
      fn_same = "unchanged.txt",
      fn_diff = "modified.txt",
      fn_source_extra = "added.txt"
    )
  )
})

test_that(".change_get_dir compares two directories", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Create two directories with different content
      dir_pre <- file.path(tempdir(), "hash_test_dir_pre")
      dir_post <- file.path(tempdir(), "hash_test_dir_post")

      dir.create(dir_pre, showWarnings = FALSE)
      dir.create(dir_post, showWarnings = FALSE)

      # Pre directory: file1, file2
      writeLines("content1", file.path(dir_pre, "file1.txt"))
      writeLines("content2_old", file.path(dir_pre, "file2.txt"))

      # Post directory: file1 (unchanged), file2 (modified), file3 (added)
      writeLines("content1", file.path(dir_post, "file1.txt"))
      writeLines("content2_new", file.path(dir_post, "file2.txt"))
      writeLines("content3", file.path(dir_post, "file3.txt"))

      # Compare
      result <- .change_get_dir(dir_pre, dir_post)

      # Verify structure
      expect_identical(length(result), 4L)
      expect_true(all(
        c("fn_dest_extra", "fn_same", "fn_diff", "fn_source_extra") %in%
          names(result)
      ))

      # Verify results
      expect_identical(length(result$fn_same), 1L)
      expect_identical(result$fn_same, "file1.txt")

      expect_identical(length(result$fn_diff), 1L)
      expect_identical(result$fn_diff, "file2.txt")

      expect_identical(length(result$fn_source_extra), 1L)
      expect_identical(result$fn_source_extra, "file3.txt")

      expect_identical(length(result$fn_dest_extra), 0L)

      # Clean up
      unlink(dir_pre, recursive = TRUE)
      unlink(dir_post, recursive = TRUE)
    }
  )
})

test_that(".zero_tbl_get_hash returns correct structure", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  expect_identical(
    .zero_tbl_get_hash(),
    data.frame(
      fn = character(0),
      version = character(0),
      hash = character(0)
    )
  )
})

test_that("both engines hash named, binary and Unicode paths exactly as earlier builds did", {
  skip_if(.is_test_select())
  withr::local_dir(testthat::test_path("project_structure"))
  root <- withr::local_tempdir()
  files <- file.path(
    root,
    c("empty", "abc", paste0(intToUtf8(233), " large.bin"))
  )
  file.create(files[1])
  writeBin(charToRaw("abc"), files[2])
  writeBin(rep(as.raw(0:255), 8193), files[3])
  paths <- stats::setNames(
    files[c(3, 1, 2, 3)],
    c("large", "empty", "text", "repeat")
  )
  for (algorithm in c("blake3", "sha256", "md5")) {
    raw_expected <- vapply(
      paths,
      digest::digest,
      character(1),
      algo = algorithm,
      serialize = FALSE,
      file = TRUE
    )
    prefixed_expected <- stats::setNames(
      paste0(algorithm, ":", raw_expected),
      names(paths)
    )
    if (algorithm == "md5") {
      expect_identical(
        unname(raw_expected[2:3]),
        c(
          "d41d8cd98f00b204e9800998ecf8427e",
          "900150983cd24fb0d6963f7d28e17f72"
        )
      )
    } else if (algorithm == "sha256") {
      expect_identical(
        unname(raw_expected[2:3]),
        c(
          "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855",
          "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
        )
      )
    } else if (algorithm == "blake3") {
      expect_identical(
        unname(raw_expected[2:3]),
        c(
          "af1349b9f5f9a1a6a0404dea36dcc9499bcb25c9adc112b7cc9a93cae41f3262",
          "6437b3ac38465133ffb63b75273a8db548c558465d79db03fd359c6cd5bd9d85"
        )
      )
    }
    for (engine in c("cpp", "legacy")) {
      expect_identical(
        .hash_file(paths, engine, algorithm = algorithm),
        prefixed_expected
      )
      expect_identical(
        .hash_file(paths, engine, algorithm = algorithm, prefix = FALSE),
        raw_expected
      )
      expect_identical(
        names(.hash_file(files, engine, algorithm = algorithm)),
        files
      )
      expect_identical(
        .hash_file(character(), engine, algorithm = algorithm),
        stats::setNames(character(), character())
      )
      expect_identical(
        .hash_file(NULL, engine, algorithm = algorithm),
        character()
      )
    }
  }
  expect_error(
    .hash_file(c(files, paste0(files[2], ".missing")), "cpp"),
    "Could not hash file:.*[.]missing"
  )
})

test_that("hashing settings apply across profiles and share directory histories", {
  skip_if(.is_test_select())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  usethis::with_project(
    project,
    {
      withr::local_envvar(c(PROJR_PROFILE = "sample"))
      expect_identical(
        .yml_settings_hashing(),
        list(approach = "cpp", cores = 1L, algorithm = "blake3")
      )
      root <- .yml_get("default")
      root$settings <- list(
        hashing = list(approach = "legacy", cores = 2L, algorithm = "sha256")
      )
      .yml_set(root)
      expect_identical(.yml_settings_hash_engine(), "legacy")
      expect_identical(.yml_settings_hash_algorithm(), "sha256")
      .yml_set(
        list(settings = list(hashing = list(approach = "cpp"))),
        "sample"
      )
      expect_identical(
        .yml_settings_hashing(),
        list(approach = "cpp", cores = 2L, algorithm = "sha256")
      )
      raw_data <- projr_path_get_dir("raw-data")
      fs::dir_create(raw_data)
      writeLines("same content", file.path(raw_data, "engine-test.txt"))
      first <- .manifest_hash_label("raw-data", TRUE, "1.0")
      expect_true(startsWith(first$hash, "sha256:"))
      .manifest_store_write(first)

      # A local profile using the earlier spelling still overrides the named profile.
      .yml_set(
        list(
          settings = list(`hash-engine` = "legacy", hashing = list(cores = 1L))
        ),
        "local"
      )
      expect_identical(
        .yml_settings_hashing(),
        list(approach = "legacy", cores = 1L, algorithm = "sha256")
      )
      second <- .manifest_hash_label("raw-data", TRUE, "1.1")
      .manifest_store_write(second)
      index <- .manifest_store_index(
        .path_get(".projr", "manifests"),
        "raw-data"
      )
      expect_identical(index$directory_version, c("v1.0", "v1.0"))
      expect_length(unique(index$snapshot), 1L)
      expect_identical(first$hash, second$hash)

      .yml_set(
        list(settings = list(hashing = list(algorithm = "md5"))),
        "local"
      )
      expect_error(projr_yml_check(), "settings[.]hashing[.]algorithm")
      .yml_set(
        list(settings = list(hashing = list(approach = "unknown"))),
        "local"
      )
      expect_error(projr_yml_check(), "settings[.]hashing[.]approach")
      for (invalid in list(0, -1, 1.5, Inf, TRUE, "2", c(1, 2))) {
        .yml_set(
          list(settings = list(hashing = list(cores = invalid))),
          "local"
        )
        expect_error(projr_yml_check(), "settings[.]hashing[.]cores")
      }
      .yml_set(list(settings = list(hashing = "cpp")), "local")
      expect_error(
        projr_yml_check(),
        "settings[.]hashing must be a YAML mapping"
      )
      .yml_set(list(settings = "legacy"), "local")
      expect_error(projr_yml_check(), "settings must be a YAML mapping")
    },
    force = TRUE
  )
})

test_that("directory hashing keeps hidden files, nested paths and file order", {
  skip_if(.is_test_select())
  withr::local_dir(testthat::test_path("project_structure"))
  root <- withr::local_tempdir()
  fs::dir_create(file.path(root, c("projr", "sub/projr", "sub/excluded")))
  files <- c(
    ".hidden",
    "sub/projr/keep",
    "a",
    "sub/.hidden",
    "sub/\u00e9.txt",
    "projr/drop",
    "sub/excluded/drop"
  )
  fs::file_create(file.path(root, files))
  all_files <- list.files(root, recursive = TRUE, all.files = TRUE)
  filtered <- all_files[!grepl("^(projr|sub/excluded)/", all_files)]
  expect_identical(
    .hash_dir(root, "1.2.3", c("projr", "sub/excluded"))$fn,
    filtered
  )
  expect_identical(.hash_dir(root, "1.2.3")$fn, all_files)
  expect_identical(.hash_dir(root, "1.2.3", ".*"), .zero_tbl_get_hash())
  expect_error(.hash_dir(file.path(root, "absent"), "1.2.3"), "must exist")
})

test_that("directory hashing follows readable links and skips broken ones", {
  skip_if(.is_test_select())
  withr::local_dir(testthat::test_path("project_structure"))
  skip_on_os("windows")
  root <- withr::local_tempdir()
  fs::dir_create(file.path(root, "nested"))
  writeLines("payload", file.path(root, "nested/file"))
  file.symlink("nested", file.path(root, "linked-directory"))
  file.symlink("nested/file", file.path(root, "linked-file"))
  file.symlink("absent", file.path(root, "dangling"))
  expected <- c("linked-directory/file", "linked-file", "nested/file")
  expect_identical(.hash_dir(root, "2.0.0")$fn, expected)
  expect_identical(.hash_dir(root, "2.0.0", "nested")$fn, expected[1:2])
  expect_error(.hash_dir_files(root, allow_links = FALSE), "symbolic links")
})

test_that("directory scans keep native filenames with invalid UTF-8 bytes", {
  skip_if(.is_test_select())
  skip_on_os("windows")
  skip_if_not(l10n_info()$`UTF-8`)
  root <- withr::local_tempdir()
  filename <- rawToChar(as.raw(c(255L, 255L, 252L)))
  path <- paste(root, filename, sep = "/")
  skip_if_not(file.create(path))
  expect_warning(expect_identical(.hash_dir_files(root), filename), NA)
  expect_identical(
    .hash_dir(
      root,
      "1.0.0",
      engine = "cpp",
      cores = 1L,
      algorithm = "blake3"
    )$fn,
    filename
  )
})

test_that("directory scans preserve the order of collation ties", {
  skip_if(.is_test_select())
  suppressWarnings(withr::local_locale(c(LC_COLLATE = "C.UTF-8")))
  root <- withr::local_tempdir()
  filenames <- c("\u00e9", "e\u0301", "a", "A", "\u00c1", "A\u0301")
  skip_if_not(all(file.create(file.path(root, filenames))))
  expected <- sort(list.files(root))
  skip_if_not(length(expected) == length(filenames))
  skip_if_not(is.unsorted(expected, strictly = TRUE))
  expect_identical(.hash_dir_files(root), expected)
})

test_that("parallel file hashing matches serial hashes and recovers from worker errors", {
  skip_if(.is_test_select())
  root <- withr::local_tempdir()
  withr::local_dir(root)
  paths <- c(
    short = "a",
    unicode = paste0(intToUtf8(233), ".bin"),
    repeat_a = "a"
  )
  writeLines("small", paths[1])
  writeBin(rep(as.raw(0:255), 1000), paths[2])
  for (engine in c("cpp", "legacy")) {
    serial <- .hash_file(paths, engine, 1L, algorithm = "blake3")
    expect_identical(
      .hash_file(paths, engine, 2L, algorithm = "blake3"),
      serial
    )
    expect_error(
      .hash_file(c(paths, "missing-file"), engine, 2L, algorithm = "blake3"),
      "missing-file"
    )
    expect_identical(
      .hash_file(paths[2:1], engine, 4L, algorithm = "blake3"),
      serial[2:1]
    )
    expect_identical(
      .hash_file(character(), engine, 2L, algorithm = "blake3"),
      setNames(character(), character())
    )
  }
})

test_that("hash workers are limited to the number of files", {
  skip_if(.is_test_select())
  testthat::local_mocked_bindings(
    .hash_file_batch = function(fn, ...) {
      rep(as.character(Sys.getpid()), length(fn))
    }
  )
  pids <- .hash_file(c("a", "b"), "legacy", 4L, algorithm = "blake3")
  expect_length(unique(pids), 2L)
  expect_false(paste0("blake3:", Sys.getpid()) %in% pids)
  expect_identical(
    unname(.hash_file("a", "legacy", 4L, algorithm = "blake3")),
    paste0("blake3:", Sys.getpid())
  )
})

test_that("hashing confines file and directory links to the selected directory", {
  skip_if(.is_test_select())
  skip_on_os("windows")
  root <- withr::local_tempdir()
  other <- withr::local_tempdir()
  fs::link_create(other, file.path(root, "external"))
  expect_error(.hash_dir_files(root), "leaves the selected directory")
  expect_identical(.hash_dir_files(root, "external"), character())
  fs::link_delete(file.path(root, "external"))
  fs::link_create(root, file.path(root, "self"))
  expect_error(.hash_dir_files(root), "cycle")
})


test_that("hash format detection and validation support prefixed and legacy bare MD5 hashes", {
  skip_if(.is_test_select())
  root <- withr::local_tempdir()
  f1 <- file.path(root, "a.txt")
  f2 <- file.path(root, "b.txt")
  writeLines("alpha", f1)
  writeLines("beta", f2)

  paths <- c("a.txt" = f1, "b.txt" = f2)
  b3 <- .hash_file(paths, "cpp", 1L, algorithm = "blake3")
  s256 <- .hash_file(paths, "cpp", 1L, algorithm = "sha256")
  m_pref <- .hash_file(paths, "cpp", 1L, algorithm = "md5")
  m_bare <- .hash_file(paths, "cpp", 1L, algorithm = "md5", prefix = FALSE)

  expect_true(all(.hash_is_valid(c(b3, s256, m_pref, m_bare))))
  expect_false(.hash_is_valid("not-a-hash"))
  expect_false(.hash_is_valid("sha1:0123456789abcdef0123456789abcdef01234567"))

  expect_identical(
    .hash_spec_detect(b3),
    list(algorithm = "blake3", prefix = TRUE)
  )
  expect_identical(
    .hash_spec_detect(s256),
    list(algorithm = "sha256", prefix = TRUE)
  )
  expect_identical(
    .hash_spec_detect(m_pref),
    list(algorithm = "md5", prefix = TRUE)
  )
  expect_identical(
    .hash_spec_detect(m_bare),
    list(algorithm = "md5", prefix = FALSE)
  )

  hashing <- list(approach = "cpp", cores = 1L, algorithm = "blake3")
  expect_identical(.restore_build_hashes(root, hashing, expected = b3), b3)
  expect_identical(.restore_build_hashes(root, hashing, expected = s256), s256)
  expect_identical(
    .restore_build_hashes(root, hashing, expected = m_pref),
    m_pref
  )
  expect_identical(
    .restore_build_hashes(root, hashing, expected = m_bare),
    m_bare
  )

  mixed <- c(
    "a.txt" = unname(m_bare[["a.txt"]]),
    "b.txt" = unname(s256[["b.txt"]])
  )
  expect_true(isTRUE(.hash_spec_detect(mixed)$mixed))
  expect_identical(
    .restore_build_hashes(root, hashing, expected = mixed),
    mixed
  )
})

test_that("builds record prefixed blake3 by default and sha256 when configured, and restore both", {
  skip_if(.is_test_select())
  for (algo in c("blake3", "sha256")) {
    project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
    archive <- withr::local_tempdir()
    usethis::with_project(project, quiet = TRUE, force = TRUE, {
      config <- .yml_get("default")
      if (algo != "blake3") {
        config$settings <- list(hashing = list(algorithm = algo))
      }
      config$remotes <- list(
        local = list(
          archive = list(
            path = archive,
            content = c("raw-data", "output"),
            structure = "archive"
          )
        )
      )
      config$build$dest <- "local:archive"
      config$build$scripts <- character()
      .yml_set(config)
      projr_version_set("0.1.0")
      input <- projr_path_get("raw-data", "input.txt")
      writeLines(paste("payload", algo), input)
      projr_build_patch(msg = paste("build", algo), project = project)

      rows <- .manifest_read_project(label = "raw-data", version = "v0.1.1")
      expected <- paste0(
        algo,
        ":",
        digest::digest(file = input, algo = algo, serialize = FALSE)
      )
      expect_identical(rows$hash, expected)

      unlink(input)
      expect_true(projr_restore("raw-data", destination = "local:archive"))
      expect_identical(readLines(input), paste("payload", algo))
    })
  }
})

test_that("projr_source accepts legacy bare MD5 fetch records without false conflicts", {
  skip_if(.is_test_select())
  base <- withr::local_tempdir()
  archive <- file.path(base, "archive")
  dir_v1 <- file.path(archive, "raw-data", "v0.1.0")
  dir_v2 <- file.path(archive, "raw-data", "v0.2.0")
  fs::dir_create(c(dir_v1, dir_v2))
  writeLines("old", file.path(dir_v1, "x.txt"))
  writeLines("new", file.path(dir_v2, "x.txt"))

  # Legacy bare MD5 archive manifest for v0.1.0, upgraded blake3 manifest for v0.2.0
  rows_v1 <- data.frame(
    label = "raw-data",
    fn = "x.txt",
    version = "v0.1.0",
    hash = unname(tools::md5sum(file.path(dir_v1, "x.txt")))
  )
  rows_v2 <- data.frame(
    label = "raw-data",
    fn = "x.txt",
    version = "v0.2.0",
    hash = unname(.hash_file(file.path(dir_v2, "x.txt"), "cpp", 1L, "blake3"))
  )
  .manifest_store_write(
    rbind(rows_v1, rows_v2),
    file.path(archive, "manifests"),
    NULL
  )
  writeLines("0.2.0", file.path(archive, "VERSION"))

  project <- file.path(base, "consumer")
  fs::dir_create(project)
  yaml::write_yaml(
    list(
      directories = list(
        `raw-data` = list(path = "inputs"),
        output = list(path = "_output"),
        cache = list(path = "_tmp")
      ),
      remotes = list(
        local = list(
          upstream = list(
            path = archive,
            content = "raw-data",
            structure = "archive"
          )
        )
      ),
      build = list(source = "local:upstream")
    ),
    file.path(project, "_projr.yml")
  )

  withr::local_dir(project)
  expect_true(projr_source(version = "0.1.0"))
  expect_identical(readLines("inputs/x.txt"), "old")
  # Record has bare MD5 from v0.1.0; upgrading to blake3 v0.2.0 must not conflict
  expect_true(grepl(
    "^[0-9a-f]{32}$",
    .source_record_read("raw-data")$files[["x.txt"]]
  ))
  expect_true(projr_source(version = "0.2.0"))
  expect_identical(readLines("inputs/x.txt"), "new")
  expect_true(startsWith(
    .source_record_read("raw-data")$files[["x.txt"]],
    "blake3:"
  ))
})
