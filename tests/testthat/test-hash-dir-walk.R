.test_dir_walk_r <- function(root, dir_exc = NULL, allow_links = TRUE) {
  testthat::local_mocked_bindings(
    dir_walk_cpp = function(...) {
      list(files = character(), dirs = character(), fallback = TRUE)
    }
  )
  .hash_dir_files(root, dir_exc, allow_links)
}

.test_dir_walk_tree <- function() {
  root <- withr::local_tempdir(.local_envir = parent.frame())
  filenames <- c(
    "a.txt",
    ".hidden",
    "b/c.txt",
    "b/.dot/d.txt",
    "b/e/f/g.txt",
    "axb/h.txt",
    "a.b/i.txt",
    "x+y/j.txt",
    "sub/excluded/k.txt",
    "sub/excluded.txt",
    "sub/kept/l.txt",
    "projr/m.txt",
    paste0("caf", intToUtf8(233), "/", intToUtf8(c(26085, 26412)), ".txt")
  )
  for (filename in filenames) {
    fs::dir_create(dirname(file.path(root, filename)))
    writeLines("x", file.path(root, filename))
  }
  fs::dir_create(file.path(root, c("empty", "b/empty")))
  root
}

test_that("the C++ directory walker matches the R walker", {
  skip_if_not(.Platform$OS.type != "windows" || l10n_info()$`UTF-8`)
  root <- .test_dir_walk_tree()
  listing <- dir_walk_cpp(root, character(), l10n_info()$`UTF-8`)
  expect_false(listing$fallback)
  expect_true(all(c("empty", "b/empty", "b/.dot") %in% listing$dirs))
  expect_true(".hidden" %in% listing$files)
  exclusions <- list(
    NULL,
    "b",
    c("projr", "sub/excluded"),
    "sub/excluded/",
    "^sub/kept",
    "a.b",
    "a.txt",
    "x+y",
    "x\\+y",
    "b/e/.*",
    ".*\\.txt",
    "[ab]",
    paste0("caf", intToUtf8(233)),
    "absent"
  )
  for (dir_exc in exclusions) {
    expected <- .test_dir_walk_r(root, dir_exc)
    expect_identical(.hash_dir_files(root, dir_exc), expected)
  }
  expect_identical(
    .hash_dir_files(root, "a.b"),
    setdiff(.hash_dir_files(root), c("a.b/i.txt", "axb/h.txt"))
  )
  expect_identical(.hash_dir_files(root, ".*"), character())
  empty <- withr::local_tempdir()
  expect_identical(.hash_dir_files(empty), .test_dir_walk_r(empty))
  expect_identical(.hash_dir_files(empty), character())
})

test_that("the C++ directory walker prunes only literal exclusions", {
  skip_if_not(.Platform$OS.type != "windows" || l10n_info()$`UTF-8`)
  root <- .test_dir_walk_tree()
  pruned <- dir_walk_cpp(root, c("b", "sub/excluded"), TRUE)
  expect_false(pruned$fallback)
  expect_false(any(startsWith(pruned$files, "b/")))
  expect_false("b" %in% pruned$dirs)
  expect_true("sub/excluded.txt" %in% pruned$files)
  # A regex exclusion is applied in R to the full listing.
  calls <- list()
  testthat::local_mocked_bindings(
    dir_walk_cpp = function(root, prune, utf8_locale) {
      calls[[length(calls) + 1L]] <<- prune
      list(files = "a", dirs = character(), fallback = FALSE)
    }
  )
  .hash_dir_files(root, c("b", "x\\+y"))
  .hash_dir_files(root, c("^b/", "a.b"))
  expect_identical(calls, list(character(), c("b", "a.b")))
})

test_that("links and special files send the C++ walker to the R walker", {
  skip_on_os("windows")
  root <- withr::local_tempdir()
  fs::dir_create(file.path(root, "nested"))
  writeLines("payload", file.path(root, "nested/file"))
  file.symlink("nested", file.path(root, "linked-directory"))
  file.symlink("nested/file", file.path(root, "linked-file"))
  file.symlink("absent", file.path(root, "dangling"))
  expect_true(dir_walk_cpp(root, character(), TRUE)$fallback)
  expect_false(
    dir_walk_cpp(
      root,
      c("linked-directory", "linked-file", "dangling"),
      TRUE
    )$fallback
  )
  for (dir_exc in list(NULL, "nested", "linked-file", "link.*")) {
    expect_identical(
      .hash_dir_files(root, dir_exc),
      .test_dir_walk_r(root, dir_exc)
    )
  }
  expect_identical(
    .hash_dir_files(root),
    c("linked-directory/file", "linked-file", "nested/file")
  )
  expect_error(.hash_dir_files(root, allow_links = FALSE), "symbolic links")

  backslash <- withr::local_tempdir()
  skip_if_not(file.create(file.path(backslash, "a\\b")))
  expect_true(dir_walk_cpp(backslash, character(), TRUE)$fallback)
  expect_error(.hash_dir_files(backslash), "literal backslash")
  expect_identical(.hash_dir_files(backslash, "a.b"), character())
  dir.create(file.path(backslash, "ignored"))
  file.create(file.path(backslash, "ignored/c\\d"))
  expect_identical(
    .test_dir_walk_r(backslash, c("a.b", "ignored")),
    character()
  )
})

test_that("the C++ directory walker reports a FIFO for the R walker", {
  skip_on_os("windows")
  skip_if(Sys.which("mkfifo") == "")
  root <- withr::local_tempdir()
  writeLines("x", file.path(root, "file"))
  skip_if_not(system2("mkfifo", file.path(root, "pipe")) == 0L)
  expect_true(dir_walk_cpp(root, character(), TRUE)$fallback)
  expect_error(.hash_dir_files(root), "Special file")
  expect_identical(.hash_dir_files(root, "pipe"), "file")
})
