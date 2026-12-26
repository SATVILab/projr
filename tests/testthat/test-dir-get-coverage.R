# Tests for improving coverage of R/dir-get.R
# These tests cover functions that were previously untested or under-tested

# ==============================================================================
# Core directory getting functions
# ==============================================================================

test_that(".dir_get works for other labels", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Test various labels with staged=TRUE
      path_output_staged <- .dir_get("output", staged = TRUE)
      expect_true(grepl("projr", path_output_staged))

      # Test with staged=FALSE
      path_output_final <- .dir_get("output", staged = FALSE)
      expect_true(is.character(path_output_final))
      expect_false(identical(path_output_staged, path_output_final))

      # Test with subdirectories
      path_with_sub <- .dir_get("cache", "subdir1", "subdir2", staged = TRUE)
      expect_true(grepl("subdir1", path_with_sub))
      expect_true(grepl("subdir2", path_with_sub))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that(".dir_get_tmp_random generates unique paths", {
  skip_if(.is_test_cran())

  # Generate multiple paths
  path1 <- .dir_get_tmp_random()
  path2 <- .dir_get_tmp_random()

  expect_true(is.character(path1))
  expect_true(is.character(path2))
  expect_false(identical(path1, path2))

  # Should be in tempdir
  expect_true(grepl(tempdir(), path1, fixed = TRUE))
  expect_true(grepl("projr", path1))

  # Test with arguments
  path_with_args <- .dir_get_tmp_random("subdir", "file.txt")
  expect_true(grepl("subdir", path_with_args))
  expect_true(grepl("file.txt", path_with_args))
})

# ==============================================================================
# Label handling functions
# ==============================================================================

test_that(".dir_get_label routes to staged and final correctly", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Staged should go to staging dir
      path_staged <- .dir_get_label("output", staged = TRUE)
      expect_true(grepl("projr", path_staged))

      # Final should go to direct path
      path_final <- .dir_get_label("output", staged = FALSE)
      expect_false(grepl("projr", path_final))

      # They should be different
      expect_false(identical(path_staged, path_final))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that(".dir_get_label_check_not_root allows special labels", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      # code and project labels should be allowed as root
      expect_identical(.dir_get_label_check_not_root(".", "code"), ".")
      expect_identical(.dir_get_label_check_not_root(".", "project"), ".")

      # Non-root paths should pass through
      expect_identical(
        .dir_get_label_check_not_root("subdir", "output"),
        "subdir"
      )
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that(".dir_get_label_check_not_root errors for root with non-special labels", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      # Get absolute path of project root
      path_proj <- fs::path_abs(.path_get()) |> as.character()

      # Should error for non-special labels when path equals project root
      expect_error(
        .dir_get_label_check_not_root(path_proj, "output"),
        "root directory of the project"
      )
      expect_error(
        .dir_get_label_check_not_root(path_proj, "cache"),
        "root directory of the project"
      )
      expect_error(
        .dir_get_label_check_not_root(path_proj, "raw-data"),
        "root directory of the project"
      )
      expect_error(
        .dir_get_label_check_not_root(".", "docs"),
        "root directory of the project"
      )
      expect_error(
        .dir_get_label_check_not_root(path_proj, "docs"),
        "root directory of the project"
      )
    },
    force = TRUE,
    quiet = TRUE
  )
})

# ==============================================================================
# Staged/final directory functions
# ==============================================================================

test_that(".dir_label_is_staged identifies staged labels", {
  skip_if(.is_test_cran())

  # Labels that should use staged paths
  expect_true(.dir_label_is_staged("output"))
  expect_true(.dir_label_is_staged("docs"))
  expect_true(.dir_label_is_staged("data"))

  # Labels that should use final paths
  expect_false(.dir_label_is_staged("raw-data"))
  expect_false(.dir_label_is_staged("cache"))
  expect_false(.dir_label_is_staged("project"))
  expect_false(.dir_label_is_staged("code"))
})

test_that(".dir_get_label_staged works correctly", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # For labels that should be staged
      path_output <- .dir_get_label_staged("output")
      expect_true(grepl("projr", path_output))
      expect_true(grepl("v0.0.0-1", path_output))

      # For labels that should fall back to final
      path_cache <- .dir_get_label_staged("cache")
      expect_true(is.character(path_cache))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that(".dir_get_label_staged_path constructs correct paths", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Should include staging path
      path_output <- .dir_get_label_staged_path("output")
      expect_true(grepl("projr", path_output))
      expect_true(grepl("output", path_output))

      # Docs always stages under the label name regardless of configured path
      path_docs <- .dir_get_label_staged_path("docs")
      expect_true(grepl("projr", path_docs))
      expect_identical(basename(path_docs), "docs")
      projr_yml_dir_path_set("docs", "published/default")
      expect_identical(basename(.dir_get_label_staged_path("docs")), "docs")
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("Bookdown stages its output without changing the configured docs path", {
  withr::local_dir(withr::local_tempdir())
  writeLines("directories: {docs: {path: published}}", "_projr.yml")
  writeLines("book_filename: test", "_bookdown.yml")
  original <- .config_file_bytes("_bookdown.yml")
  engines <- list(bookdown = NULL)
  restore <- .build_engines_backup_project(engines)
  .build_engines_override_project(engines, restore)
  expect_identical(.yml_bd_get_output_dir(), .dir_get_label_staged_path("docs"))
  expect_identical(.yml_get(NULL)$directories$docs$path, "published")
  restore()
  expect_identical(.config_file_bytes("_bookdown.yml"), original)
})

# ==============================================================================
# Markdown directory functions
# ==============================================================================

test_that(".path_get_cache_auto_dir works correctly", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Without create, should return path (but parent may be created by .init)
      path_no_create <- .path_get_cache_auto_dir(create = FALSE, profile = NULL)
      expect_true(is.character(path_no_create))

      # With create, should create directory
      path_create <- .path_get_cache_auto_dir(
        "newsubdir",
        create = TRUE,
        profile = NULL
      )
      expect_true(dir.exists(path_create))

      # With subdirectories
      path_sub <- .path_get_cache_auto_dir(
        "sub1",
        "sub2",
        create = FALSE,
        profile = NULL
      )
      expect_true(grepl("sub1", path_sub))
      expect_true(grepl("sub2", path_sub))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that(".path_get_cache_auto works correctly for files", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Without create, should return path but not create parent dir
      path_no_create <- .path_get_cache_auto(
        "file.txt",
        create = FALSE,
        profile = NULL
      )
      expect_true(is.character(path_no_create))
      expect_true(grepl("file.txt", path_no_create))

      # With create, should create parent directory
      path_create <- .path_get_cache_auto(
        "subdir",
        "file.txt",
        create = TRUE,
        profile = NULL
      )
      expect_true(dir.exists(dirname(path_create)))
      expect_true(grepl("file.txt", path_create))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that(".dir_get_staging works correctly", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Should include version in path
      path <- .dir_get_staging(create = FALSE, profile = NULL)
      expect_true(is.character(path))
      expect_true(grepl("projr", path))
      expect_true(grepl("v0\\.0\\.0-1", path))

      # With subdirectories
      path_sub <- .dir_get_staging(
        "subdir",
        create = FALSE,
        profile = NULL
      )
      expect_true(grepl("subdir", path_sub))

      # With create
      path_create <- .dir_get_staging(
        "testdir",
        create = TRUE,
        profile = NULL
      )
      expect_true(dir.exists(path_create))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that(".path_get_staging works correctly for files", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Should include version in path
      path <- .path_get_staging(
        "file.txt",
        create = FALSE,
        profile = NULL
      )
      expect_true(is.character(path))
      expect_true(grepl("projr", path))
      expect_true(grepl("v0\\.0\\.0-1", path))
      expect_true(grepl("file.txt", path))

      # With create, should create parent directory
      path_create <- .path_get_staging(
        "subdir",
        "file.txt",
        create = TRUE,
        profile = NULL
      )
      expect_true(dir.exists(dirname(path_create)))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that(".dir_get_cache_auto_path returns cache directory path", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Should return the cache directory path from yml
      path <- .dir_get_cache_auto_path(profile = NULL)
      expect_true(is.character(path))
      expect_true(length(path) == 1)
    },
    force = TRUE,
    quiet = TRUE
  )
})
