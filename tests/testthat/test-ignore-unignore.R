# Tests for R/ignore-unignore.R
# Focus on increasing test coverage for unignore functionality

test_that("projr_unignore_manual handles empty strings", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Create ignore files with projr section
      writeLines(
        c(
          "# Start of projr section: do not edit by hand (update with projr_ignore_auto())",
          "# End of projr section"
        ),
        ".gitignore"
      )
      writeLines(
        c(
          "# Start of projr section: do not edit by hand (update with projr_ignore_auto())",
          "# End of projr section"
        ),
        ".Rbuildignore"
      )

      # Test with only empty strings
      result <- projr_unignore_manual(c("", ""))
      expect_false(result)

      # Test with mix of empty and valid - function doesn't return invisible(TRUE)
      # It calls sub-functions that may return invisible(TRUE), but main function doesn't
      projr_unignore_manual(c("", "valid.txt", ""))

      # Check that only valid.txt was added
      gitignore <- readLines(".gitignore")
      expect_true(any(grepl("!/valid.txt", gitignore)))
    }
  )
})

test_that("projr_unignore_manual handles non-character input", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Test with numeric input
      result <- projr_unignore_manual(123)
      expect_false(result)

      # Test with NULL
      result <- projr_unignore_manual(NULL)
      expect_false(result)

      # Test with list
      result <- projr_unignore_manual(list("test"))
      expect_false(result)
    }
  )
})

test_that("projr_unignore_manual distinguishes files and directories", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Remove existing ignore files
      if (file.exists(".gitignore")) {
        unlink(".gitignore")
      }
      if (file.exists(".Rbuildignore")) {
        unlink(".Rbuildignore")
      }

      # Create projr sections
      writeLines(
        c(
          "# Start of projr section: do not edit by hand (update with projr_ignore_auto())",
          "# End of projr section"
        ),
        ".gitignore"
      )
      writeLines(
        c(
          "# Start of projr section: do not edit by hand (update with projr_ignore_auto())",
          "# End of projr section"
        ),
        ".Rbuildignore"
      )

      # Create a file and directory
      file.create("myfile.txt")
      dir.create("mydir")

      # Unignore both
      projr_unignore_manual(c("myfile.txt", "mydir"))

      # Check .gitignore
      gitignore <- readLines(".gitignore")
      # File should not have /**
      expect_true(any(grepl("!/myfile.txt", gitignore, fixed = TRUE)))
      expect_false(any(grepl("!/myfile.txt/**", gitignore, fixed = TRUE)))
      # Directory should have /**
      expect_true(any(grepl("!mydir/**", gitignore, fixed = TRUE)))
    }
  )
})

test_that("projr_unignore_manual handles paths with trailing slashes", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Remove existing ignore files
      if (file.exists(".gitignore")) {
        unlink(".gitignore")
      }
      if (file.exists(".Rbuildignore")) {
        unlink(".Rbuildignore")
      }

      writeLines(
        c(
          "# Start of projr section: do not edit by hand (update with projr_ignore_auto())",
          "# End of projr section"
        ),
        ".gitignore"
      )
      writeLines(
        c(
          "# Start of projr section: do not edit by hand (update with projr_ignore_auto())",
          "# End of projr section"
        ),
        ".Rbuildignore"
      )

      # Unignore path with trailing slash (treated as directory)
      projr_unignore_manual("mypath/")

      # Check .gitignore - paths with trailing / are treated as dirs
      # and should have /** appended (after stripping the trailing /)
      gitignore <- readLines(".gitignore")
      # The pattern should be !mypath/** (grepl needs escaped \)
      expect_true(any(grepl("!mypath/", gitignore)))
    }
  )
})

test_that("projr_unignore_manual handles nonexistent paths", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Remove existing ignore files
      if (file.exists(".gitignore")) {
        unlink(".gitignore")
      }
      if (file.exists(".Rbuildignore")) {
        unlink(".Rbuildignore")
      }

      writeLines(
        c(
          "# Start of projr section: do not edit by hand (update with projr_ignore_auto())",
          "# End of projr section"
        ),
        ".gitignore"
      )
      writeLines(
        c(
          "# Start of projr section: do not edit by hand (update with projr_ignore_auto())",
          "# End of projr section"
        ),
        ".Rbuildignore"
      )

      # Unignore nonexistent path (should be treated as file)
      projr_unignore_manual("nonexistent.log")

      # Check .gitignore - should NOT have /** (treated as file)
      gitignore <- readLines(".gitignore")
      expect_true(any(grepl("!/nonexistent.log", gitignore)))
      expect_false(any(grepl("!/nonexistent.log/\\*\\*", gitignore)))
    }
  )
})

test_that("projr_unignore_manual_dir handles empty strings", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Test with only empty strings
      result <- projr_unignore_manual_dir(c("", ""))
      expect_false(result)

      # Test with character(0)
      result <- projr_unignore_manual_dir(character(0))
      expect_false(result)
    }
  )
})

test_that("projr_unignore_manual_dir handles non-character input", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Test with numeric
      result <- projr_unignore_manual_dir(456)
      expect_false(result)

      # Test with NULL
      result <- projr_unignore_manual_dir(NULL)
      expect_false(result)
    }
  )
})

test_that("projr_unignore_manual_file handles empty strings", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Test with only empty strings
      result <- projr_unignore_manual_file(c("", ""))
      expect_false(result)

      # Test with character(0)
      result <- projr_unignore_manual_file(character(0))
      expect_false(result)
    }
  )
})

test_that("projr_unignore_manual_file handles non-character input", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Test with numeric
      result <- projr_unignore_manual_file(789)
      expect_false(result)

      # Test with NULL
      result <- projr_unignore_manual_file(NULL)
      expect_false(result)
    }
  )
})

test_that("projr_unignore_manual_file_git handles existing ! prefix", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Remove existing .gitignore
      if (file.exists(".gitignore")) {
        unlink(".gitignore")
      }

      writeLines(
        c(
          "# Start of projr section: do not edit by hand (update with projr_ignore_auto())",
          "# End of projr section"
        ),
        ".gitignore"
      )

      # Unignore with existing ! prefix
      projr_unignore_manual_file_git("!alreadyhas.txt")

      # Check .gitignore - should have single !
      gitignore <- readLines(".gitignore")
      expect_true(any(grepl("!alreadyhas.txt", gitignore)))
      # Should not have double !!
      expect_false(any(grepl("!!alreadyhas.txt", gitignore)))
    }
  )
})

test_that("projr_unignore_manual_file_git handles multiple ! prefixes", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Remove existing .gitignore
      if (file.exists(".gitignore")) {
        unlink(".gitignore")
      }

      writeLines(
        c(
          "# Start of projr section: do not edit by hand (update with projr_ignore_auto())",
          "# End of projr section"
        ),
        ".gitignore"
      )

      # Unignore with multiple ! prefixes
      projr_unignore_manual_file_git("!!!multiple.txt")

      # Check .gitignore - should have single !
      gitignore <- readLines(".gitignore")
      expect_true(any(grepl("!multiple.txt", gitignore)))
      # Should not have !!
      expect_false(any(grepl("!!multiple.txt", gitignore)))
    }
  )
})

test_that("projr_unignore_manual_dir_git handles existing /** suffix", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Remove existing .gitignore
      if (file.exists(".gitignore")) {
        unlink(".gitignore")
      }

      writeLines(
        c(
          "# Start of projr section: do not edit by hand (update with projr_ignore_auto())",
          "# End of projr section"
        ),
        ".gitignore"
      )

      # Unignore directory that already has /**
      projr_unignore_manual_dir_git("mydir/**")

      # Check .gitignore - should have /** but not doubled
      gitignore <- readLines(".gitignore")
      expect_true(any(grepl("!mydir/\\*\\*", gitignore)))
      expect_false(any(grepl("!mydir/\\*\\*/\\*\\*", gitignore)))
    }
  )
})

test_that("projr_unignore_manual_dir_git handles paths without /** suffix", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Remove existing .gitignore
      if (file.exists(".gitignore")) {
        unlink(".gitignore")
      }

      writeLines(
        c(
          "# Start of projr section: do not edit by hand (update with projr_ignore_auto())",
          "# End of projr section"
        ),
        ".gitignore"
      )

      # Unignore directory without /**
      projr_unignore_manual_dir_git("plaindir")

      # Check .gitignore - should have /** appended
      gitignore <- readLines(".gitignore")
      expect_true(any(grepl("!plaindir/\\*\\*", gitignore)))
    }
  )
})

test_that("manual R package exclusions are removed only for literal paths", {
  root <- withr::local_tempdir()
  usethis::with_project(root, force = TRUE, quiet = TRUE, {
    writeLines("build: {git: false}", "_projr.yml")
    path <- ".Rbuildignore"
    expect_false(projr_unignore_manual_file_rbuild("missing"))
    expect_false(file.exists(path))
    markers <- c(
      "# Start of projr section",
      "^managed$",
      "# End of projr section"
    )
    lines <- c(
      "^myfile\\.txt$",
      "^other$",
      markers,
      "^mydir/",
      "^mydir$",
      "^mydir2/"
    )
    writeLines(lines, path)
    expect_false(projr_unignore_manual_file_rbuild("  myfile.txt///"))
    expect_true(projr_unignore_manual_file_rbuild("myfile.txt///"))
    expect_true(projr_unignore_manual_dir_rbuild("mydir///"))
    expect_identical(readLines(path), c("^other$", markers, "^mydir2/"))
    expect_false(projr_unignore_manual_dir_rbuild("managed"))
    expect_false(projr_unignore_manual_file_rbuild("*"))
    expect_identical(readLines(path), c("^other$", markers, "^mydir2/"))
  })
})

test_that("broader and managed R exclusions cannot be overridden", {
  root <- withr::local_tempdir()
  usethis::with_project(root, force = TRUE, quiet = TRUE, {
    writeLines("build: {git: false}", "_projr.yml")
    path <- ".Rbuildignore"
    exact <- utils::glob2rx("inst/notes.txt")
    for (rule in list(
      "^INST$",
      "\\.txt$",
      c("# Start of projr section", exact, "# End of projr section")
    )) {
      lines <- c(exact, rule)
      writeLines(lines, path)
      expect_warning(
        expect_false(projr_unignore_manual_file_rbuild("inst/notes.txt")),
        "still matches"
      )
      expect_identical(readLines(path), lines)
    }
  })
})

test_that("R CMD build includes files restored by manual package helpers", {
  skip_if(.is_test_cran())
  work <- withr::local_tempdir()
  project <- file.path(work, "fixture")
  dir.create(file.path(project, "inst", "extras"), recursive = TRUE)
  usethis::with_project(project, force = TRUE, quiet = TRUE, {
    writeLines(
      c(
        "Package: fixture",
        "Version: 1.0.0",
        "Title: Test Package",
        "Description: Check inclusion in source packages.",
        "License: MIT",
        "Author: Test Author",
        "Maintainer: Test Author <test@example.org>"
      ),
      "DESCRIPTION"
    )
    file.create("NAMESPACE")
    writeLines("build: {git: false}", "_projr.yml")
    writeLines("one", "inst/notes.txt")
    writeLines("two", "inst/extras/notes.txt")
    writeLines("keep", "inst/keep.txt")
    build <- function() {
      processx::run(
        file.path(R.home("bin"), "R"),
        c("CMD", "build", "--no-manual", "--no-build-vignettes", "fixture"),
        wd = work
      )
      utils::untar(file.path(work, "fixture_1.0.0.tar.gz"), list = TRUE)
    }
    targets <- c("fixture/inst/notes.txt", "fixture/inst/extras/notes.txt")
    if (!file.exists("inst/Notes.txt")) {
      dir.create("inst/Extras")
      variants <- c("inst/Notes.txt", "inst/Extras/notes.txt")
      file.create(variants)
      targets <- c(targets, paste0("fixture/", variants))
    }
    projr_ignore_file_rbuild("inst/notes.txt")
    projr_ignore_dir_rbuild("inst/extras")
    before <- build()
    expect_true("fixture/inst/keep.txt" %in% before)
    expect_false(any(targets %in% before))
    expect_true(projr_unignore_manual_file_rbuild("inst/notes.txt"))
    expect_true(projr_unignore_manual_dir_rbuild("inst/extras"))
    expect_true(all(targets %in% build()))

    if (nzchar(Sys.which("git"))) {
      processx::run("git", c("init", "--quiet"))
      dir.create("other")
      ignored <- function() {
        processx::run(
          "git",
          c("check-ignore", "--quiet", "--", "inst/notes.txt"),
          error_on_status = FALSE
        )$status
      }
      withr::with_dir("other", projr_ignore("inst"))
      expect_identical(ignored(), 0L)
      expect_false(any(targets %in% build()))
      withr::with_dir("other", expect_true(projr_unignore_manual("inst")))
      expect_identical(ignored(), 1L)
      expect_true(all(targets %in% build()))
    }
  })
})

test_that(".unignore_manual_path_add handles empty input", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Create a gitignore file
      writeLines(
        c(
          "# Start of projr section: do not edit by hand (update with projr_ignore_auto())",
          "# End of projr section"
        ),
        ".gitignore"
      )

      # Try to add empty vector
      result <- .unignore_manual_path_add(character(0), ".gitignore")
      expect_false(result)

      # Try to add only empty strings
      result <- .unignore_manual_path_add(c("", ""), ".gitignore")
      expect_false(result)
    }
  )
})

test_that(".unignore_manual_path_add adds patterns after projr section", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Create gitignore with projr section
      initial_content <- c(
        "manual_pattern1",
        "",
        "# Start of projr section: do not edit by hand (update with projr_ignore_auto())",
        "",
        "auto_pattern",
        "# End of projr section"
      )
      writeLines(initial_content, ".gitignore")

      # Add unignore pattern
      .unignore_manual_path_add("!unignore_pattern", ".gitignore")

      # Check file
      gitignore <- readLines(".gitignore")

      # Unignore pattern should be AFTER projr section (in the end portion)
      unignore_idx <- which(gitignore == "!unignore_pattern")
      end_idx <- which(grepl("End of projr section", gitignore))

      expect_true(length(unignore_idx) > 0)
      expect_true(length(end_idx) > 0)
      expect_true(unignore_idx[1] > end_idx[1])

      # Manual pattern should still exist
      expect_true(any(grepl("manual_pattern1", gitignore)))

      # Projr section should still exist
      expect_true(any(grepl("auto_pattern", gitignore)))
    }
  )
})

test_that(".unignore_manual_path_add handles file without projr section", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Create gitignore without projr section
      initial_content <- c("existing_pattern")
      writeLines(initial_content, ".gitignore")

      # Add unignore pattern
      .unignore_manual_path_add("!new_unignore", ".gitignore")

      # Check file
      gitignore <- readLines(".gitignore")

      # Should have new pattern
      expect_true(any(grepl("!new_unignore", gitignore)))

      # Existing pattern should still be there
      expect_true(any(grepl("existing_pattern", gitignore)))

      # Should create projr section markers
      expect_true(any(grepl("Start of projr section", gitignore)))
      expect_true(any(grepl("End of projr section", gitignore)))
    }
  )
})

test_that(".unignore_manual_path_add removes duplicates", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Create gitignore
      writeLines(
        c(
          "# Start of projr section: do not edit by hand (update with projr_ignore_auto())",
          "# End of projr section"
        ),
        ".gitignore"
      )

      # Add same pattern multiple times
      .unignore_manual_path_add(
        c("!pattern1", "!pattern1", "!pattern2"),
        ".gitignore"
      )

      # Check file
      gitignore <- readLines(".gitignore")

      # Each pattern should appear only once
      count_pattern1 <- sum(gitignore == "!pattern1")
      count_pattern2 <- sum(gitignore == "!pattern2")

      expect_equal(count_pattern1, 1)
      expect_equal(count_pattern2, 1)
    }
  )
})

test_that(".unignore_manual_path_add_get_updated_end handles empty end", {
  skip_if(.is_test_cran())

  # Test with length 0 end
  result <- .unignore_manual_path_add_get_updated_end(
    c("!ignore1", "!ignore2"),
    character(0)
  )
  expect_identical(result, c("!ignore1", "!ignore2"))
})

test_that(".unignore_manual_path_add_get_updated_end handles single empty string end", {
  skip_if(.is_test_cran())

  # Test with single empty string
  result <- .unignore_manual_path_add_get_updated_end(c("!ignore1"), "")
  expect_identical(result, c("", "!ignore1"))
})

test_that(".unignore_manual_path_add_get_updated_end handles non-empty single end", {
  skip_if(.is_test_cran())

  # Test with non-empty single element
  result <- .unignore_manual_path_add_get_updated_end(
    c("!ignore1", "!ignore2"),
    "# End marker"
  )
  expect_identical(result, c("# End marker", "", "!ignore1", "!ignore2"))
})

test_that(".unignore_manual_path_add_get_updated_end handles multiple end elements", {
  skip_if(.is_test_cran())

  # Test with multiple end elements
  result <- .unignore_manual_path_add_get_updated_end(
    c("!ignore1", "!ignore2"),
    c("# End marker", "more content")
  )
  expect_identical(
    result,
    c("# End marker", "more content", "!ignore1", "!ignore2")
  )
})

test_that(".unignore_manual_path_add_get_updated_end avoids duplicates", {
  skip_if(.is_test_cran())

  # Test when ignore patterns are already in end
  result <- .unignore_manual_path_add_get_updated_end(
    c("!ignore1", "!ignore2"),
    c("# End marker", "!ignore1")
  )

  # !ignore1 should not be duplicated
  expect_identical(result, c("# End marker", "!ignore1", "!ignore2"))
})

test_that("projr_unignore_manual works with mixed existing and nonexistent paths", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Remove existing ignore files
      if (file.exists(".gitignore")) {
        unlink(".gitignore")
      }
      if (file.exists(".Rbuildignore")) {
        unlink(".Rbuildignore")
      }

      writeLines(
        c(
          "# Start of projr section: do not edit by hand (update with projr_ignore_auto())",
          "# End of projr section"
        ),
        ".gitignore"
      )
      writeLines(
        c(
          "# Start of projr section: do not edit by hand (update with projr_ignore_auto())",
          "# End of projr section"
        ),
        ".Rbuildignore"
      )

      # Create a file but not a directory
      file.create("existing.txt")

      # Unignore both existing and nonexistent
      projr_unignore_manual(c(
        "existing.txt",
        "nonexistent.log",
        "nonexistent_dir/"
      ))

      # Check .gitignore
      gitignore <- readLines(".gitignore")

      # Existing file should be unignored without /**
      expect_true(any(grepl("!/existing.txt", gitignore)))
      expect_false(any(grepl("!/existing.txt/\\*\\*", gitignore)))

      # Nonexistent file (no trailing slash) should be unignored without /**
      expect_true(any(grepl("!/nonexistent.log", gitignore)))
      expect_false(any(grepl("!/nonexistent.log/\\*\\*", gitignore)))

      # Nonexistent path with trailing slash should be treated as directory
      # Should have /** pattern
      expect_true(any(grepl("!nonexistent_dir/", gitignore)))
    }
  )
})

test_that("projr_unignore_manual is idempotent", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Remove existing ignore files
      if (file.exists(".gitignore")) {
        unlink(".gitignore")
      }

      writeLines(
        c(
          "# Start of projr section: do not edit by hand (update with projr_ignore_auto())",
          "# End of projr section"
        ),
        ".gitignore"
      )

      # Unignore multiple times
      projr_unignore_manual("test.txt")
      projr_unignore_manual("test.txt")
      projr_unignore_manual("test.txt")

      # Check that it only appears once in the manual section
      gitignore <- readLines(".gitignore")
      count <- sum(gitignore == "!/test.txt")
      expect_equal(count, 1)
    }
  )
})

test_that("projr_unignore_manual_file_git handles empty and non-character input", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Empty strings
      result <- projr_unignore_manual_file_git(c("", ""))
      expect_false(result)

      # Non-character
      result <- projr_unignore_manual_file_git(456)
      expect_false(result)
    }
  )
})

test_that("projr_unignore_manual_dir_git handles empty and non-character input", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Empty strings
      result <- projr_unignore_manual_dir_git(c("", ""))
      expect_false(result)

      # Non-character
      result <- projr_unignore_manual_dir_git(NULL)
      expect_false(result)
    }
  )
})

test_that("projr_unignore_manual_file_rbuild handles empty and non-character input", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Empty strings
      result <- projr_unignore_manual_file_rbuild(c("", ""))
      expect_false(result)

      # Non-character
      result <- projr_unignore_manual_file_rbuild(list("test"))
      expect_false(result)
    }
  )
})

test_that("projr_unignore_manual_dir_rbuild handles empty and non-character input", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Empty strings
      result <- projr_unignore_manual_dir_rbuild(c("", ""))
      expect_false(result)

      # Non-character
      result <- projr_unignore_manual_dir_rbuild(789)
      expect_false(result)
    }
  )
})

test_that("unsafe or incomplete package rule selections leave every line intact", {
  root <- withr::local_tempdir()
  usethis::with_project(root, force = TRUE, quiet = TRUE, {
    writeLines("build: {git: false}", "_projr.yml")
    unsafe <- c("./inst/notes.txt", "inst/report[[ab].txt")
    rules <- c("^inst/notes", utils::glob2rx(unsafe), "^inst/private/")
    writeLines(rules, ".Rbuildignore")
    for (path in unsafe) {
      expect_false(projr_unignore_manual_file_rbuild(path))
      expect_identical(readLines(".Rbuildignore"), rules)
    }
    expect_false(projr_unignore_manual_dir_rbuild(c("inst/private", "missing")))
    expect_identical(readLines(".Rbuildignore"), rules)
    expect_true(projr_unignore_manual_dir_rbuild("inst/private"))
    expect_identical(readLines(".Rbuildignore"), rules[-4])
  })
})

test_that("combined unignore removes selected parent and child rules together", {
  root <- withr::local_tempdir()
  usethis::with_project(root, force = TRUE, quiet = TRUE, {
    writeLines("build: {git: false}", "_projr.yml")
    paths <- c("inst/notes.txt", "inst/", "other/")
    projr_ignore(paths)
    expect_true(projr_unignore_manual(paths))
    expect_false(any(grepl("^\\^(inst|other)", readLines(".Rbuildignore"))))
    expect_true(all(
      c("!inst/**", "!other/**", "!inst/notes.txt") %in% readLines(".gitignore")
    ))
  })
})

test_that("manual package rule removal preserves mixed endings between duplicates", {
  root <- withr::local_tempdir()
  usethis::with_project(root, force = TRUE, quiet = TRUE, {
    writeLines("build: {git: false}", "_projr.yml")
    writeBin(charToRaw("^a$\r\n^keep$\n^a$\r\n"), ".Rbuildignore")
    expect_true(projr_unignore_manual_file_rbuild("a"))
    expect_identical(
      readBin(".Rbuildignore", "raw", 100L),
      charToRaw("^keep$\n")
    )
  })
})

test_that("whitespace never selects another file for unignoring", {
  skip_on_os("windows")
  root <- withr::local_tempdir()
  usethis::with_project(root, force = TRUE, quiet = TRUE, {
    writeLines("build: {git: false}", "_projr.yml")
    dir.create("inst")
    file.create("inst/file.txt", "inst/file.txt ")
    projr_ignore_file("inst/file.txt")
    rules <- function() lapply(c(".gitignore", ".Rbuildignore"), readLines)
    before <- rules()
    expect_false(projr_unignore_manual_file_rbuild("inst/file.txt "))
    expect_false(projr_unignore_manual_file("inst/file.txt "))
    expect_false(projr_unignore_manual(c("inst/file.txt", "inst/file.txt ")))
    expect_false(projr_unignore_manual_dir("inst /"))
    expect_identical(rules(), before)
  })
})

test_that("empty Git directory exceptions cannot expose unrelated files", {
  skip_if_not(nzchar(Sys.which("git")))
  root <- withr::local_tempdir()
  usethis::with_project(root, force = TRUE, quiet = TRUE, {
    processx::run("git", c("init", "--quiet"))
    writeLines("build: {git: false}", "_projr.yml")
    writeLines("private.csv", ".gitignore")
    file.create("private.csv")
    dir.create("!")
    projr_ignore_dir_rbuild("!/")
    rules <- function() lapply(c(".gitignore", ".Rbuildignore"), readLines)
    before <- rules()
    visible <- function() {
      processx::run(
        "git",
        c("ls-files", "--others", "--exclude-standard", "--", "private.csv")
      )$stdout
    }
    expect_identical(visible(), "")
    for (path in c(
      "/",
      "!/",
      "!",
      "///",
      "!!!///",
      "/**",
      "!!/**",
      "!/**/",
      "!/** "
    )) {
      expect_false(projr_unignore_manual(path))
      expect_false(projr_unignore_manual(c("notes.txt", path)))
      expect_false(projr_unignore_manual_dir(c("docs", path)))
      expect_false(projr_unignore_manual_file(c("notes.txt", path)))
      expect_false(projr_unignore_manual_dir_git(c("docs", path)))
      expect_false(projr_unignore_manual_file_git(c("notes.txt", path)))
      expect_identical(rules(), before)
      expect_identical(visible(), "")
    }
    expect_true(projr_unignore_manual_dir_git(c("!docs/**", "!!figures/")))
    expect_true(all(c("!docs/**", "!figures/**") %in% readLines(".gitignore")))
    expect_identical(visible(), "")
  })
})

test_that("combined exceptions target only literal project paths", {
  skip_if_not(nzchar(Sys.which("git")))
  root <- withr::local_tempdir()
  usethis::with_project(root, force = TRUE, quiet = TRUE, {
    processx::run("git", c("init", "--quiet"))
    writeLines("build: {git: false}", "_projr.yml")
    dirs <- c("!private", "private", "raw[1]", "raw1")
    for (dir in dirs) {
      dir.create(dir)
      file.create(file.path(dir, "report.csv"))
    }
    file.create("report.csv")
    writeLines(
      c(
        "\\!private/**",
        "private/**",
        "raw\\[1\\]/**",
        "raw1/**",
        "report.csv"
      ),
      ".gitignore"
    )
    projr_ignore_dir_rbuild("!private/")
    projr_ignore_file_rbuild("report.csv")
    rules <- function() {
      lapply(c(".gitignore", ".Rbuildignore"), function(path) {
        readBin(path, "raw", file.size(path))
      })
    }
    visible <- function() {
      processx::run(
        "git",
        c("ls-files", "--others", "--exclude-standard", "--", "*.csv")
      )$stdout
    }
    before <- rules()
    expect_identical(visible(), "")
    for (path in c(
      "!private/",
      "raw[1]/",
      "*/",
      "raw?/",
      "raw]/",
      "raw\\1",
      "a\nb",
      "a\rb",
      "./private",
      "private/../raw1",
      "raw+"
    )) {
      expect_false(projr_unignore_manual(path))
      selection <- c("report.csv", path)
      expect_false(projr_unignore_manual(selection))
      expect_false(projr_unignore_manual_dir(selection))
      expect_false(projr_unignore_manual_file(selection))
      expect_identical(rules(), before)
      expect_identical(visible(), "")
    }
    expect_true(projr_unignore_manual("report.csv"))
    expect_identical(visible(), "report.csv\n")
    expect_true(projr_unignore_manual_dir_git("!private/"))
    expect_match(visible(), "private/report.csv", fixed = TRUE)
  })
})

test_that("Git exceptions override later exclusions without rewriting manual rules", {
  skip_if_not(nzchar(Sys.which("git")))
  root <- withr::local_tempdir()
  usethis::with_project(root, force = TRUE, quiet = TRUE, {
    processx::run("git", c("init", "--quiet"))
    writeLines("build: {git: false}", "_projr.yml")
    dir.create("reports")
    file.create("report.csv", "reports/table.csv", "other.csv")
    paths <- c("report.csv", "reports/")
    projr_ignore(paths)
    bytes <- function() readBin(".gitignore", "raw", file.size(".gitignore"))
    manual <- charToRaw(
      "!/report.csv\r\n!reports/**\n!other.csv\r\n*.csv\n# manual\r\n"
    )
    writeBin(c(bytes(), manual), ".gitignore")
    writeLines("directories: {output: {path: _result}}", "_projr.yml")
    visible <- function() {
      processx::run(
        "git",
        c("ls-files", "--others", "--exclude-standard", "--", "*.csv")
      )$stdout
    }
    expect_identical(visible(), "")
    expect_true(projr_unignore_manual(paths))
    expect_identical(visible(), "report.csv\nreports/table.csv\n")
    expect_true(projr_unignore_manual_file_git("!other.csv"))
    expect_identical(visible(), "other.csv\nreport.csv\nreports/table.csv\n")
    after <- bytes()
    expect_match(rawToChar(after), rawToChar(manual), fixed = TRUE)
    expect_match(rawToChar(after), "_result", fixed = TRUE)
    projr_unignore_manual(paths)
    projr_unignore_manual_file_git("!other.csv")
    projr_unignore_manual_dir_git("reports")
    expect_identical(bytes(), after)
  })
})
