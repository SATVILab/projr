# bookdown
# ------------------------
test_that("projr_build_dev works", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      original <- readLines("_bookdown.yml")
      projr_build_dev()
      expect_identical(readLines("_bookdown.yml"), original)
      expect_true(file.exists(projr_path_get(
        "docs",
        "index.html",
        create = FALSE
      )))
      desc_file <- read.dcf(file.path(dir_test, "DESCRIPTION"))
      expect_identical(desc_file[1, "Version"][[1]], "0.0.0-1")
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that("projr_build_output works", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = TRUE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      .yml_dest_rm_type_all("default")
      .yml_git_set_commit(TRUE, TRUE, NULL)
      .yml_git_set_add_untracked(TRUE, TRUE, NULL)
      .yml_git_set_push(FALSE, TRUE, NULL)
      original <- readLines("_bookdown.yml")
      projr_build("patch", msg = "test")
      expect_identical(readLines("_bookdown.yml"), original)
      expect_true(file.exists(projr_path_get(
        "docs",
        "index.html",
        create = FALSE,
        safe = FALSE
      )))
      desc_file <- read.dcf(file.path(dir_test, "DESCRIPTION"))
      expect_identical(desc_file[1, "Version"][[1]], "0.0.1-1")
      # run repeat build
      projr_build("minor", msg = "test")
    },
    quiet = TRUE,
    force = TRUE
  )
})

# Test version bumping behavior
test_that("Version bumping works correctly for each component", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = TRUE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Set initial version to something non-default to test different positions
      initial_version <- "1.2.3"
      projr_version_set(initial_version)

      # Test patch bump
      # debugonce(.build_post_finalise_artefacts)
      # debugonce(.build_copy_docs_bookdown)
      projr_build_patch(msg = "Patch bump test")
      expect_identical(projr_version_get(), "1.2.4-1")

      # Test minor bump
      projr_build_minor(msg = "Minor bump test")
      expect_identical(projr_version_get(), "1.3.0-1")

      # Test major bump
      projr_build_major(msg = "Major bump test")
      expect_identical(projr_version_get(), "2.0.0-1")

      # Test custom bump_component parameter
      desc::desc_set_version("3.4.5")
      projr_build(bump_component = "patch", msg = "Custom patch")
      expect_identical(projr_version_get(), "3.4.6-1")
    },
    quiet = TRUE,
    force = TRUE
  )
})

# Test bookdown _files directory copying
test_that("bookdown _files directory is copied correctly", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = TRUE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Modify index.Rmd to include a code chunk with a plot
      # This will cause bookdown to create a _files directory
      index_content <- c(
        "---",
        "title: \"Test Book\"",
        "author: \"Test Author\"",
        "description: \"Test\"",
        "---",
        "",
        "# Chapter 1",
        "",
        "This is a test with a plot:",
        "",
        "```{r test-plot, fig.cap=\"Test Plot\"}",
        "plot(1:10, 1:10)",
        "```"
      )
      writeLines(index_content, "index.Rmd")

      # Run build - this will render bookdown and create the _files directory
      projr_build_patch(msg = "Test bookdown files")

      # Get book filename from _bookdown.yml
      book_filename <- .yml_bd_get_book_filename()
      files_dir_name <- paste0(book_filename, "_files")

      # Check that _files directory was copied to final docs location
      docs_dir <- projr_path_get_dir("docs", safe = FALSE)
      dest_files_dir <- file.path(docs_dir, files_dir_name)

      # The _files directory should exist in the final docs location
      expect_true(dir.exists(dest_files_dir))

      # There should be figure files inside
      figure_files <- list.files(
        dest_files_dir,
        recursive = TRUE,
        pattern = "\\.(png|jpg|jpeg)$"
      )
      expect_true(length(figure_files) > 0)
    },
    quiet = TRUE,
    force = TRUE
  )
})

# Test that pre-existing files are cleared
# Note: does not test whether they're cleared at the
# correct stage.
test_that("Pre/post/never clearing options work correctly", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Set up test files
      output_dir <- projr_path_get_dir("output", safe = FALSE, create = TRUE)
      test_file <- file.path(output_dir, "test.txt")
      writeLines("test", test_file)

      # Test "pre" clearing (default)
      projr_build_patch(msg = "Test pre clearing", clear_output = "pre")
      # Output should exist after build but be freshly created
      expect_true(dir.exists(output_dir))
      expect_false(file.exists(test_file))

      # Recreate test file for next test
      writeLines("test", test_file)

      # Test "never" clearing
      projr_build_patch(msg = "Test never clearing", clear_output = "never")
      # Output file should still exist after build
      expect_true(file.exists(test_file))

      # Test "post" clearing
      projr_build_patch(msg = "Test post clearing", clear_output = "post")
      # Output directory should be empty after build completion
      expect_true(dir.exists(output_dir))
      expect_equal(length(list.files(output_dir)), 0)
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that("a production build archives the script output under the same invocation UUID", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(rm_engine = TRUE)
  usethis::with_project(
    dir_test,
    {
      projr_version_set("1.2.2")
      config <- .yml_get("default")
      config$directories$output$path <- "results-@uuid"
      config$build$scripts <- "analysis.R"
      .yml_set(config)
      projr_yml_dest_add_local(
        "backup",
        "output",
        path = "archives/run-@uuid",
        structure = "archive"
      )
      writeLines(
        'writeLines("analysis result", projr::projr_path_get("output", "result.txt"))',
        "analysis.R"
      )

      projr_build_patch(msg = "Archive analysis output")
      results <- list.files(pattern = "^results-")
      expect_length(results, 1L)
      uuid <- sub("^results-", "", results)
      archive <- file.path("archives", paste0("run-", uuid))
      expect_identical(
        readLines(file.path(archive, "output", "v1.2.3", "result.txt")),
        "analysis result"
      )
      expect_identical(
        projr_buildlog()$destinations$local$backup$destination,
        archive
      )
      expect_identical(.yml_dir_get_path_raw("output", NULL), "results-@uuid")
    },
    quiet = TRUE,
    force = TRUE
  )
})

# Test error handling and version recovery
test_that("Failed builds handle version appropriately", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  skip_on_ci()
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Create an intentionally broken Rmd file
      broken_rmd <- "index.Rmd"
      writeLines(
        c(
          "---",
          "title: \"Test\"",
          "---",
          "",
          "```{r}",
          "# This will cause an error",
          "stop('Intentional error')",
          "```"
        ),
        broken_rmd
      )

      # Record initial version
      initial_version <- projr_version_get()

      # Define custom error handler to prevent test from failing
      tryCatch(
        {
          # This build should fail
          projr_build_patch(msg = "This should fail")
        },
        error = function(e) {
          # Do nothing, we expect an error
        }
      )

      # Version should be back to initial version after failed build
      expect_identical(projr_version_get(), initial_version)
    },
    quiet = TRUE,
    force = TRUE
  )
})

# rmarkdown
test_that("projr_build_ works with rmarkdown", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(
    git = FALSE,
    set_env_var = TRUE
  )
  skip_if(.is_test_select())
  usethis::with_project(
    path = dir_test,
    code = {
      .test_setup_project_lit_docs("rmarkdown")
      # dev build
      projr_build_dev()
      expect_true(dir.exists(".projr/v0.0.0-1/docs"))
      expect_true(file.exists(".projr/v0.0.0-1/docs/index.html"))
      expect_false(file.exists("index.html"))
      # output build
      if (dir.exists("docs")) {
        unlink("docs", recursive = TRUE)
      }
      projr_build_patch(msg = "Test")
      expect_true(!dir.exists(".projr/v0.0.0-1/docs"))
      expect_true(dir.exists("docs"))
      expect_true(file.exists("docs/index.html"))
    },
    quiet = TRUE,
    force = TRUE
  )
})

# quarto projects
test_that("projr_build_ works with quarto projects", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(
    git = FALSE,
    set_env_var = TRUE
  )
  skip_if(.is_test_select())
  usethis::with_project(
    path = dir_test,
    code = {
      .test_setup_project_lit_docs("quarto_project")
      original <- readLines("_quarto.yml")
      # dev build
      projr_build_dev()
      expect_identical(readLines("_quarto.yml"), original)
      expect_true(
        dir.exists(".projr/v0.0.0-1/docs")
      )
      expect_true(
        length(.file_ls(".projr/v0.0.0-1/docs")) > 5
      )

      # output build
      projr_build_patch(msg = "Test")
      expect_identical(readLines("_quarto.yml"), original)
      expect_true(
        !dir.exists(".projr/v0.0.0-1/docs")
      )
      expect_true(dir.exists("docs"))
      expect_true(length(.file_ls("docs")) > 5)
      expect_true(file.exists("docs/index.html"))
    },
    quiet = TRUE,
    force = TRUE
  )
})

# quarto
test_that("projr_build_ works with quarto", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(
    git = FALSE,
    set_env_var = TRUE
  )
  skip_if(.is_test_select())
  usethis::with_project(
    path = dir_test,
    code = {
      .test_setup_project_lit_docs("quarto")
      # dev build
      projr_build_dev()
      expect_true(dir.exists(".projr/v0.0.0-1/docs"))
      expect_true(file.exists(".projr/v0.0.0-1/docs/index.html"))
      expect_false(file.exists("index.html"))
      # output build
      if (dir.exists("docs")) {
        unlink("docs", recursive = TRUE)
      }
      projr_build_patch(msg = "Test")
      expect_true(
        !dir.exists(".projr/v0.0.0-1/docs")
      )
      expect_true(dir.exists("docs"))
      expect_true(file.exists("docs/index.html"))
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that("projr_build_dev runs and collects only scripts selected by the caller", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(
    git = FALSE,
    set_env_var = TRUE,
    rm_engine = TRUE
  )

  usethis::with_project(
    path = dir_test,
    code = {
      config <- .yml_get("default")
      config[["dev"]] <- list(scripts = "unused-config.Rmd")
      .yml_set(config, "default")

      dir.create("reports")
      writeLines("local input", "reports/input.txt")
      writeLines("# Nested directory", "reports/README.md")
      writeLines(
        c(
          "---",
          "title: Selected",
          "output:",
          "  html_document:",
          "    self_contained: false",
          "---",
          "",
          "Selected report.",
          "",
          "```{r}",
          "stopifnot(readLines('input.txt') == 'local input')",
          "plot(1:3)",
          "```"
        ),
        "reports/selected.Rmd"
      )
      writeLines(
        c(
          "---",
          "title: Quarto report",
          "format: html",
          "output-file: quarto-report.html",
          "---",
          "",
          "```{r}",
          "stopifnot(readLines('input.txt') == 'local input')",
          "plot(1:3)",
          "```"
        ),
        "reports/figure.qmd"
      )
      writeLines("Excluded report.", "reports/excluded.Rmd")
      writeLines("Old output.", "reports/excluded.html")

      withr::with_dir("reports", {
        original_wd <- getwd()
        projr_build_dev(
          scripts = c(
            "reports/figure.qmd",
            "reports/*.Rmd",
            paste0("!", file.path(dir_test, "reports", "excluded.Rmd"))
          )
        )
        expect_identical(getwd(), original_wd)
      })

      docs <- projr_path_get_dir("docs", safe = TRUE)
      expect_true(file.exists(file.path(docs, "selected.html")))
      expect_true(dir.exists(file.path(docs, "selected_files")))
      expect_true(file.exists(file.path(docs, "quarto-report.html")))
      # Standalone Quarto HTML embeds its figure rather than using figure_files/.
      expect_false(dir.exists(file.path(docs, "figure_files")))
      expect_true(any(grepl(
        "data:image/png;base64",
        readLines(file.path(docs, "quarto-report.html"), warn = FALSE),
        fixed = TRUE
      )))
      expect_false(file.exists(file.path(docs, "excluded.html")))
      expect_identical(readLines("reports/excluded.html"), "Old output.")
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("repeated standalone documents accept flat renderer arguments", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      unlink("_output.yml")
      writeLines(
        c(
          "---",
          "title: \"Test Document\"",
          "params:",
          "  message: \"Default message\"",
          "---",
          "",
          "```{r}",
          "cat(params$message, '\\n', file = 'messages.txt', append = TRUE, sep = '')",
          "```"
        ),
        "params.Rmd"
      )

      projr_build_dev(
        scripts = c("params.Rmd", "params.Rmd"),
        args_engine = list(params = list(message = "Custom message"))
      )
      expect_identical(readLines("messages.txt"), rep("Custom message", 2L))
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that("PROJR_CLEAR_OUTPUT environment variable works correctly", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())

  old_val <- Sys.getenv("PROJR_CLEAR_OUTPUT", unset = "")
  on.exit(
    if (nzchar(old_val)) {
      Sys.setenv(PROJR_CLEAR_OUTPUT = old_val)
    } else {
      Sys.unsetenv("PROJR_CLEAR_OUTPUT")
    }
  )

  # Test default value (read inside a project, which may set build.clear-output)
  withr::local_dir(withr::local_tempdir())
  yaml::write_yaml(list(directories = list()), "_projr.yml")
  Sys.unsetenv("PROJR_CLEAR_OUTPUT")
  expect_identical(.build_get_clear_output(NULL), "never")

  # Test "pre" value
  Sys.setenv(PROJR_CLEAR_OUTPUT = "pre")
  expect_identical(.build_get_clear_output(NULL), "pre")

  # Test "post" value
  Sys.setenv(PROJR_CLEAR_OUTPUT = "post")
  expect_identical(.build_get_clear_output(NULL), "post")

  # Test "never" value
  Sys.setenv(PROJR_CLEAR_OUTPUT = "never")
  expect_identical(.build_get_clear_output(NULL), "never")

  # Test invalid value
  Sys.setenv(PROJR_CLEAR_OUTPUT = "invalid")
  expect_error(.build_get_clear_output(NULL))
})

test_that("PROJR_CLEAR_OUTPUT explicit parameter overrides env var", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())

  old_val <- Sys.getenv("PROJR_CLEAR_OUTPUT", unset = "")
  on.exit(
    if (nzchar(old_val)) {
      Sys.setenv(PROJR_CLEAR_OUTPUT = old_val)
    } else {
      Sys.unsetenv("PROJR_CLEAR_OUTPUT")
    }
  )

  # Set env var to one value
  Sys.setenv(PROJR_CLEAR_OUTPUT = "never")

  # Explicit parameter should override
  expect_identical(.build_get_clear_output("pre"), "pre")
  expect_identical(.build_get_clear_output("post"), "post")
  expect_identical(.build_get_clear_output("never"), "never")
})

test_that("PROJR_CLEAR_OUTPUT validates input strictly", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())

  old_val <- Sys.getenv("PROJR_CLEAR_OUTPUT", unset = "")
  on.exit(
    if (nzchar(old_val)) {
      Sys.setenv(PROJR_CLEAR_OUTPUT = old_val)
    } else {
      Sys.unsetenv("PROJR_CLEAR_OUTPUT")
    }
  )

  # Test case sensitivity
  Sys.setenv(PROJR_CLEAR_OUTPUT = "PRE")
  expect_error(.build_get_clear_output(NULL))

  Sys.setenv(PROJR_CLEAR_OUTPUT = "Post")
  expect_error(.build_get_clear_output(NULL))

  Sys.setenv(PROJR_CLEAR_OUTPUT = "NEVER")
  expect_error(.build_get_clear_output(NULL))

  # Test other invalid values
  Sys.setenv(PROJR_CLEAR_OUTPUT = "always")
  expect_error(.build_get_clear_output(NULL))
})

# Test .build_get_output_run
test_that(".build_get_output_run returns correct values", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())

  # Production builds should return TRUE
  expect_true(.build_get_output_run("major"))
  expect_true(.build_get_output_run("minor"))
  expect_true(.build_get_output_run("patch"))

  # Dev builds should return FALSE
  expect_false(.build_get_output_run(NULL))
  expect_false(.build_get_output_run("dev"))
})

# Test .build_ensure_version
test_that(".build_ensure_version creates VERSION file when missing", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Remove both VERSION and DESCRIPTION
      version_path <- .path_get("VERSION")
      desc_path <- .path_get("DESCRIPTION")
      if (file.exists(version_path)) {
        file.remove(version_path)
      }
      if (file.exists(desc_path)) {
        file.remove(desc_path)
      }

      # Function should create VERSION with 0.0.1
      .build_ensure_version()
      expect_true(file.exists(version_path))
      expect_identical(projr_version_get(), "0.0.1")
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_ensure_version does nothing when VERSION exists", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Set version to something specific
      projr_version_set("1.2.3")

      # Function should not change version
      .build_ensure_version()
      expect_identical(projr_version_get(), "1.2.3")
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_ensure_version does nothing when DESCRIPTION exists", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Remove VERSION but keep DESCRIPTION
      version_path <- .path_get("VERSION")
      if (file.exists(version_path)) {
        file.remove(version_path)
      }

      # Set version in DESCRIPTION
      desc::desc_set_version("2.3.4")

      # Function should not create VERSION or change version
      .build_ensure_version()
      expect_false(file.exists(version_path))
      expect_identical(projr_version_get(), "2.3.4")
    },
    quiet = TRUE,
    force = TRUE
  )
})

# Test .build_post_dev
test_that(".build_post_dev appends dev component after production build", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = TRUE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Disable git operations for this test
      .yml_git_set_commit(FALSE, TRUE, NULL)
      .yml_git_set_push(FALSE, TRUE, NULL)

      # Set initial version
      projr_version_set("1.0.0")

      # Create version list (simulating post-build state)
      version_run_on_list <- list(
        version_run_on = "1.0.0",
        version_post = "1.0.0"
      )

      # Call .build_post_dev with production build
      .build_post_dev(
        bump_component = "patch",
        version_run_on_list = version_run_on_list,
        msg = "test"
      )

      # Version should now have dev component
      current_version <- projr_version_get()
      expect_true(grepl("-", current_version))
      expect_true(grepl("^1\\.0\\.0-", current_version))
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_post_dev leaves the dev version uncommitted", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = TRUE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      .yml_git_set_commit(TRUE, TRUE, NULL)
      .yml_git_set_push(FALSE, TRUE, NULL)
      projr_version_set("1.0.0")
      .git_commit_all(msg = "Build v1.0.0: test", add_untracked = TRUE)
      head_before <- gert::git_log(max = 1)$commit[[1]]

      .build_post_dev(
        bump_component = "patch",
        version_run_on_list = list(desc = list(success = "1.0.0")),
        msg = "test"
      )

      expect_identical(projr_version_get(), "1.0.0-1")
      expect_identical(gert::git_log(max = 1)$commit[[1]], head_before)
      # The bump stays in the working tree (DESCRIPTION here; VERSION in a
      # project without one).
      expect_true(any(
        c("VERSION", "DESCRIPTION") %in% gert::git_status()$file
      ))
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".build_post_dev skips dev bump for dev builds", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Set initial dev version
      projr_version_set("1.0.0-1")
      initial_version <- projr_version_get()

      # Create version list
      version_run_on_list <- list(
        version_run_on = "1.0.0-1",
        version_post = "1.0.0-1"
      )

      # Call .build_post_dev with dev build (NULL bump_component)
      result <- .build_post_dev(
        bump_component = NULL,
        version_run_on_list = version_run_on_list,
        msg = "test"
      )

      # Should return FALSE and not change version
      expect_false(result)
      expect_identical(projr_version_get(), initial_version)
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that("development builds preserve an existing version on success and failure", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  usethis::with_project(
    project,
    {
      writeLines(
        c(
          "directories: {cache: {path: cache}, output: {path: output-@version}}",
          "dev: {scripts: [analysis.R]}"
        ),
        "_projr.yml"
      )
      description <- c(
        "Package: analysis",
        "Version: 1.2.3",
        "Title: Example",
        "Description: An example",
        "  spanning two lines."
      )
      writeLines(description, "DESCRIPTION")
      writeBin(charToRaw("9.8.7"), "VERSION")
      writeLines(
        'writeLines(projr::projr_path_get_dir("output", safe = FALSE), "result")',
        "analysis.R"
      )
      # A versioned DESCRIPTION takes precedence over a differing root VERSION.
      local_mocked_bindings(projr_version_set = function(...) {
        stop("unexpected version write")
      })
      expect_warning(
        projr_build_dev(bump = TRUE, project = "."),
        "Remove bump = TRUE"
      )
      expect_identical(readLines("result"), "output-v1.2.3")
      writeLines('stop("script failure")', "analysis.R")
      expect_error(projr_build_dev(project = "."), "script failure")
      expect_identical(readLines("DESCRIPTION"), description)
      expect_identical(readBin("VERSION", "raw", 100L), charToRaw("9.8.7"))
      expect_false(dir.exists(".projr/manifests"))
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that("a first development build and its log work without a project version", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  usethis::with_project(
    project,
    {
      writeLines(
        c(
          'path <- projr::projr_path_get_cache_build("result", create = TRUE)',
          'writeLines("finished", path)'
        ),
        "analysis.R"
      )
      projr_build_dev(project = ".")
      expect_identical(
        readLines(projr_path_get_cache_build("result")),
        "finished"
      )
      expect_equal(basename(projr_path_get_cache_build_dir()), "dev")
      history <- readLines(".projr/logs/dev/history/builds.md")
      expect_false(any(grepl("**Version**", history, fixed = TRUE)))
      expect_true(file.exists("_projr.yml"))
      expect_false(any(file.exists(c(
        "VERSION",
        ".projr/manifests",
        ".projr/builds",
        ".projr/legacy",
        "BUILDLOG.md",
        "CHANGELOG.md"
      ))))
      expect_error(
        .template_expand("output-@version"),
        "@version requires a project version"
      )
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that("an analysis can list dependencies in DESCRIPTION without a Version field", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  usethis::with_project(
    project,
    {
      description <- charToRaw("Imports: stats\r\n")
      writeBin(description, "DESCRIPTION")
      writeLines(
        c(
          'version <- if (file.exists("VERSION")) projr::projr_version_get() else "none"',
          'writeLines(version, "observed")'
        ),
        "analysis.R"
      )

      projr_build_dev(project = ".")
      expect_identical(readLines("observed"), "none")
      expect_false(file.exists("VERSION"))
      expect_identical(readBin("DESCRIPTION", "raw", 100L), description)

      saved <- charToRaw("v2.3.4")
      writeBin(saved, "VERSION")
      projr_build_dev(project = ".")
      expect_identical(readLines("observed"), "2.3.4")
      expect_identical(readBin("VERSION", "raw", 100L), saved)
      expect_identical(readBin("DESCRIPTION", "raw", 100L), description)

      unlink("VERSION")
      projr_build_patch(project = ".")
      expect_identical(readLines("observed"), "0.0.2")
      expect_identical(readLines("VERSION"), "v0.0.2-1")
      expect_identical(readBin("DESCRIPTION", "raw", 100L), description)
    },
    quiet = TRUE,
    force = TRUE
  )
})

# Test projr_build_dev with profile parameter
test_that("projr_build_dev profile parameter works", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Set a profile-specific path configuration
      projr_yml_dir_path_set("output", "_output_test", "test-profile")

      # Build with profile
      old_profile <- Sys.getenv("PROJR_PROFILE", unset = "")
      projr_build_dev(profile = "test-profile")
      current_profile <- Sys.getenv("PROJR_PROFILE", unset = "")

      # Profile should be reset after build
      expect_identical(current_profile, old_profile)
    },
    quiet = TRUE,
    force = TRUE
  )
})

# Test clear_output parameter with projr_build_dev
test_that("projr_build_dev respects clear_output parameter", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  usethis::with_project(
    path = dir_test,
    code = {
      # Test that clear_output="never" doesn't error and completes build
      expect_no_error({
        projr_build_dev(clear_output = "never")
      })

      # Test that clear_output="pre" works
      expect_no_error({
        projr_build_dev(clear_output = "pre")
      })

      # Test that clear_output="post" works
      expect_no_error({
        projr_build_dev(clear_output = "post")
      })
    },
    quiet = TRUE,
    force = TRUE
  )
})
