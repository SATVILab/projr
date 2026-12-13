# Tests for .build_copy_docs with scripts parameter
# =================================================

test_that(".build_copy_docs uses scripts parameter to detect engine (qmd)", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)

  usethis::with_project(
    path = dir_test,
    code = {
      # Create a bookdown project configuration (_bookdown.yml)
      # This would normally make .engine_get_auto() return "bookdown"
      writeLines(c('book_filename: "mybook"'), "_bookdown.yml")

      # Create a .qmd file that we want to build
      qmd_file <- "test.qmd"
      writeLines(
        c(
          "---",
          "title: Test",
          "format: html",
          "---",
          "",
          "# Test Content"
        ),
        qmd_file
      )

      # Simulate building this qmd file (create output file)
      writeLines("<html><body>Test</body></html>", "test.html")

      # Call .build_copy_docs with scripts parameter
      # Should use quarto_document engine, not bookdown
      withr::local_envvar(c(PROJR_OUTPUT_LEVEL = "std"))
      expect_message(
        .build_copy_docs(output_run = FALSE, engines = .engines_get(qmd_file)),
        "Collected 1 rendered document in"
      )

      # Check that the HTML file was copied to docs directory
      docs_dir <- projr_path_get_dir("docs", safe = TRUE)
      expect_true(file.exists(file.path(docs_dir, "test.html")))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that(".build_copy_docs uses scripts parameter to detect engine (Rmd)", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)

  usethis::with_project(
    path = dir_test,
    code = {
      unlink("_bookdown.yml")
      # Create a _quarto.yml file
      # This would normally make .engine_get_auto() return "quarto_project"
      writeLines(
        c(
          "project:",
          "  type: website"
        ),
        "_quarto.yml"
      )

      # Create an .Rmd file that we want to build
      rmd_file <- "test.Rmd"
      writeLines(
        c(
          "---",
          "title: Test",
          "output: html_document",
          "---",
          "",
          "# Test Content"
        ),
        rmd_file
      )

      # Simulate building this Rmd file (create output file)
      writeLines("<html><body>Test</body></html>", "test.html")

      # Call .build_copy_docs with scripts parameter
      # Should use rmd engine, not quarto_project
      withr::local_envvar(c(PROJR_OUTPUT_LEVEL = "std"))
      expect_message(
        .build_copy_docs(output_run = FALSE, engines = .engines_get(rmd_file)),
        "Collected 1 rendered document in"
      )

      # Check that the HTML file was copied to docs directory
      docs_dir <- projr_path_get_dir("docs", safe = TRUE)
      expect_true(file.exists(file.path(docs_dir, "test.html")))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that(".build_copy_docs with NULL scripts uses project configuration", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)

  usethis::with_project(
    path = dir_test,
    code = {
      # Create a bookdown project
      writeLines(c('book_filename: "mybook"'), "_bookdown.yml")

      # Call .build_copy_docs with NULL scripts (default behavior)
      # Should use bookdown engine from project configuration
      # This should work without error even if no files exist
      expect_silent(.build_copy_docs(output_run = FALSE))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that(".build_copy_docs with empty scripts vector skips document collection", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)

  usethis::with_project(
    path = dir_test,
    code = {
      # Create a quarto project
      writeLines(
        c(
          "project:",
          "  type: website"
        ),
        "_quarto.yml"
      )

      # Call .build_copy_docs with empty scripts vector
      # Should skip document collection
      expect_silent(.build_copy_docs(output_run = FALSE, engines = list()))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that(".build_copy propagates scripts parameter correctly", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)

  usethis::with_project(
    path = dir_test,
    code = {
      # Create a bookdown config but build a qmd file
      writeLines(c('book_filename: "mybook"'), "_bookdown.yml")

      # Create test files
      qmd_file <- "test.qmd"
      writeLines(
        c(
          "---",
          "title: Test",
          "format: html",
          "---",
          "",
          "# Test Content"
        ),
        qmd_file
      )
      writeLines("<html><body>Test</body></html>", "test.html")

      # Mock version list
      version_run_on_list <- list()

      # Call .build_copy with scripts parameter
      # Should pass scripts to .build_copy_docs
      withr::local_envvar(c(PROJR_OUTPUT_LEVEL = "std"))
      expect_message(
        .build_copy(
          output_run = FALSE,
          bump_component = "dev",
          version_run_on_list = version_run_on_list,
          engines = .engines_get(qmd_file)
        ),
        "Collected 1 rendered document in"
      )

      # Check that HTML file was copied using quarto engine
      docs_dir <- projr_path_get_dir("docs", safe = TRUE)
      expect_true(file.exists(file.path(docs_dir, "test.html")))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("mixed standalone documents collect the outputs requested for each engine", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(
    git = FALSE,
    set_env_var = TRUE,
    rm_engine = TRUE
  )

  usethis::with_project(
    dir_test,
    {
      unlink("_output.yml")
      writeLines(
        c(
          "---",
          "output:",
          "  html_document:",
          "    self_contained: false",
          "---",
          "",
          "# Test"
        ),
        "report.Rmd"
      )
      writeLines("# Quarto report", "summary.qmd")
      config <- .yml_get("default")
      config$directories$`docs-html` <- list(
        path = "html-reports",
        documents = "report.Rmd"
      )
      config$directories$`docs-markdown` <- list(
        path = "markdown-reports",
        documents = "summary.qmd"
      )
      yaml::write_yaml(config, "_projr.yml")
      projr_build_dev(
        scripts = c("report.Rmd", "summary.qmd"),
        args_engine = list(
          rmd = list(
            output_file = "renamed.html",
            output_dir = "rendered",
            quiet = TRUE
          ),
          quarto_document = list(
            output_format = "gfm",
            output_file = "brief.md"
          )
        )
      )

      docs <- projr_path_get_dir("docs-markdown", safe = TRUE)
      html <- projr_path_get_dir("docs-html", safe = TRUE)
      expect_true(file.exists(file.path(html, "renamed.html")))
      expect_true(dir.exists(file.path(html, "renamed_files")))
      expect_false(file.exists("rendered/renamed.html"))
      expect_true(any(grepl(
        "Quarto report",
        readLines(file.path(docs, "brief.md"))
      )))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("documents sharing a basename keep their companion assets in separate folders", {
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(rm_engine = TRUE)
  usethis::with_project(dir_test, {
    outputs <- lapply(c("first", "second"), function(folder) {
      dir.create(file.path(folder, "report_files"), recursive = TRUE)
      writeLines(folder, file.path(folder, "report.html"))
      writeLines(folder, file.path(folder, "report_files", "plot.txt"))
      file.path(folder, c("report.html", "report_files"))
    })
    withr::local_envvar(c(PROJR_OUTPUT_LEVEL = "std"))
    expect_message(
      .build_copy_docs(
        FALSE,
        stats::setNames(outputs, c("document_output", "document_output"))
      ),
      "Collected 2 rendered documents in"
    )
    docs <- projr_path_get_dir("docs", safe = TRUE)
    for (folder in c("first", "second")) {
      expect_identical(
        readLines(file.path(docs, folder, "report.html")),
        folder
      )
      expect_identical(
        readLines(file.path(docs, folder, "report_files", "plot.txt")),
        folder
      )
    }

    writeLines("project page", file.path(docs, "index.html"))
    writeLines("standalone", "second/index.html")
    .build_copy_docs(
      FALSE,
      list(quarto_project = NULL, document_output = "second/index.html")
    )
    expect_identical(readLines(file.path(docs, "index.html")), "project page")
    expect_identical(
      readLines(file.path(docs, "second", "index.html")),
      "standalone"
    )

    writeLines("conflicting root page", "index.html")
    expect_error(
      .build_copy_docs(
        FALSE,
        list(quarto_project = NULL, document_output = "index.html")
      ),
      "distinct output filenames"
    )
    expect_identical(readLines(file.path(docs, "index.html")), "project page")
  })
})

test_that("post-build clearing preserves a document rendered into its final directory", {
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(rm_engine = TRUE)
  usethis::with_project(dir_test, {
    withr::local_envvar(PROJR_BUILD_UUID = "clear-docs-in-place-test")
    docs <- projr_path_get_dir("docs", safe = FALSE)
    stale <- file.path(docs, "stale.html")
    writeLines("stale", stale)
    .build_clear_post_record("docs")
    output <- file.path(docs, "rendered.html")
    writeLines("in place", output)
    .build_clear_post_safe(output_run = TRUE, clear_output = "post")
    withr::local_envvar(c(PROJR_OUTPUT_LEVEL = "std"))
    expect_message(
      .build_copy_docs(TRUE, list(document_output = output)),
      "Collected 1 rendered document in"
    )
    expect_false(file.exists(stale))
    expect_identical(readLines(output), "in place")
  })
})

test_that("standalone documents and their assets go to their configured docs labels", {
  skip_if(.is_test_select())
  skip_if_not_installed("rmarkdown")
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    config <- list(
      directories = list(
        docs = list(path = "published/default", documents = "public/*.Rmd"),
        `docs-public` = list(
          path = "published/public",
          documents = "public/*.Rmd"
        ),
        `docs-team` = list(path = "published/team", documents = "team/*.Rmd")
      ),
      build = list(
        git = FALSE,
        renv = FALSE,
        scripts = c("public/report.Rmd", "team/report.Rmd", "summary.Rmd")
      )
    )
    yaml::write_yaml(config, "_projr.yml")
    writeLines("0.0.1-1", "VERSION")
    fs::dir_create(c("public", "team"))
    file.create(config$build$scripts)
    renders <- character()
    local_mocked_bindings(
      .build_engine = function(scripts, ...) {
        renders <<- c(renders, as.character(fs::path_rel(scripts)))
        html <- sub("[.]Rmd$", ".html", scripts)
        assets <- sub("[.]Rmd$", "_files", scripts)
        fs::dir_create(assets)
        writeLines(dirname(fs::path_rel(scripts)), html)
        writeLines("figure", file.path(assets, "figure.txt"))
        c(html, assets)
      }
    )

    projr_build_dev(project = root)
    labels <- c("docs-public", "docs-team")
    for (label in labels) {
      docs <- projr_path_get_dir(label)
      expect_identical(
        readLines(file.path(docs, "report.html")),
        sub("^docs-", "", label)
      )
      expect_true(file.exists(file.path(docs, "report_files", "figure.txt")))
      expect_false(dir.exists(projr_path_get_dir(
        label,
        safe = FALSE,
        create = FALSE
      )))
    }
    expect_true(file.exists(projr_path_get(
      "docs",
      "summary.html",
      create = FALSE
    )))
    general <- projr_path_get_dir("docs")
    expect_identical(readLines(file.path(general, "report.html")), "public")
    expect_true(file.exists(file.path(general, "report_files", "figure.txt")))
    expect_identical(renders, config$build$scripts)

    for (label in labels) {
      writeLines("stale", projr_path_get(label, "old.html", safe = FALSE))
    }
    projr_build_patch(
      "Route rendered documents",
      project = root,
      clear_output = "post"
    )
    for (label in labels) {
      docs <- projr_path_get_dir(label, safe = FALSE)
      expect_setequal(list.files(docs), c("report.html", "report_files"))
      expect_true(file.exists(file.path(
        ".projr",
        "manifests",
        label,
        "versions.csv"
      )))
    }
    expect_true(file.exists("published/default/summary.html"))
    expect_identical(readLines("published/default/report.html"), "public")
    expect_true(file.exists("published/default/report_files/figure.txt"))
    expect_identical(renders, rep(config$build$scripts, 2L))
  })
})

test_that("Quarto Markdown outputs are collected with the rendered extension", {
  skip_if(.is_test_select())
  for (format in c("gfm", "commonmark", "markdown_strict")) {
    expect_identical(
      .build_copy_docs_quarto_paths_get(
        list(format = format),
        "reports/report.qmd"
      ),
      c("reports/report_files", "reports/report.md")
    )
  }
})
