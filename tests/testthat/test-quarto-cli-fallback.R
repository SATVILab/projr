test_that(".build_quarto_cli_args maps quarto_render options to CLI flags", {
  skip_if(.is_test_select())
  cli <- .build_quarto_cli_args(list(
    input = "report.qmd",
    output_format = "html",
    output_file = "out.html",
    execute = TRUE,
    execute_params = list(alpha = 0.5, label = "run1"),
    execute_dir = "work",
    cache = FALSE,
    metadata = list(title = "Custom Title"),
    profile = c("site-a", "print"),
    quiet = TRUE,
    as_job = FALSE,
    quarto_args = c("-M", "embed-resources:true"),
    pandoc_args = c("--toc")
  ))
  on.exit(unlink(cli$temp_files), add = TRUE)

  expect_identical(cli$args[1:2], c("render", "report.qmd"))
  expect_true(all(c("--to", "html") %in% cli$args))
  expect_true(all(c("--output", "out.html") %in% cli$args))
  expect_true("--execute" %in% cli$args)
  expect_true("--no-cache" %in% cli$args)
  expect_true("--quiet" %in% cli$args)
  expect_true(all(c("--profile", "site-a,print") %in% cli$args))
  expect_true(all(c("-M", "embed-resources:true", "--toc") %in% cli$args))
  expect_false(any(grepl("as_job", cli$args)))

  params_idx <- match("--execute-params", cli$args)
  expect_false(is.na(params_idx))
  params_yml <- yaml::read_yaml(cli$args[[params_idx + 1L]])
  expect_identical(params_yml$alpha, 0.5)
  expect_identical(params_yml$label, "run1")

  meta_idx <- match("--metadata-file", cli$args)
  expect_false(is.na(meta_idx))
  meta_yml <- yaml::read_yaml(cli$args[[meta_idx + 1L]])
  expect_identical(meta_yml$title, "Custom Title")

  expect_error(
    .build_quarto_cli_args(list(input = "a.qmd", bogus_opt = TRUE)),
    "Unsupported Quarto CLI option"
  )
})

test_that("Quarto dependency checks accept either R package or CLI and error when neither exists", {
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      writeLines(
        c(
          "directories: {cache: {path: _tmp}, docs: {path: docs}}",
          "build: {scripts: [report.qmd], readme: false, git: false}"
        ),
        "_projr.yml"
      )
      writeLines(c("---", "title: Test", "---", "", "Hello"), "report.qmd")

      # CLI available, R package unavailable -> accepted
      local_mocked_bindings(
        .build_quarto_pkg_available = function() FALSE,
        .build_quarto_path = function() "/fake/bin/quarto"
      )
      expect_true(.build_quarto_available())
      expect_true(.build_quarto_require())
      status_cli <- projr_build_check_packages()
      expect_true(status_cli$available)

      # Neither R package nor CLI available -> clear error & missing reported
      local_mocked_bindings(
        .build_quarto_pkg_available = function() FALSE,
        .build_quarto_path = function() ""
      )
      expect_false(.build_quarto_available())
      expect_error(
        .build_quarto_require(),
        "QUARTO_PATH.*quarto"
      )
      status_none <- projr_build_check_packages()
      expect_false(status_none$available)
      expect_true("quarto" %in% status_none$missing)
    }
  )
})

test_that("QUARTO_PATH overrides Quarto CLI discovery", {
  skip_if(.is_test_select())
  fake_bin <- withr::local_tempfile(pattern = "fake-quarto-")
  writeLines("#!/bin/sh", fake_bin)
  local_mocked_bindings(.build_quarto_pkg_available = function() FALSE)
  withr::with_envvar(c(QUARTO_PATH = fake_bin), {
    expect_identical(.build_quarto_path(), fake_bin)
  })
})

test_that("Quarto CLI fallback renders standalone qmd, notebook, and project without quarto R package", {
  skip_if(.is_test_select())
  skip_if(.is_test_cran())
  skip_if(!nzchar(unname(Sys.which("quarto"))), "Quarto CLI not available")

  local_mocked_bindings(.build_quarto_pkg_available = function() FALSE)

  # 1. Standalone .qmd with output_file, metadata, and execute_params
  dir_qmd <- withr::local_tempdir()
  usethis::with_project(
    path = dir_qmd,
    force = TRUE,
    quiet = TRUE,
    code = {
      writeLines(
        c(
          "directories: {cache: {path: _tmp}, docs: {path: docs}}",
          "build: {scripts: [report.qmd], readme: false, git: false}"
        ),
        "_projr.yml"
      )
      writeLines(
        c(
          "---",
          "title: Standalone CLI",
          "format: html",
          "params:",
          "  label: default-label",
          "---",
          "",
          "```{r}",
          "cat('PARAM:', params$label)",
          "```"
        ),
        "report.qmd"
      )
      expect_true(projr_build_dev(
        project = dir_qmd,
        args_engine = list(
          output_file = "custom-report.html",
          metadata = list(subtitle = "CLI Fallback Subtitle"),
          execute_params = list(label = "cli-param-value"),
          quiet = TRUE
        )
      ))
      out_html <- file.path(
        projr_path_get_dir("docs", safe = TRUE),
        "custom-report.html"
      )
      expect_true(file.exists(out_html))
      html_text <- paste(readLines(out_html, warn = FALSE), collapse = "\n")
      expect_match(html_text, "CLI Fallback Subtitle", fixed = TRUE)
      expect_match(html_text, "cli-param-value", fixed = TRUE)
    }
  )

  # 2. Jupyter notebook (.ipynb)
  dir_nb <- withr::local_tempdir()
  usethis::with_project(
    path = dir_nb,
    force = TRUE,
    quiet = TRUE,
    code = {
      writeLines(
        c(
          "directories: {cache: {path: _tmp}, docs: {path: docs}}",
          "build: {scripts: [analysis.ipynb], execute-notebooks: false, readme: false, git: false}"
        ),
        "_projr.yml"
      )
      nb <- list(
        cells = list(list(
          cell_type = "markdown",
          metadata = stats::setNames(list(), character()),
          source = list(
            "# Notebook CLI Render\n",
            "\n",
            "Rendered via Quarto CLI."
          )
        )),
        metadata = list(
          kernelspec = list(
            display_name = "Python 3",
            language = "python",
            name = "python3"
          )
        ),
        nbformat = 4L,
        nbformat_minor = 5L
      )
      jsonlite::write_json(nb, "analysis.ipynb", auto_unbox = TRUE)
      expect_true(projr_build_dev(
        project = dir_nb,
        args_engine = list(quiet = TRUE)
      ))
      out_nb <- file.path(
        projr_path_get_dir("docs", safe = TRUE),
        "analysis.html"
      )
      expect_true(file.exists(out_nb))
      nb_text <- paste(readLines(out_nb, warn = FALSE), collapse = "\n")
      expect_match(nb_text, "Rendered via Quarto CLI", fixed = TRUE)
    }
  )

  # 3. Quarto project with profile
  dir_proj <- withr::local_tempdir()
  usethis::with_project(
    path = dir_proj,
    force = TRUE,
    quiet = TRUE,
    code = {
      writeLines(
        c(
          "directories: {cache: {path: _tmp}, docs: {path: docs}}",
          "build: {readme: false, git: false}"
        ),
        "_projr.yml"
      )
      writeLines(
        c(
          "project:",
          "  type: default",
          "  output-dir: _site"
        ),
        "_quarto.yml"
      )
      writeLines(
        c(
          "subtitle: Alt Profile Subtitle"
        ),
        "_quarto-alt.yml"
      )
      writeLines(
        c(
          "---",
          "title: Project CLI",
          "format: html",
          "---",
          "",
          "Project body."
        ),
        "index.qmd"
      )
      expect_true(projr_build_dev(
        project = dir_proj,
        args_engine = list(profile = "alt", quiet = TRUE)
      ))
      out_proj <- file.path(
        projr_path_get_dir("docs", safe = TRUE),
        "index.html"
      )
      expect_true(file.exists(out_proj))
      proj_text <- paste(readLines(out_proj, warn = FALSE), collapse = "\n")
      expect_match(proj_text, "Alt Profile Subtitle", fixed = TRUE)
    }
  )
})
