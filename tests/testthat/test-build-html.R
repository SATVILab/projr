test_that("standalone Quarto HTML embeds its resources unless told otherwise", {
  skip_if(.is_test_select())
  skip_if_not_installed("quarto")
  skip_if(is.null(quarto::quarto_path()))
  withr::local_dir(withr::local_tempdir())
  yaml::write_yaml(list(directories = list()), "_projr.yml")
  grDevices::png("figure.png", width = 200, height = 200)
  graphics::plot.new()
  grDevices::dev.off()
  write_doc <- function(front = character()) {
    writeLines(
      c("---", "title: Report", front, "---", "", "![](figure.png)"),
      "report.qmd"
    )
  }
  rendered <- function() {
    unlink(c("report.html", "report_files"), recursive = TRUE)
    expect_null(.build_engine_qmd("report.qmd", list()))
    html <- paste(readLines("report.html", warn = FALSE), collapse = "\n")
    grepl("data:image/png;base64", html, fixed = TRUE)
  }

  write_doc()
  expect_true(rendered())
  expect_false(dir.exists("report_files"))

  # The document's own choice wins.
  write_doc(c("format:", "  html:", "    embed-resources: false"))
  expect_false(rendered())

  # And the setting turns it off.
  write_doc()
  yaml::write_yaml(
    list(directories = list(), settings = list("self-contained-html" = FALSE)),
    "_projr.yml"
  )
  expect_false(rendered())
})

test_that("embedding is added only when nothing else sets it", {
  skip_if(.is_test_select())
  withr::local_dir(withr::local_tempdir())
  yaml::write_yaml(list(directories = list()), "_projr.yml")
  writeLines(c("---", "title: Report", "---"), "plain.qmd")
  writeLines(c("---", "self-contained: true", "---"), "own.qmd")
  args <- .build_quarto_embed_args("plain.qmd", list(input = "plain.qmd"))
  expect_identical(args$quarto_args, c("-M", "embed-resources:true"))
  expect_null(.build_quarto_embed_args("own.qmd", list())$quarto_args)
  given <- list(quarto_args = c("-M", "embed-resources:false"))
  expect_identical(.build_quarto_embed_args("plain.qmd", given), given)
  yaml::write_yaml(
    list(directories = list(), settings = list("self-contained-html" = "yes")),
    "_projr.yml"
  )
  expect_error(projr_yml_check(), class = "projr_config_error")
})

test_that("R Markdown self-contained-html helper respects setting, YAML, args_engine and format", {
  skip_if(.is_test_select())
  withr::local_dir(withr::local_tempdir())
  writeLines(c("---", "title: Plain", "---"), "plain.Rmd")
  writeLines(
    c(
      "---",
      "title: Own",
      "output:",
      "  html_document:",
      "    self_contained: true",
      "---"
    ),
    "own.Rmd"
  )
  writeLines(c("---", "title: PDF", "output: pdf_document", "---"), "pdf.Rmd")
  writeLines(
    c("---", "title: Notebook", "output: html_notebook", "---"),
    "nb.Rmd"
  )

  # Default (true): unchanged
  yaml::write_yaml(list(directories = list()), "_projr.yml")
  expect_null(
    .build_rmd_embed_args("plain.Rmd", list(input = "plain.Rmd"))$output_options
  )

  # self-contained-html: false sets self_contained = FALSE for standalone HTML
  yaml::write_yaml(
    list(directories = list(), settings = list("self-contained-html" = FALSE)),
    "_projr.yml"
  )
  args <- .build_rmd_embed_args("plain.Rmd", list(input = "plain.Rmd"))
  expect_identical(args$output_options$self_contained, FALSE)

  # Document YAML takes precedence
  expect_null(
    .build_rmd_embed_args("own.Rmd", list(input = "own.Rmd"))$output_options
  )

  # args_engine takes precedence
  given <- list(
    input = "plain.Rmd",
    output_options = list(self_contained = TRUE)
  )
  expect_identical(.build_rmd_embed_args("plain.Rmd", given), given)

  # Non-HTML and unsupported formats are untouched
  expect_null(
    .build_rmd_embed_args("pdf.Rmd", list(input = "pdf.Rmd"))$output_options
  )
  expect_null(
    .build_rmd_embed_args("nb.Rmd", list(input = "nb.Rmd"))$output_options
  )
  expect_null(
    .build_rmd_embed_args(
      "plain.Rmd",
      list(input = "plain.Rmd", output_format = "pdf_document")
    )$output_options
  )
})

test_that("standalone R Markdown and Quarto collect _files/ when self-contained-html is false", {
  skip_if(.is_test_select())
  skip_if_not_installed("rmarkdown")
  skip_if(!rmarkdown::pandoc_available(), "pandoc not available")

  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  withr::local_dir(project)
  unlink("_output.yml")
  config <- .yml_get("default")

  write_rmd <- function(extra_yaml = character()) {
    writeLines(
      c(
        "---",
        "title: Rmd Report",
        extra_yaml,
        "---",
        "",
        "```{r}",
        "plot(1:5, 1:5)",
        "```"
      ),
      "report-rmd.Rmd"
    )
  }

  # Default (true): self-contained HTML, no _files directory collected
  write_rmd("output: html_document")
  config$build$scripts <- "report-rmd.Rmd"
  config$settings <- NULL
  .yml_set(config)
  projr_build_dev(project = project)
  docs_dir <- projr_path_get_dir("docs", safe = TRUE)
  html_default <- paste(
    readLines(file.path(docs_dir, "report-rmd.html"), warn = FALSE),
    collapse = "\n"
  )
  expect_true(grepl("data:image/png;base64", html_default, fixed = TRUE))
  expect_false(dir.exists(file.path(docs_dir, "report-rmd_files")))

  # settings.self-contained-html: false -> _files/ created and collected
  config$settings <- list("self-contained-html" = FALSE)
  .yml_set(config)
  unlink(docs_dir, recursive = TRUE)
  projr_build_dev(project = project)
  docs_dir <- projr_path_get_dir("docs", safe = TRUE)
  html_ext <- paste(
    readLines(file.path(docs_dir, "report-rmd.html"), warn = FALSE),
    collapse = "\n"
  )
  expect_false(grepl("data:image/png;base64", html_ext, fixed = TRUE))
  expect_true(grepl("report-rmd_files/", html_ext, fixed = TRUE))
  expect_true(dir.exists(file.path(docs_dir, "report-rmd_files")))

  # Document YAML self_contained: true overrides project setting
  write_rmd(c("output:", "  html_document:", "    self_contained: true"))
  unlink(docs_dir, recursive = TRUE)
  projr_build_dev(project = project)
  docs_dir <- projr_path_get_dir("docs", safe = TRUE)
  html_override <- paste(
    readLines(file.path(docs_dir, "report-rmd.html"), warn = FALSE),
    collapse = "\n"
  )
  expect_true(grepl("data:image/png;base64", html_override, fixed = TRUE))
  expect_false(dir.exists(file.path(docs_dir, "report-rmd_files")))

  # Standalone Quarto with settings.self-contained-html: false collects _files/
  if (
    requireNamespace("quarto", quietly = TRUE) &&
      !is.null(quarto::quarto_path())
  ) {
    writeLines(
      c(
        "---",
        "title: Qmd Report",
        "format: html",
        "---",
        "",
        "```{r}",
        "plot(1:5, 1:5)",
        "```"
      ),
      "report-qmd.qmd"
    )
    config$build$scripts <- "report-qmd.qmd"
    config$settings <- list("self-contained-html" = FALSE)
    .yml_set(config)
    unlink(docs_dir, recursive = TRUE)
    projr_build_dev(project = project)
    docs_dir <- projr_path_get_dir("docs", safe = TRUE)
    html_qmd <- paste(
      readLines(file.path(docs_dir, "report-qmd.html"), warn = FALSE),
      collapse = "\n"
    )
    expect_false(grepl("data:image/png;base64", html_qmd, fixed = TRUE))
    expect_true(grepl("report-qmd_files/", html_qmd, fixed = TRUE))
    expect_true(dir.exists(file.path(docs_dir, "report-qmd_files")))
  }
})
