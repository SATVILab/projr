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
