test_that("Quarto staging preserves authored YAML types and restores the original bytes", {
  withr::local_dir(withr::local_tempdir())
  writeLines("directories: {docs: {path: published}}", "_projr.yml")
  writeLines(
    c(
      "# Keep this comment",
      "project: {type: website, output-dir: _site, render: [index.qmd]}",
      "website:",
      "  navbar: {left: [{text: Home, href: index.qmd}]}",
      "  search: false",
      "format: {html: {toc: true}}"
    ),
    "_quarto.yaml"
  )
  original <- .config_file_bytes("_quarto.yaml")
  engines <- list(quarto_project = NULL)
  restore <- .build_engines_backup_project(engines)
  .build_engines_override_project(engines, restore)
  staged <- .quarto_read("_quarto.yaml")
  expect_identical(staged$project$render, list("index.qmd"))
  expect_identical(
    staged$website$navbar$left,
    list(list(text = "Home", href = "index.qmd"))
  )
  expect_false(staged$website$search)
  expect_true(staged$format$html$toc)
  path <- staged$project[["output-dir"]]
  expect_identical(path, .dir_get_label_staged_path("docs"))
  local_mocked_bindings(
    .build_quarto_require = function() NULL,
    .build_quarto_render = function(args) {
      expect_identical(args$quarto_args, c("--output-dir", path))
    }
  )
  expect_null(.build_engine_quarto_project(list(execute = FALSE)))
  restore()
  expect_identical(.config_file_bytes("_quarto.yaml"), original)
  expect_false(file.exists("_quarto.yml"))
})
