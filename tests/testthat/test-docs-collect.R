test_that("docs collection needs an explicit boolean", {
  withr::local_dir(withr::local_tempdir())
  writeLines("build: {docs-collect: no-thanks}", "_projr.yml")
  expect_error(projr_yml_check(), "build.docs-collect")
})

test_that("native standalone outputs are available to hooks without a docs label", {
  skip_if_not_installed("rmarkdown")
  skip_if_not(rmarkdown::pandoc_available())
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines(
    c(
      "directories: {output: {path: results}}",
      "build:",
      "  git: false",
      "  docs-collect: false",
      "  steps: report.Rmd",
      "  hooks: {post-output: select.R}",
      "dev: {hooks: {post-output: select.R}}"
    ),
    "_projr.yml"
  )
  writeLines(
    c("---", "output: html_document", "---", "Native report"),
    "report.Rmd"
  )
  writeLines(
    'stopifnot(file.copy("report.html", "selected.html", overwrite = TRUE))',
    "select.R"
  )
  for (build in list(projr_build_dev, projr_build_patch)) {
    expect_true(build(project = root))
    expect_true(file.exists("report.html"))
    expect_true(file.exists("selected.html"))
    expect_false(dir.exists("docs"))
    unlink(c("report.html", "selected.html"))
  }
})

test_that("native Quarto projects leave existing docs out of clearing and publication", {
  skip_if_not(nzchar(Sys.which("quarto")))
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines(
    c(
      "directories:",
      "  output: {path: results, include: [docs]}",
      "  docs: {path: old-docs}",
      "remotes: {local: {store: {path: archive}}}",
      "build:",
      "  git: false",
      "  docs-collect: false",
      "  clear-output: post",
      "  steps: index.qmd",
      "  dest: {store: {content: [output, docs]}}",
      "  hooks: {post-output: select.R}",
      "dev: {hooks: {post-output: select.R}}"
    ),
    "_projr.yml"
  )
  dir.create("old-docs")
  writeLines("keep", "old-docs/old.txt")
  writeLines(
    c("project:", "  type: website", "  output-dir: site"),
    "_quarto.yml"
  )
  writeLines(c("---", "title: Native report", "---", "Hello"), "index.qmd")
  writeLines(
    c(
      'target <- projr::projr_path_get("output", "selected.html")',
      'stopifnot(file.copy("site/index.html", target, overwrite = TRUE))'
    ),
    "select.R"
  )
  for (build in list(projr_build_dev, projr_build_patch)) {
    expect_true(build(project = root))
    expect_true(file.exists("site/index.html"))
    expect_identical(readLines("old-docs/old.txt"), "keep")
    expect_identical(list.files("old-docs"), "old.txt")
    unlink("site", recursive = TRUE)
  }
  expect_true(file.exists("results/selected.html"))
  expect_false(dir.exists("results/docs"))
  expect_false(dir.exists(".projr/manifests/docs"))
  expect_identical(names(.reproduce_baseline("0.0.1", "store")), "output")
  archived <- list.files("archive", recursive = TRUE)
  expect_true(any(grepl("selected.html$", archived)))
  expect_false(any(grepl("old.txt$|^docs/", archived)))
})
