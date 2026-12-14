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
  expect_true(.reproduce_compare(.reproduce_baseline("0.0.1", "store"))$exact)
  archived <- list.files("archive", recursive = TRUE)
  expect_true(any(grepl("selected.html$", archived)))
  expect_false(any(grepl("old.txt$|^docs/", archived)))
})

test_that("native project renderers cannot replace raw inputs or scripts", {
  withr::local_dir(withr::local_tempdir())
  writeLines(
    c(
      "directories: {raw-data: {path: incoming}}",
      "build: {docs-collect: false, git: false, hooks: {pre: pre.R}}"
    ),
    "_projr.yml"
  )
  dir.create("incoming")
  writeLines("keep", "incoming/old.txt")
  writeLines("file.create('ran')", "pre.R")
  writeLines("project: {type: website, output-dir: incoming}", "_quarto.yml")
  writeLines("Report", "index.qmd")
  expect_error(projr_build_patch(project = getwd()), "overlaps raw input")
  expect_false(file.exists("ran"))
  writeLines("project: {type: website, output-dir: site}", "_quarto.yml")
  writeLines("project: {output-dir: incoming}", "_quarto-risk.yml")
  expect_error(
    .build_native_project_check("quarto_project", list(profile = "risk")),
    "overlaps raw input"
  )
  expect_error(
    .build_native_project_check("bookdown", list(output_dir = "incoming")),
    "overlaps raw input"
  )
  expect_error(
    .build_native_project_check(
      "bookdown",
      list(output_dir = "reports"),
      "reports/run.R"
    ),
    "protected"
  )
  expect_identical(readLines("incoming/old.txt"), "keep")
})

test_that("inactive docs cannot be cleared or included through another output", {
  withr::local_dir(withr::local_tempdir())
  dir.create("results/docs", recursive = TRUE)
  writeLines("old", "results/docs/old.txt")
  config <- c(
    "directories:",
    "  output: {path: results, include: [docs]}",
    "  docs: {path: results/docs}",
    "build: {steps: [], git: false, docs-collect: false, clear-output: pre}"
  )
  writeLines(config, "_projr.yml")
  expect_error(projr_build_patch(project = getwd()), "overlaps directory")
  writeLines(sub("results/docs", "old-docs", config), "_projr.yml")
  expect_error(projr_build_patch(project = getwd()), "previous docs copy")
  expect_identical(readLines("results/docs/old.txt"), "old")
})

test_that("native collection opt-out still rejects duplicate renderer destinations", {
  withr::local_dir(withr::local_tempdir())
  writeLines("build: {docs-collect: false}", "_projr.yml")
  writeLines("rendered", "report.html")
  expect_error(
    .build_copy(
      FALSE,
      NULL,
      NULL,
      engines = list(
        document_output = "report.html",
        document_output = "report.html"
      )
    ),
    "share a destination"
  )
})
