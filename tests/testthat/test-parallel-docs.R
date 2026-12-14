test_that("parallel document validation enforces project boundaries and collisions before hooks", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  dir.create("dir-a")
  dir.create("dir-b")
  file.create(
    "init.R",
    "report.Rmd",
    "report.qmd",
    "other.Rmd",
    "other.qmd",
    "dir-a/same.Rmd",
    "dir-b/same.Rmd",
    "dir-a/same.qmd",
    "dir-b/same.qmd",
    "note.ipynb"
  )
  writeLines('file.create("hook-ran.txt")', "pre.R")

  # Standalone .Rmd and .qmd allowed in parallel groups
  config <- list(
    directories = list(
      docs = list(path = "docs"),
      cache = list(path = "cache")
    ),
    build = list(
      git = FALSE,
      `r-packages` = list(snapshot = FALSE),
      hooks = list(pre = "pre.R"),
      steps = list(list(parallel = c("report.Rmd", "other.qmd")))
    )
  )
  yaml::write_yaml(config, "_projr.yml")
  engines <- .engines_get(.scripts_get(NULL, "patch", NULL))
  expect_identical(names(engines), c("rmd", "quarto_document"))

  # Same basename in different directories is allowed
  config$build$steps <- list(list(
    parallel = c("dir-a/same.Rmd", "dir-b/same.Rmd")
  ))
  yaml::write_yaml(config, "_projr.yml")
  engines <- .engines_get(.scripts_get(NULL, "patch", NULL))
  expect_identical(names(engines), c("rmd", "rmd"))

  # Same document in two branches is rejected
  config$build$steps <- list(list(
    parallel = c("report.Rmd", "./report.Rmd")
  ))
  yaml::write_yaml(config, "_projr.yml")
  expect_error(
    .engines_get(.scripts_get(NULL, "patch", NULL)),
    "repeats script"
  )

  # Same stem in same directory across branches is rejected (colliding intermediates)
  config$build$steps <- list(list(
    parallel = c("report.Rmd", "report.qmd")
  ))
  yaml::write_yaml(config, "_projr.yml")
  expect_error(
    .engines_get(.scripts_get(NULL, "patch", NULL)),
    "colliding intermediate paths"
  )
  expect_error(
    projr_build_dev(project = root),
    "colliding intermediate paths"
  )
  expect_false(file.exists("hook-ran.txt"))

  # Notebooks remain rejected in parallel groups
  config$build$steps <- list(list(
    parallel = c("note.ipynb", "init.R")
  ))
  yaml::write_yaml(config, "_projr.yml")
  expect_error(
    .engines_get(.scripts_get(NULL, "patch", NULL)),
    "standalone R Markdown or Quarto documents"
  )

  # Quarto project members rejected in parallel, standalone Rmd allowed
  writeLines("project:\n  type: default\n", "_quarto.yml")
  config$build$steps <- list(list(
    parallel = c("report.qmd", "init.R")
  ))
  yaml::write_yaml(config, "_projr.yml")
  expect_error(
    .engines_get(.scripts_get(NULL, "patch", NULL)),
    "cannot include Quarto project documents"
  )
  expect_error(
    projr_build_dev(project = root),
    "cannot include Quarto project documents"
  )
  expect_false(file.exists("hook-ran.txt"))

  config$build$steps <- list(list(
    parallel = c("report.Rmd", "other.Rmd")
  ))
  yaml::write_yaml(config, "_projr.yml")
  expect_identical(
    names(.engines_get(.scripts_get(NULL, "patch", NULL))),
    c("rmd", "rmd")
  )
  unlink("_quarto.yml")

  # Bookdown project members rejected in parallel, standalone qmd allowed
  writeLines("book_filename: book\n", "_bookdown.yml")
  config$build$steps <- list(list(
    parallel = c("report.Rmd", "init.R")
  ))
  yaml::write_yaml(config, "_projr.yml")
  expect_error(
    .engines_get(.scripts_get(NULL, "patch", NULL)),
    "cannot include Bookdown project documents"
  )
  config$build$steps <- list(list(
    parallel = c("report.qmd", "other.qmd")
  ))
  yaml::write_yaml(config, "_projr.yml")
  expect_identical(
    names(.engines_get(.scripts_get(NULL, "patch", NULL))),
    c("quarto_document", "quarto_document")
  )
  unlink("_bookdown.yml")
})

test_that("standalone R Markdown documents render sequentially and in parallel with assets, options and collection", {
  skip_if_not_installed("rmarkdown")
  skip_if(!rmarkdown::pandoc_available(), "pandoc not available")

  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  withr::local_dir(project)
  dir.create("dir-a")
  dir.create("dir-b")

  config <- .yml_get("default")
  config$build$steps <- list(
    list(
      parallel = list(
        "report-a.Rmd",
        "report-b.Rmd",
        "dir-a/shared.Rmd",
        "dir-b/shared.Rmd"
      )
    ),
    "combine.R"
  )

  writeLines(
    c(
      "---",
      "title: Report A",
      "output: html_document",
      "params:",
      "  tag: default",
      "---",
      "",
      "```{r}",
      'source("helper.R")',
      'plot_colours <- c(Control = "red")',
      'stopifnot(plot_colour() == "red")',
      'writeLines(as.character(Sys.getpid()), "a.pid")',
      'if (Sys.getenv("OVERLAP") == "yes") {',
      '  deadline <- Sys.time() + 20',
      '  while (!file.exists("b.pid") && Sys.time() < deadline) Sys.sleep(0.05)',
      '  stopifnot(file.exists("b.pid"))',
      "} else {",
      '  stopifnot(!file.exists("b.pid"))',
      "}",
      'cat("TAG_A:", params$tag, "\\n")',
      "plot(1:5, 1:5)",
      'writeLines("a", "a.done")',
      "```"
    ),
    "report-a.Rmd"
  )
  writeLines(
    c(
      "---",
      "title: Report B",
      "output: html_document",
      "params:",
      "  tag: default",
      "---",
      "",
      "```{r}",
      'writeLines(as.character(Sys.getpid()), "b.pid")',
      'if (Sys.getenv("OVERLAP") == "yes") {',
      '  deadline <- Sys.time() + 20',
      '  while (!file.exists("a.pid") && Sys.time() < deadline) Sys.sleep(0.05)',
      '  stopifnot(file.exists("a.pid"))',
      "}",
      'cat("TAG_B:", params$tag, "\\n")',
      'writeLines("b", "b.done")',
      "```"
    ),
    "report-b.Rmd"
  )
  writeLines(
    c(
      "---",
      "title: Shared A",
      "output: html_document",
      "params:",
      "  tag: default",
      "---",
      "",
      "`r paste('DIR_A', params$tag)`"
    ),
    "dir-a/shared.Rmd"
  )
  writeLines(
    c(
      "---",
      "title: Shared B",
      "output: html_document",
      "params:",
      "  tag: default",
      "---",
      "",
      "`r paste('DIR_B', params$tag)`"
    ),
    "dir-b/shared.Rmd"
  )
  writeLines(
    c(
      'stopifnot(file.exists("a.done"), file.exists("b.done"))',
      'writeLines("combined", "combine.done")'
    ),
    "combine.R"
  )

  config$settings[["self-contained-html"]] <- FALSE
  writeLines("plot_colour <- function() plot_colours[[1L]]", "helper.R")
  # The fixture also ships a Bookdown output format. Test standalone HTML.
  unlink("_output.yml")
  # Ignore prediction covers parallel documents
  .yml_set(config)
  projr_ignore_auto()
  gitignore <- readLines(".gitignore", warn = FALSE)
  expect_true(any(grepl("report-a\\.html", gitignore)))
  expect_true(any(grepl("dir-a/shared\\.html", gitignore)))

  for (policy in list(
    NULL,
    list(enabled = TRUE, workers = 1),
    list(enabled = TRUE, workers = 2)
  )) {
    config$settings$parallel <- policy
    .yml_set(config)
    overlap <- identical(policy$workers, 2)
    unlink(c("a.pid", "b.pid", "a.done", "b.done", "combine.done"))
    docs_dir <- projr_path_get_dir("docs", staged = TRUE)
    unlink(docs_dir, recursive = TRUE)

    withr::with_envvar(c(OVERLAP = if (overlap) "yes" else "no"), {
      projr_build_dev(
        args_engine = list(rmd = list(params = list(tag = "custom-tag"))),
        project = project
      )
    })

    expect_true(file.exists("combine.done"))
    if (overlap) {
      expect_false(identical(readLines("a.pid"), readLines("b.pid")))
    }

    docs_dir <- projr_path_get_dir("docs", staged = TRUE)
    expect_true(file.exists(file.path(docs_dir, "report-a.html")))
    for (report in c("report-a", "report-b")) {
      assets <- paste0(report, "_files")
      expect_true(dir.exists(file.path(docs_dir, assets)))
      html <- readLines(
        file.path(docs_dir, paste0(report, ".html")),
        warn = FALSE
      )
      expect_true(any(grepl(paste0(assets, "/"), html, fixed = TRUE)))
    }
    expect_true(file.exists(file.path(docs_dir, "report-b.html")))
    expect_true(file.exists(file.path(docs_dir, "dir-a", "shared.html")))
    expect_true(file.exists(file.path(docs_dir, "dir-b", "shared.html")))
    expect_true(any(grepl(
      "TAG_A: custom-tag",
      readLines(file.path(docs_dir, "report-a.html"), warn = FALSE)
    )))
    expect_true(any(grepl(
      "TAG_B: custom-tag",
      readLines(file.path(docs_dir, "report-b.html"), warn = FALSE)
    )))
    expect_true(any(grepl(
      "DIR_A custom-tag",
      readLines(file.path(docs_dir, "dir-a", "shared.html"), warn = FALSE)
    )))
    expect_true(any(grepl(
      "DIR_B custom-tag",
      readLines(file.path(docs_dir, "dir-b", "shared.html"), warn = FALSE)
    )))
  }
})

test_that("default R Markdown embedding preserves explicit render environments", {
  skip_if_not_installed("rmarkdown")
  skip_if_not(rmarkdown::pandoc_available())
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines(
    c(
      "directories: {docs: {path: docs}}",
      "dev: {steps: [one.Rmd, {parallel: [two.Rmd]}]}"
    ),
    "_projr.yml"
  )
  for (doc in c("one", "two")) {
    writeLines(
      c(
        "---",
        "output: html_document",
        "---",
        "```{r}",
        'stopifnot(identical(render_marker, "given"))',
        'plot(1:3)',
        "```"
      ),
      paste0(doc, ".Rmd")
    )
  }
  envir <- list2env(list(render_marker = "given"), parent = globalenv())
  projr_build_dev(
    project = root,
    args_engine = list(envir = envir, quiet = TRUE)
  )
  docs <- projr_path_get_dir("docs", staged = TRUE)
  for (doc in c("one", "two")) {
    html <- readLines(file.path(docs, paste0(doc, ".html")), warn = FALSE)
    expect_true(any(grepl("data:image/png", html, fixed = TRUE)))
    expect_false(dir.exists(file.path(docs, paste0(doc, "_files"))))
  }
})

test_that("failed parallel Rmd document kills sibling workers and names the document", {
  skip_if_not_installed("rmarkdown")
  skip_if(!rmarkdown::pandoc_available(), "pandoc not available")

  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  withr::local_dir(project)
  config <- .yml_get("default")
  config$settings$parallel <- list(enabled = TRUE, workers = 2)
  config$dev$steps <- list(
    list(parallel = c("bad-doc.Rmd", "slow-doc.Rmd")),
    "after.R"
  )
  .yml_set(config)

  writeLines(
    c(
      "---",
      "title: Bad Doc",
      "output: html_document",
      "---",
      "",
      "```{r}",
      'deadline <- Sys.time() + 20',
      'while (!file.exists("slow.ready") && Sys.time() < deadline) Sys.sleep(0.05)',
      'stopifnot(file.exists("slow.ready"))',
      'stop("rmd boom diagnostic")',
      "```"
    ),
    "bad-doc.Rmd"
  )
  writeLines(
    c(
      "---",
      "title: Slow Doc",
      "output: html_document",
      "---",
      "",
      "```{r}",
      'held <- filelock::lock("slow.lock")',
      'file.create("slow.ready")',
      "Sys.sleep(30)",
      "```"
    ),
    "slow-doc.Rmd"
  )
  writeLines('file.create("after.ran")', "after.R")

  expect_error(
    projr_build_dev(project = project),
    "bad-doc\\.Rmd.*failed(.|\n)*rmd boom diagnostic"
  )
  expect_true(file.exists("slow.ready"))
  expect_false(file.exists("after.ran"))
  held <- filelock::lock("slow.lock", timeout = 0)
  expect_false(is.null(held))
  if (!is.null(held)) filelock::unlock(held)
})

.test_parallel_quarto <- function(cli) {
  if (cli) {
    local_mocked_bindings(.build_quarto_pkg_available = function() FALSE)
  } else {
    skip_if_not_installed("quarto")
  }
  skip_if(!nzchar(Sys.which("quarto")), "quarto CLI not available")

  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  withr::local_dir(project)
  dir.create("sub-a")
  dir.create("sub-b")

  config <- .yml_get("default")
  config$build$steps <- list(
    list(
      parallel = list(
        "doc-a.qmd",
        "doc-b.qmd",
        "sub-a/note.qmd",
        "sub-b/note.qmd"
      )
    ),
    "after.R"
  )

  writeLines(
    c(
      "---",
      "title: Doc A",
      "format:",
      "  html:",
      "    embed-resources: false",
      "params:",
      "  tag: default",
      "---",
      "",
      "```{r}",
      'writeLines(as.character(Sys.getpid()), "qa.pid")',
      'if (Sys.getenv("OVERLAP") == "yes") {',
      '  deadline <- Sys.time() + 30',
      '  while (!file.exists("qb.pid") && Sys.time() < deadline) Sys.sleep(0.05)',
      '  stopifnot(file.exists("qb.pid"))',
      "} else {",
      '  stopifnot(!file.exists("qb.pid"))',
      "}",
      'cat("QTAG_A:", params$tag, "\\n")',
      "plot(1:5, 1:5)",
      'writeLines("a", "qa.done")',
      "```"
    ),
    "doc-a.qmd"
  )
  writeLines(
    c(
      "---",
      "title: Doc B",
      "format: html",
      "params:",
      "  tag: default",
      "---",
      "",
      "```{r}",
      'writeLines(as.character(Sys.getpid()), "qb.pid")',
      'if (Sys.getenv("OVERLAP") == "yes") {',
      '  deadline <- Sys.time() + 30',
      '  while (!file.exists("qa.pid") && Sys.time() < deadline) Sys.sleep(0.05)',
      '  stopifnot(file.exists("qa.pid"))',
      "}",
      'cat("QTAG_B:", params$tag, "\\n")',
      'writeLines("b", "qb.done")',
      "```"
    ),
    "doc-b.qmd"
  )
  writeLines(
    c(
      "---",
      "title: Note A",
      "format: html",
      "params:",
      "  tag: default",
      "---",
      "",
      "```{r}",
      'cat("SUB_A:", params$tag, "\\n")',
      "```"
    ),
    "sub-a/note.qmd"
  )
  writeLines(
    c(
      "---",
      "title: Note B",
      "format: html",
      "params:",
      "  tag: default",
      "---",
      "",
      "```{r}",
      'cat("SUB_B:", params$tag, "\\n")',
      "```"
    ),
    "sub-b/note.qmd"
  )
  writeLines(
    c(
      'stopifnot(file.exists("qa.done"), file.exists("qb.done"))',
      'writeLines("after", "after.done")'
    ),
    "after.R"
  )

  # Ignore prediction covers parallel Quarto documents
  .yml_set(config)
  projr_ignore_auto()
  gitignore <- readLines(".gitignore", warn = FALSE)
  expect_true(any(grepl("doc-a\\.html", gitignore)))
  expect_true(any(grepl("sub-a/note\\.html", gitignore)))

  for (policy in list(
    NULL,
    list(enabled = TRUE, workers = 1),
    list(enabled = TRUE, workers = 2)
  )) {
    config$settings$parallel <- policy
    .yml_set(config)
    overlap <- identical(policy$workers, 2)
    unlink(c("qa.pid", "qb.pid", "qa.done", "qb.done", "after.done"))
    docs_dir <- projr_path_get_dir("docs", staged = TRUE)
    unlink(docs_dir, recursive = TRUE)

    withr::with_envvar(c(OVERLAP = if (overlap) "yes" else "no"), {
      projr_build_dev(
        args_engine = list(
          quarto_document = list(execute_params = list(tag = "q-custom"))
        ),
        project = project
      )
    })

    expect_true(file.exists("after.done"))
    if (overlap) {
      expect_false(identical(readLines("qa.pid"), readLines("qb.pid")))
    }

    docs_dir <- projr_path_get_dir("docs", staged = TRUE)
    expect_true(file.exists(file.path(docs_dir, "doc-a.html")))
    expect_true(dir.exists(file.path(docs_dir, "doc-a_files")))
    expect_true(file.exists(file.path(docs_dir, "doc-b.html")))
    expect_true(file.exists(file.path(docs_dir, "sub-a", "note.html")))
    expect_true(file.exists(file.path(docs_dir, "sub-b", "note.html")))
    expect_true(any(grepl(
      "QTAG_A: q-custom",
      readLines(file.path(docs_dir, "doc-a.html"), warn = FALSE)
    )))
    expect_true(any(grepl(
      "QTAG_B: q-custom",
      readLines(file.path(docs_dir, "doc-b.html"), warn = FALSE)
    )))
    expect_true(any(grepl(
      "SUB_A: q-custom",
      readLines(file.path(docs_dir, "sub-a", "note.html"), warn = FALSE)
    )))
    expect_true(any(grepl(
      "SUB_B: q-custom",
      readLines(file.path(docs_dir, "sub-b", "note.html"), warn = FALSE)
    )))
  }
}

test_that("standalone Quarto documents use the wrapper at every worker count", {
  .test_parallel_quarto(FALSE)
})

test_that("standalone Quarto documents use the CLI at every worker count", {
  .test_parallel_quarto(TRUE)
})

test_that("failed parallel Quarto document kills sibling workers and names the document", {
  skip_if_not_installed("quarto")
  skip_if(!nzchar(Sys.which("quarto")), "quarto CLI not available")

  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  withr::local_dir(project)
  config <- .yml_get("default")
  config$settings$parallel <- list(enabled = TRUE, workers = 2)
  config$dev$steps <- list(
    list(parallel = c("bad-q.qmd", "slow-q.qmd")),
    "after.R"
  )
  .yml_set(config)

  writeLines(
    c(
      "---",
      "title: Bad Q",
      "format: html",
      "---",
      "",
      "```{r}",
      'deadline <- Sys.time() + 30',
      'while (!file.exists("slowq.ready") && Sys.time() < deadline) Sys.sleep(0.05)',
      'stopifnot(file.exists("slowq.ready"))',
      'stop("qmd boom diagnostic")',
      "```"
    ),
    "bad-q.qmd"
  )
  writeLines(
    c(
      "---",
      "title: Slow Q",
      "format: html",
      "---",
      "",
      "```{r}",
      'held <- filelock::lock("slowq.lock")',
      'file.create("slowq.ready")',
      "Sys.sleep(30)",
      "```"
    ),
    "slow-q.qmd"
  )
  writeLines('file.create("after.ran")', "after.R")

  expect_error(
    projr_build_dev(project = project),
    "bad-q\\.qmd.*failed(.|\n)*qmd boom diagnostic"
  )
  expect_true(file.exists("slowq.ready"))
  expect_false(file.exists("after.ran"))
  held <- filelock::lock("slowq.lock", timeout = 0)
  expect_false(is.null(held))
  if (!is.null(held)) filelock::unlock(held)
})

test_that("standalone GitBook keeps explicit formats and library paths", {
  withr::local_dir(withr::local_tempdir())
  writeLines("directories: {docs: {path: docs}}", "_projr.yml")
  dir.create("reports")
  path <- "reports/report.Rmd"
  writeLines(c("---", "output: html_document", "---"), path)
  writeLines("bookdown::gitbook: default", "reports/_output.yml")
  options_for <- function(...) {
    .build_rmd_render(
      path,
      list(...),
      TRUE,
      launch = function(fun, args, step) args[[1L]]$output_options
    )
  }
  expect_identical(options_for(), list(lib_dir = NULL, split_by = "none"))
  expect_null(options_for(output_format = "html_document"))
  expect_null(options_for(output_format = "all"))
  custom <- list(lib_dir = "private", toc_depth = 4)
  expect_identical(
    options_for(output_options = custom),
    c(custom, list(split_by = "none"))
  )

  expect_error(
    options_for(output_options = list(split_by = "section")),
    "build.docs-collect: false"
  )
  writeLines("bookdown::gitbook: {split_by: chapter}", "reports/_output.yml")
  expect_error(options_for(), "split_by")
  expect_identical(
    options_for(output_options = list(split_by = 0)),
    list(split_by = 0, lib_dir = NULL)
  )
  writeLines("bookdown::gitbook: {lib_dir: libs}", "reports/_output.yml")
  expect_identical(options_for(), list(split_by = "none"))
  writeLines("bookdown::gitbook: default", "reports/_output.yml")
  writeLines(
    c("", "---", "output:", "  bookdown::gitbook: {lib_dir: assets}", "..."),
    path
  )
  expect_identical(options_for(), list(split_by = "none"))
  unlink("reports/_output.yml")
  writeLines(c("---", "output: bookdown::gitbook", "---"), path)
  expect_identical(options_for(), list(lib_dir = NULL, split_by = "none"))
  expect_identical(
    options_for(output_format = "all"),
    list(lib_dir = NULL, split_by = "none")
  )
  writeLines(
    c("bookdown::gitbook: {toc_depth: 3}", "bookdown::pdf_book: default"),
    "reports/_output.yml"
  )
  expect_identical(options_for(), list(lib_dir = NULL, split_by = "none"))
  writeLines(
    c("bookdown::gitbook: default", "html_document: {lib_dir: keep}"),
    "reports/_output.yml"
  )
  expect_null(options_for())
  unlink("reports/_output.yml")
  writeLines("build: {docs-collect: false}", "_projr.yml")
  expect_null(options_for())
  expect_identical(
    options_for(output_options = list(split_by = "chapter")),
    list(split_by = "chapter")
  )
})

test_that("R Markdown collects notebook stems and positional output names", {
  skip_if_not_installed("rmarkdown")
  skip_if_not(rmarkdown::pandoc_available())
  withr::local_dir(withr::local_tempdir())
  writeLines("directories: {docs: {path: docs}}", "_projr.yml")
  writeLines(c("---", "title: Report", "---", "", "Body."), "report.nb.Rmd")
  render <- function(...) {
    output <- .build_rmd_render(
      "report.nb.Rmd",
      list(..., output_options = list(self_contained = FALSE), quiet = TRUE),
      TRUE,
      launch = function(fun, args, step) do.call(fun, args)
    )
    basename(output[file.exists(output)])
  }
  expect_identical(render(), c("report.nb.html", "report_files"))
  expect_identical(
    render("html_document", "alternate.html"),
    c("alternate.html", "alternate_files")
  )
  expect_identical(
    render(output_file = "alternate.NB.html"),
    c("alternate.NB.html", "alternate.NB_files")
  )
})

test_that("renamed HTML does not claim an unrelated companion directory", {
  skip_if_not_installed("bookdown")
  skip_if_not(rmarkdown::pandoc_available())
  withr::local_dir(withr::local_tempdir())
  writeLines("directories: {docs: {path: docs}}", "_projr.yml")
  writeLines(
    c("---", "title: Report", "---", "", "# Intro", "", "Body."),
    "report.Rmd"
  )
  dir.create("intro_files")
  writeLines("private", "intro_files/notes.txt")
  outputs <- .build_rmd_render(
    "report.Rmd",
    list(output_format = bookdown::gitbook(), quiet = TRUE),
    TRUE,
    launch = function(fun, args, step) do.call(fun, args)
  )
  expect_identical(basename(outputs), "intro.html")
})

test_that("pipelines and stages with parallel documents validate and collect outputs", {
  skip_if_not_installed("rmarkdown")
  skip_if_not_installed("bookdown")
  skip_if(!rmarkdown::pandoc_available(), "pandoc not available")

  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  withr::local_dir(project)
  # Shared output settings select GitBook for these standalone reports.
  writeLines("bookdown::gitbook: {toc_depth: 3}", "_output.yml")
  for (folder in c("libs", "introduction_files")) {
    dir.create(folder)
    writeLines("private", file.path(folder, "unrelated.txt"))
  }
  writeLines(
    c(
      "---",
      "title: Stage A",
      "output: html_document",
      "---",
      "",
      "# Introduction",
      "",
      "Stage A body.",
      "",
      "# Conclusion",
      "",
      "End of stage A."
    ),
    "stage-a.Rmd"
  )
  writeLines(
    c(
      "---",
      "title: Stage B",
      "output: html_document",
      "---",
      "",
      "Stage B body."
    ),
    "stage-b.Rmd"
  )
  writeLines('writeLines("post", "post.txt")', "after-stage.R")

  config <- .yml_get("default")
  config$pipelines <- list(
    reports = list(
      stages = list(
        render = list(
          steps = list(list(parallel = c("stage-a.Rmd", "stage-b.Rmd")))
        )
      )
    )
  )
  config$dev <- list(steps = list(list(pipeline = "reports")))
  for (workers in 1:2) {
    config$settings$parallel <- list(enabled = TRUE, workers = workers)
    .yml_set(config)
    expect_true(projr_build_dev(project = project))
    docs <- file.path(withr::local_tempdir(), "moved")
    expect_true(file.rename(projr_path_get_dir("docs", staged = TRUE), docs))
    for (report in c("stage-a", "stage-b")) {
      html <- readLines(file.path(docs, paste0(report, ".html")), warn = FALSE)
      if (report == "stage-a") {
        expect_true(any(grepl("End of stage A.", html, fixed = TRUE)))
      }
      links <- unlist(regmatches(
        html,
        gregexpr('(?:src|href)="[^"]+[.](?:js|css)"', html, perl = TRUE)
      ))
      files <- sub('"$', '', sub('^.*="', '', links))
      local <- files[!grepl("^(https?:)?//", files)]
      expect_gt(length(local), 0L)
      expect_true(all(startsWith(local, paste0(report, "_files/"))))
      expect_true(all(file.exists(file.path(docs, local))))
    }
    expect_identical(readLines("libs/unrelated.txt"), "private")
    expect_identical(readLines("introduction_files/unrelated.txt"), "private")
    expect_false(
      "unrelated.txt" %in% basename(list.files(docs, recursive = TRUE))
    )
  }

  # Downstream stage cannot consume rendered docs produced by parallel doc stage
  config$pipelines$reports$stages$consume <- list(
    raw = "docs",
    steps = "after-stage.R"
  )
  .yml_set(config)
  expect_error(
    projr_build_dev(project = project),
    "A stage cannot consume those docs"
  )
})
