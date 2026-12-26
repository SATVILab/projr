test_that("quarto-project preserves singleton sequences and replaces inherited lists", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    dir.create(".projr/config", recursive = TRUE)
    writeLines(
      c(
        "profile: shorter",
        "directories: {docs: {path: docs}}",
        "quarto-project:",
        "  project: {type: book}",
        "  book:",
        "    chapters: [index.qmd, other.qmd]",
        "    appendices: [appendix.qmd]",
        "  format: {html: {toc: true}}"
      ),
      "_projr.yml"
    )
    writeLines(
      c(
        "quarto-project:",
        "  book:",
        "    chapters: [index.qmd, {part: Results, chapters: [results.qmd]}]",
        "  format: {html: {theme: cosmo}}"
      ),
      ".projr/config/shorter.yml"
    )
    writeLines("quarto-project: {book: {appendices: []}}", "_projr-local.yml")
    file.create("index.qmd", "results.qmd", "other.qmd", "appendix.qmd")
    expect_true(projr_yml_check())
    config <- projr_yml_get()[["quarto-project"]]
    expect_identical(config$format$html, list(toc = TRUE, theme = "cosmo"))
    expect_identical(config$book$chapters[[2]]$chapters, list("results.qmd"))
    expect_identical(config$book$appendices, list())
    expect_identical(
      .quarto_selection(config, c("index.qmd", "results.qmd"))$book$chapters,
      config$book$chapters
    )
    parts <- list(
      "index.qmd",
      list(
        part = "Results",
        chapters = list("first.qmd", "second.qmd", "draft.qmd")
      )
    )
    expect_identical(
      .quarto_chapters(parts, c("index.qmd", "second.qmd", "first.qmd")),
      list(
        "index.qmd",
        list(part = "Results", chapters = list("second.qmd", "first.qmd"))
      )
    )
    expect_output(plan <- projr_build_plan("dev"), "results.qmd")
    expect_identical(
      as.character(plan$documents),
      c("index.qmd", "results.qmd")
    )
    expect_false(file.exists("_quarto.yml"))
    expect_false(dir.exists(".quarto"))
    writeLines("quarto-project: [invalid]", "_projr-local.yml")
    expect_error(projr_yml_check(), "quarto-project must be a YAML mapping")
  })
})

test_that("the project marker orders one render and conflicts with selected documents", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines(
      'build: {steps: [prepare.R, "@quarto-project", after.R]}',
      "_projr.yml"
    )
    file.create("prepare.R", "after.R", "index.qmd")
    steps <- .scripts_get(NULL, "patch", NULL)
    expect_error(.engines_get(steps), "requires a Quarto project")
    writeLines(
      c(
        "quarto-project:",
        "  project: {type: website, render: [index.qmd]}",
        "  website: {navbar: {left: [index.qmd]}}"
      ),
      "_projr-local.yml"
    )
    engines <- .engines_get(steps)
    expect_identical(names(engines), c("r", "quarto_project", "r"))
    expect_null(engines[[2L]])
    expect_error(.engines_get(c(steps, "index.qmd")), "without explicit Quarto")
    expect_error(.engines_get(rep("@quarto-project", 2)), "once")
    writeLines(
      c(
        "pipelines: {report: {steps: [index.qmd]}}",
        'build: {steps: ["@quarto-project", {pipeline: report}]}'
      ),
      "_projr.yml"
    )
    expect_error(projr_build_plan("dev"), "without explicit Quarto")
    writeLines("project: {type: website, render: [draft.qmd]}", "_quarto.yml")
    writeLines("project: {render: [another.qmd]}", "_quarto-public.yml")
    restore <- .build_engines_backup_project(engines)
    .quarto_override(c("results.qmd", "index.qmd"), restore, "public")
    expect_identical(
      .quarto_read("_quarto.yml")$project$render,
      list("results.qmd", "index.qmd")
    )
    expect_identical(
      .quarto_read("_quarto.yml")$website$navbar$left,
      list("index.qmd")
    )
    expect_null(.quarto_read("_quarto-public.yml")$project$render)
    restore()
    expect_identical(
      readLines("_quarto-public.yml"),
      "project: {render: [another.qmd]}"
    )
  })
})

test_that("book planning and dependencies retain profile appendices after selection", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines(
      c(
        "directories: {docs: {path: docs}}",
        "profile: {quarto: print}",
        "quarto-project: {book: {chapters: [other.qmd]}}"
      ),
      "_projr.yml"
    )
    writeLines("project: {type: book}", "_quarto.yml")
    writeLines("book: {appendices: [appendix.qmd]}", "_quarto-print.yml")
    writeLines("# Intro", "index.qmd")
    writeLines(c("```{r}", "1+1", "```"), "appendix.qmd")
    selected <- .engines_get("index.qmd")
    expect_identical(
      basename(.build_document_sources(selected)),
      c("index.qmd", "appendix.qmd")
    )
    expect_true(.build_renv_quarto_needs_r(
      selected,
      "print",
      getwd(),
      NULL,
      FALSE
    ))
    dir.create("docs")
    file.copy("appendix.qmd", "docs/appendix.qmd")
    writeLines("book: {appendices: [docs/appendix.qmd]}", "_quarto-print.yml")
    expect_error(
      projr_build_plan("patch", steps = "index.qmd"),
      "overlap|docs/appendix.qmd"
    )
  })
})

test_that("manuscripts select a separate article and ordered notebooks", {
  config <- list(
    project = list(type = "manuscript"),
    manuscript = list(
      article = "main.qmd",
      notebooks = list(list(notebook = "model.ipynb", title = "Model"))
    )
  )
  selected <- .quarto_selection(
    config,
    c("data.ipynb", "main.qmd", "model.ipynb")
  )
  expect_identical(selected$manuscript$article, "main.qmd")
  expect_identical(
    selected$manuscript$notebooks,
    c(list("data.ipynb"), config$manuscript$notebooks)
  )
  expect_identical(
    .quarto_selection(config, "new.qmd")$manuscript,
    list(article = "new.qmd", notebooks = list())
  )
})

test_that("generated books stage the selected chapters and restore files on errors", {
  skip_if(.is_test_cran())
  skip_if(!nzchar(.build_quarto_path()), "Quarto CLI not available")
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines(
      c(
        "directories: {docs: {path: docs}}",
        "quarto-project:",
        "  project: {type: book}",
        "  book: {title: Report, chapters: [index.qmd, other.qmd]}",
        "  format: {html: {toc: true}}"
      ),
      "_projr.yml"
    )
    writeLines(
      "quarto-project: {book: {chapters: [index.qmd, results.qmd]}}",
      "_projr-short.yml"
    )
    for (name in c("index", "other", "results", "appendix", "native")) {
      writeLines(paste("#", name), paste0(name, ".qmd"))
    }
    docs <- function() {
      list.files(
        projr_path_get_dir("docs", staged = TRUE),
        pattern = "[.]html$"
      )
    }
    projr_build_dev(project = root, steps = "@quarto-project")
    expect_setequal(docs(), c("index.html", "other.html"))
    expect_false(file.exists("_quarto.yml"))
    projr_build_dev(project = root, steps = c("!index.qmd", "!other.qmd"))
    expect_length(docs(), 0L)
    expect_false(file.exists("_quarto.yml"))
    writeLines(
      "quarto-project: {book: {chapters: [missing.qmd]}}",
      "_projr-local.yml"
    )
    expect_error(projr_build_dev(project = root))
    expect_false(file.exists("_quarto.yml"))
    unlink("_projr-local.yml")

    writeLines(
      c(
        "# Keep these bytes",
        "project: {type: book}",
        "book: {chapters: [native.qmd]}"
      ),
      "_quarto.yml"
    )
    writeLines(
      c(
        "book: {chapters: [other.qmd], appendices: [appendix.qmd]}",
        "project: {output-dir: print-site}",
        "format: {html: {toc: false}}"
      ),
      "_quarto-print.yml"
    )
    bytes <- function() {
      lapply(c("_quarto.yml", "_quarto-print.yml"), .config_file_bytes)
    }
    before <- bytes()
    run <- function() {
      projr_build_dev(
        project = root,
        profile = "short",
        args_engine = list(quarto_project = list(profile = "print"))
      )
    }
    run()
    expect_setequal(docs(), c("index.html", "results.html", "appendix.html"))
    expect_false(dir.exists("print-site"))
    expect_identical(bytes(), before)
    selection <- c("index.qmd", "appendix.qmd")
    expect_identical(
      basename(.build_document_sources(.engines_get(selection), "print")),
      selection
    )
    projr_build_dev(
      project = root,
      steps = selection,
      args_engine = list(profile = "print")
    )
    page <- readLines(
      file.path(projr_path_get_dir("docs", staged = TRUE), "index.html"),
      warn = FALSE
    )
    expect_equal(
      sum(grepl(
        'href="[^"]*appendix.html"[^>]*class="sidebar-item-text',
        page
      )),
      1L
    )
    expect_identical(bytes(), before)
    writeLines("dev: {hooks: {post-output: fail.R}}", "_projr-local.yml")
    writeLines("stop('failed after rendering')", "fail.R")
    expect_error(run(), "failed after rendering")
    expect_identical(bytes(), before)
  })
})

test_that("manuscript exclusions remove notebook descriptors and protect the article", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines("build: {docs-collect: false}", "_projr.yml")
    writeLines(
      c(
        "project: {type: manuscript}",
        "manuscript: {article: main.qmd, notebooks: [first.qmd, {notebook: second.qmd, title: Test}]}"
      ),
      "_quarto.yml"
    )
    file.create("main.qmd", "first.qmd", "second.qmd")
    local_mocked_bindings(.build_quarto_project_inspect = function(profile) {
      list(
        config = .quarto_read("_quarto.yml"),
        files = list(
          input = .path_get(c("main.qmd", "first.qmd", "second.qmd")),
          config = .path_get("_quarto.yml")
        )
      )
    })
    engines <- .engines_get("!second.qmd")
    restore <- .build_engines_backup_project(engines)
    .build_engines_override_project(engines, restore)
    expect_identical(
      .quarto_read("_quarto.yml")$manuscript$notebooks,
      list("first.qmd")
    )
    restore()
    expect_error(
      .build_engines_override_project(.engines_get("!main.qmd")),
      "require their article"
    )
  })
})

test_that("native output checks apply Quarto profiles after root metadata", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines(
      c(
        "build: {docs-collect: false}",
        "directories: {raw-data: {path: source-data}}",
        "profile: {quarto: print}",
        "quarto-project:",
        "  project: {type: website, render: [index.qmd]}",
        "  metadata-files: [additional.yml]"
      ),
      "_projr.yml"
    )
    writeLines("project: {output-dir: metadata-folder}", "additional.yml")
    writeLines("project: {output-dir: source-data}", "_quarto-print.yml")
    writeLines("# Index", "index.qmd")
    dir.create("source-data")
    writeLines("original", "source-data/sentinel")
    local_mocked_bindings(.build_quarto_render = function(...) {
      stop("unexpected render")
    })
    expect_error(projr_build_plan("dev"), "overlaps raw input")
    expect_error(projr_build_dev(project = root), "overlaps raw input")
    expect_identical(readLines("source-data/sentinel"), "original")
    expect_false(file.exists("_quarto.yml"))
    writeLines("profile: {default: print}", "additional.yml")
    writeLines(
      "build: {docs-collect: false}\nquarto-project: {metadata-file: additional.yml}",
      "_projr.yml"
    )
    expect_identical(
      .build_quarto_project_config()$project[["output-dir"]],
      "source-data"
    )
  })
})

test_that("website planning distinguishes cleared render lists from recursive globs", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    dir.create("docs")
    writeLines("directories: {docs: {path: docs}}", "_projr.yml")
    writeLines("project: {type: website, render: ['*.qmd']}", "_quarto.yml")
    writeLines("# Index", "index.qmd")
    writeLines(c("```{r}", "print(1)", "```"), "docs/model.qmd")
    expect_error(projr_build_plan("patch"), "overlap|docs/model.qmd")
    writeLines("quarto-project: {project: {render: []}}", "_projr-local.yml")
    invisible(capture.output(plan <- projr_build_plan("patch")))
    expect_length(plan$documents, 0L)
    expect_false(.build_renv_quarto_needs_r(
      .engines_get(),
      NULL,
      getwd(),
      NULL,
      FALSE
    ))
    expect_false(dir.exists(".quarto"))
  })
})

test_that("Quarto keeps a pre-hook file and local profile when overriding includes", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines(
      c(
        "build: {docs-collect: false}",
        "quarto-project:",
        "  profile: {default: public}",
        "  project: {type: website, render: [index.qmd]}"
      ),
      "_projr.yml"
    )
    writeLines("profile: {default: private}", "_quarto.yml.local")
    writeLines("project: {render: [private.qmd]}", "_quarto-private.yml")
    writeLines("project: {render: [public.qmd]}", "_quarto-public.yml")
    writeLines("# authored\nproject: {render: [extra.qmd]}", "additional.yml")
    file.create("index.qmd", "extra.qmd", "private.qmd", "public.qmd")
    engines <- .engines_get()
    restore <- .build_engines_backup_project(engines)
    writeBin(
      charToRaw("metadata-file: additional.yml\r\n# hook"),
      "_quarto.yml"
    )
    bytes <- function() {
      lapply(
        c(
          "_quarto.yml",
          "_quarto.yml.local",
          "additional.yml",
          "_quarto-private.yml",
          "_quarto-public.yml"
        ),
        .config_file_bytes
      )
    }
    before <- bytes()
    .build_engines_override_project(engines, restore)
    expect_identical(
      .quarto_read("_quarto.yml.local")$profile$default,
      "private"
    )
    expect_null(.quarto_read("additional.yml")$project$render)
    expect_null(.quarto_read("_quarto-private.yml")$project$render)
    if (nzchar(.build_quarto_path()) && !.is_test_cran()) {
      expect_identical(
        basename(.build_quarto_project_inspect()$files$input),
        "index.qmd"
      )
    }
    restore()
    expect_identical(bytes(), before)
  })
})
