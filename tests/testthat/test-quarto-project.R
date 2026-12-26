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
        chapters = list("./first.qmd", "second.qmd", "draft.qmd")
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
    writeLines("# References", "references.qmd")
    writeLines(
      "quarto-project: {book: {references: references.qmd}}",
      "_projr-local.yml"
    )
    selection <- c("index.qmd", "references.qmd", "appendix.qmd")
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
    for (name in c("references", "appendix")) {
      link <- paste0('href="[^"]*', name, '.html"[^>]*class="sidebar-item-text')
      expect_equal(sum(grepl(link, page)), 1L)
    }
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
      config <- .quarto_read("_quarto.yml")
      list(
        config = config,
        files = list(
          input = .build_quarto_project_files(config),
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

test_that("Quarto checks protect documents before production clears collected outputs", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    dir.create("pages")
    dir.create("docs/pages", recursive = TRUE)
    writeLines("# Public", "pages/public.qmd")
    writeLines("# Keep", "docs/pages/source.qmd")
    base <- c(
      "build: {git: false, clear-output: pre}",
      "directories: {docs: {path: docs}}"
    )
    for (config in c(
      "render: ['pages/*.qmd']",
      "render: ['[st]ource.qmd']",
      "render: ['{source,public}.qmd']",
      "render: ['*.{qmd,md}']",
      "output-dir: docs"
    )) {
      project <- paste0("project: {type: website, ", config, "}")
      for (native in c(FALSE, TRUE)) {
        writeLines(
          c(base, if (!native) paste0("quarto-project: {", project, "}")),
          "_projr.yml"
        )
        if (native) {
          writeLines(project, "_quarto.yml")
        }
        expect_error(projr_build_plan("patch"), "overlap|docs/pages/source.qmd")
        expect_error(
          projr_build_patch(project = root, msg = "Protect source"),
          "overlap|docs/pages/source.qmd"
        )
        expect_identical(readLines("docs/pages/source.qmd"), "# Keep")
        if (native) unlink("_quarto.yml")
      }
    }
  })
})

test_that("Quarto globs search at every depth unless anchored", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines("build: {git: false}", "_projr.yml")
    dir.create("pages/sub", recursive = TRUE)
    dir.create("docs/pages", recursive = TRUE)
    files <- c(
      "pages/a.qmd",
      "pages/sub/a.qmd",
      "docs/pages/a.qmd",
      "index.qmd",
      "docs/index.qmd"
    )
    file.create(files)
    check <- function(pattern, which) {
      inputs <- .build_quarto_project_files(list(
        project = list(render = pattern)
      ))
      expect_setequal(
        as.character(fs::path_rel(inputs)),
        files[which]
      )
    }
    check("pages/*.qmd", c(1, 3))
    check("./pages/*.qmd", 1)
    check("/pages/*.qmd", 1)
    check("pages/a.qmd", 1)
    check("index.qmd", 4)
    check("pages", 1:2)
    check("pages/", 1:2)
    check("pages/**/*.qmd", 1:3)
    check("*/a.qmd", 1:3)
    check("!pages/*.qmd", integer())
    check(c("**/*.qmd", "!pages/*.qmd"), c(2, 4, 5))
    check(c("**/*.qmd", "!./pages/*.qmd"), 2:5)
    check(c("*.qmd", "!index.qmd"), 1:3)
    check(c("pages", "!pages/sub/a.qmd"), 1:2)
    check("[ab].qmd", 1:3)
    check("{a,b}.qmd", 1:3)
    check("[!a]*.qmd", 4:5)
    files <- c(files, "read.md")
    file.create("read.md", "AGENTS.md")
    check("*.md", 6)
    expect_error(check("@(a|b).qmd", 1:3), "extended Quarto render")
    check("*.{qmd,md}", 1:6)
  })
})

test_that("native profile arrays and space-separated defaults protect raw inputs", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines(
      c(
        "build: {docs-collect: false}",
        "directories: {raw-data: {path: source-data}}",
        "quarto-project: {project: {type: website, render: [index.qmd]}}"
      ),
      "_projr.yml"
    )
    writeLines("profile: {default: [beta]}", "additional.yml")
    writeLines(
      "project: {output-dir: source-data, render: [draft.qmd]}",
      "_quarto-alpha.yml"
    )
    writeLines("project: {output-dir: public-site}", "_quarto-beta.yml")
    file.create("index.qmd", "draft.qmd")
    dir.create("source-data")
    writeLines("original", "source-data/sentinel")
    for (config in list(
      c("profile: {default: [alpha]}", "metadata-file: additional.yml"),
      "profile: {default: 'alpha beta'}"
    )) {
      writeLines(config, "_quarto.yml")
      expect_error(projr_build_plan("dev"), "overlaps raw input")
      expect_error(projr_build_dev(project = root), "overlaps raw input")
      expect_identical(readLines("source-data/sentinel"), "original")
    }
    unlink("_quarto.yml")
    local_mocked_bindings(.build_quarto_project_inspect = function(...) {
      list(config = list(project = list(`output-dir` = "source-data")))
    })
    expect_error(
      .build_native_project_check("quarto_project", list(), inspect = TRUE),
      "overlaps raw input"
    )
  })
})

test_that("manuscript articles remain protected alongside discovered notebooks", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines(
      c(
        "directories: {docs: {path: docs}}",
        "quarto-project: {project: {type: manuscript, render: [notebook.qmd]}, manuscript: {article: docs/paper.qmd}}"
      ),
      "_projr.yml"
    )
    dir.create("docs")
    file.create("notebook.qmd", "docs/paper.qmd")
    expect_error(projr_build_plan("patch"), "overlap|docs/paper.qmd")
    config <- .build_quarto_project_config()
    config$project$render <- c("docs/paper.qmd", "notebook.qmd")
    expect_identical(
      basename(.build_quarto_project_files(config)),
      c("paper.qmd", "notebook.qmd")
    )
  })
})

test_that("book navigation and the 404 page are inputs alongside selected chapters", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    dir.create("docs")
    writeLines("# Intro", "index.qmd")
    writeLines("# Keep", "docs/page.qmd")
    writeLines(c("```{r}", "1 + 1", "```"), "404.qmd")
    base <- c(
      "build: {git: false, clear-output: pre}",
      "directories: {docs: {path: docs}}",
      "quarto-project:",
      "  project: {type: book}",
      "  book:",
      "    title: Check",
      "    chapters: [index.qmd]"
    )
    for (region in c("left", "center", "right")) {
      footer <- paste0(
        "    page-footer: {",
        region,
        ": [{href: docs/page.qmd, text: About}]}"
      )
      writeLines(c(base, footer), "_projr.yml")
      expect_error(projr_build_plan("patch"), "docs/page.qmd")
      expect_error(projr_build_patch(project = root), "docs/page.qmd")
      expect_identical(readLines("docs/page.qmd"), "# Keep")
    }
    expect_false(dir.exists(".quarto"))
    writeLines(base, "_projr.yml")
    selected <- .engines_get("index.qmd")
    expect_identical(
      basename(.build_document_sources(selected)),
      c("index.qmd", "404.qmd")
    )
    expect_true(.build_renv_quarto_needs_r(
      selected,
      NULL,
      getwd(),
      NULL,
      FALSE
    ))
  })
})

test_that("website discovery ignores inherited book lists and stages before exclusions", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines(
      c(
        "project: {type: book}",
        "book: {title: Report, chapters: [index.qmd]}"
      ),
      "_quarto.yml"
    )
    writeLines(
      c(
        "build: {git: false, clear-output: pre}",
        "directories: {docs: {path: docs}}",
        "quarto-project: {project: {type: website, output-dir: docs}}"
      ),
      "_projr.yml"
    )
    dir.create("docs")
    writeLines("# Index", "index.qmd")
    writeLines("# Keep", "docs/page.qmd")
    expect_error(projr_build_plan("patch"), "docs/page.qmd")
    expect_error(projr_build_patch(project = root), "docs/page.qmd")
    expect_identical(readLines("docs/page.qmd"), "# Keep")
    if (nzchar(.build_quarto_path()) && !.is_test_cran()) {
      writeLines("project: {output-dir: docs}", "_quarto-print.yml")
      native <- c("_quarto.yml", "_quarto-print.yml")
      before <- lapply(native, .config_file_bytes)
      expect_true(projr_build_dev(
        project = root,
        steps = "!docs/page.qmd",
        args_engine = list(profile = "print")
      ))
      docs <- projr_path_get_dir("docs", staged = TRUE)
      expect_true(file.exists(file.path(docs, "index.html")))
      expect_false(file.exists(file.path(docs, "docs", "page.html")))
      expect_identical(lapply(native, .config_file_bytes), before)
    }
  })
})

test_that("the pre-clear check inspects effective Quarto inputs and restores configuration", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines(
      c(
        "build: {git: false, clear-output: pre}",
        "directories: {docs: {path: docs}}",
        "quarto-project: {project: {type: website, render: [index.qmd]}}"
      ),
      "_projr.yml"
    )
    dir.create("docs")
    writeLines("# Index", "index.qmd")
    writeLines("# Keep", "docs/page.qmd")
    local_mocked_bindings(.build_quarto_project_inspect = function(profile) {
      expect_true(file.exists("_quarto.yml"))
      list(files = list(input = .path_get(c("index.qmd", "docs/page.qmd"))))
    })
    expect_error(projr_build_patch(project = root), "docs/page.qmd")
    expect_identical(readLines("docs/page.qmd"), "# Keep")
    expect_false(file.exists("_quarto.yml"))
  })
})

test_that("Quarto metadata includes are protected in collected and native outputs", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    dir.create("docs")
    writeLines("project: {render: [index.qmd]}", "docs/pages.yml")
    file.create("index.qmd", "draft.qmd")
    for (collect in c(TRUE, FALSE)) {
      writeLines(
        c(
          paste0(
            "build: {git: false, clear-output: pre, docs-collect: ",
            tolower(collect),
            "}"
          ),
          if (collect) "directories: {docs: {path: docs}}",
          "quarto-project:",
          "  project: {type: website, output-dir: docs}",
          "  metadata-file: docs/pages.yml"
        ),
        "_projr.yml"
      )
      problem <- if (collect) "docs/pages.yml" else "overlaps protected"
      expect_error(projr_build_plan("patch"), problem)
      expect_error(projr_build_patch(project = root), problem)
      expect_identical(
        readLines("docs/pages.yml"),
        "project: {render: [index.qmd]}"
      )
    }
  })
})

test_that("scripts can generate book chapters before a marked project render", {
  skip_if(.is_test_cran())
  skip_if(!nzchar(.build_quarto_path()), "Quarto CLI not available")
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines(
      c(
        "build: {git: false, clear-output: pre, steps: [prepare.R, '@quarto-project', '!draft.qmd']}",
        "directories: {docs: {path: docs}}",
        "quarto-project:",
        "  project: {type: book}",
        "  book: {title: Generated, chapters: [index.qmd, generated.qmd, draft.qmd]}"
      ),
      "_projr.yml"
    )
    writeLines("writeLines('# Generated', 'generated.qmd')", "prepare.R")
    writeLines("# Intro", "index.qmd")
    dir.create("docs")
    writeLines("old", "docs/old.html")
    writeLines("# Draft", "draft.qmd")
    writeLines(
      "quarto-project: {format: {html: {css: docs/style.css}}}",
      "_projr-local.yml"
    )
    writeLines("body {}", "docs/style.css")
    expect_error(projr_build_plan("patch"), "docs/style.css")
    expect_error(projr_build_patch(project = root), "docs/style.css")
    expect_identical(readLines("docs/style.css"), "body {}")
    expect_false(file.exists("generated.qmd"))
    unlink("_projr-local.yml")
    expect_true(projr_build_patch(project = root))
    expect_true(file.exists("docs/generated.html"))
    expect_false(file.exists("docs/draft.html"))
    expect_false(file.exists("docs/old.html"))
  })
})

test_that("book exclusions remove linked pages and stop on an automatic 404", {
  skip_if(.is_test_cran())
  skip_if(!nzchar(.build_quarto_path()), "Quarto CLI not available")
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines(
      c(
        "directories: {docs: {path: docs}}",
        "quarto-project:",
        "  project: {type: book}",
        "  book:",
        "    title: Report",
        "    chapters: [index.qmd, {file: chapter.qmd, text: Text}]",
        "    page-footer: {left: [{href: info.qmd, text: Info}]}"
      ),
      "_projr.yml"
    )
    for (name in c("index", "chapter", "info", "404")) {
      writeLines(paste("#", name), paste0(name, ".qmd"))
    }
    selected <- .build_quarto_project_config(
      scripts = c("index.qmd", "chapter.qmd")
    )
    expect_identical(
      selected$book$chapters[[2]],
      list(file = "chapter.qmd", text = "Text")
    )
    exclude <- c("!chapter.qmd", "!info.qmd")
    expect_error(
      projr_build_dev(project = root, steps = c(exclude, "!404.qmd")),
      "excluded book page.*404.qmd"
    )
    expect_false(file.exists("_quarto.yml"))
    unlink("404.qmd")
    expect_true(projr_build_dev(project = root, steps = exclude))
    docs <- projr_path_get_dir("docs", staged = TRUE)
    expect_identical(list.files(docs, pattern = "[.]html$"), "index.html")
    expect_false(file.exists("_quarto.yml"))
  })
})

test_that("equivalent manuscript paths keep the article and notebook metadata", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines(
      c(
        "directories: {docs: {path: docs}}",
        "quarto-project:",
        "  project: {type: manuscript}",
        "  manuscript: {article: ./paper.qmd, notebooks: [{notebook: ./analysis.qmd, title: Data}]}"
      ),
      "_projr.yml"
    )
    writeLines("# Paper", "paper.qmd")
    writeLines("# Analysis", "analysis.qmd")
    selected <- .build_quarto_project_config(
      scripts = c("analysis.qmd", "paper.qmd")
    )
    expect_identical(selected$manuscript$article, "paper.qmd")
    expect_identical(selected$manuscript$notebooks[[1]]$title, "Data")
    if (nzchar(.build_quarto_path()) && !.is_test_cran()) {
      engines <- .engines_get("!analysis.qmd")
      restore <- .build_engines_backup_project(engines)
      .build_engines_override_project(engines, restore)
      expect_identical(
        basename(.build_quarto_project_inspect()$files$input),
        "paper.qmd"
      )
      restore()
    }
  })
})

test_that("book labels never select or exclude files with matching names", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    dir.create("docs")
    writeLines(
      c(
        "build: {git: false, clear-output: pre}",
        "directories: {docs: {path: docs}}",
        "quarto-project:",
        "  project: {type: book}",
        "  book:",
        "    title: Report",
        "    chapters: [index.qmd, {file: intro.qmd, text: docs/example.qmd}]",
        "    appendices: [{file: extra.qmd, text: intro.qmd}]"
      ),
      "_projr.yml"
    )
    files <- c("index.qmd", "intro.qmd", "extra.qmd")
    file.create(files, "docs/example.qmd")
    invisible(capture.output(plan <- projr_build_plan("patch")))
    expect_identical(as.character(plan$documents), files)
    config <- .build_quarto_project_config(scripts = files[1:2])
    expect_identical(
      config$book$chapters[[2]],
      list(file = "intro.qmd", text = "docs/example.qmd")
    )
    expect_identical(basename(.build_quarto_project_files(config)), files)
    expect_identical(
      .build_quarto_filter_chapters(config$book$appendices, "intro.qmd"),
      config$book$appendices
    )

    part <- list(
      part = "Results",
      chapters = list(list(href = "extra.qmd", text = "intro.qmd"))
    )
    expect_identical(
      .quarto_chapters(list(part), files[2:3]),
      list("intro.qmd", part)
    )
    expect_identical(
      .build_quarto_filter_chapters(list(part), "intro.qmd"),
      list(part)
    )
    dir.create("methods")
    file.create("methods/intro.qmd")
    methods <- list(
      part = "methods",
      chapters = list(list(url = "methods/intro.qmd", text = "Methods"))
    )
    expect_identical(
      .quarto_chapters(list(methods), "methods/intro.qmd"),
      list(methods)
    )
    expect_identical(
      .build_quarto_filter_chapters(list(methods), "methods/intro.qmd"),
      list()
    )
    part$part <- "intro.qmd"
    expect_identical(.quarto_chapters(list(part), "extra.qmd"), part$chapters)
    expect_identical(.quarto_chapter_files(list(part)), files[2:3])
    expect_identical(
      .build_quarto_filter_chapters(list(part), "intro.qmd"),
      part$chapters
    )
  })
})

test_that("Quarto resources cannot be cleared by collected or native outputs", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    dir.create("docs")
    writeLines("# Test", "index.qmd")
    writeLines("original", "docs/data.csv")
    for (resources in c("docs/data.csv", "docs/*.csv", "docs/", "data.csv")) {
      writeLines(
        c(
          "build: {git: false, clear-output: pre}",
          "directories: {docs: {path: docs}}",
          paste0(
            "quarto-project: {project: {type: website, render: [index.qmd], resources: ['",
            resources,
            "']}}"
          )
        ),
        "_projr.yml"
      )
      expect_error(projr_build_plan("patch"), "docs/data.csv")
      expect_error(projr_build_patch(project = root), "docs/data.csv")
      expect_identical(readLines("docs/data.csv"), "original")
    }
    expect_false(dir.exists(".quarto"))
    writeLines(
      c(
        "build: {docs-collect: false}",
        "quarto-project: {project: {type: website, output-dir: docs, resources: [docs/data.csv]}}"
      ),
      "_projr.yml"
    )
    expect_error(projr_build_plan("dev"), "overlaps protected")
    expect_error(projr_build_dev(project = root), "overlaps protected")
    expect_identical(readLines("docs/data.csv"), "original")
    writeLines(
      "quarto-project: {project: {resources: ['docs/*.csv', '!docs/data.csv']}}",
      "_projr-local.yml"
    )
    expect_false(any(basename(.quarto_config_files(NULL)) == "data.csv"))
  })
})

test_that("Quarto project flags cannot bypass profile and output checks", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines(
      c(
        "build: {git: false, docs-collect: false}",
        "directories: {raw-data: {path: source-data}}",
        "quarto-project: {project: {type: website, render: [index.qmd]}}"
      ),
      "_projr.yml"
    )
    writeLines(
      "project: {output-dir: source-data, render: [draft.qmd]}",
      "_quarto-print.yml"
    )
    dir.create("source-data")
    writeLines("keep", "source-data/data.csv")
    file.create("index.qmd", "draft.qmd")
    for (flags in list(
      c("--profile", "print"),
      "--profile=print",
      c("--output-dir", "source-data"),
      "--output-dir=source-data"
    )) {
      for (name in c(
        "quarto_args",
        "pandoc_args",
        "quarto-args",
        "pandoc-args"
      )) {
        args <- stats::setNames(list(flags), name)
        expect_error(
          projr_build_plan("dev", args_engine = args),
          "overlaps raw input"
        )
        expect_error(
          projr_build_dev(project = root, args_engine = args, fetch = FALSE),
          "overlaps raw input"
        )
        expect_identical(readLines("source-data/data.csv"), "keep")
      }
    }
    for (direct in list(
      list(output_dir = "source-data"),
      list("output-dir" = "source-data")
    )) {
      expect_error(
        projr_build_plan("dev", args_engine = direct),
        "overlaps raw input"
      )
      expect_error(
        projr_build_dev(project = root, args_engine = direct, fetch = FALSE),
        "overlaps raw input"
      )
      expect_identical(readLines("source-data/data.csv"), "keep")
      expect_error(
        .quarto_project_args(c(
          direct,
          list(quarto_args = "--output-dir=safe")
        )),
        "only once"
      )
    }
    expect_error(
      .quarto_project_args(list(
        output_dir = "safe",
        "output-dir" = "source-data"
      )),
      "only once"
    )
    expect_error(
      .quarto_project_args(list("output-dir=source-data" = TRUE)),
      "named values"
    )
    expect_false(file.exists("_quarto.yml"))
    args <- list(
      quarto_args = c("--profile=public", "--quiet"),
      pandoc_args = "--output-dir=safe"
    )
    normal <- .build_args_by_engine(
      list(quarto_project = NULL),
      args
    )$quarto_project
    expect_identical(
      normal,
      list(
        quarto_args = c("--quiet", "--output-dir", "safe"),
        profile = "public"
      )
    )
    expect_identical(
      .build_args_by_engine(
        list(quarto_document = "index.qmd"),
        args
      )$quarto_document,
      args
    )
    expect_error(
      .quarto_project_args(c(args, list(profile = "print"))),
      "only once"
    )
    expect_error(
      .quarto_project_args(list(
        quarto_args = "--profile=print",
        pandoc_args = "--profile=print"
      )),
      "only once"
    )
    expect_error(
      .quarto_project_args(list(quarto_args = "--profile")),
      "Missing value"
    )
    writeLines("build: {docs-collect: true}", "_projr-local.yml")
    expect_error(.quarto_project_args(args), "collects Quarto documents")
    expect_error(.quarto_project_args(direct), "collects Quarto documents")
    expect_false(file.exists("VERSION"))
  })
})

test_that("Quarto exclusions survive marker and explicit selections without editing environment files", {
  skip_if(.is_test_cran())
  skip_if(!nzchar(.build_quarto_path()), "Quarto CLI not available")
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines("# Index", "index.qmd")
    writeLines("# Draft", "draft.qmd")
    writeLines("CATALOG=default", "_environment")
    original <- .config_file_bytes("_environment")
    for (book in c(FALSE, TRUE)) {
      writeLines(
        c(
          "directories: {docs: {path: docs}}",
          "quarto-project:",
          if (book) {
            c(
              "  project: {type: book}",
              "  book: {title: Report, chapters: [index.qmd], appendices: [draft.qmd]}"
            )
          } else {
            "  project: {type: website, render: [index.qmd, draft.qmd]}"
          }
        ),
        "_projr.yml"
      )
      selection <- c(if (book) "*.qmd" else "@quarto-project", "!draft.qmd")
      invisible(capture.output(
        plan <- projr_build_plan("dev", steps = selection)
      ))
      expect_identical(as.character(plan$documents), "index.qmd")
      expect_true(projr_build_dev(project = root, steps = selection))
      docs <- projr_path_get_dir("docs", staged = TRUE)
      expect_true(file.exists(file.path(docs, "index.html")))
      expect_false(file.exists(file.path(docs, "draft.html")))
      expect_identical(.config_file_bytes("_environment"), original)
      expect_false(file.exists("_quarto.yml"))
    }
  })
})

test_that("a website respects exclusions for files created by an earlier script", {
  skip_if(.is_test_cran())
  skip_if(!nzchar(.build_quarto_path()), "Quarto CLI not available")
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines(
      c(
        "build: {git: false, clear-output: pre, steps: [prepare.R, '@quarto-project', '!draft.qmd']}",
        "directories: {docs: {path: docs}}",
        "quarto-project:",
        "  project: {type: website, render: [index.qmd, generated.qmd, draft.qmd]}"
      ),
      "_projr.yml"
    )
    dir.create("docs")
    writeLines("# Intro", "index.qmd")
    writeLines(
      c(
        "writeLines('# Generated', 'generated.qmd')",
        "writeLines('# Draft', 'draft.qmd')"
      ),
      "prepare.R"
    )
    writeLines(
      "quarto-project: {website: {title: Example, navbar: {logo: docs/logo.svg}}}",
      "_projr-local.yml"
    )
    writeLines("<svg/>", "docs/logo.svg")
    expect_error(projr_build_plan("patch"), "docs/logo.svg")
    expect_error(projr_build_patch(project = root), "docs/logo.svg")
    expect_identical(readLines("docs/logo.svg"), "<svg/>")
    expect_false(file.exists("draft.qmd"))
    unlink("_projr-local.yml")
    expect_true(projr_build_patch(project = root))
    expect_true(file.exists("docs/generated.html"))
    expect_false(file.exists("docs/draft.html"))
    unlink("generated.qmd")
    expect_true(projr_build_dev(
      project = root,
      steps = c("prepare.R", "@quarto-project", "!draft.qmd")
    ))
    staged <- projr_path_get_dir("docs", staged = TRUE)
    expect_true(file.exists(file.path(staged, "generated.html")))
    expect_false(file.exists(file.path(staged, "draft.html")))
  })
})

test_that("Quarto discovers and excludes long Markdown extensions", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines("quarto-project: {project: {type: website}}", "_projr.yml")
    files <- c("index.qmd", "draft.markdown", "misc.rmarkdown")
    file.create(files)
    expect_setequal(basename(.build_document_sources(.engines_get())), files)
    exclude <- paste0("!", files[-1L])
    for (steps in list(exclude, c("@quarto-project", exclude))) {
      engines <- .engines_get(.scripts_get_final(steps))
      expect_identical(basename(.build_document_sources(engines)), "index.qmd")
      if (nzchar(.build_quarto_path()) && !.is_test_cran()) {
        restore <- .build_engines_backup_project(engines)
        .build_engines_override_project(engines, restore)
        expect_identical(
          basename(.build_quarto_project_inspect()$files$input),
          "index.qmd"
        )
        restore()
      }
    }
  })
})

test_that("native profile assets combine before a projr list replaces them", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    dir.create("docs")
    writeLines("body {}", "docs/style.css")
    file.create("print.css", "index.qmd", "prepare.R")
    writeLines(
      c(
        "build: {git: false, clear-output: pre, steps: [prepare.R, '@quarto-project']}",
        "directories: {docs: {path: docs}}",
        "profile: {quarto: print}",
        "quarto-project: {book: {chapters: [index.qmd, generated.qmd]}}"
      ),
      "_projr.yml"
    )
    writeLines(
      c("project: {type: book}", "format: {html: {css: [docs/style.css]}}"),
      "_quarto.yml"
    )
    writeLines("format: {html: {css: [print.css]}}", "_quarto-print.yml")
    expect_error(projr_build_plan("patch"), "docs/style.css")
    expect_error(projr_build_patch(project = root), "docs/style.css")
    expect_identical(readLines("docs/style.css"), "body {}")
    writeLines(
      "quarto-project: {format: {html: {css: [print.css]}}}",
      "_projr-local.yml"
    )
    expect_false("style.css" %in% basename(.quarto_config_files("print")))
  })
})

test_that("render scripts and local navigation links survive output clearing", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    dir.create("docs")
    file.create("index.qmd")
    writeLines("writeLines('built','prepared.txt')", "docs/setup.R")
    writeLines("original", "docs/data.csv")
    original <- .config_file_bytes("docs/data.csv")
    writeLines("print('prepared')", "docs/setup.py")
    writeLines("meta: {name: Example}", "docs/_brand.yml")
    config <- c(
      "build: {git: false, clear-output: post}",
      "directories: {docs: {path: docs}}",
      "quarto-project:",
      "  project:",
      "    type: website",
      "    render: [index.qmd]"
    )
    for (setting in c(
      "    brand: docs/_brand.yml",
      "    pre-render: python3 -W ignore docs/setup.py",
      "    pre-render: env python3 docs/setup.py",
      "    pre-render: R --file=docs/setup.R",
      "    pre-render: docs/setup.R",
      "    pre-render: Rscript docs/setup.R",
      '    post-render: Rscript --vanilla "docs/setup.R"',
      "    post-render: [docs/setup.R --check]",
      "  website: {navbar: {logo: logo.svg, logo-href: docs/data.csv}}",
      "  website: {other-links: [{text: Data, href: docs/data.csv}]}",
      "  website: {code-links: {text: Code, href: docs/setup.R}}",
      "  website: {sidebar: {contents: [docs/data.csv]}}",
      "  website: {sidebar: {contents: [{text: Guide, section: docs/data.csv, contents: [index.qmd]}]}}",
      "  website: {sidebar: [{contents: [{section: Overview, contents: [{section: /docs/data.csv}]}]}]}",
      "  website: {navbar: {left: [docs/data.csv]}}",
      "  website: {navbar: {left: [{text: Download, href: docs/data.csv}]}}"
    )) {
      clear <- if (grepl("logo-href|sidebar", setting)) {
        sub("post", "pre", config)
      } else {
        config
      }
      writeLines(c(clear, setting), "_projr.yml")
      path <- regmatches(setting, regexpr("docs/[a-zA-Z_.]+", setting))
      expect_error(projr_build_plan("patch"), path)
      expect_error(projr_build_patch(project = root), path)
      expect_true(file.exists(path))
      expect_identical(.config_file_bytes("docs/data.csv"), original)
      expect_false(file.exists("prepared.txt"))
    }
    writeLines(
      c(
        config,
        "  website: {navbar: {left: [{text: docs/setup.R, href: 'https://example.org/docs/data.csv'}]}}"
      ),
      "_projr.yml"
    )
    expect_length(.quarto_config_files(NULL), 0L)
    writeLines(
      c(
        config,
        "  website: {sidebar: {contents: [{section: docs, text: docs/setup.R}, {section: index.qmd, href: docs/data.csv}]}}"
      ),
      "_projr.yml"
    )
    expect_identical(basename(.quarto_config_files(NULL)), "index.qmd")
    file.create("docs/my script.py")
    expect_identical(
      basename(.quarto_local_assets(list(
        project = list(
          `pre-render` = 'python3 -u "docs/my script.py" result.csv'
        )
      ))),
      "my script.py"
    )
  })
})

test_that("Quarto YAML roots and labels survive staging without changing projr booleans", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    file.create("index.qmd", "draft.qmd")
    writeLines(
      c("build: {git: No}", "directories: {docs: {path: docs}}"),
      "_projr.yml"
    )
    writeLines(
      c(
        "project: {type: website, render: [index.qmd]}",
        "website: {title: No, navbar: {left: [{text: Yes, href: index.qmd}]}}"
      ),
      "_quarto.yaml"
    )
    expect_identical(names(.engines_get()), "quarto_project")
    writeLines(
      "quarto-project: {website: {description: On, search: false}}",
      "_projr-local.yml"
    )
    expect_false(.yml_get(NULL)$build$git)
    expect_identical(
      .yml_parse(
        "quarto-project: {labels: [Yes, No, On, Off, true, FALSE]}",
        "test"
      )[["quarto-project"]]$labels,
      list("Yes", "No", "On", "Off", TRUE, FALSE)
    )
    original <- .config_file_bytes("_quarto.yaml")
    engines <- .engines_get()
    restore <- .build_engines_backup_project(engines)
    .build_engines_override_project(engines, restore)
    website <- .quarto_read("_quarto.yaml")$website
    expect_identical(website$title, "No")
    expect_identical(website$navbar$left[[1]]$text, "Yes")
    expect_identical(website$description, "On")
    expect_false(website$search)
    expect_false(file.exists("_quarto.yml"))
    if (nzchar(.build_quarto_path()) && !.is_test_cran()) {
      expect_identical(
        basename(.build_quarto_project_inspect()$files$input),
        "index.qmd"
      )
    }
    restore()
    expect_identical(.config_file_bytes("_quarto.yaml"), original)
    writeLines("project: {type: book}", "_quarto.yml")
    expect_identical(.build_quarto_project_config()$project$type, "book")
  })
})

test_that("late exclusions reject ambiguous directory globs", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines("build: {git: false}", "_projr.yml")
    expect_error(.quarto_late_render("pages*"), "Cannot safely exclude")
    patterns <- c("*.qmd", "pages/*.{qmd,md}", "!draft*")
    expect_identical(.quarto_late_render(patterns), patterns)
  })
})

test_that("native Quarto pre-render can add wanted pages without reviving excluded drafts", {
  skip_if(.is_test_cran())
  skip_if(!nzchar(.build_quarto_path()), "Quarto CLI not available")
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines("directories: {docs: {path: docs}}", "_projr.yml")
    writeLines("# Index", "index.qmd")
    writeLines(
      c(
        "dir.create('pages', showWarnings = FALSE)",
        "writeLines('# Draft', 'draft.qmd')",
        "writeLines('# Public', 'pages/public.qmd')",
        "writeLines('# Private', 'pages/draft.qmd')"
      ),
      "gen.R"
    )
    for (selection in c(
      "",
      "  render: [index.qmd, pages]",
      "  render: [index.qmd, '*']",
      "  render: [index.qmd, '**/*']"
    )) {
      unlink(c("draft.qmd", "pages"), recursive = TRUE)
      writeLines(
        c(
          "# keep",
          "project:",
          "  type: website",
          "  pre-render: gen.R",
          selection
        ),
        "_quarto.yml"
      )
      original <- .config_file_bytes("_quarto.yml")
      expect_true(projr_build_dev(
        project = root,
        steps = c("@quarto-project", "!draft.qmd", "!pages/dr*.qmd")
      ))
      docs <- projr_path_get_dir("docs", staged = TRUE)
      expect_true(file.exists("draft.qmd"))
      expect_true(file.exists("pages/draft.qmd"))
      expect_setequal(
        list.files(docs, recursive = TRUE, pattern = "[.]html$"),
        c("index.html", "pages/public.html")
      )
      expect_identical(.config_file_bytes("_quarto.yml"), original)
    }
  })
})

test_that("Quarto output overrides expose former output pages to selection", {
  skip_if(.is_test_cran())
  skip_if(!nzchar(.build_quarto_path()), "Quarto CLI not available")
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    dir.create("docs")
    writeLines("# Index", "index.qmd")
    writeLines("# Draft", "docs/draft.qmd")
    writeLines("# Public", "docs/public.qmd")
    writeLines(
      c(
        "build: {git: false, docs-collect: false}",
        "quarto-project: {project: {type: website, output-dir: docs}}"
      ),
      "_projr.yml"
    )
    steps <- c("@quarto-project", "!docs/draft.qmd")
    for (options in list(
      list(output_dir = "rendered"),
      list(quarto_args = "--output-dir=rendered")
    )) {
      plan <- projr_build_plan("dev", steps = steps, args_engine = options)
      expect_setequal(
        as.character(plan$documents),
        c("index.qmd", "docs/public.qmd")
      )
      expect_true(projr_build_dev(
        project = root,
        steps = steps,
        args_engine = options,
        fetch = FALSE
      ))
      expect_true(file.exists("rendered/docs/public.html"))
      expect_false(file.exists("rendered/docs/draft.html"))
      expect_false(file.exists("_quarto.yml"))
    }
  })
})

test_that("plain pipeline selections survive exclusions from another list", {
  skip_if(.is_test_cran())
  skip_if(!nzchar(.build_quarto_path()), "Quarto CLI not available")
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines("# Index", "index.qmd")
    writeLines("# Draft", "draft.qmd")
    writeLines("project: {type: website}", "_quarto.yml")
    writeLines(
      c(
        "build: {git: false, steps: [index.qmd, '!draft.qmd', {pipeline: report}]}",
        "pipelines: {report: {steps: [draft.qmd]}}",
        "directories: {docs: {path: docs}}"
      ),
      "_projr.yml"
    )
    expect_setequal(
      as.character(projr_build_plan("dev")$documents),
      c("index.qmd", "draft.qmd")
    )
    expect_true(projr_build_dev(project = root))
    docs <- projr_path_get_dir("docs", staged = TRUE)
    expect_true(all(file.exists(file.path(
      docs,
      c("index.html", "draft.html")
    ))))
  })
})

test_that("projr setters retain Quarto booleans and labels", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines("# Index", "index.qmd")
    writeLines(
      c(
        "build: {git: false}",
        "directories: {docs: {path: docs}}",
        "quarto-project:",
        "  project: {type: website, render: [index.qmd]}",
        "  website: {title: No, search: false}",
        "  format: {html: {toc: true}}"
      ),
      "_projr.yml"
    )
    original <- projr_yml_get()[["quarto-project"]]
    projr_yml_dir_path_set("output", "results")
    expect_identical(projr_yml_get()[["quarto-project"]], original)
    .yml_set_root(.yml_get_default())
    expect_identical(projr_yml_get()[["quarto-project"]], original)
    expect_true(any(grepl("git: no", readLines("_projr.yml"))))
    if (nzchar(.build_quarto_path()) && !.is_test_cran()) {
      engines <- .engines_get()
      restore <- .build_engines_backup_project(engines)
      .build_engines_override_project(engines, restore)
      expect_identical(
        basename(.build_quarto_project_inspect()$files$input),
        "index.qmd"
      )
      restore()
    }
  })
})

test_that("active Quarto brand assets survive output cleanup", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    dir.create("docs")
    writeLines("# Hello", "index.qmd")
    writeLines("<svg/>", "docs/logo.svg")
    config <- c(
      "build: {git: false, clear-output: pre}",
      "directories: {docs: {path: docs}}",
      "quarto-project:",
      "  website: {title: MyShop, navbar: {left: [index.qmd]}}"
    )
    for (brand in c("", ", brand: _brand.yml")) {
      logo <- if (nzchar(brand)) "docs/logo.svg" else "/docs/logo.svg"
      writeLines(paste0("logo: {medium: ", logo, "}"), "_brand.yml")
      writeLines(
        c(
          config,
          paste0("  project: {type: website, render: [index.qmd]", brand, "}")
        ),
        "_projr.yml"
      )
      expect_error(projr_build_plan("patch"), "docs/logo.svg")
      expect_error(projr_build_patch(project = root), "docs/logo.svg")
      expect_identical(readLines("docs/logo.svg"), "<svg/>")
    }
    dir.create("_brand")
    writeLines(
      c(
        "logo:",
        "  images: {mark: {path: ../docs/logo.svg, alt: ../docs/label.svg}}",
        "  medium: {light: mark, dark: ../docs/dark.svg}",
        "typography:",
        "  fonts: [{family: MyFont, source: file, files: [{path: ../docs/face.woff}]}]"
      ),
      "_brand/_brand.yaml"
    )
    file.create("docs/label.svg", "docs/dark.svg", "docs/face.woff")
    for (brand in list(TRUE, list(light = "_brand/_brand.yaml"))) {
      expect_setequal(
        basename(.quarto_brand_files(list(brand = brand))),
        c("_brand.yaml", "logo.svg", "dark.svg", "face.woff")
      )
    }
    expect_length(
      .quarto_brand_files(list(
        brand = FALSE,
        project = list(brand = "_brand.yml")
      )),
      0L
    )
  })
})

test_that("manuscript resources are protected before notebook generation", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    dir.create("docs")
    writeLines("# Article", "main.qmd")
    writeLines("original", "docs/data.csv")
    writeLines("writeLines('# Notebook', 'generated.qmd')", "prepare.R")
    writeLines(
      c(
        "build: {git: false, clear-output: pre, steps: [prepare.R, '@quarto-project']}",
        "directories: {docs: {path: docs}}",
        "quarto-project:",
        "  project: {type: manuscript}",
        "  manuscript: {article: main.qmd, notebooks: [generated.qmd], resources: [docs/data.csv]}"
      ),
      "_projr.yml"
    )
    expect_error(projr_build_plan("patch"), "docs/data.csv")
    expect_error(
      .quarto_check_before_clear(
        list(r = "prepare.R", quarto_project = NULL),
        NULL
      ),
      "docs/data.csv"
    )
    expect_error(projr_build_patch(project = root), "docs/data.csv")
    expect_false(file.exists("generated.qmd"))
    expect_identical(readLines("docs/data.csv"), "original")
    if (nzchar(.build_quarto_path()) && !.is_test_cran()) {
      writeLines("# Notebook", "generated.qmd")
      engines <- list(quarto_project = NULL)
      restore <- .build_engines_backup_project(engines)
      .build_engines_override_project(engines, restore)
      resources <- .build_quarto_project_inspect()$files$resources
      restore()
      expect_true("data.csv" %in% basename(resources))
    }
  })
})

test_that("Quarto project options cannot replace the selected render target", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    dir.create("pages")
    writeLines("# Index", "index.qmd")
    writeLines("# Required", "pages/required.qmd")
    writeLines(
      c(
        "build: {git: false}",
        "directories: {docs: {path: docs}}",
        "quarto-project: {project: {type: website}}"
      ),
      "_projr.yml"
    )
    steps <- c("index.qmd", "pages/required.qmd")
    for (options in list(
      list(input = "index.qmd"),
      list(quarto_project = list(input = "pages")),
      list(inp = "index.qmd"),
      list("index.qmd"),
      list(quarto_args = "index.qmd"),
      list(pandoc_args = "index.qmd")
    )) {
      expect_error(
        projr_build_plan("dev", steps = steps, args_engine = options),
        "input must be the project root"
      )
      expect_error(
        projr_build_dev(project = root, steps = steps, args_engine = options),
        "input must be the project root"
      )
      expect_false(file.exists("VERSION"))
    }
    expect_length(.quarto_project_args(list(input = ".")), 0L)
    expect_length(.quarto_project_args(list(input = root)), 0L)
  })
})

test_that("inline Quarto brand settings are read as assets and preserve native discovery", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    dir.create("assets")
    writeLines(
      '<svg xmlns="http://www.w3.org/2000/svg" width="20" height="20"/>',
      "assets/logo.svg"
    )
    writeLines("# Index", "index.qmd")
    writeLines(
      c("build: {git: false}", "directories: {docs: {path: docs}}"),
      "_projr.yml"
    )
    writeLines(
      c("project: {type: website}", "brand: {logo: {medium: assets/logo.svg}}"),
      "_quarto.yml"
    )
    original <- .config_file_bytes("_quarto.yml")
    expect_true("logo.svg" %in% basename(.quarto_config_files(NULL)))
    expect_identical(
      as.character(projr_build_plan("dev")$documents),
      "index.qmd"
    )
    if (nzchar(.build_quarto_path()) && !.is_test_cran()) {
      expect_true(projr_build_dev(project = root))
      docs <- projr_path_get_dir("docs", staged = TRUE)
      expect_true(file.exists(file.path(docs, "index.html")))
      expect_identical(.config_file_bytes("_quarto.yml"), original)
    }
    writeLines("logo: {medium: /assets/extra.svg}", "_brand.yml")
    file.create("assets/extra.svg")
    expect_true(all(
      c("logo.svg", "extra.svg") %in% basename(.quarto_config_files(NULL))
    ))
  })
})

test_that("Quarto protects both URL-encoded and decoded local assets", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    dir.create("docs")
    writeLines("# Home", "index.qmd")
    for (source in c(
      "navbar: {logo: /docs/test%20mark.svg}",
      "navbar: {left: [{href: 'docs/test%20mark.svg?download#here', text: Link}]}",
      "title: Brand"
    )) {
      writeLines(
        c(
          "build: {git: false, clear-output: pre}",
          "directories: {docs: {path: docs}}",
          "quarto-project:",
          "  project: {type: website, render: [index.qmd]}",
          paste0("  website: {", source, "}")
        ),
        "_projr.yml"
      )
      if (source == "title: Brand") {
        writeLines("logo: {medium: docs/test%20mark.svg}", "_brand.yml")
      }
      writeLines("original", "docs/test mark.svg")
      expect_error(projr_build_plan("patch"), "docs/test mark.svg")
      expect_error(projr_build_patch(project = root), "docs/test mark.svg")
      expect_identical(readLines("docs/test mark.svg"), "original")
      file.create("docs/test%20mark.svg")
      expect_true(all(
        c("test mark.svg", "test%20mark.svg") %in%
          basename(.quarto_config_files(NULL))
      ))
      unlink("docs/test%20mark.svg")
    }
    expect_setequal(
      .quarto_asset_paths("/a%23b.csv?download#top"),
      c("a%23b.csv", "a#b.csv")
    )
  })
})

test_that("Quarto project-root metadata overrides are restored", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    dir.create("includes")
    writeLines("# Home", "index.qmd")
    writeLines("# Draft", "draft.qmd")
    writeLines("quarto-project: {project: {render: [index.qmd]}}", "_projr.yml")
    include <- "includes/pages.yml"
    writeLines(c("# keep", "project: {render: [draft.qmd]}"), include)
    original <- .config_file_bytes(include)
    for (field in c(
      "metadata-file: /includes/pages.yml",
      "metadata-files: [/includes/pages.yml]"
    )) {
      writeLines(c("project: {type: website}", field), "_quarto.yml")
      engines <- .engines_get()
      restore <- .build_engines_backup_project(engines)
      .build_engines_override_project(engines, restore)
      expect_null(.quarto_read(include)$project$render)
      if (nzchar(.build_quarto_path()) && !.is_test_cran()) {
        expect_identical(
          basename(.build_quarto_project_inspect()$files$input),
          "index.qmd"
        )
      }
      restore()
      expect_identical(.config_file_bytes(include), original)
    }
  })
})

test_that("root-relative Quarto selections match absolute projr documents", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines("directories: {docs: {path: docs}}", "_projr.yml")
    for (file in c("index", "res", "appendix", "paper", "notes")) {
      writeLines(paste("#", file), paste0(file, ".qmd"))
    }
    for (book in c(TRUE, FALSE)) {
      if (book) {
        config <- "book: {title: Report, chapters: [index.qmd, {part: Results, chapters: [/res.qmd]}], appendices: [/appendix.qmd]}"
        files <- c("index.qmd", "res.qmd", "appendix.qmd")
      } else {
        config <- "manuscript: {article: /paper.qmd, notebooks: [{notebook: /notes.qmd, title: Analysis}]}"
        files <- c("notes.qmd", "paper.qmd")
      }
      type <- if (book) "book" else "manuscript"
      writeLines(
        c(paste0("project: {type: ", type, "}"), config),
        "_quarto.yml"
      )
      original <- .config_file_bytes("_quarto.yml")
      absolute <- as.character(.path_get(files))
      expect_setequal(
        .build_quarto_project_files(.build_quarto_project_config()),
        absolute
      )
      selected <- .build_quarto_project_config(scripts = absolute)
      if (book) {
        expect_length(selected$book$chapters, 2L)
        expect_identical(selected$book$chapters[[2]]$part, "Results")
        expect_identical(selected$book$appendices, list("/appendix.qmd"))
      } else {
        expect_identical(selected$manuscript$article, "paper.qmd")
        expect_identical(selected$manuscript$notebooks[[1]]$title, "Analysis")
      }
      if (nzchar(.build_quarto_path()) && !.is_test_cran()) {
        excluded <- if (book) "appendix.qmd" else "notes.qmd"
        for (steps in list(absolute, paste0("!", excluded))) {
          engines <- .engines_get(steps)
          restore <- .build_engines_backup_project(engines)
          .build_engines_override_project(engines, restore)
          inputs <- basename(.build_quarto_project_inspect()$files$input)
          restore()
          expected <- if (length(steps) == 1L) {
            setdiff(files, excluded)
          } else {
            files
          }
          expect_equal(sort(inputs), sort(expected))
          expect_identical(.config_file_bytes("_quarto.yml"), original)
        }
      }
    }
  })
})

test_that("Quarto rechecks redirected native outputs against earlier and current inputs", {
  skip_if(.is_test_cran())
  skip_if(!nzchar(.build_quarto_path()), "Quarto CLI not available")
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines(
      "build: {git: false, docs-collect: false}\nquarto-project: {project: {type: website, render: [index.qmd]}}",
      "_projr.yml"
    )
    writeLines("# Home", "index.qmd")
    dir.create("site")
    writeLines("# Later", "site/finish.R")
    writeLines("<svg/>", "site/logo.svg")
    steps <- c("prepare.R", "@quarto-project")
    for (later in c(TRUE, FALSE)) {
      generated <- c(
        "project: {output-dir: site}",
        if (!later) "website: {navbar: {logo: site/logo.svg}}"
      )
      writeLines(
        paste0("writeLines(", deparse1(generated), ", '_quarto.yml')"),
        "prepare.R"
      )
      expect_error(
        projr_build_dev(
          project = root,
          steps = c(steps, if (later) "site/finish.R"),
          fetch = FALSE
        ),
        "Native document output overlaps protected project files"
      )
      expect_identical(readLines("site/finish.R"), "# Later")
      expect_identical(readLines("site/logo.svg"), "<svg/>")
      expect_identical(readLines("_quarto.yml"), generated)
      unlink("_quarto.yml")
    }
    writeLines(
      "writeLines('project: {output-dir: safe}', '_quarto.yml')",
      "prepare.R"
    )
    expect_true(projr_build_dev(
      project = root,
      steps = c(steps, "site/finish.R"),
      fetch = FALSE
    ))
    expect_true(file.exists("safe/index.html"))
  })
})

test_that("explicit Quarto website steps preserve literal glob characters", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines(
      c(
        "build: {git: false, steps: ['report[1].qmd']}",
        "directories: {docs: {path: docs}}",
        "quarto-project: {project: {type: website}}"
      ),
      "_projr.yml"
    )
    dir.create("nested")
    literals <- c("report[1].qmd", "report{1,2}.qmd")
    if (.Platform$OS.type != "windows") {
      literals <- c(literals, "report*.qmd", "report?.qmd", "report(a|b).qmd")
    }
    for (name in c(literals, "nested/report[1].qmd", "report1.qmd")) {
      writeLines("# Page", name)
    }
    expect_identical(
      as.character(projr_build_plan("dev")$documents),
      "report[1].qmd"
    )
    expect_setequal(
      basename(.build_quarto_project_files(.build_quarto_project_config(
        scripts = literals
      ))),
      literals
    )
    # An authored render glob retains its normal meaning.
    expect_identical(
      basename(.quarto_render_files(
        "report[1].qmd",
        .path_get(c("report1.qmd", literals))
      )),
      "report1.qmd"
    )
    for (type in c("book", "manuscript")) {
      expect_error(
        .quarto_selection(list(project = list(type = type)), literals),
        "as a glob"
      )
    }
    if (nzchar(.build_quarto_path()) && !.is_test_cran()) {
      engines <- .engines_get(literals)
      restore <- .build_engines_backup_project(engines)
      .build_engines_override_project(engines, restore)
      inputs <- .build_quarto_project_inspect()$files$input
      restore()
      expect_equal(sort(basename(inputs)), sort(literals))
      expect_true(projr_build_dev(project = root, fetch = FALSE))
      docs <- projr_path_get_dir("docs", staged = TRUE)
      expect_true(file.exists(file.path(docs, "report[1].html")))
      expect_false(file.exists(file.path(docs, "report1.html")))
    }
  })
})

test_that("pending Quarto chapters protect metadata files without treating labels as files", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    dir.create("docs")
    writeLines("# Home", "index.qmd")
    writeLines("writeLines('# Generated', 'generated.qmd')", "prepare.R")
    writeLines("<svg/>", "docs/banner.svg")
    writeLines("{}", "docs/custom.theme")
    writeLines("toc-title-document: Contents", "docs/labels.yml")
    writeLines("keep", "docs/label")
    base <- c(
      "build: {git: false, clear-output: pre, steps: [prepare.R, '@quarto-project']}",
      "directories: {docs: {path: docs}}",
      "quarto-project:",
      "  project: {type: book}",
      "  book: {title: docs/label, chapters: [index.qmd, generated.qmd]}",
      "  website: {navbar: {left: [{text: docs/label, href: index.qmd}]}}",
      "  format:",
      "    html:",
      "      html-math-method: {method: docs/label}"
    )
    engines <- list(r = "prepare.R", quarto_project = NULL)
    for (setting in c(
      "      title-block-banner: docs/banner.svg",
      "      highlight-style: docs/custom.theme",
      "  language: /docs/labels.yml"
    )) {
      writeLines(c(base, setting), "_projr.yml")
      path <- sub(".*: /?", "", setting)
      before <- .config_file_bytes(path)
      expect_error(projr_build_plan("patch"), path)
      expect_error(.quarto_check_before_clear(engines, NULL), path)
      expect_error(projr_build_patch(project = root), path)
      expect_identical(.config_file_bytes(path), before)
      expect_false(file.exists("generated.qmd"))
    }
    writeLines(base, "_projr.yml")
    expect_no_error(.quarto_check_before_clear(engines, NULL))
    expect_length(
      .quarto_metadata_resources(list(description = strrep("a", 500L))),
      0L
    )

    # An excluded manuscript notebook must not reappear as metadata.
    writeLines(
      c(
        base[1:3],
        "  project: {type: manuscript}",
        "  manuscript: {article: index.qmd, notebooks: [generated.qmd, docs/notes.qmd]}"
      ),
      "_projr.yml"
    )
    writeLines("# Notes", "docs/notes.qmd")
    attr(engines, "excluded_documents") <- "!docs/notes.qmd"
    expect_no_error(.quarto_check_before_clear(engines, NULL))
  })
})

test_that("Quarto pre-render preserves literal exclusions and generated globs together", {
  skip_if(.is_test_cran())
  skip_if(!nzchar(.build_quarto_path()), "Quarto CLI not available")
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines("directories: {docs: {path: docs}}", "_projr.yml")
    writeLines("project: {type: website, pre-render: gen.R}", "_quarto.yml")
    writeLines("# Home", "index.qmd")
    writeLines("# Private", "report[1].qmd")
    writeLines("# Public", "report1.qmd")
    writeLines(
      c(
        "writeLines('# Private', 'draft1.qmd')",
        "writeLines('# Public', 'draft3.qmd')"
      ),
      "gen.R"
    )
    steps <- c("@quarto-project", "!report[1].qmd", "!draft[12].qmd")
    expect_setequal(
      as.character(projr_build_plan("dev", steps = steps)$documents),
      c("index.qmd", "report1.qmd")
    )
    expect_true(projr_build_dev(project = root, steps = steps, fetch = FALSE))
    docs <- projr_path_get_dir("docs", staged = TRUE)
    expect_true(file.exists("draft1.qmd"))
    expect_setequal(
      list.files(docs, pattern = "[.]html$"),
      c("index.html", "report1.html", "draft3.html")
    )
  })
})

test_that("implicit Quarto Connect selection precedes group defaults and restores overrides", {
  root <- withr::local_tempdir()
  withr::local_envvar(c(RSTUDIO_PRODUCT = "CONNECT", QUARTO_PROFILE = NA))
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines(
      c(
        "directories: {docs: {path: docs}}",
        "quarto-project: {project: {type: website, render: [index.qmd]}}"
      ),
      "_projr.yml"
    )
    writeLines("# Index", "index.qmd")
    writeLines("# Draft", "draft.qmd")
    writeLines("project: {render: [draft.qmd]}", "_quarto-preview.yml")
    for (ext in c("yml", "yaml")) {
      file <- paste0("_quarto-connect.", ext)
      writeLines(c("# preserve", "project: {render: [draft.qmd]}"), file)
      original <- .config_file_bytes(file)
      if (ext == "yaml") {
        writeLines("profile: {group: [preview, connect]}", "_quarto.yml")
      }
      expect_identical(basename(names(.quarto_layers(NULL)$layers)), file)
      expect_identical(
        basename(names(.quarto_layers("preview")$layers)),
        "_quarto-preview.yml"
      )
      engines <- .engines_get("index.qmd")
      restore <- .build_engines_backup_project(engines)
      .build_engines_override_project(engines, restore)
      expect_null(.quarto_read(file)$project$render)
      if (nzchar(.build_quarto_path()) && !.is_test_cran()) {
        inspected <- .build_quarto_project_inspect()$files
        expect_identical(basename(inspected$input), "index.qmd")
        expect_true(file %in% basename(inspected$config))
      }
      restore()
      expect_identical(.config_file_bytes(file), original)
      writeLines("profile: {default: preview}", "_quarto.yml")
      expect_identical(
        basename(names(.quarto_layers(NULL)$layers)),
        "_quarto-preview.yml"
      )
      unlink(file)
    }
  })
})

test_that("Quarto translation files include only active language families", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    dir.create("docs")
    writeLines("directories: {docs: {path: docs}}", "_projr.yml")
    writeLines("# Home", "index.qmd")
    files <- c(
      "docs/labels.yaml",
      "docs/labels-fr.yaml",
      "_language.yml",
      "_language-fr.yml"
    )
    for (file in c(
      files,
      "docs/labels-fr.yml",
      "docs/labels2.yaml",
      "_language.yaml"
    )) {
      writeLines("toc-title-document: Contents", file)
    }
    writeLines(
      c("project: {type: website}", "language: /docs/labels.yaml"),
      "_quarto.yml"
    )
    expected <- c("_quarto.yml", basename(files))
    expect_setequal(basename(.quarto_config_files(NULL)), expected)
    if (nzchar(.build_quarto_path()) && !.is_test_cran()) {
      expect_setequal(
        basename(.build_quarto_project_inspect()$files$config),
        expected
      )
    }
    writeLines(
      c(
        "project: {type: website}",
        "language: {toc-title-document: /docs/labels.yaml}"
      ),
      "_quarto.yml"
    )
    expect_false("labels.yaml" %in% basename(.quarto_config_files(NULL)))
  })
})

test_that("Quarto preserves page fragments and downloads in site markup", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    dir.create("book")
    dir.create("docs")
    writeLines("# Home", "book/a.qmd")
    base <- c(
      "build: {git: false, clear-output: pre}",
      "directories: {docs: {path: docs}}",
      "quarto-project:",
      "  project: {type: website, render: [book/a.qmd]}",
      "  website:"
    )
    fields <- c(
      "body-header",
      "body-footer",
      "margin-header",
      "margin-footer",
      "header",
      "footer"
    )
    fragments <- paste0("docs/", fields, ".html")
    for (i in seq_along(fields)) {
      writeLines(paste0("<span>fragment-", i, "</span>"), fragments[i])
    }
    file.create(
      "docs/news.csv",
      "docs/test.csv",
      "docs/my image.png",
      "docs/plain.csv"
    )
    settings <- c(
      paste0("    ", fields[1:4], ": ../", fragments[1:4]),
      "    sidebar: {header: ../docs/header.html, footer: ../docs/footer.html, contents: [book/a.qmd]}",
      "    page-footer: '[Download](/docs/test.csv)'",
      "    announcement: '[News](/docs/news.csv)'"
    )
    writeLines(c(base, settings), "_projr.yml")
    inputs <- .quarto_config_files(NULL, "book/a.qmd")
    expect_setequal(
      as.character(fs::path_rel(inputs)),
      c("book/a.qmd", fragments, "docs/news.csv", "docs/test.csv")
    )
    expect_error(projr_build_patch(project = root), "docs/")
    expect_true(all(file.exists(fragments)))
    for (line in settings[6:7]) {
      writeLines(c(base, line), "_projr.yml")
      expect_error(projr_build_plan("patch"), "docs/(test|news).csv")
    }
    writeLines(
      c(
        base,
        "    page-footer: 'Read docs/plain.csv or [online](https://example.org/docs/test.csv) or `[code](/docs/news.csv)`'"
      ),
      "_projr.yml"
    )
    expect_length(.quarto_config_files(NULL, "book/a.qmd"), 0)
    expect_length(.quarto_markup_links("<!-- no links -->"), 0L)
    book <- list(
      book = list(
        sidebar = list(list(header = "/docs/header.html")),
        "page-footer" = list(
          left = "![alt](../docs/my%20image.png?raw=1#x)",
          right = '<a href="/docs/test.csv">get</a><img src="../docs/news.csv">'
        )
      )
    )
    expect_setequal(
      as.character(fs::path_rel(.quarto_page_assets(book, "book/a.qmd"))),
      c(
        "docs/header.html",
        "docs/test.csv",
        "docs/news.csv",
        "docs/my image.png"
      )
    )
  })
})

test_that("Quarto inspection accepts sidebars with missing fragment fields", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines("build: {git: false}", "_projr.yml")
    writeLines("Main header", "fragment.html")
    bars <- data.frame(title = c("Main", "Draft"))
    assets <- function(bars) {
      basename(.quarto_page_assets(
        list(website = list(sidebar = bars)),
        "index.qmd"
      ))
    }
    expect_length(assets(bars), 0L)
    bars$header <- c("fragment.html", NA_character_)
    expect_identical(assets(bars), "fragment.html")
    bars$footer <- rev(bars$header)
    bars$header <- NULL
    expect_identical(assets(bars), "fragment.html")
  })
})

test_that("Quarto checks multiple inspected sidebars before clearing", {
  skip_if(.is_test_cran())
  skip_if(!nzchar(.build_quarto_path()), "Quarto CLI not available")
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines("build: {git: false, clear-output: pre}", "_projr.yml")
    writeLines("# Home", "index.qmd")
    writeLines("# Draft", "draft.qmd")
    writeLines("Main header", "fragment.html")
    writeLines(
      c(
        "project: {type: website, render: [index.qmd, draft.qmd]}",
        "website:",
        "  sidebar:",
        "    - {title: Main, contents: [index.qmd]}",
        "    - {title: Draft, contents: [draft.qmd]}"
      ),
      "_quarto.yml"
    )
    expect_no_error(.quarto_check_before_clear(.engines_get(), NULL))
    writeLines(
      sub(
        "title: Main",
        "title: Main, header: fragment.html",
        readLines("_quarto.yml")
      ),
      "_quarto.yml"
    )
    actual <- .build_quarto_project_inspect()
    expect_identical(
      basename(.quarto_page_assets(actual$config, actual$files$input)),
      "fragment.html"
    )
  })
})

test_that("Quarto protects fragments in sibling output directories", {
  workspace <- withr::local_tempdir()
  root <- file.path(workspace, "project")
  dir.create(root)
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    dir.create("../out")
    writeLines("# Home", "index.qmd")
    file <- "../out/header.html"
    writeLines("<div>partnerbanner</div>", file)
    config <- c(
      "build: {git: false, clear-output: pre}",
      "directories: {docs: {path: ../out}}",
      "quarto-project:",
      "  project: {type: website, render: [index.qmd]}"
    )
    for (header in c(file, as.character(fs::path_abs(file)))) {
      writeLines(
        c(config, paste0("  website: {body-header: '", header, "'}")),
        "_projr.yml"
      )
      expect_error(projr_build_plan("patch"), "out/header.html")
      expect_error(projr_build_patch(project = root), "out/header.html")
      expect_identical(readLines(file), "<div>partnerbanner</div>")
    }
    writeLines(
      c(
        config,
        "  website: {page-footer: 'See ../out/header.html or [online](https://example.org/out/header.html)'}"
      ),
      "_projr.yml"
    )
    expect_length(.quarto_config_files(NULL, "index.qmd"), 0L)
  })
})

test_that("Quarto protects literal fragment names and their own downloads", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    dir.create("docs")
    writeLines("# Home", "index.qmd")
    writeLines(
      "<a href='docs/station.csv'>Station records</a>",
      "fragment.html"
    )
    writeLines("Station data", "docs/station.csv")
    writeLines("<div>Priority</div>", "docs/chapter#4.html")
    writeLines("[Station](/docs/station.csv?copy=1)", "fragment.md")
    base <- c(
      "build: {git: false, clear-output: pre}",
      "directories: {docs: {path: docs}}",
      "quarto-project:",
      "  project: {type: website, render: [index.qmd]}"
    )
    for (file in c("fragment.html", "fragment.md", "docs/chapter#4.html")) {
      writeLines(
        c(base, paste0("  website: {body-header: '", file, "'}")),
        "_projr.yml"
      )
      expected <- if (file == "docs/chapter#4.html") {
        file
      } else {
        "docs/station.csv"
      }
      expect_error(projr_build_patch(project = root), expected)
      expect_true(file.exists(expected))
    }
    dir.create("book")
    writeLines("<a href='../docs/station.csv'>Station</a>", "book/header.html")
    site <- list(website = list("body-header" = "/book/header.html"))
    paths <- .quarto_page_assets(site, "book/a.qmd")
    expect_setequal(
      as.character(fs::path_rel(paths)),
      c("book/header.html", "docs/station.csv")
    )
    writeLines("<!-- no links -->", "fragment.html")
    expect_length(.quarto_fragment_links("fragment.html"), 0)
    writeBin(
      c(as.raw(255), charToRaw(" [station](docs/station.csv)")),
      "fragment.md"
    )
    expect_identical(.quarto_fragment_links("fragment.md"), "docs/station.csv")
  })
})

test_that("the Quarto marker rejects only overlapping standalone Markdown steps", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines("# Home", "index.qmd")
    writeLines("file.create('launched')", "prepare.R")
    base <- c("build: {git: false}", "directories: {docs: {path: docs}}")
    for (report in c("report.md", "report.Rmd")) {
      writeLines("# Report", report)
      steps <- c("prepare.R", "@quarto-project", report)
      writeLines(
        c(base, "quarto-project: {project: {type: default}}"),
        "_projr.yml"
      )
      expect_error(
        projr_build_plan("dev", steps = steps),
        "@quarto-project already renders"
      )
      expect_error(
        projr_build_dev(project = root, steps = steps, fetch = FALSE),
        "@quarto-project already renders"
      )
      expect_false(file.exists("launched"))
      writeLines(
        c(
          base,
          "quarto-project: {project: {type: default, render: [index.qmd]}}"
        ),
        "_projr.yml"
      )
      plan <- projr_build_plan("dev", steps = steps)
      expect_setequal(as.character(plan$documents), c(report, "index.qmd"))
      file.remove(report)
    }
  })
})

test_that("Quarto protects downloads, scripts and styles in project includes", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    dir.create("docs")
    writeLines("# Home", "index.qmd")
    writeLines("Station data", "docs/station.csv")
    file.create("docs/style.css", "docs/app.js")
    writeLines('<a href="docs/station.csv">Station data</a>', "before.html")
    writeLines('<script src="docs/app.js"></script>', "after.html")
    writeLines('<link rel="stylesheet" href="/docs/style.css">', "head.html")
    base <- c(
      "build: {git: false, clear-output: pre}",
      "directories: {docs: {path: docs}}",
      "quarto-project:",
      "  project: {type: website, render: [index.qmd]}"
    )
    for (field in c(
      "format: {html: {include-before-body: before.html}}",
      "include-in-header: {file: head.html}",
      "include-after-body: [after.html]",
      "format: {html: {include-in-header: [{text: '<script src=\"docs/app.js\"></script>'}, {file: head.html}]}}",
      "include-before-body: {text: '<a href=\"docs/station.csv\">Download</a>'}",
      "header-includes: '<link href=\"/docs/style.css\" rel=\"stylesheet\">'"
    )) {
      writeLines(c(base, paste0("  ", field)), "_projr.yml")
      expect_error(
        projr_build_patch(project = root),
        "docs/(station.csv|app.js|style.css)"
      )
    }
    expect_identical(readLines("docs/station.csv"), "Station data")
    writeLines(
      c(base, "  include-after-body: {text: 'docs/station.csv'}"),
      "_projr.yml"
    )
    expect_length(.quarto_config_files(NULL), 0L)
  })
})

test_that("selected Markdown appendices render once with the book", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines(
      c("build: {git: false}", "directories: {docs: {path: docs}}"),
      "_projr.yml"
    )
    writeLines(
      c(
        "project: {type: book}",
        "book: {title: Example, chapters: [index.qmd]}"
      ),
      "_quarto.yml"
    )
    file.create("index.qmd", "extra.md", "extra.Rmd", "report.md")
    for (extra in c("extra.md", "extra.Rmd")) {
      writeLines(
        paste0("book: {appendices: [{file: ./", extra, ", text: Appendix}]}"),
        "_quarto-print.yml"
      )
      for (steps in list(c("index.qmd", extra), c(extra, "index.qmd"))) {
        engines <- .engines_get(c(steps, "report.md"), "print")
        expect_identical(names(engines), c("quarto_project", "pandoc"))
        expect_identical(engines[[2L]], "report.md")
        expect_identical(
          basename(.build_document_sources(engines, "print", FALSE)),
          c("report.md", "index.qmd", extra)
        )
      }
      conflict <- list(quarto_project = "index.qmd", pandoc = extra)
      expect_error(
        .build_document_sources(conflict, "print", FALSE),
        "Quarto project already renders"
      )
    }
  })
})
