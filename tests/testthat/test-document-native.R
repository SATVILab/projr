.test_native_notebook <- function(path, marker, execute = NULL) {
  frontmatter <- if (!is.null(execute)) {
    paste0("---\nexecute:\n  enabled: ", tolower(execute), "\n---\n")
  } else {
    "# Notebook"
  }
  metadata <- stats::setNames(list(), character())
  jsonlite::write_json(
    list(
      nbformat = 4L,
      nbformat_minor = 4L,
      metadata = list(
        kernelspec = list(
          name = "python3",
          display_name = "Python 3",
          language = "python"
        ),
        language_info = list(name = "python", file_extension = ".py")
      ),
      cells = list(
        list(cell_type = "markdown", metadata = metadata, source = frontmatter),
        list(
          cell_type = "code",
          metadata = metadata,
          execution_count = NULL,
          outputs = list(),
          source = paste0(
            "from pathlib import Path\nPath('",
            marker,
            "').write_text('ran')"
          )
        )
      )
    ),
    path,
    auto_unbox = TRUE,
    null = "null"
  )
}

test_that("explicit formats, notebook discovery and Quarto membership preserve order", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines("directories: {docs: {path: rendered}}", "_projr.yml")
    paths <- c(
      "README.md",
      "report.md",
      "layout.typ",
      "main.tex",
      "run.R",
      "chapter.qmd",
      "member.ipynb",
      "outside.ipynb"
    )
    file.create(paths)
    expect_identical(
      basename(as.character(unlist(.engines_get(), use.names = FALSE))),
      c("chapter.qmd", "member.ipynb", "outside.ipynb", "run.R")
    )
    expect_identical(
      names(.engines_get(.scripts_get_final(paths))),
      c(
        "pandoc",
        "typst",
        "latex",
        "r",
        "quarto_document",
        "notebook",
        "notebook"
      )
    )
    expect_setequal(
      basename(.scripts_get_final("*")),
      c("chapter.qmd", "member.ipynb", "outside.ipynb", "run.R")
    )
    writeLines("project: {type: website}", "_quarto.yml")
    engines <- .engines_get(
      c("member.ipynb", "run.R", "chapter.qmd", "outside.ipynb", "README.md"),
      "reports"
    )
    expect_identical(names(engines), c("r", "quarto_project"))
    expect_identical(
      engines$quarto_project,
      c("member.ipynb", "chapter.qmd", "outside.ipynb")
    )
  })
})

test_that("notebook execution is enabled by default and Quarto members are restored", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines("directories: {docs: {path: rendered}}", "_projr.yml")
    .test_native_notebook("member.ipynb", "marker")
    .test_native_notebook("opt-out.ipynb", "marker", execute = FALSE)
    before <- function(path) readBin(path, "raw", n = file.size(path))
    originals <- lapply(c("member.ipynb", "opt-out.ipynb"), before)
    seen <- list()
    local_mocked_bindings(
      .dep_install = function(...) NULL,
      .build_quarto_project_inspect = function(profile) {
        list(
          files = list(input = .path_get(c("member.ipynb", "opt-out.ipynb")))
        )
      },
      .build_quarto_render = function(args) {
        if (is.null(args$input)) {
          expect_true(.notebook_execute(.build_frontmatter_get("member.ipynb")))
          expect_identical(before("opt-out.ipynb"), originals[[2L]])
          stop("render failed")
        }
        seen <<- c(seen, list(args$execute))
        invisible(NULL)
      }
    )
    .build_engine_qmd("member.ipynb", list(), notebook = TRUE)
    .build_engine_qmd("opt-out.ipynb", list(), notebook = TRUE)
    expect_identical(seen, list(TRUE, FALSE))
    writeLines(
      c(
        "directories: {docs: {path: rendered}}",
        "build: {execute-notebooks: false}"
      ),
      "_projr.yml"
    )
    .build_engine_qmd("member.ipynb", list(), notebook = TRUE)
    expect_identical(seen, list(TRUE, FALSE, NULL))
    writeLines("directories: {docs: {path: rendered}}", "_projr.yml")
    expect_match(
      suppressWarnings(suppressMessages(.build_engine_quarto_project(
        list(),
        c("member.ipynb", "opt-out.ipynb")
      ))),
      "render failed"
    )
    expect_identical(
      lapply(c("member.ipynb", "opt-out.ipynb"), before),
      originals
    )
  })
})

test_that("native Pandoc and Typst outputs collect from nested sources", {
  skip_if(
    !nzchar(.build_quarto_path()) &&
      any(!nzchar(Sys.which(c("pandoc", "typst"))))
  )
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines(
      c(
        "directories: {docs: {path: rendered}}",
        "build: {git: false, r-packages: {snapshot: false}}"
      ),
      "_projr.yml"
    )
    fs::dir_create("reports")
    writeLines("# Native Markdown", "reports/note.md")
    writeLines("= Native Typst", "reports/note.typ")
    projr_build_dev(
      steps = c("reports/note.typ", "reports/note.md"),
      project = root
    )
    expect_setequal(
      list.files(projr_path_get_dir("docs")),
      c("note.pdf", "note.html")
    )
    expect_true(all(file.exists(c("reports/note.md", "reports/note.typ"))))
  })
})

test_that("document sources and user rules survive ignores for successful and failed renders", {
  skip_if(!nzchar(Sys.which("git")))
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    processx::run("git", "init")
    writeLines(c("Package: docnative", "Version: 0.1.0-1"), "DESCRIPTION")
    writeLines("/my-git-file", ".gitignore")
    writeLines("^my-package-file$", ".Rbuildignore")
    writeLines("0.1.0-1", "VERSION")
    yaml::write_yaml(
      list(
        directories = list(docs = list(path = "rendered")),
        build = list(
          git = FALSE,
          `r-packages` = list(snapshot = FALSE),
          steps = c("README.md", "nested/report.tex")
        )
      ),
      "_projr.yml"
    )
    fs::dir_create("nested")
    sources <- c(
      "README.md",
      "root.qmd",
      "root.Rmd",
      "root.ipynb",
      "root.md",
      "nested/report.tex",
      "nested/other.md",
      "nested/layout.typ"
    )
    file.create(sources)
    latex <- file.path(root, "latex-fixture.R")
    writeLines(
      c(
        "args <- commandArgs(trailingOnly = TRUE)",
        "input <- tail(args, 1L)",
        "stopifnot('-pdf' %in% args, file.exists('report.tex'))",
        "if (identical(readLines(input), 'fail')) {",
        "  writeLines('failed', 'extra.run.xml')",
        "  stop('latex failed', call. = FALSE)",
        "}",
        "for (file in c('report.pdf', 'report.aux', 'extra.bcf')) writeLines('generated', file)"
      ),
      latex
    )
    local_mocked_bindings(
      .build_native_document_command = function(engine) {
        expect_identical(engine, "latex")
        c(file.path(R.home("bin"), "Rscript"), "--vanilla", latex)
      }
    )
    projr_build_patch("Render a nested document", project = root)
    expect_true(file.exists("rendered/report.pdf"))
    writeLines("fail", "nested/report.tex")
    expect_error(projr_build_dev(project = root), "latex failed")

    ignored <- c(
      "nested/report.pdf",
      "nested/report.aux",
      "nested/extra.bcf",
      "nested/extra.run.xml"
    )
    git_ignored <- function(path) {
      processx::run(
        "git",
        c("check-ignore", "--no-index", "-q", "--", path),
        error_on_status = FALSE
      )$status ==
        0L
    }
    rbuild_ignored <- function(path) {
      rules <- readLines(".Rbuildignore")
      rules <- rules[nzchar(rules) & !startsWith(rules, "#")]
      any(vapply(rules, grepl, logical(1), x = path, ignore.case = TRUE))
    }
    for (check in list(git_ignored, rbuild_ignored)) {
      expect_true(all(vapply(ignored, check, logical(1))))
      expect_false(any(vapply(sources, check, logical(1))))
      expect_false(check("README.html"))
    }
    expect_identical(readLines(".gitignore")[[1L]], "/my-git-file")
    expect_identical(readLines(".Rbuildignore")[[1L]], "^my-package-file$")
  })
})

test_that("a native profile can supply a book with a notebook appendix", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines("build: {docs-collect: false}", "_projr.yml")
    writeLines("project: {type: default}", "_quarto.yml")
    writeLines(
      c(
        "project: {type: book}",
        "book: {chapters: [index.qmd], appendices: [extra.ipynb]}"
      ),
      "_quarto-print.yml"
    )
    .test_native_notebook("extra.ipynb", "marker")
    before <- .config_file_bytes("extra.ipynb")
    local_mocked_bindings(.build_quarto_project_inspect = function(profile) {
      expect_identical(profile, "print")
      list(files = list(input = .path_get(c("index.qmd", "extra.ipynb"))))
    })
    restore <- .build_project_notebook_execution("index.qmd", "print")
    expect_true(.notebook_execute(.build_frontmatter_get("extra.ipynb")))
    restore()
    expect_identical(.config_file_bytes("extra.ipynb"), before)
  })
})
