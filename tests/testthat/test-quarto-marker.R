test_that("the marker previews default targets without changing standalone discovery", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines(
      c(
        "directories: {docs: {path: docs}}",
        "build: {git: false, steps: [prepare.R, '@quarto-project', '!draft.qmd', finish.py]}",
        "pipelines: {reports: {steps: [index.qmd]}}"
      ),
      "_projr.yml"
    )
    dir.create("reports")
    file.create("index.qmd", "reports/results.qmd", "draft.qmd", "_notes.qmd")
    file.create("prepare.R", "finish.py", "README.md", "README.Rmd")
    expect_output(plan <- projr_build_plan("patch"), "reports/results.qmd")
    expect_setequal(
      as.character(plan$documents),
      c("index.qmd", "reports/results.qmd")
    )
    expect_identical(
      names(plan$steps[[1]]$engines),
      c("r", "quarto_project", "python")
    )
    expect_error(
      projr_build_plan(
        "dev",
        steps = list("@quarto-project", list(pipeline = "reports"))
      ),
      "without explicit Quarto"
    )
    local_mocked_bindings(.quarto_layers = function(...) {
      stop("Unexpected project")
    })
    expect_output(
      single <- projr_build_plan("dev", pipeline = "reports"),
      "index.qmd"
    )
    expect_identical(names(single$steps[[1]]$engines), "quarto_document")
    expect_false(file.exists("_quarto.yml"))
    expect_false(dir.exists(".quarto"))
  })
})

test_that("explicit Quarto documents skip discovery during preview and recovery", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines("build: {git: false}", "_projr.yml")
    file.create("index.qmd")
    config <- list(project = list(render = c("index.qmd", "results.qmd")))
    local_mocked_bindings(.quarto_discover_files = function(...) {
      stop("Unexpected project scan")
    })
    expect_identical(basename(.build_quarto_project_files(config)), "index.qmd")
    proposed <- .build_quarto_project_files(
      config,
      missing = .path_get("results.qmd")
    )
    expect_identical(basename(proposed), config$project$render)
    expect_false(file.exists("results.qmd"))
  })
})

test_that("the marker discovers generated documents once between scripts and cleans up", {
  skip_if(.is_test_cran())
  skip_if(!nzchar(.build_quarto_path()), "Quarto CLI not available")
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines(
      c(
        "directories: {docs: {path: docs}}",
        "build: {git: false, clear-output: pre}"
      ),
      "_projr.yml"
    )
    writeLines(
      c(
        "# %% [markdown]",
        "# Prepare the reports",
        "# %%",
        "stopifnot(!file.exists('_quarto.yml'))",
        "writeLines('# Generated', 'generated.qmd')",
        "writeLines('# Draft', 'draft.qmd')"
      ),
      "prepare.R"
    )
    writeLines(
      "stopifnot(length(list.files('.projr/staging', '^generated[.]html$', recursive = TRUE)) == 1L)",
      "finish.R"
    )
    writeLines(c("# %% [markdown]", "# Draft", "# %%", "print(1)"), "draft.py")
    renders <- 0L
    render <- .build_quarto_render
    local_mocked_bindings(.build_quarto_render = function(args) {
      renders <<- renders + 1L
      expect_identical(.quarto_read("_quarto.yml")$project$type, "default")
      render(args)
    })
    expect_true(projr_build_patch(
      project = root,
      steps = c(
        "prepare.R",
        "@quarto-project",
        "!draft.qmd",
        "!draft.py",
        "finish.R"
      ),
      args_engine = list(quarto_project = list(execute = FALSE))
    ))
    expect_identical(renders, 1L)
    expect_identical(
      list.files("docs", "[.]html$", recursive = TRUE),
      "generated.html"
    )
    expect_false(file.exists("_quarto.yml"))
  })
})

test_that("a failed in-place render removes the temporary default project", {
  skip_if(.is_test_cran())
  skip_if(!nzchar(.build_quarto_path()), "Quarto CLI not available")
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines("build: {git: false, docs-collect: false}", "_projr.yml")
    writeLines("# Intro", "index.qmd")
    local_mocked_bindings(.build_quarto_render = function(args) {
      stopifnot(identical(.quarto_read("_quarto.yml")$project$type, "default"))
      stop("test render failure")
    })
    expect_error(
      projr_build_dev(project = root, steps = "@quarto-project", fetch = FALSE),
      "test render failure"
    )
    expect_false(file.exists("_quarto.yml"))
  })
})

test_that("output globs protect Quarto extensions before the marker creates its project", {
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines(
      c(
        "build: {git: false}",
        "directories: {docs: {path: docs}}",
        "files: {output: '*/*.css'}"
      ),
      "_projr.yml"
    )
    dir.create("_extensions")
    dir.create("results")
    file.create("_extensions/style.css", "results/report.css")
    file.create("prepare.R")
    expect_output(
      plan <- projr_build_plan(
        "patch",
        steps = c("prepare.R", "@quarto-project")
      ),
      "quarto_project"
    )
    expect_identical(plan$files[["files-output"]]$paths, "results/report.css")
    expect_output(
      code <- projr_build_plan("patch", steps = "prepare.R"),
      "prepare.R"
    )
    expect_identical(names(code$steps[[1L]]$engines), "r")
    expect_setequal(
      code$files[["files-output"]]$paths,
      c("_extensions/style.css", "results/report.css")
    )
    expect_false(file.exists("_quarto.yml"))
  })
})

test_that("marker exclusions apply to the documents Quarto discovers", {
  skip_if(.is_test_cran())
  skip_if(!nzchar(.build_quarto_path()), "Quarto CLI not available")
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines("directories: {docs: {path: docs}}", "_projr.yml")
    writeLines("# Index", "index.qmd")
    writeLines(c("# %% [markdown]", "# Draft"), "private.jl")
    writeLines(c("/ %% [raw]", "/ Text"), "notes.q")
    steps <- c("@quarto-project", "!private.jl", "!*.q")
    engines <- .engines_get(.scripts_get_final(steps))
    expect_identical(attr(engines, "excluded_documents"), steps[-1L])
    restore <- .build_engines_backup_project(engines)
    tryCatch(
      {
        .build_engines_override_project(engines, restore)
        expect_identical(
          basename(.build_quarto_project_inspect()$files$input),
          "index.qmd"
        )
      },
      finally = restore()
    )
  })
})

test_that("a named Quarto directory follows its root link and prunes nested cycles", {
  skip_on_os("windows")
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    dir.create("sources/drafts", recursive = TRUE)
    file.create("index.qmd", "sources/drafts/report.qmd")
    expect_true(file.symlink("sources", "alias"))
    expect_true(file.symlink("..", "sources/drafts/again"))
    writeLines("directories: {docs: {path: docs}}", "_projr.yml")
    for (entry in c(
      "alias",
      "alias/drafts",
      "./alias/drafts/*.qmd",
      "/alias/drafts/*.qmd"
    )) {
      writeLines(
        sprintf("project: {type: default, render: [index.qmd, '%s']}", entry),
        "_quarto.yml"
      )
      expect_output(
        plan <- projr_build_plan("dev", steps = "@quarto-project"),
        "alias/drafts/report.qmd"
      )
      expect_identical(
        as.character(plan$documents),
        c("index.qmd", "alias/drafts/report.qmd")
      )
    }
  })
})

test_that("the marker lets a Quarto pre-render create the first report", {
  skip_if(.is_test_cran())
  skip_if(!nzchar(.build_quarto_path()), "Quarto CLI not available")
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines(
      c(
        "directories: {docs: {path: docs}}",
        "build: {git: false, steps: [prepare.R, '@quarto-project']}",
        "profile: {quarto: reports}"
      ),
      "_projr.yml"
    )
    writeLines(
      c(
        "# %% [markdown]",
        "# Prepare",
        "# %%",
        "cat('ran\\n', file = 'trace', append = TRUE)"
      ),
      "prepare.R"
    )
    writeLines("project: {pre-render: generate.R}", "_quarto-reports.yml")
    writeLines("writeLines('# Generated', 'generated.qmd')", "generate.R")
    expect_true(projr_build_dev(
      project = root,
      fetch = FALSE,
      args_engine = list(quarto_project = list(execute = FALSE))
    ))
    expect_identical(readLines("trace"), "ran")
    docs <- projr_path_get_dir("docs", staged = TRUE)
    expect_identical(list.files(docs, pattern = "[.]html$"), "generated.html")
    expect_false(file.exists("_quarto.yml"))
  })
})
