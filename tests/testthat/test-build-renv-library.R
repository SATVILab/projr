test_that("renv renders keep a populated library from the same checkout", {
  skip_if(.is_test_cran())
  local_mocked_bindings(project = function(...) NULL, .package = "renv")
  project <- withr::local_tempdir()
  withr::local_envvar(c(
    RENV_PATHS_LIBRARY = NA,
    RENV_PATHS_LIBRARY_ROOT = NA,
    RENV_PATHS_RENV = NA,
    RENV_PROFILE = NA,
    R_USER_CACHE_DIR = withr::local_tempdir()
  ))
  withr::local_dir(project)
  writeLines("directories: {cache: {path: _tmp}}", "_projr.yml")
  writeLines("{}", "renv.lock")
  analysis <- renv::paths$library(project = project)
  fs::dir_create(file.path(analysis, "example"))
  file.create("renv/activate.R")
  writeLines("Package: example", file.path(analysis, "example", "DESCRIPTION"))
  writeLines(c("Package: analysis", "Version: 1.2.3"), "DESCRIPTION")
  canonical <- renv::paths$library(project = project)
  # Older renv versions use the same library for both project types.
  skip_if(identical(analysis, canonical))
  fs::dir_create(file.path(canonical, "renv"))
  writeLines("Package: renv", file.path(canonical, "renv", "DESCRIPTION"))

  # The library paths are narrowed below, so load what expectations need first.
  loadNamespace("waldo")
  before <- .libPaths()
  withr::defer(.libPaths(before, include.site = FALSE))
  vars <- c("RENV_PATHS_LIBRARY", "R_LIBS_USER")
  withr::local_envvar(Sys.getenv(vars, unset = NA_character_, names = TRUE))
  env <- Sys.getenv(vars, unset = NA_character_)
  for (start in c(analysis, canonical)) {
    .libPaths(c(start, before), include.site = FALSE)
    libs <- .libPaths()
    restore <- .build_renv_library_start()
    expect_equal(.libPaths()[1], normalizePath(analysis, winslash = "/"))
    expect_equal(renv::paths$library(project = project), analysis)
    restore()
    expect_identical(.libPaths(), libs)
    expect_identical(Sys.getenv(vars, unset = NA_character_), env)
  }

  fs::dir_create(file.path(canonical, "another"))
  writeLines("Package: another", file.path(canonical, "another", "DESCRIPTION"))
  restore <- .build_renv_library_start()
  withr::defer(restore())
  expect_equal(.libPaths()[1], normalizePath(canonical, winslash = "/"))
  expect_false(analysis %in% .libPaths())
  writeLines("---", "report.Rmd")
  writeLines(
    c(
      "directories: {cache: {path: _tmp}, docs: {path: docs}}",
      "build: {steps: [report.Rmd]}"
    ),
    "_projr.yml"
  )
  files <- list.files(project, recursive = TRUE, all.files = TRUE)
  status <- projr_build_check_packages()
  expect_false(status$available)
  expect_true(all(c("knitr", "rmarkdown") %in% status$missing))
  expect_match(status$message, canonical, fixed = TRUE)
  expect_match(status$install_cmds, "renv::install", fixed = TRUE)
  expect_identical(
    list.files(project, recursive = TRUE, all.files = TRUE),
    files
  )
})

test_that("Quarto checks use the profiles that select the project inputs", {
  skip_if(.is_test_cran())
  skip_if(!nzchar(.build_quarto_path()), "Quarto CLI not available")
  local_mocked_bindings(project = function(...) NULL, .package = "renv")
  withr::local_envvar(c(
    PROJR_PROFILE = NA,
    QUARTO_PROFILE = NA,
    RENV_PROFILE = NA
  ))
  usethis::with_project(
    withr::local_tempdir(),
    {
      writeLines(
        c(
          "profile: research",
          "directories: {docs: {path: docs}}",
          "build: {git: false}"
        ),
        "_projr.yml"
      )
      writeLines("profile: {quarto: [extra, draft]}", "_projr-research.yml")
      writeLines("project: {type: default, render: [index.qmd]}", "_quarto.yml")
      writeLines("project: {render: [script.qmd]}", "_quarto-draft.yml")
      writeLines("Hello", "index.qmd")
      writeLines(c("```{r}", "1 + 1", "```"), "script.qmd")
      writeLines("{}", "renv.lock")

      loadNamespace("waldo")
      before <- .libPaths()
      withr::defer(.libPaths(before, include.site = FALSE))
      .libPaths(.Library, include.site = FALSE)
      engines <- list(quarto_project = NULL)
      runtime <- c("rmarkdown", "knitr")
      files <- list.files(all.files = TRUE)
      expect_setequal(projr_build_check_packages()$missing, runtime)
      withr::with_envvar(c(QUARTO_PROFILE = "plain"), {
        expect_true(projr_build_check_packages()$available)
      })
      writeLines("project: {type: default}", "_quarto.yml")
      expect_setequal(projr_build_check_packages("default")$missing, runtime)
      expect_setequal(list.files(all.files = TRUE), files)
      writeLines("project: {type: default, render: [index.qmd]}", "_quarto.yml")

      expect_setequal(.build_renderer_packages(engines), runtime)
      excluded <- .engines_get("!script.qmd")
      expect_length(.build_renderer_packages(excluded), 0L)
      withr::with_envvar(c(QUARTO_PROFILE = "plain"), {
        expect_error(
          projr_build_dev(
            project = getwd(),
            args_engine = list(profile = "draft")
          ),
          "Missing renv render packages: rmarkdown, knitr"
        )
      })
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("read-only Quarto input checks understand recursive and negative render lists", {
  withr::local_dir(withr::local_tempdir())
  writeLines("build: {git: false}", "_projr.yml")
  fs::dir_create("reports/deep")
  writeLines("A", "index.qmd")
  writeLines("B", "reports/deep/script.qmd")
  files <- function(patterns) {
    paths <- .build_quarto_project_files(list(
      project = list(render = patterns)
    ))
    basename(paths)
  }
  expect_setequal(files("**/*.qmd"), c("index.qmd", "script.qmd"))
  expect_identical(files(c("**/*.qmd", "!reports/**/*.qmd")), "index.qmd")
  expect_identical(files("!index.qmd"), character())
  expect_false(dir.exists(".quarto"))
})

test_that("Quarto dependency checks honour equivalent excluded paths", {
  withr::local_dir(withr::local_tempdir())
  writeLines("build: {git: false}", "_projr.yml")
  writeLines("project: {type: default, render: [analysis.qmd]}", "_quarto.yml")
  writeLines(c("```{r}", "1 + 1", "```"), "analysis.qmd")
  root <- getwd()
  local_mocked_bindings(.build_quarto_inspect = function(input, profile) {
    list(
      engine = "knitr",
      files = list(input = file.path(root, "analysis.qmd"))
    )
  })
  needs_r <- function(excluded, inspect) {
    .build_renv_quarto_needs_r(
      list(quarto_project = NULL),
      NULL,
      root,
      excluded,
      inspect
    )
  }
  for (inspect in c(FALSE, TRUE)) {
    expect_true(needs_r(NULL, inspect))
    expect_false(needs_r(file.path(root, ".", "analysis.qmd"), inspect))
  }
  writeLines(c("```{r}", "1 + 1", "```"), "README.Rmd")
  writeLines(c("```{r}", "1 + 1", "```"), "_child.Rmd")
  writeLines("Plain text", "analysis.qmd")
  writeLines(c("project: {type: default}", "engine: knitr"), "_quarto.yml")
  expect_true(needs_r(NULL, FALSE))
  expect_false(needs_r(file.path(root, "analysis.qmd"), FALSE))
  writeLines(c("```{r}", "1 + 1", "```"), "report.Rmd")
  expect_true(needs_r(file.path(root, "analysis.qmd"), FALSE))
})
