.with_study_project <- function(code) {
  skip_if(
    any(is.na(utils::installed.packages(lib.loc = .Library)[, "Priority"])),
    "Extra packages in R system library"
  )
  root <- withr::local_tempdir()
  withr::local_dir(root)
  withr::local_envvar(
    c(
      PROJR_PROFILE = NA,
      PROJR_RUN_CONFIG = NA,
      RENV_PROFILE = NA,
      RENV_PROJECT = NA,
      RENV_PATHS_LOCKFILE = NA,
      RENV_PATHS_LIBRARY = NA,
      RENV_PATHS_LIBRARY_ROOT = NA,
      RENV_PATHS_ROOT = file.path(root, ".renv-root"),
      R_PROFILE_USER = NA,
      R_ENVIRON_USER = NA
    )
  )
  dir.create(".study")
  writeLines(
    "build: {git: false, steps: [run.R], r-packages: {snapshot: false}}",
    "_projr.yml"
  )
  writeLines("settings: {r: {library: .study}}", "_projr-local.yml")
  writeLines("file.create('ran')", "run.R")
  usethis::with_project(root, code, force = TRUE, quiet = TRUE)
}

test_that("an isolated study uses its own package version in scripts and hooks", {
  skip_if(.is_test_cran())
  .with_study_project({
    study <- normalizePath(".study", winslash = "/")
    tools <- .libPaths()
    tool <- loadNamespace("filelock")
    version <- getNamespaceVersion(tool)
    # A different implementation of a projr import in the study library.
    src <- withr::local_tempdir()
    fs::dir_create(file.path(src, "R"))
    writeLines(
      c(
        "Package: filelock",
        "Version: 0.0.1",
        "Title: Offline Example",
        "Description: A historical analysis dependency.",
        "License: MIT",
        "Author: Test",
        "Maintainer: Test <test@example.org>"
      ),
      file.path(src, "DESCRIPTION")
    )
    writeLines("export(value)", file.path(src, "NAMESPACE"))
    writeLines("value <- function() 'study'", file.path(src, "R", "value.R"))
    utils::install.packages(
      src,
      lib = study,
      repos = NULL,
      type = "source",
      quiet = TRUE
    )
    writeLines(
      c(
        "library(filelock)",
        "stopifnot(!'projr' %in% loadedNamespaces())",
        "writeLines(c(value(), as.character(getNamespaceVersion('filelock')),",
        "  getNamespaceInfo(asNamespace('filelock'), 'path')), 'result')"
      ),
      "run.R"
    )
    writeLines("writeLines(filelock::value(), 'from-hook')", "hook.R")
    writeLines(
      c(
        "build: {git: false, steps: [run.R], hooks: {post: hook.R}, r-packages: {snapshot: false}}",
        "dev: {hooks: {pre: hook.R}}"
      ),
      "_projr.yml"
    )
    processx::run(
      .path_rscript_get(),
      c("--vanilla", "run.R"),
      env = c(
        "current",
        R_LIBS = study,
        R_LIBS_USER = study,
        R_LIBS_SITE = "NULL"
      )
    )
    direct <- readLines("result")
    expect_identical(direct[1:2], c("study", "0.0.1"))
    expect_equal(
      normalizePath(direct[3]),
      normalizePath(file.path(study, "filelock"))
    )
    for (build in list(projr_build_dev, projr_build_patch)) {
      unlink(c("result", "from-hook"))
      expect_true(build(project = getwd()))
      expect_identical(readLines("result"), direct)
      expect_identical(readLines("from-hook"), "study")
      expect_identical(.libPaths(), tools)
      expect_identical(getNamespaceVersion("filelock"), version)
      expect_identical(list.files(study), "filelock")
    }
    record <- projr_buildlog()
    expect_true(record$r_analysis$separate_library)
    expect_false(grepl(".study", jsonlite::toJSON(record), fixed = TRUE))
    expect_identical(record$r_analysis$changes[[1L]]$loaded$filelock, "0.0.1")
    writeLines("writeLines(projr::projr_version_get(), 'version')", "helper.R")
    expect_error(
      projr_build_dev(project = getwd(), steps = "helper.R"),
      "remove settings.r.library"
    )
    unlink("_projr-local.yml")
    writeLines("dev: {hooks: {pre: []}}", "_projr-local.yml")
    expect_true(projr_build_dev(project = getwd(), steps = "helper.R"))
    expect_true(file.exists("version"))
  })
})

test_that("missing study renderers are never installed as build tools", {
  .with_study_project({
    study <- normalizePath(".study", winslash = "/")
    withr::local_envvar(c(PROJR_AUTO_INSTALL = "true"))
    writeLines(
      c(
        "directories: {docs: {path: docs}}",
        "build: {git: false, steps: [report.Rmd]}",
        "dev: {hooks: {pre: run.R}}"
      ),
      "_projr.yml"
    )
    writeLines("Hello", "report.Rmd")
    local_mocked_bindings(.build_install_tools = function(...) {
      stop("installer ran")
    })
    status <- projr_build_check_packages()
    expect_false(status$available)
    expect_setequal(status$missing, c("rmarkdown", "knitr"))
    expect_length(status$install_cmds, 0L)
    expect_match(status$message, study, fixed = TRUE)
    expect_error(
      projr_build_dev(project = getwd()),
      "analysis packages: rmarkdown, knitr"
    )
    expect_false(file.exists("ran"))
    expect_length(list.files(study), 0L)
  })
})

test_that("renv selections keep study pins separate from tool installations", {
  .with_study_project({
    writeLines(
      c(
        "profile: {renv: historical}",
        "settings: {r: {library: renv}}",
        "build: {git: false, steps: [run.R], r-packages: {snapshot: false}}"
      ),
      "_projr.yml"
    )
    unlink("_projr-local.yml")
    dir.create("renv/profiles/historical", recursive = TRUE)
    lock <- "renv/profiles/historical/renv.lock"
    writeLines(
      '{"Packages":{"filelock":{"Package":"filelock","Version":"0.0.1"}}}',
      lock
    )
    before <- tools::md5sum(lock)
    target <- withr::with_envvar(
      c(RENV_PROFILE = "historical"),
      renv::paths$library(project = getwd())
    )
    fs::dir_create(target)
    seen <- list()
    local_mocked_bindings(.packages_provision = function(
      tool,
      project,
      library,
      packages,
      ...
    ) {
      seen <<- list(library, packages)
    })
    expect_error(projr_packages_restore(), "Unavailable packages.*filelock")
    expect_identical(
      seen,
      list(normalizePath(target, winslash = "/"), "filelock")
    )
    install <- .build_install_target("filelock")
    expect_identical(install$library, .libPaths()[[1L]])
    expect_false(install$renv)
    expect_null(install$locked)
    writeLines(
      "writeLines(c(Sys.getenv('RENV_PROFILE'), .libPaths()), 'paths')",
      "run.R"
    )
    expect_true(projr_build_dev(project = getwd()))
    expect_identical(
      readLines("paths"),
      c("historical", normalizePath(c(target, .Library), winslash = "/"))
    )
    expect_identical(tools::md5sum(lock), before)
    expect_identical(Sys.getenv("RENV_PROFILE"), "")
    expect_length(list.files(target), 0L)
  })
})

test_that("unsafe or absent library selections stop before build writes", {
  .with_study_project({
    for (value in list(TRUE, "", "missing", "renv", .libPaths()[[1L]])) {
      yaml::write_yaml(
        list(settings = list(r = list(library = value))),
        "_projr-local.yml"
      )
      expect_error(projr_build_dev(project = getwd()), "settings.r.library")
      expect_false(file.exists("ran"))
      expect_false(dir.exists(".projr"))
    }
  })
})

test_that("standalone snapshots ignore packages found only beside projr", {
  skip_if(.is_test_cran())
  .with_study_project({
    study <- normalizePath(".study", winslash = "/")
    writeLines(
      "settings: {r: {library: .study, packages: {tool: renv}}}",
      "_projr-local.yml"
    )
    writeLines("jsonlite::toJSON(42)", "run.R")
    expect_error(
      projr_packages_snapshot(),
      "Missing renv snapshot dependencies.*jsonlite"
    )
    expect_false(file.exists(".projr/renv.lock"))
    fs::dir_copy(find.package("jsonlite"), file.path(study, "jsonlite"))
    before <- tools::md5sum(file.path(study, "jsonlite", "DESCRIPTION"))
    result <- projr_packages_snapshot()
    expect_identical(result$status, "complete")
    expect_identical(
      names(.packages_read_lock(result$lockfile, "renv")),
      "jsonlite"
    )
    expect_identical(tools::md5sum(names(before)), before)
    expect_identical(list.files(study), "jsonlite")
  })
})

test_that("R Markdown chunks and parallel scripts use only the study and R libraries", {
  skip_if(.is_test_cran())
  skip_on_os("windows")
  skip_if_not_installed("rmarkdown")
  skip_if_not(rmarkdown::pandoc_available())
  .with_study_project({
    study <- normalizePath(".study", winslash = "/")
    packages <- c("rmarkdown", "knitr")
    deps <- tools::package_dependencies(
      packages,
      db = utils::installed.packages(),
      recursive = TRUE
    )
    for (name in unique(c(packages, unlist(deps)))) {
      path <- find.package(name)
      if (dirname(path) != .Library) {
        fs::link_create(path, file.path(study, name))
      }
    }
    writeLines(
      c(
        "directories: {docs: {path: docs}}",
        "build:",
        "  git: false",
        "  steps:",
        "    - parallel: [report.Rmd, run.R]"
      ),
      "_projr.yml"
    )
    writeLines(
      c(
        "---",
        "output: md_document",
        "---",
        "```{r}",
        "stopifnot(!'projr' %in% loadedNamespaces())",
        "writeLines(.libPaths(), 'chunk')",
        "```"
      ),
      "report.Rmd"
    )
    writeLines("writeLines(.libPaths(), 'script')", "run.R")
    for (workers in 1:2) {
      unlink(c("chunk", "script"))
      yaml::write_yaml(
        list(
          settings = list(
            r = list(library = ".study"),
            parallel = list(enabled = TRUE, workers = workers)
          )
        ),
        "_projr-local.yml"
      )
      expect_true(projr_build_dev(project = getwd()))
      expect_identical(
        readLines("script"),
        c(study, normalizePath(.Library, winslash = "/"))
      )
      expect_identical(readLines("chunk"), readLines("script"))
    }
  })
})

test_that("an analysis library cannot be erased by output clearing", {
  .with_study_project({
    fs::dir_create("output/library")
    writeLines("original", "output/library/sentinel")
    writeLines(
      c(
        "directories: {output: {path: output}}",
        "build: {git: false, steps: [], clear-output: pre, r-packages: {snapshot: false}}"
      ),
      "_projr.yml"
    )
    writeLines("settings: {r: {library: output/library}}", "_projr-local.yml")
    expect_error(
      projr_build_patch(project = getwd()),
      "settings.r.library overlaps"
    )
    expect_identical(readLines("output/library/sentinel"), "original")
    expect_false(file.exists("VERSION"))
  })
})

test_that("R startup cannot preload dependencies from the driver", {
  .with_study_project({
    dep <- normalizePath(dirname(find.package("jsonlite")), winslash = "/")
    writeLines(
      paste0(
        "loadNamespace('jsonlite', lib.loc = ",
        encodeString(dep, quote = '"'),
        ")"
      ),
      ".Rprofile"
    )
    expect_error(
      projr_build_dev(project = getwd()),
      "startup loaded jsonlite outside"
    )
    expect_false(file.exists("ran"))
  })
})

test_that("a package needed in both libraries has independent version checks", {
  .with_study_project({
    study <- normalizePath(".study", winslash = "/")
    local_mocked_bindings(
      .build_check_packages_remote = function(...) {
        list(packages = "gert", uv = FALSE)
      },
      .build_project_dependencies = function(...) {
        list(packages = "gert", constraints = c(gert = "== 0.0.1"))
      },
      .build_package_versions = function(packages, libraries = .libPaths()) {
        c(gert = if (study %in% libraries) "0.0.1" else tool_version)
      }
    )
    tool_version <- "2.0.0"
    expect_true(projr_build_check_packages()$available)
    tool_version <- NA_character_
    plan <- .build_package_plan(TRUE)
    expect_identical(plan$missing_tools, "gert")
    expect_length(plan$missing_analysis, 0L)
    expect_match(
      .build_package_report(plan)$message,
      .libPaths()[[1L]],
      fixed = TRUE
    )
  })
})

test_that("study libraries stay out of Git and package archives", {
  skip_if(.is_test_cran())
  skip_if_not(nzchar(Sys.which("git")))
  .with_study_project({
    .test_git_init_branch("main")
    writeLines("Package: example", "DESCRIPTION")
    fs::dir_create(".study-backup")
    writeLines("keep", ".study-backup/file")
    writeLines("private", ".study/file")
    projr_ignore_auto()
    paths <- c(".study/file", ".study-backup/file")
    expect_identical(.git_check_ignored(paths, cli = TRUE)$path, paths[[1L]])
    rules <- readLines(".Rbuildignore")
    rules <- grep("study", rules, value = TRUE)
    expect_identical(
      grep(paste(rules, collapse = "|"), paths, value = TRUE),
      paths[[1L]]
    )
  })
})

test_that("raw and output file groups cannot use the analysis library", {
  .with_study_project({
    dir.create("study")
    writeLines("settings: {r: {library: study}}", "_projr-local.yml")
    fs::dir_copy(find.package("filelock"), "study/filelock")
    paths <- list.files("study", recursive = TRUE, full.names = TRUE)
    before <- tools::md5sum(paths)
    build <- "build: {git: false, steps: [run.R], r-packages: {snapshot: false}}"
    for (kind in c("raw", "output")) {
      writeLines(
        c(
          build,
          paste0("files: {", kind, ": study/filelock/Meta/package.rds}")
        ),
        "_projr.yml"
      )
      expect_error(
        projr_build_patch(project = getwd(), clear_output = "pre"),
        "settings.r.library"
      )
    }
    writeLines(
      c(build, "directories: {cache: {path: study, hash: true}}"),
      "_projr.yml"
    )
    expect_error(
      projr_build_patch(project = getwd()),
      "settings.r.library overlaps"
    )
    expect_false(file.exists("ran"))
    writeLines(
      c(build, "files: {output: {paths: ['**/*.rds'], missing: ignore}}"),
      "_projr.yml"
    )
    writeLines("saveRDS(42, 'result.rds')", "run.R")
    expect_true(projr_build_patch(project = getwd(), clear_output = "pre"))
    expect_equal(.build_files_outputs(), "result.rds")
    expect_identical(tools::md5sum(paths), before)
  })
})

test_that("file lookup does not need an installed or separate analysis library", {
  .with_study_project({
    writeLines("files: {raw: ['*.csv']}", "_projr.yml")
    writeLines("settings: {r: {library: renv}}", "_projr-local.yml")
    writeLines('{"Packages":{}}', "renv.lock")
    writeLines("value", "survey.csv")
    expect_equal(basename(projr_path_get_files("files-raw")), "survey.csv")
    path <- renv::paths$library(project = getwd())
    fs::dir_create(path)
    withr::local_libpaths(path, action = "prefix")
    expect_equal(basename(projr_path_get_files("files-raw")), "survey.csv")
  })
})

test_that("current replay keeps the original study library and its package inventory", {
  skip_if(.is_test_cran())
  .with_study_project({
    tools <- .libPaths()
    write("directories: {output: {path: out}}", "_projr.yml", append = TRUE)
    writeLines(
      c(
        "seen <- requireNamespace('filelock', quietly = TRUE)",
        "writeLines(c(.libPaths()[1], as.character(seen)), 'out/probe.txt')"
      ),
      "run.R"
    )
    expect_true(projr_build_patch(project = getwd()))
    expected <- c(normalizePath(".study", winslash = "/"), "FALSE")
    expect_identical(readLines("out/probe.txt"), expected)
    replay <- projr_reproduce(project = getwd())
    expect_true(replay$exact)
    expect_true(replay$dependencies$r_analysis$separate_library)
    expect_false("filelock" %in% replay$dependencies$packages$package)
    expect_identical(.libPaths(), tools)
    unlink(".study", recursive = TRUE)
    expect_error(
      projr_reproduce(project = getwd()),
      "Missing settings.r.library"
    )
    expect_identical(readLines("out/probe.txt"), expected)
  })
})
