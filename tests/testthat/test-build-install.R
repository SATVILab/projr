test_that("loaded renderer namespaces do not hide a physically empty renv library", {
  skip_if_not_installed("rmarkdown")
  skip_if_not_installed("knitr")
  loadNamespace("rmarkdown")
  loadNamespace("knitr")
  loadNamespace("waldo")
  root <- withr::local_tempdir()
  withr::local_dir(root)
  withr::local_envvar(c(
    PROJR_AUTO_INSTALL = NA,
    RENV_PATHS_LIBRARY = file.path(root, "library"),
    RENV_PROFILE = NA
  ))
  writeLines(
    c(
      "settings: {build-dependencies: {install: always}}",
      "directories: {docs: {path: docs}}",
      "build: {git: false, steps: [report.Rmd], r-packages: {snapshot: false}}",
      "dev: {hooks: {pre: pre.R}}"
    ),
    "_projr.yml"
  )
  writeLines("file.create('ran')", "pre.R")
  writeLines("Hello", "report.Rmd")
  writeLines("{}", "renv.lock")
  packages <- c("rmarkdown", "knitr")
  libraries <- .libPaths()
  target <- renv::paths$library(project = root)
  fs::dir_create(target)
  withr::defer(.libPaths(libraries, include.site = FALSE))
  .libPaths(target, include.site = FALSE)
  skip_if(length(find.package(packages, lib.loc = .libPaths(), quiet = TRUE)))
  calls <- list()
  install <- function(packages, project, library, prompt, ...) {
    calls[[length(calls) + 1L]] <<- list(packages, library)
    if (!noop) {
      for (package in packages) {
        fs::dir_copy(
          find.package(package, lib.loc = libraries),
          file.path(library, package)
        )
      }
    }
  }
  local_mocked_bindings(install = install, restore = install, .package = "renv")
  noop <- TRUE
  expect_setequal(projr_build_check_packages(dev = TRUE)$missing, packages)
  expect_length(calls, 0L)
  expect_error(projr_build_dev(project = root), "Missing renv render packages")
  expect_false(file.exists("ran"))
  expect_length(calls, 1L)
  expect_setequal(calls[[1L]][[1L]], packages)
  expect_identical(calls[[1L]][[2L]], target)
  noop <- FALSE
  pinned <- as.character(getNamespaceVersion("knitr"))
  jsonlite::write_json(
    list(Packages = list(knitr = list(Version = pinned))),
    "renv.lock",
    auto_unbox = TRUE
  )
  status <- projr_build_check_packages()
  expect_match(status$install_cmds[1L], "renv::restore", fixed = TRUE)
  expect_match(status$install_cmds[2L], "renv::install", fixed = TRUE)
  expect_true(.build_check_packages_available(TRUE, list(rmd = "report.Rmd")))
  expect_identical(calls[[2L]], list("knitr", target))
  expect_identical(calls[[3L]], list("rmarkdown", target))
  expect_true(projr_build_check_packages()$available)
})

test_that("a development preview resolves pipelines and offers production tools once", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  withr::local_envvar(c(PROJR_AUTO_INSTALL = NA))
  writeLines(
    c(
      "directories: {docs: {path: docs}, output: {path: out}}",
      "remotes: {s3: {release: {bucket: study, aws-profile: production}}}",
      "pipelines: {work: {steps: ['*.Rmd', '!skip.Rmd']}}",
      "dev: {steps: [{pipeline: work}]}",
      "build: {git: false, steps: [], dest: {release: {content: output}}}"
    ),
    "_projr.yml"
  )
  writeLines("Hello", "report.Rmd")
  writeLines("Hello", "skip.Rmd")
  files <- list.files(all.files = TRUE)
  offered <- character()
  prompts <- character()
  interactive <- FALSE
  accept <- FALSE
  local_mocked_bindings(
    .build_package_versions = function(packages) {
      stats::setNames(
        ifelse(packages %in% offered, "2.1.0", NA_character_),
        packages
      )
    },
    .is_interactive_and_not_test = function() interactive,
    .build_install_ask = function(message) {
      prompts <<- c(prompts, message)
      accept
    },
    .build_install_tools = function(packages, uv) {
      offered <<- c(offered, packages)
      if ("paws.storage" %in% packages) stop("offline production install")
    },
    .s3_profile_credentials = function(...) {
      stop("production credentials requested")
    },
    .s3_client = function(...) stop("production network access")
  )
  status <- projr_build_check_packages(dev = TRUE)
  expect_true("rmarkdown" %in% status$missing)
  expect_identical(status$production$missing, "paws.storage")
  expect_identical(list.files(all.files = TRUE), files)
  expect_error(.build_check_packages_available(FALSE), "rmarkdown")
  expect_length(prompts, 0L)
  interactive <- TRUE
  expect_error(.build_check_packages_available(FALSE), "rmarkdown")
  expect_length(prompts, 1L)
  expect_match(prompts, "paws.storage", fixed = TRUE)
  expect_match(prompts, .libPaths()[1L], fixed = TRUE)
  expect_length(offered, 0L)
  accept <- TRUE
  expect_false(.build_check_packages_available(FALSE))
  expect_length(prompts, 2L)
  expect_true(all(c("rmarkdown", "paws.storage") %in% offered))
  expect_identical(list.files(all.files = TRUE), files)
})

test_that("production-only hooks and unavailable remotes leave a runnable dev build", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines(
    c(
      "directories: {output: {path: out}}",
      "remotes: {s3: {release: {bucket: study, aws-profile: production}}}",
      "build: {git: false, steps: [], hooks: {pre: publish.py}, dest: release}",
      "dev: {steps: []}"
    ),
    "_projr.yml"
  )
  withr::local_envvar(c(
    PROJR_PYTHON = "not-a-python",
    PROJR_AUTO_INSTALL = "false"
  ))
  local_mocked_bindings(
    .build_package_versions = function(packages) {
      stats::setNames(rep(NA_character_, length(packages)), packages)
    },
    .build_install_ask = function(...) stop("unexpected prompt"),
    .s3_profile_credentials = function(...) {
      stop("production credentials requested")
    }
  )
  expect_true(projr_build_check_packages(dev = TRUE)$available)
  expect_false(projr_build_check_packages()$available)
  expect_true(projr_build_dev(project = root))
})

test_that("disabled copy sources require no client and unused remotes are optional", {
  withr::local_dir(withr::local_tempdir())
  writeLines(
    c(
      "directories: {raw-data: {path: raw}}",
      "remotes: {s3: {store: {bucket: example}}}",
      "build: {git: false, steps: [], source: {store: {cue: never}}}"
    ),
    "_projr.yml"
  )
  expect_length(.build_check_packages_remote()$packages, 0L)
  expect_identical(
    .build_check_packages_remote(all_remotes = TRUE)$packages,
    "paws.storage"
  )
  sources <- .yml_build_source_get()
  sources[[1L]]$cue <- "always"
  expect_identical(
    .build_check_packages_remote(sources, NULL)$packages,
    "paws.storage"
  )
  sources[[1L]]$cue <- "if-empty"
  dir.create("raw")
  writeLines("input", "raw/example")
  expect_length(.build_check_packages_remote(sources, NULL)$packages, 0L)
})

test_that("build install policy respects PROJR_AUTO_INSTALL and reproduction", {
  withr::local_dir(withr::local_tempdir())
  withr::local_envvar(c(PROJR_AUTO_INSTALL = NA))
  writeLines("build: {git: false}", "_projr.yml")
  expect_identical(.build_install_policy(), "ask")
  writeLines("settings: {build-dependencies: {install: always}}", "_projr.yml")
  expect_identical(.build_install_policy(), "always")
  withr::with_envvar(c(PROJR_AUTO_INSTALL = "false"), {
    expect_identical(.build_install_policy(), "never")
  })
  writeLines("settings: {build-dependencies: {install: never}}", "_projr.yml")
  withr::local_envvar(c(PROJR_AUTO_INSTALL = "true"))
  expect_identical(.build_install_policy(), "always")
  withr::local_options(projr.reproduce.session = TRUE)
  expect_identical(.build_install_policy(), "never")
  writeLines("settings: {build-dependencies: {install: yes}}", "_projr.yml")
  expect_error(projr_yml_check(), "settings.build-dependencies.install")
})

test_that("uv is offered once, verified, and never installed by a preview", {
  withr::local_dir(withr::local_tempdir())
  writeLines(
    c(
      "directories: {output: {path: out}}",
      "remotes: {hf: {hub: {repo: team/study}}}",
      "build: {git: false, steps: [], dest: hub}"
    ),
    "_projr.yml"
  )
  withr::local_envvar(c(
    PROJR_AUTO_INSTALL = "true",
    PROJR_PYTHON = "absent-python",
    PROJR_UV = NA
  ))
  attempts <- 0L
  local_mocked_bindings(
    .uv_candidates = function() character(),
    .hf_python_runner = function(...) NULL,
    .uv_find = function() if (attempts > 1L) "uv",
    .uv_install = function() attempts <<- attempts + 1L
  )
  status <- projr_build_check_packages()
  expect_false(status$available)
  expect_match(status$message, .uv_managed_path(), fixed = TRUE)
  expect_identical(attempts, 0L)
  expect_error(.build_check_packages_available(TRUE), "projr_uv_install")
  expect_true(.build_check_packages_available(TRUE))
  expect_identical(attempts, 2L)
})

test_that("build tools are recorded without editing the analyst's dependency file", {
  skip_if(.is_test_cran())
  skip_if_not_installed("rmarkdown")
  skip_if_not(rmarkdown::pandoc_available())
  withr::local_dir(withr::local_tempdir())
  writeLines(
    c(
      "directories: {docs: {path: docs}}",
      "build: {git: false, r-packages: {snapshot: false}, steps: [demo.Rmd]}"
    ),
    "_projr.yml"
  )
  writeLines("{}", "renv.lock")
  writeLines(c("---", "title: Example", "---", "", "Hello"), "demo.Rmd")
  expect_true(projr_build_patch(project = getwd()))
  expect_false(file.exists("_dependencies.R"))
  expect_identical(
    projr_buildlog()$build_tools$rmarkdown,
    as.character(utils::packageVersion("rmarkdown"))
  )
  original <- charToRaw("# Private choices\r\nlibrary(stats)")
  writeBin(original, "_dependencies.R")
  expect_true(projr_build_dev(project = getwd()))
  expect_identical(readBin("_dependencies.R", "raw", 100L), original)
})

test_that("only selected existing citation files need their generators", {
  withr::local_dir(withr::local_tempdir())
  writeLines("build: {steps: [], git: false, cite: true}", "_projr.yml")
  expect_length(.build_check_packages_citations(), 0L)
  dir.create("inst")
  writeLines("citation()", "inst/CITATION")
  expect_identical(.build_check_packages_citations(), "cffr")
  expect_false("cffr" %in% .build_package_plan(FALSE)$packages)
})

test_that("unattended production preparation is optional in development", {
  withr::local_dir(withr::local_tempdir())
  withr::local_envvar(c(PROJR_AUTO_INSTALL = NA))
  writeLines(
    c(
      "settings: {build-dependencies: {install: always}}",
      "build: {steps: [], git: false}",
      "dev: {steps: []}"
    ),
    "_projr.yml"
  )
  writeLines("A README", "README.Rmd")
  attempted <- FALSE
  local_mocked_bindings(
    .build_package_versions = function(packages) {
      stats::setNames(rep(NA_character_, length(packages)), packages)
    },
    .build_install_ask = function(...) stop("unexpected prompt"),
    .build_install_tools = function(packages, uv) {
      attempted <<- TRUE
      expect_setequal(packages, c("rmarkdown", "knitr"))
      stop("offline")
    }
  )
  expect_true(projr_build_dev(project = getwd()))
  expect_true(attempted)
})

test_that("inspection never executes a configured R, Python or uv wrapper", {
  skip_on_os("windows")
  root <- withr::local_tempdir()
  withr::local_dir(root)
  wrapper <- file.path(root, "wrapper")
  writeLines(c("#!/bin/sh", "touch ran", "exit 1"), wrapper)
  Sys.chmod(wrapper, "0755")
  writeLines(
    c("Package: study", "Version: 1.0.0", "Depends: R (>= 3.5)"),
    "DESCRIPTION"
  )
  writeLines(
    c(
      "settings: {r: {path: wrapper}}",
      "directories: {output: {path: out, package: true}}",
      "remotes: {hf: {hub: {repo: team/study}}}",
      "build: {steps: [], git: false, dest: hub, hooks: {pre: setup.py}}",
      "dev: {steps: []}"
    ),
    "_projr.yml"
  )
  writeLines("pass", "setup.py")
  withr::local_envvar(c(PROJR_PYTHON = wrapper, PROJR_UV = wrapper))
  status <- projr_build_check_packages()
  expect_false(file.exists("ran"))
  expect_true(is.logical(status$available))
  withr::local_envvar(c(PROJR_PYTHON = "absent-python"))
  expect_false(
    "projr::projr_uv_install()" %in% projr_build_check_packages()$install_cmds
  )
  expect_true(is.logical(
    projr_build_check_packages(dev = TRUE)$production$available
  ))
  expect_false(file.exists("ran"))
  expect_error(projr_build_patch(project = root), "not a working Rscript")
  expect_true(file.exists("ran"))
})

test_that("an installed renderer at a different pin needs an approved project restore", {
  skip_if_not_installed("knitr")
  skip_if_not_installed("rmarkdown")
  root <- normalizePath(withr::local_tempdir(), winslash = "/")
  withr::local_dir(root)
  withr::local_envvar(c(
    RENV_PATHS_LIBRARY = file.path(root, "library"),
    RENV_PROFILE = NA,
    PROJR_AUTO_INSTALL = "false"
  ))
  writeLines(
    c(
      "directories: {docs: {path: docs}}",
      "build: {git: false, steps: [demo.Rmd], r-packages: {snapshot: false}}",
      "dev: {steps: []}"
    ),
    "_projr.yml"
  )
  writeLines("Hello", "demo.Rmd")
  writeLines('{"Packages":{"knitr":{"Version":"0.0.1"}}}', "renv.lock")
  before <- .libPaths()
  withr::defer(.libPaths(before, include.site = FALSE))
  installed <- find.package("knitr", lib.loc = before)
  original <- read.dcf(file.path(installed, "DESCRIPTION"), "Version")[[1L]]
  target <- renv::paths$library(project = root)
  attempted <- 0L
  noop <- TRUE
  local_mocked_bindings(
    restore = function(packages, library, project, lockfile, prompt) {
      attempted <<- attempted + 1L
      expect_identical(packages, "knitr")
      expect_identical(library, target)
      expect_identical(lockfile, file.path(root, "renv.lock"))
      expect_false(prompt)
      if (!noop) {
        fs::dir_create(file.path(library, "knitr", "Meta"))
        file.copy(
          file.path(installed, "Meta", "package.rds"),
          file.path(library, "knitr", "Meta")
        )
        writeLines(
          c("Package: knitr", "Version: 0.0.1"),
          file.path(library, "knitr", "DESCRIPTION")
        )
      }
    },
    .package = "renv"
  )
  status <- projr_build_check_packages(dev = TRUE)
  expect_true(status$available)
  expect_identical(status$production$missing, "knitr")
  expect_match(status$production$message, "0.0.1", fixed = TRUE)
  expect_match(status$production$message, original, fixed = TRUE)
  expect_match(status$production$install_cmds, "renv::restore", fixed = TRUE)
  expect_error(.build_check_packages_available(TRUE), "knitr")
  expect_identical(attempted, 0L)
  withr::local_envvar(c(PROJR_AUTO_INSTALL = "true"))
  expect_error(.build_check_packages_available(TRUE), "locked version")
  expect_identical(attempted, 1L)
  noop <- FALSE
  expect_false(.build_check_packages_available(FALSE))
  expect_identical(attempted, 2L)
  expect_true(projr_build_check_packages()$available)
  expect_identical(
    read.dcf(file.path(installed, "DESCRIPTION"), "Version")[[1L]],
    original
  )
})
