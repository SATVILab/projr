.package_fixture <- function(code) {
  root <- withr::local_tempdir()
  withr::local_envvar(c(
    PROJR_PROFILE = NA,
    RENV_PROFILE = NA,
    RENV_PATHS_LIBRARY = file.path(root, "library"),
    RENV_PATHS_ROOT = file.path(root, "cache"),
    RENV_PATHS_LOCKFILE = NA
  ))
  writeLines("build: {git: false}", file.path(root, "_projr.yml"))
  usethis::with_project(root, code, force = TRUE, quiet = TRUE)
}

.write_package_fixture <- function(library, name, version) {
  fs::dir_create(file.path(library, name))
  writeLines(
    c(paste("Package:", name), paste("Version:", version)),
    file.path(library, name, "DESCRIPTION")
  )
}

.local_pinned_fixture <- function() {
  env <- parent.frame()
  library <- withr::local_tempdir(.local_envir = env)
  .write_package_fixture(library, "pinnedFixture", "0.2")
  withr::local_libpaths(library, action = "prefix", .local_envir = env)
}

test_that("analysis package operations default independently of settings and profiles", {
  .package_fixture({
    expect_true(.packages_enabled("snapshot", TRUE))
    expect_false(.packages_enabled("snapshot", FALSE))
    expect_identical(
      .packages_settings()[["must-work"]],
      list(
        restore = "auto",
        install = "auto",
        snapshot = "auto"
      )
    )
    writeLines(
      c(
        "build: {r-packages: {snapshot: false, restore: true}}",
        "settings: {r: {packages: {tool: pak, must-work: true}}}"
      ),
      "_projr.yml"
    )
    expect_true(projr_yml_check())
    expect_true(.packages_enabled("restore", TRUE))
    expect_false(.packages_enabled("restore", FALSE))
    expect_false(.packages_enabled("install", TRUE))
    expect_false(.packages_enabled("snapshot", TRUE))
    expect_true(all(unlist(.packages_settings()[["must-work"]])))
    writeLines(
      c(
        "settings: {r: {packages: {must-work: {restore: false}}}}",
        "dev: {r-packages: {install: true}}"
      ),
      "_projr-local.yml"
    )
    expect_true(projr_yml_check())
    expect_identical(
      .packages_settings()[["must-work"]],
      list(
        restore = FALSE,
        install = "auto",
        snapshot = "auto"
      )
    )
    expect_identical(.packages_settings()$tool, "pak")
    expect_true(.packages_enabled("install", FALSE))
    expect_false(.packages_enabled("install", TRUE))
  })
})

test_that("invalid package choices fail even when no operations are selected", {
  .package_fixture({
    for (value in c(
      "tool: invalid",
      "install: update",
      "restore: true",
      "snapshot: never",
      "must-work: 'true'",
      "must-work: []",
      "must-work: null",
      "must-work: {restore: null}",
      "tool: null",
      "must-work: [true, false]",
      "must-work: {extra: true}",
      "must-work: {install: sometimes}"
    )) {
      writeLines(
        paste0("settings: {r: {packages: {", value, "}}}"),
        "_projr.yml"
      )
      expect_error(projr_yml_check(), "settings.r.packages")
    }
    for (value in c(
      "dev: {r-packages: {snapshot: true}}",
      "build: {r-packages: {install: missing}}",
      "dev: {r-packages: true}",
      "dev: {r-packages: []}",
      "build: {r-packages: {update: true}}"
    )) {
      writeLines(value, "_projr.yml")
      expect_error(projr_yml_check(), "r-packages")
    }
  })
})

test_that("standalone restore does no discovery, accepts an empty lock and reports absent locks", {
  .package_fixture({
    local_mocked_bindings(
      .packages_dependencies = function(...) stop("Unexpected scan"),
      .packages_provision = function(...) stop("Unexpected install")
    )
    expect_error(projr_packages_restore(), "No suitable lockfile")
    writeLines('{"Packages":{}}', "renv.lock")
    unlink("_projr.yml")
    expect_identical(projr_packages_restore()$status, "complete")
    expect_false(file.exists("_projr.yml"))
    expect_false(file.exists(".Rprofile"))
    expect_false(dir.exists("renv"))
    writeLines("{}", "renv.lock")
    expect_error(projr_packages_restore(), "Invalid package records")
  })
})

test_that("renv profile restore checks the installed pin and retries only unresolved packages", {
  .package_fixture({
    writeLines(
      c(
        "profile: {renv: study}",
        "settings: {r: {packages: {must-work: {restore: false}}}}"
      ),
      "_projr-study.yml"
    )
    path <- "renv/profiles/study/renv.lock"
    fs::dir_create(dirname(path))
    writeLines(
      '{"Packages":{"pinnedFixture":{"Package":"pinnedFixture","Version":"0.1"},"unavailableFixture":{"Package":"unavailableFixture","Version":"1.0"}}}',
      path
    )
    writeLines('{"Packages":{}}', "renv.lock")
    calls <- list()
    local_mocked_bindings(
      .packages_provision = function(
        tool,
        project,
        library,
        packages,
        lockfile,
        ...
      ) {
        expect_identical(tool, "renv")
        expect_identical(lockfile, normalizePath(path, winslash = "/"))
        expect_identical(library, renv::paths$library(project = project))
        calls[[length(calls) + 1L]] <<- packages
        if (length(calls) == 1L) {
          return(TRUE)
        }
        for (name in packages) {
          version <- if (name == "pinnedFixture") "0.1" else "1.0"
          .write_package_fixture(library, name, version)
        }
      }
    )
    .local_pinned_fixture()
    library <- .libPaths()
    expect_warning(
      report <- projr_packages_restore("study"),
      "pinnedFixture 0\\.2 installed, locked 0\\.1"
    )
    expect_identical(report$status, "partial")
    expect_setequal(report$packages, c("pinnedFixture", "unavailableFixture"))
    expect_identical(calls[[1]], "unavailableFixture")
    writeLines(
      "settings: {r: {packages: {restore: exact}}}",
      "_projr-local.yml"
    )
    expect_identical(projr_packages_restore("study")$status, "complete")
    expect_setequal(calls[[2]], c("pinnedFixture", "unavailableFixture"))
    expect_identical(projr_packages_restore("study")$status, "complete")
    expect_length(calls, 2)
    expect_identical(.libPaths(), library)
    expect_identical(Sys.getenv("RENV_PROFILE"), "")
  })
})

test_that("install discovers new analysis code separately from a pak restore", {
  .package_fixture({
    fs::dir_create(".projr")
    writeLines(
      '{"lockfile_version":1,"packages":[{"package":"oldFixture","version":"1.0"}]}',
      ".projr/pkg.lock"
    )
    writeLines("library(newFixture)", "analysis.R")
    calls <- list()
    local_mocked_bindings(
      .packages_provision = function(tool, project, library, packages, ...) {
        expect_identical(tool, "pak")
        calls[[length(calls) + 1L]] <<- packages
        TRUE
      }
    )
    expect_error(projr_packages_restore(), "oldFixture")
    expect_error(projr_packages_install(), "newFixture")
    expect_identical(calls, list("oldFixture", "newFixture"))
    writeLines(
      c("Package: declared", "Version: 1.0", "Imports: jsonlite"),
      "DESCRIPTION"
    )
    expect_identical(projr_packages_install()$status, "complete")
    expect_length(calls, 2)
  })
})

test_that("optional preparation warns once per operation and leaves the script responsible for its errors", {
  skip_if(.is_test_cran())
  .package_fixture({
    writeLines(
      c(
        "build: {git: false, steps: [run.R], r-packages: {install: true, restore: true, snapshot: false}}",
        "dev: {r-packages: {install: true}}"
      ),
      "_projr.yml"
    )
    writeLines("library(unusedFixture)", "unused.R")
    writeLines("writeLines('ok', 'result')", "run.R")
    local_mocked_bindings(.packages_provision = function(...) {
      stop("Offline https://private:password@example.org/path")
    })
    warnings <- character()
    withCallingHandlers(
      expect_true(projr_build_patch(project = getwd())),
      warning = function(w) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    expect_identical(readLines("result"), "ok")
    expect_length(warnings, 2)
    expect_match(warnings[[1]], "restore failed")
    expect_match(warnings[[2]], "unusedFixture")
    result <- projr_buildlog()$r_packages
    expect_identical(result$install$packages, "unusedFixture")
    expect_match(result$install$reason, "Offline")
    expect_false(grepl("private|password", result$install$reason))
    expect_identical(result$restore$status, "failed")
    expect_null(result$snapshot)
    writeLines("library(unusedFixture)", "run.R")
    expect_warning(
      expect_error(projr_build_dev(project = getwd()), "unusedFixture"),
      "install failed"
    )
  })
})

test_that("required preparation stops before hooks and a disabled operation stays disabled", {
  .package_fixture({
    writeLines(
      c(
        "dev: {steps: [], hooks: {pre: pre.R}, r-packages: {restore: true}}",
        "settings: {r: {packages: {must-work: {restore: true}}}}"
      ),
      "_projr.yml"
    )
    writeLines("file.create('ran')", "pre.R")
    expect_error(projr_build_dev(project = getwd()), "restore failed")
    expect_false(file.exists("ran"))
    writeLines("dev: {r-packages: {restore: false}}", "_projr-local.yml")
    expect_true(projr_build_dev(project = getwd()))
    expect_true(file.exists("ran"))
  })
})

test_that("a partial restore and a subsequent install preserve existing locks for both phases", {
  skip_if(.is_test_cran())
  .package_fixture({
    withr::local_envvar(c(R_PKG_TEST_IN_PROGRESS = NA))
    writeLines(
      c(
        "build: {git: false, steps: [], r-packages: {restore: true, install: true}}",
        "settings: {r: {packages: {tool: renv}}}"
      ),
      "_projr.yml"
    )
    .local_pinned_fixture()
    file <- "renv.lock"
    writeLines(
      '{"Packages":{"pinnedFixture":{"Package":"pinnedFixture","Version":"0.1"}}}',
      file
    )
    before <- .pub_file_bytes(file)
    local_mocked_bindings(
      .packages_provision = function(...) stop("Unexpected install"),
      .packages_snapshot_renv = function(...) stop("Replaced intended pins")
    )
    warnings <- character()
    withCallingHandlers(
      projr_build_patch(project = getwd()),
      warning = function(w) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    expect_identical(.pub_file_bytes(file), before)
    result <- projr_buildlog()$r_packages
    expect_identical(result$restore$status, "partial")
    expect_identical(result$install$status, "complete")
    expect_identical(result$snapshot$pre$status, "failed")
    expect_identical(result$snapshot$post$status, "failed")
    expect_equal(sum(grepl("Preserving intended pins", warnings)), 2L)
  })
})

test_that("automatic restore respects the recorded ordinary lock when both formats exist", {
  .package_fixture({
    fs::dir_create(".projr")
    writeLines('{"Packages":{}}', ".projr/renv.lock")
    expect_identical(projr_packages_restore()$tool, "renv")
    writeLines('{"lockfile_version":1,"packages":[]}', ".projr/pkg.lock")
    expect_error(projr_packages_restore(), "Both lockfiles")
    local_mocked_bindings(projr_buildlog = function(...) {
      list(
        r_packages = list(
          snapshot = list(
            pre = list(status = "complete", lockfile = ".projr/pkg.lock"),
            post = list(status = "failed")
          )
        )
      )
    })
    expect_identical(projr_packages_restore()$tool, "pak")
  })
})

test_that("missing-tool and discovery errors use the same policy as other incomplete operations", {
  .package_fixture({
    writeLines("settings: {r: {packages: {tool: renvvv}}}", "_projr.yml")
    writeLines("library(analysisFixtureMissing)", "analysis.R")
    local_mocked_bindings(.rscript_call = function(...) {
      stop("No compatible renvvv")
    })
    expect_error(
      projr_packages_install(),
      "No compatible renvvv.*analysisFixtureMissing"
    )
    writeLines(
      "settings: {r: {packages: {must-work: false}}}",
      "_projr-local.yml"
    )
    local_mocked_bindings(.packages_dependencies = function(...) {
      stop("Scan failed")
    })
    expect_warning(report <- projr_packages_install(), "Scan failed")
    expect_identical(report$status, "failed")
    expect_identical(report$tool, "renvvv")
  })
})

test_that("an installed version alone cannot prove a Git commit was restored", {
  .package_fixture({
    commit <- strrep("a", 40L)
    version <- as.character(utils::packageVersion("jsonlite"))
    jsonlite::write_json(
      list(
        Packages = list(
          jsonlite = list(
            Package = "jsonlite",
            Version = version,
            RemoteSha = commit
          )
        )
      ),
      "renv.lock",
      auto_unbox = TRUE
    )
    local_mocked_bindings(.packages_provision = function(...) {
      stop("Unrequested install")
    })
    expect_error(
      projr_packages_restore(),
      "jsonlite does not match locked commit"
    )
  })
})

test_that("a pre-build snapshot consumes the install scan once", {
  .package_fixture({
    restore <- .build_user_start()
    on.exit(restore(), add = TRUE)
    writeLines("jsonlite::toJSON(1)", "run.R")
    expect_identical(.packages_run("install")$status, "complete")
    writeLines("digest::digest(1)", "run.R")
    expect_identical(.packages_dependencies(getwd(), FALSE), "jsonlite")
    expect_identical(.packages_dependencies(getwd(), FALSE), "digest")
  })
})

test_that("a clean renv profile can restore and install from a local source repository before analysis", {
  skip_if(.is_test_cran())
  skip_if(.Platform$OS.type == "windows" && getRversion() < "4.2")
  .package_fixture({
    repo <- withr::local_tempdir()
    contrib <- file.path(repo, "src", "contrib")
    fs::dir_create(contrib)
    withr::with_dir(repo, {
      for (name in c("lockedFixture", "addedFixture")) {
        fs::dir_create(file.path(name, "R"))
        writeLines(
          c(
            paste("Package:", name),
            "Version: 1.2.3",
            "Title: Offline Test",
            "Description: A local source fixture.",
            "License: MIT",
            "Author: Test",
            "Maintainer: Test <test@example.org>"
          ),
          file.path(name, "DESCRIPTION")
        )
        writeLines("export(value)", file.path(name, "NAMESPACE"))
        writeLines("value <- function() 'ok'", file.path(name, "R", "value.R"))
        utils::tar(
          file.path(contrib, paste0(name, "_1.2.3.tar.gz")),
          name,
          compression = "gzip",
          tar = "internal"
        )
      }
      tools::write_PACKAGES(contrib, type = "source")
    })
    path <- normalizePath(repo, winslash = "/")
    url <- paste0(
      "file://",
      if (!startsWith(path, "/")) "/",
      utils::URLencode(path)
    )
    withr::local_options(list(repos = c(CRAN = url)))
    withr::local_envvar(c(
      RENV_CONFIG_PAK_ENABLED = "FALSE",
      RENV_CONFIG_REPOS_OVERRIDE = url
    ))
    writeLines(
      c(
        "profile: {renv: study}",
        "build: {git: false, steps: [run.R], r-packages: {restore: true, install: true, snapshot: false}}"
      ),
      "_projr.yml"
    )
    writeLines(
      "writeLines(c(lockedFixture::value(),addedFixture::value()), 'result')",
      "run.R"
    )
    lock <- "renv/profiles/study/renv.lock"
    fs::dir_create(dirname(lock))
    jsonlite::write_json(
      list(
        R = list(
          Version = as.character(getRversion()),
          Repositories = list(list(Name = "CRAN", URL = url))
        ),
        Packages = list(
          lockedFixture = list(
            Package = "lockedFixture",
            Version = "1.2.3",
            Source = "Repository",
            Repository = "CRAN"
          )
        )
      ),
      lock,
      auto_unbox = TRUE
    )
    before <- .pub_file_bytes(lock)
    expect_true(projr_build_patch(project = getwd()))
    expect_identical(readLines("result"), c("ok", "ok"))
    expect_identical(.pub_file_bytes(lock), before)
    results <- projr_buildlog()$r_packages
    expect_identical(results$restore$packages, "lockedFixture")
    expect_identical(results$install$packages, "addedFixture")
    expect_false(file.exists(".Rprofile"))
  })
})
