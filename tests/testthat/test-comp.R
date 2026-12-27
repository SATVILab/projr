.test_comp <- function() {
  root <- withr::local_tempdir(.local_envir = parent.frame())
  writeLines(
    c(
      "comp:",
      "  repos:",
      "    - owner/a A",
      "  projects:",
      "    - A",
      "    - project: B",
      "      profile: [alpha, beta]",
      "      build: patch"
    ),
    file.path(root, "_projr.yml")
  )
  writeLines(
    c("comp:", "  projects:", "    - B"),
    file.path(root, "_projr-report.yml")
  )
  fs::dir_create(file.path(root, c("A", "B")))
  root
}

test_that("comp entries are validated, normalized and replaced by profiles", {
  usethis::with_project(.test_comp(), quiet = TRUE, force = TRUE, {
    withr::local_envvar(PROJR_PROFILE = "")
    comp <- .comp_get()
    expect_identical(comp$repos, "owner/a A")
    expect_identical(
      comp$projects,
      list(
        list(project = "A", profile = NULL, build = "dev"),
        list(project = "B", profile = c("alpha", "beta"), build = "patch")
      )
    )
    expect_identical(
      .comp_get("report")$projects,
      list(list(project = "B", profile = NULL, build = "dev"))
    )
    expect_identical(Sys.getenv("PROJR_PROFILE"), "")
    expect_error(
      .comp_check(list(projects = list(list(project = "A", build = "x")))),
      "build"
    )
    expect_error(.comp_check(list(other = 1)), "comp")
  })
})

test_that("projr_comp_run builds in order and stops at the first failure", {
  root <- .test_comp()
  .build_project_approve(root)
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    withr::local_envvar(PROJR_PROFILE = "")
    calls <- list()
    local_mocked_bindings(
      .comp_build_project = function(root, build, profile, restore) {
        calls[[length(calls) + 1L]] <<- list(
          project = basename(root),
          build = build,
          profile = profile
        )
      }
    )
    projr_comp_run()
    expect_identical(
      calls,
      list(
        list(project = "A", build = "dev", profile = NULL),
        list(project = "B", build = "patch", profile = c("alpha", "beta"))
      )
    )

    local_mocked_bindings(
      .comp_build_project = function(root, build, profile, restore) {
        stop("script failed")
      }
    )
    expect_error(
      projr_comp_run(),
      "failed at A: script failed\nCompleted: none. Not started: B."
    )

    fs::dir_delete(file.path(root, "B"))
    expect_error(projr_comp_run(), "projr_comp_clone")
  })
})

test_that("a development override applies to every compendium entry for one run", {
  root <- .test_comp()
  .build_project_approve(root)
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    withr::local_envvar(PROJR_PROFILE = "")
    builds <- character()
    local_mocked_bindings(
      .comp_build_project = function(root, build, profile, restore) {
        expect_true(restore)
        builds <<- c(builds, build)
      }
    )
    projr_comp_run(build = "dev", restore = TRUE)
    expect_identical(builds, c("dev", "dev"))
    expect_identical(.comp_get()$projects[[2L]]$build, "patch")
  })
})

test_that("projr_comp_run needs approval and keeps to the compendium", {
  root <- .test_comp()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    withr::local_envvar(PROJR_PROFILE = "")
    local_mocked_bindings(
      .comp_build_project = function(...) NULL,
      .build_is_interactive = function() FALSE
    )
    expect_error(projr_comp_run(), "no saved build approval")
    .build_project_approve(root)
    expect_no_error(projr_comp_run())
    writeLines(
      c("comp:", "  projects:", "    - ../elsewhere"),
      file.path(root, "_projr.yml")
    )
    expect_error(projr_comp_run(), "inside the compendium")
  })
})

test_that("an early exit in the child profile stops the compendium", {
  root <- .test_comp()
  .build_project_approve(root)
  home <- withr::local_tempdir()
  writeLines("COMP_HOME=yes", file.path(home, ".Renviron"))
  # A check launched by callr can inherit its site files without its flag.
  site <- file.path(home, "callr-sev-ab123456")
  outer <- file.path(home, "callr-sev-ab123455")
  profile <- file.path(home, "callr-spr-ab123457")
  writeLines("R_PROFILE_USER=wrong-profile", site)
  writeLines("R_PROFILE_USER=outer-profile", outer)
  writeLines("stop('unexpected site profile')", profile)
  writeLines(
    "quit(status = if (Sys.getenv('COMP_HOME') == 'yes') 0L else 1L)",
    file.path(root, "A", ".Rprofile")
  )
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    withr::local_envvar(c(
      HOME = home,
      R_USER = home,
      R_ENVIRON = site,
      R_PROFILE = profile,
      R_ENVIRON_USER = "",
      CALLR_IS_RUNNING = NA,
      CALLR_R_ENVIRON_BAK = outer,
      CALLR_R_PROFILE_BAK = NA,
      COMP_HOME = NA,
      PROJR_PROFILE = ""
    ))
    expect_error(
      projr_comp_run(),
      "failed at A: Project build did not complete (exit status 0)",
      fixed = TRUE
    )
  })
})

test_that("compendium reports read producer inputs across moves and retries", {
  skip_if(.is_test_cran())
  # Leave space for the versioned CAS locator in Windows checks.
  root <- .dir_create_private("", tempdir())
  withr::defer(unlink(root, recursive = TRUE))
  analysis <- file.path(root, "A")
  report <- file.path(root, "Report")
  scratch <- file.path(root, "tmp")
  fs::dir_create(c(analysis, report, scratch))
  .build_project_approve(root)
  withr::local_envvar(c(
    PROJR_PROFILE = "",
    TMPDIR = scratch,
    TMP = scratch,
    TEMP = scratch,
    R_PROFILE_USER = file.path(root, ".Rprofile"),
    R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)
  ))
  package <- getNamespaceInfo(asNamespace("projr"), "path")
  load_package <- if (file.exists(file.path(package, "R", "comp.R"))) {
    # The child normally loads the package installed in its own project.
    # When testing a source checkout, expose that same version via its profile.
    sprintf(
      "pkgload::load_all(%s, compile = FALSE, quiet = TRUE)",
      encodeString(package, quote = '"')
    )
  } else {
    # The check library may be absent from the child's search path.
    sprintf(
      ".libPaths(c(%s, .libPaths()))",
      encodeString(dirname(package), quote = '"')
    )
  }
  writeLines(
    "stop('unexpected compendium startup')",
    file.path(root, ".Rprofile")
  )
  writeLines(
    c(load_package, "Sys.setenv(COMP_FIXTURE_CHECKOUT = 'Analysis')"),
    file.path(analysis, ".Rprofile")
  )
  writeLines(
    c(load_package, "Sys.setenv(COMP_FIXTURE_CHECKOUT = 'Report')"),
    file.path(report, ".Rprofile")
  )
  writeLines(
    c(
      "comp:",
      "  projects:",
      "    - project: A",
      "      profile: scratch",
      "    - Report"
    ),
    file.path(root, "_projr.yml")
  )
  writeLines(
    c(
      "directories:",
      "  output: {path: results}",
      "remotes:",
      "  local:",
      "    store: {path: ../Store, structure: cas}",
      "build:",
      "  git: false",
      "  dest: {store: {content: [output]}}",
      "dev:",
      "  steps: analysis.R"
    ),
    file.path(analysis, "_projr.yml")
  )
  writeLines(
    c(
      "stopifnot(Sys.getenv('COMP_FIXTURE_CHECKOUT') == 'Analysis')",
      "writeLines(readLines('sample-input.txt'), projr::projr_path_get('output', 'sample.txt'))"
    ),
    file.path(analysis, "analysis.R")
  )
  writeLines(
    c(
      "directories:",
      "  raw-data: {path: inputs}",
      "  output: {path: results}",
      "remotes:",
      "  project:",
      "    analysis: {path: ../A, stage: dev, profile: scratch}",
      "build:",
      "  git: false",
      "  source:",
      "    analysis:",
      "      mode: direct",
      "      content: {raw-data: output}",
      "dev:",
      "  steps: report.R"
    ),
    file.path(report, "_projr.yml")
  )
  writeLines(
    c(
      "stopifnot(Sys.getenv('COMP_FIXTURE_CHECKOUT') == 'Report')",
      "input <- projr::projr_path_get('raw-data', 'sample.txt')",
      "observed <- c(readLines(input), normalizePath(input, winslash = '/'))",
      "if (file.exists('fail')) {",
      "  writeLines(observed, 'read-before-error.txt')",
      "  stop('deliberate report failure')",
      "}",
      "writeLines(observed, projr::projr_path_get('output', 'report.txt'))"
    ),
    file.path(report, "report.R")
  )
  observed <- file.path(
    report,
    ".projr/staging",
    "v0.0.0-1",
    "output",
    "report.txt"
  )
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    cwd <- getwd()
    store <- file.path(root, "Store")
    inventory <- function(path) {
      tools::md5sum(fs::dir_ls(path, all = TRUE, recurse = TRUE, type = "file"))
    }
    writeLines(
      "comp: {projects: [{project: A, build: patch}]}",
      "_projr-publish.yml"
    )
    writeLines("published", file.path(analysis, "sample-input.txt"))
    expect_identical(basename(projr_comp_run(profile = "publish")), "A")
    published <- withr::with_dir(analysis, projr_version_get())
    stored <- inventory(store)
    expect_gt(length(stored), 0L)

    settings <- file.path(analysis, "_projr-scratch.yml")
    for (run in c("first", "second", "moved")) {
      cache <- if (run == "first") "cache-first" else "cache-second"
      writeLines(
        c(
          "directories:",
          paste0("  cache: {path: ", cache, ", projr: true}"),
          if (run == "moved") "  output: {path: moved-results}"
        ),
        settings
      )
      writeLines(run, file.path(analysis, "sample-input.txt"))

      expect_identical(basename(projr_comp_run()), c("A", "Report"))
      expect_identical(getwd(), cwd)
      payload <- file.path(
        analysis,
        withr::with_dir(
          analysis,
          projr_path_get_staging_dir(profile = "scratch")
        ),
        "output",
        "sample.txt"
      )
      expect_identical(readLines(payload), run)
      expect_identical(
        readLines(observed),
        c(run, normalizePath(payload, winslash = "/"))
      )
      expect_false(dir.exists(file.path(report, "inputs")))
      expect_length(
        list.files(
          report,
          "^sample\\.txt$",
          recursive = TRUE,
          all.files = TRUE
        ),
        0L
      )
    }

    writeLines(c("comp:", "  projects: [Report]"), "_projr-report-only.yml")
    report_config <- file.path(report, "_projr.yml")
    config <- yaml::read_yaml(report_config)
    config$remotes$project$analysis$path <- "../A/cache-second"
    yaml::write_yaml(config, report_config)
    previous <- readLines(observed)
    expect_error(
      projr_comp_run(profile = "report-only"),
      "cache-second is not the root of a projr project",
      fixed = TRUE
    )
    expect_identical(readLines(observed), previous)
    expect_identical(getwd(), cwd)

    config$remotes$project$analysis$path <- "../A"
    config$dev$hooks <- list(pre = "switch.R")
    yaml::write_yaml(config, report_config)
    writeLines(
      c(
        "if (file.exists('switch')) {",
        "  config <- yaml::read_yaml('../A/_projr-scratch.yml')",
        "  config$directories$cache$path <- 'unused-cache'",
        "  yaml::write_yaml(config, '../A/_projr-scratch.yml')",
        "}"
      ),
      file.path(report, "switch.R")
    )
    inputs <- fs::dir_create(file.path(report, "inputs"))
    writeLines("local raw file", file.path(inputs, "keep.txt"))
    local_raw <- inventory(inputs)
    producer <- inventory(analysis)
    file.create(file.path(report, "fail"))
    expect_error(
      projr_comp_run(profile = "report-only"),
      "deliberate report failure"
    )
    expect_identical(
      readLines(file.path(report, "read-before-error.txt")),
      previous
    )
    expect_false(file.exists(observed))
    expect_identical(inventory(analysis), producer)
    expect_identical(inventory(inputs), local_raw)
    expect_identical(inventory(store), stored)

    unlink(file.path(report, "fail"))
    original <- readLines(settings)
    file.create(file.path(report, "switch"))
    expect_identical(
      basename(projr_comp_run(profile = "report-only")),
      "Report"
    )
    expect_identical(
      yaml::read_yaml(settings)$directories$cache$path,
      "unused-cache"
    )
    expect_identical(readLines(observed), previous)
    writeLines(original, settings)
    expect_identical(inventory(analysis), producer)
    expect_identical(inventory(inputs), local_raw)

    config$dev$hooks <- NULL
    config$remotes <- list(
      local = list(
        store = list(
          path = "../Store",
          structure = "cas"
        )
      )
    )
    config$directories$`raw-data`$path <- "cas-inputs"
    config$build$source <- list(
      store = list(
        mode = "direct",
        version = published,
        content = list(`raw-data` = "output")
      )
    )
    yaml::write_yaml(config, report_config)
    expect_error(
      projr_comp_run(profile = "report-only"),
      "mode: direct requires a local archive or latest remote"
    )
    expect_identical(readLines(observed), previous)
    expect_false(dir.exists(file.path(report, "cas-inputs")))

    config$build$source$store$mode <- "copy"
    yaml::write_yaml(config, report_config)
    expect_identical(
      basename(projr_comp_run(profile = "report-only")),
      "Report"
    )
    copied <- file.path(report, "cas-inputs", "sample.txt")
    expect_identical(
      readLines(observed),
      c("published", normalizePath(copied, winslash = "/"))
    )
    expect_identical(inventory(analysis), producer)
    expect_identical(inventory(inputs), local_raw)
    expect_identical(inventory(store), stored)
    expect_identical(getwd(), cwd)
  })
  expect_length(list.files(scratch, "^Rscript"), 0L)
})

test_that("explicit restore uses the loaded projr and keeps the member library first", {
  skip_if(.is_test_cran())
  member <- withr::local_tempdir()
  driver <- withr::local_tempdir()
  other <- withr::local_tempdir()
  src <- withr::local_tempdir()
  dir.create(file.path(src, "R"))
  writeLines(
    c(
      "Package: projr",
      "Version: 1.0.0",
      "Title: Test Library",
      "Description: Test library selection.",
      "License: MIT",
      "Author: Test Author",
      "Maintainer: Test Author <test@example.org>"
    ),
    file.path(src, "DESCRIPTION")
  )
  writeLines("export(projr_build_dev)", file.path(src, "NAMESPACE"))
  for (lib in c(other, driver)) {
    writeLines(
      if (lib == driver) {
        c(
          ".gha_restore_dependencies <- function() {",
          "  stopifnot(requireNamespace('renv', quietly = TRUE))",
          if (requireNamespace("pak", quietly = TRUE)) {
            "  stopifnot(requireNamespace('pak', quietly = TRUE))"
          },
          "  writeLines(.libPaths()[1], 'restored')",
          "  lib <- renv::paths$library(project = getwd())",
          "  stopifnot(normalizePath(lib) %in% normalizePath(.libPaths()))",
          "  site <- normalizePath(.Library.site)",
          "  stopifnot(!any(site %in% normalizePath(.libPaths())))",
          "  renv::restore(project = getwd(), library = lib, lockfile = 'renv.lock', prompt = FALSE)",
          "  .libPaths(c(lib, .libPaths()))",
          "  stopifnot(any(site %in% normalizePath(.libPaths())))",
          "}",
          "projr_build_dev <- function(...) {",
          "  writeLines('driver', 'built')",
          "  writeLines(.libPaths(), 'paths')",
          "  writeLines(Sys.getenv('R_LIBS'), 'inherited')",
          "}"
        )
      } else {
        "projr_build_dev <- function(...) writeLines('member', 'built')"
      },
      file.path(src, "R", "fixture.R")
    )
    processx::run(
      file.path(R.home("bin"), "R"),
      c(
        "CMD",
        "INSTALL",
        "--no-byte-compile",
        "--no-help",
        "--no-html",
        "-l",
        lib,
        src
      )
    )
  }
  writeLines(
    sprintf(
      ".libPaths(c(%s, %s), include.site = FALSE)",
      encodeString(member, quote = '"'),
      encodeString(other, quote = '"')
    ),
    file.path(member, ".Rprofile")
  )
  # The shared restore target starts on the caller's path only. The member
  # explicitly excludes site libraries, which .libPaths adds back by default.
  withr::local_envvar(c(RENV_PATHS_LIBRARY = withr::local_tempdir()))
  target <- renv::paths$library(project = member)
  dir.create(target, recursive = TRUE)
  writeLines(
    sprintf('{"R":{"Version":"%s"},"Packages":{}}', getRversion()),
    file.path(member, "renv.lock")
  )
  site <- withr::local_tempdir()
  # Source references can load the instrumented projr before the fixture driver.
  launch <- removeSource(.comp_build_project)
  environment(launch) <- baseenv()
  callr::r(
    function(launch, member, driver, other, target, site) {
      Sys.setenv(R_LIBS_SITE = site)
      .libPaths(c(other, target, .libPaths()), include.site = FALSE)
      loadNamespace("projr", lib.loc = driver)
      .r_interpreter <- function(...) {
        list(rscript = file.path(R.home("bin"), "Rscript"))
      }
      environment(launch) <- environment()
      launch(member, "dev", NULL)
      stopifnot(identical(readLines(file.path(member, "built")), "member"))
      launch(member, "dev", NULL, restore = TRUE)
    },
    args = list(launch, member, driver, other, target, site)
  )
  expect_identical(readLines(file.path(member, "built")), "driver")
  paths <- readLines(file.path(member, "paths"))
  expect_identical(
    normalizePath(paths),
    normalizePath(c(target, member, other, .Library))
  )
  expect_identical(
    readLines(file.path(member, "inherited")),
    paste(paths, collapse = .Platform$path.sep)
  )
  expect_identical(
    normalizePath(readLines(file.path(member, "restored"))),
    normalizePath(member)
  )
})
