test_that("Rscript selects site, project and home startup files independently", {
  skip_if(.is_test_cran())
  home <- withr::local_tempdir()
  root <- withr::local_tempdir()
  withr::local_dir(root)
  withr::local_envvar(c(
    HOME = home,
    R_USER = home,
    R_ENVIRON_USER = "",
    R_PROFILE_USER = "",
    R_ENVIRON = file.path(home, "Renviron.site"),
    R_PROFILE = file.path(home, "Rprofile.site"),
    FROM_PARENT = "parent",
    FROM_ENV = NA,
    FROM_PROFILE = NA
  ))
  writeLines("SITE_ENV=site", file.path(home, "Renviron.site"))
  writeLines(
    "Sys.setenv(SITE_PROFILE='site')",
    file.path(home, "Rprofile.site")
  )
  writeLines("FROM_ENV=home", file.path(home, ".Renviron"))
  writeLines("Sys.setenv(FROM_PROFILE='home')", file.path(home, ".Rprofile"))
  writeLines("directories: {cache: {path: scratch}}", "_projr.yml")
  variables <- c(
    "SITE_ENV",
    "SITE_PROFILE",
    "FROM_PARENT",
    "FROM_ENV",
    "FROM_PROFILE"
  )
  for (mode in c("normal", "exclude-user")) {
    restore <- .build_user_start(r = .r_interpreter(list(startup = mode)))
    tryCatch(
      {
        fallback <- if (mode == "normal") "home" else ""
        for (environment in c(TRUE, FALSE)) {
          for (profile in c(TRUE, FALSE)) {
            unlink(c(".Renviron", ".Rprofile"))
            if (environment) {
              writeLines("FROM_ENV=project", ".Renviron")
            }
            if (profile) {
              writeLines("Sys.setenv(FROM_PROFILE='project')", ".Rprofile")
            }
            expect_identical(
              .build_user_call(
                function(keys) unname(Sys.getenv(keys)),
                list(variables)
              ),
              c(
                "site",
                "site",
                "parent",
                if (environment) "project" else fallback,
                if (profile) "project" else fallback
              )
            )
          }
        }
        writeLines("FROM_ENV=project", ".Renviron")
        writeLines("Sys.setenv(FROM_PROFILE='project')", ".Rprofile")
        withr::with_envvar(
          c(
            R_ENVIRON_USER = file.path(home, ".Renviron"),
            R_PROFILE_USER = file.path(home, ".Rprofile")
          ),
          {
            expect_identical(
              .build_user_call(
                function(keys) unname(Sys.getenv(keys)),
                list(variables[4:5])
              ),
              rep(if (mode == "normal") "home" else "project", 2)
            )
          }
        )
      },
      finally = restore()
    )
  }
})

test_that("exclude-user keeps the project profile and renv library in hooks and workers", {
  skip_if(.is_test_cran())
  skip_if_not_installed("rmarkdown")
  skip_if_not(rmarkdown::pandoc_available())
  root <- withr::local_tempdir()
  home <- withr::local_tempdir()
  withr::local_dir(root)
  withr::local_envvar(c(
    HOME = home,
    R_USER = home,
    R_ENVIRON_USER = NA,
    R_PROFILE_USER = NA,
    RENV_PROFILE = NA,
    RENV_PROJECT = NA,
    RENV_PATHS_LIBRARY = NA,
    RENV_PATHS_LIBRARY_ROOT = NA
  ))
  writeLines("FROM_HOME=yes", file.path(home, ".Renviron"))
  writeLines('stop("used home profile")', file.path(home, ".Rprofile"))
  writeLines('Sys.setenv(FROM_PROJECT="yes")', ".Rprofile")
  profile <- "analysis"
  library <- withr::with_envvar(
    c(RENV_PROFILE = profile),
    renv::paths$library(project = root)
  )
  fs::dir_create(c("renv/profiles/analysis", library))
  writeLines("{}", "renv/profiles/analysis/renv.lock")
  writeLines(library, "expected-library")
  writeLines(
    c(
      'stopifnot(!interactive(), Sys.getenv("FROM_PROJECT") == "yes", !nzchar(Sys.getenv("FROM_HOME")))',
      'stopifnot(Sys.getenv("RENV_PROFILE") == "analysis")',
      'stopifnot(normalizePath(.libPaths()[1]) == normalizePath(readLines("expected-library")))'
    ),
    "check.R"
  )
  writeLines('source("check.R")', "first.R")
  writeLines(
    c(
      "---",
      "output: md_document",
      "---",
      "```{r}",
      'source("check.R")',
      "```"
    ),
    "report.Rmd"
  )
  writeLines(
    c(
      "profile: {renv: analysis}",
      "settings: {r: {startup: exclude-user}, parallel: {enabled: true, workers: 2}}",
      "directories: {docs: {path: docs}}",
      "dev: {hooks: {both: check.R}, steps: [{parallel: [first.R, report.Rmd]}]}"
    ),
    "_projr.yml"
  )
  expect_true(projr_build_dev(project = root))
  expect_false(nzchar(Sys.getenv("FROM_PROJECT")))
})

test_that("exclude-user keeps project startup even when earlier files redirect selectors", {
  skip_if(.is_test_cran())
  home <- withr::local_tempdir()
  withr::local_dir(withr::local_tempdir())
  withr::local_envvar(c(
    R_USER = home,
    HOME = home,
    R_ENVIRON = file.path(home, "Renviron.site"),
    R_PROFILE = "",
    STARTUP_TEST_ENV = NA,
    STARTUP_TEST_PROFILE = NA
  ))
  writeLines("STARTUP_TEST_ENV=home", file.path(home, ".Renviron"))
  writeLines(
    "Sys.setenv(STARTUP_TEST_PROFILE='home')",
    file.path(home, ".Rprofile")
  )
  writeLines("R_ENVIRON_USER=~/.Renviron", file.path(home, "Renviron.site"))
  writeLines(
    c("STARTUP_TEST_ENV=project", "R_PROFILE_USER=~/.Rprofile"),
    ".Renviron"
  )
  writeLines("Sys.setenv(STARTUP_TEST_PROFILE='project')", ".Rprofile")
  close <- .build_user_start(r = .r_interpreter(list(startup = "exclude-user")))
  withr::defer(close())
  expect_identical(
    .build_user_call(
      function() {
        unname(Sys.getenv(c("STARTUP_TEST_ENV", "STARTUP_TEST_PROFILE")))
      },
      list()
    ),
    c("project", "project")
  )
})

test_that("shared R workers retain the build version and changes made before a branch", {
  withr::local_dir(withr::local_tempdir())
  writeLines(
    c(
      "settings: {r: {session: shared}}",
      "dev: {steps: [first.R, {parallel: [second.R]}, last.R]}"
    ),
    "_projr.yml"
  )
  writeLines(c("StudyGroup=startup", "PROJR_BUILD_VERSION=v0.0.1"), ".Renviron")
  writeLines(
    c(
      'writeLines(Sys.getenv("PROJR_BUILD_VERSION"),"version-seen")',
      'Sys.setenv(StudyGroup="changed")'
    ),
    "first.R"
  )
  writeLines('writeLines(Sys.getenv("StudyGroup"), "branch-r")', "second.R")
  writeLines('writeLines(Sys.getenv("StudyGroup"), "final")', "last.R")
  writeLines("3.1.4", "VERSION")
  expect_true(projr_build_dev(project = getwd()))
  expect_identical(readLines("version-seen"), "v3.1.4")
  expect_identical(readLines("branch-r"), "changed")
  expect_identical(readLines("final"), "changed")
})
