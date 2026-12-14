test_that("a build shares R state across its steps and keeps it out of the caller", {
  project <- withr::local_tempdir()
  withr::local_envvar(c(PROJR_PROFILE = NA, PROJR_TEST_SCRIPT_ENV = "caller"))
  withr::local_options(projr.test.script.option = "caller")
  rlang::local_bindings(projr_test_script_object = "caller", .env = globalenv())

  writeLines(
    c(
      "settings: {r: {session: shared}}",
      "directories: {cache: {path: cache/@uuid}}",
      "build: {git: false, r-packages: {snapshot: false}, steps: analysis.R}",
      "dev: {hooks: {pre: pre.R, post: post.R}}"
    ),
    file.path(project, "_projr.yml")
  )
  writeLines(
    "dev: {clear-old-builds: false}",
    file.path(project, "_projr-audit.yml")
  )
  dir.create(file.path(project, "library"))
  writeLines(
    'projr_test_script_object <- "worker"',
    file.path(project, "helper.R")
  )
  writeLines(
    c(
      'source("helper.R")',
      'options(projr.test.script.option = "worker")',
      'Sys.setenv(PROJR_TEST_SCRIPT_ENV = "worker")',
      '.libPaths("library")',
      'setwd("library")'
    ),
    file.path(project, "pre.R")
  )
  writeLines(
    c(
      'stopifnot(projr_test_script_object == "worker")',
      'stopifnot(getOption("projr.test.script.option") == "worker")',
      'stopifnot(Sys.getenv("PROJR_TEST_SCRIPT_ENV") == "worker")',
      'stopifnot(Sys.getenv("PROJR_PROFILE") == "audit")',
      'stopifnot(basename(.libPaths()[1L]) == "library")',
      'writeLines(as.character(Sys.getpid()), "analysis-pid")'
    ),
    file.path(project, "analysis.R")
  )
  writeLines(
    c(
      'stopifnot(readLines("analysis-pid") == as.character(Sys.getpid()))',
      'stopifnot(nzchar(Sys.getenv("PROJR_BUILD_FINISHED")))'
    ),
    file.path(project, "post.R")
  )
  writeLines('stop("script failed")', file.path(project, "fail.R"))
  scripts <- "analysis.R"
  if (nzchar(.python_find(c("python3", "python")))) {
    writeLines(
      c("import os", "assert os.environ['PROJR_TEST_SCRIPT_ENV'] == 'worker'"),
      file.path(project, "check.py")
    )
    scripts <- c(scripts, "check.py")
  }
  wd <- getwd()
  libraries <- .libPaths()
  expect_true(projr_build_dev(
    project = project,
    profile = "audit",
    steps = scripts
  ))
  expect_false(
    as.integer(readLines(file.path(project, "analysis-pid"))) == Sys.getpid()
  )
  expect_error(
    projr_build_dev(project = project, profile = "audit", steps = "fail.R"),
    "script failed"
  )
  expect_identical(getwd(), wd)
  expect_identical(.libPaths(), libraries)
  expect_identical(getOption("projr.test.script.option"), "caller")
  expect_identical(Sys.getenv("PROJR_TEST_SCRIPT_ENV"), "caller")
  expect_identical(globalenv()$projr_test_script_object, "caller")
  expect_identical(
    Sys.getenv("PROJR_PROFILE", unset = NA_character_),
    NA_character_
  )
  expect_false(file.exists(file.path(project, ".projr/build.lock")))
})

test_that("R step handoffs retry only the open of a temporarily busy file", {
  path <- withr::local_tempfile()
  saveRDS(42L, path)
  read_step <- .analysis_read
  environment(read_step) <- environment()
  attempts <- 0L
  open <- function(...) {
    attempts <<- attempts + 1L
    if (attempts == 1L) {
      warning("Permission denied")
      stop("cannot open the connection")
    }
    base::open(...)
  }
  expect_identical(read_step(path), 42L)
  expect_identical(attempts, 2L)

  writeLines("invalid", path)
  expect_error(read_step(path))
  expect_identical(attempts, 3L)

  open <- function(...) {
    warning("Permission denied")
    stop("cannot open the connection")
  }
  error <- expect_error(read_step(path), "Permission denied")
  expect_match(conditionMessage(error), path, fixed = TRUE)

  unlink(path)
  before <- getAllConnections()
  expect_error(.analysis_read(path), "Cannot open R step file")
  expect_length(setdiff(getAllConnections(), before), 0L)
})

test_that("read-only UUID paths leave the session options alone", {
  project <- withr::local_tempdir()
  withr::local_dir(project)
  withr::local_options(projr.session_uuid = NULL)
  writeLines("directories: {cache: {path: cache/@uuid}}", "_projr.yml")
  path <- projr_path_get_dir("cache", create = FALSE)
  expect_identical(projr_path_get_dir("cache", create = FALSE), path)
  expect_null(getOption("projr.session_uuid"))
  expect_false(dir.exists(path))
})

test_that("R sessions isolate the caller, each branch and the resumed sequence", {
  skip_if(.is_test_cran())
  skip_if_not_installed("rmarkdown")
  skip_if_not(rmarkdown::pandoc_available())
  skip_if(!nzchar(.python_find(c("python3", "python"))))
  project <- withr::local_tempdir()
  withr::local_dir(project)
  withr::local_envvar(c(
    Test = "caller",
    PROJR_TEST_SECRET = "private-sentinel",
    PROJR_LOG_DETAILED = "TRUE",
    R_PROFILE_USER = NA,
    R_ENVIRON_USER = NA
  ))
  rlang::local_bindings(private_object = "caller", .env = globalenv())
  dir.create("custom-library")
  writeLines("helper <- function() lookup", "helper.R")
  writeLines(
    c(
      'stopifnot(!interactive(), !length(readLines("stdin", n = 1L)))',
      # Older Rscript -e leaves one empty line on the R console.
      'console <- readLines(stdin(), n = 2L)',
      'stopifnot(!length(console) || identical(console, ""))',
      'stopifnot(!exists("private_object"), Sys.getenv("Test") == "caller")',
      'source("helper.R")',
      'lookup <- "from script"',
      'stopifnot(helper() == lookup)',
      'Sys.setenv(Test = "original")',
      '.libPaths(c("custom-library", .libPaths()))',
      'library(splines)',
      'private_object <- "original"',
      'writeLines(as.character(Sys.getpid()), "first.pid")'
    ),
    "first.R"
  )
  writeLines(
    c(
      'shared <- Sys.getenv("EXPECTED") == "original"',
      'stopifnot(!interactive(), Sys.getenv("Test") == Sys.getenv("EXPECTED"))',
      'stopifnot((basename(.libPaths()[[1]]) == "custom-library") == shared)',
      'stopifnot(!exists("private_object"), !"package:splines" %in% search())',
      'source("helper.R")',
      'lookup <- "from branch"',
      'stopifnot(helper() == lookup)'
    ),
    "branch-check.R"
  )
  writeLines(
    c(
      'source("branch-check.R")',
      'Sys.setenv(Test = "branch")',
      'private_object <- "branch"',
      'library(splines)'
    ),
    "left.R"
  )
  writeLines(
    c(
      'if (Sys.getenv("EXPECTED") == "original") {',
      '  stopifnot(private_object == "branch", Sys.getenv("Test") == "branch")',
      '  detach("package:splines", unload = TRUE)',
      '} else source("branch-check.R")'
    ),
    "next.R"
  )
  writeLines('source("branch-check.R")', "right.R")
  writeLines(
    c(
      "import os, sys",
      "assert not sys.stdin.read(1)",
      "expected = 'branch' if os.environ['EXPECTED'] == 'original' else 'caller'",
      "assert os.environ['Test'] == expected"
    ),
    "inside.py"
  )
  writeLines(
    c(
      "import os, sys",
      "assert not sys.stdin.read(1)",
      "assert os.environ['Test'] == os.environ['EXPECTED']"
    ),
    "check.py"
  )
  writeLines(
    c(
      'shared <- Sys.getenv("EXPECTED") == "original"',
      'stopifnot(!interactive(), Sys.getenv("Test") == Sys.getenv("EXPECTED"))',
      'stopifnot((basename(.libPaths()[[1]]) == "custom-library") == shared)',
      'stopifnot(("package:splines" %in% search()) == shared)',
      'stopifnot(exists("private_object") == shared)',
      'if (shared) stopifnot(private_object == "original")',
      'stopifnot((readLines("first.pid") == as.character(Sys.getpid())) == shared)'
    ),
    "check.R"
  )
  writeLines(
    c(
      "---",
      "output: md_document",
      "---",
      "```{r}",
      'source("check.R")',
      'source("helper.R")',
      'lookup <- "from report"',
      'stopifnot(helper() == lookup)',
      "```"
    ),
    "report.Rmd"
  )
  writeLines(
    c('source("check.R")', 'writeLines("done", "post-finished")'),
    "after.R"
  )
  config <- list(
    directories = list(docs = list(path = "docs")),
    build = list(
      git = FALSE,
      `r-packages` = list(snapshot = FALSE),
      steps = list(
        "first.R",
        list(parallel = list(c("left.R", "inside.py", "next.R"), "right.R")),
        "check.py",
        "report.Rmd"
      ),
      hooks = list(post = "after.R")
    )
  )
  for (shared in c(FALSE, TRUE)) {
    for (enabled in c(FALSE, TRUE)) {
      config$settings <- list(
        r = if (shared) list(session = "shared") else list(startup = "normal"),
        parallel = list(enabled = enabled, workers = 2)
      )
      yaml::write_yaml(config, "_projr.yml")
      unlink("post-finished")
      withr::with_envvar(
        c(EXPECTED = if (shared) "original" else "caller"),
        projr_build_patch("R process checks", project = project)
      )
      expect_identical(readLines("post-finished"), "done")
      expect_identical(Sys.getenv("Test"), "caller")
      expect_identical(globalenv()$private_object, "caller")
      record <- projr_buildlog()
      analysis <- record$r_analysis
      expect_identical(analysis$session, if (shared) "shared" else "isolated")
      expect_identical(analysis$startup, "normal")
      paths <- vapply(analysis$steps, `[[`, "", "path")
      expect_setequal(
        paths,
        c("first.R", "left.R", "next.R", "right.R", "report.Rmd")
      )
      expect_true(length(analysis$inventories) < length(paths))
      expect_true(length(analysis$changes) < length(paths))
      expect_true(is.list(record$session_info))
      first <- analysis$steps[[1L]]
      expect_identical(
        analysis$changes[[first$changes]]$loaded$splines,
        as.character(utils::packageVersion("splines"))
      )
      if (shared) {
        following <- analysis$steps[[match("next.R", paths)]]
        expect_true(
          "splines" %in% analysis$changes[[following$changes]]$unloaded
        )
      }
      log <- readLines(.log_file_get_most_recent(), warn = FALSE)
      expect_true(any(grepl('R step.*after.R', log)))
      json <- readLines(.buildlog_record_path(record$version), warn = FALSE)
      expect_false(any(grepl("private-sentinel", c(log, json), fixed = TRUE)))
      expect_false(grepl(project, jsonlite::toJSON(analysis), fixed = TRUE))
    }
  }
})

test_that("invalid R session and startup policies fail before any writes", {
  project <- withr::local_tempdir()
  withr::local_dir(project)
  for (setting in c("session", "startup")) {
    r <- stats::setNames(list("no"), setting)
    yaml::write_yaml(list(settings = list(r = r)), "_projr.yml")
    expect_error(
      projr_build_dev(project = project),
      paste0("settings.r.", setting)
    )
    expect_identical(list.files(all.files = TRUE, no.. = TRUE), "_projr.yml")
  }
})

test_that("R inventories retain project paths but omit external directories", {
  withr::local_dir(withr::local_tempdir())
  close <- .build_user_start(r = list(session = "isolated", startup = "normal"))
  withr::defer(close())
  local_mocked_bindings(.log_build_append = function(...) NULL)
  for (path in c(
    "../private/place.R",
    as.character(fs::path_abs("sensitive/job.R")),
    "reports/analysis.R"
  )) {
    .analysis_record(list(type = "r", path = path), list(), list())
  }
  expect_identical(
    vapply(.build_user_state$current$analysis$steps, `[[`, "", "path"),
    c("place.R", "job.R", "reports/analysis.R")
  )
})


test_that("failed R workers stop their own children before rollback", {
  skip_if(.is_test_cran())
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines(
    c(
      'held <- filelock::lock("grandchild.lock")',
      'file.create("grandchild.ready")',
      'Sys.sleep(2)',
      'writeLines("late", "managed/stable.txt")'
    ),
    "grandchild.R"
  )
  writeLines(
    c(
      'r <- file.path(R.home("bin"), "Rscript")',
      'env <- Sys.getenv(c("PATH", "R_HOME", "HOME", "R_USER", "R_LIBS", "R_LIBS_USER", "R_LIBS_SITE", "LANG"), unset = NA)',
      'child <- processx::process$new(r, c("--vanilla", "grandchild.R"), env = env[!is.na(env)], cleanup = FALSE)',
      'deadline <- Sys.time() + 5',
      'while (!file.exists("grandchild.ready") && Sys.time() < deadline) Sys.sleep(.02)',
      'stopifnot(file.exists("grandchild.ready"))',
      'stop("worker failed")'
    ),
    "fail.R"
  )
  dir.create("managed")
  for (policy in c("isolated", "shared")) {
    unlink("grandchild.ready")
    writeLines("original", "managed/stable.txt")
    writeLines(
      c(
        paste0(
          "settings: {r: {session: ",
          policy,
          "}, parallel: {enabled: true, workers: 2}}"
        ),
        "directories: {output: {path: managed}}",
        "build: {git: false, r-packages: {snapshot: false}, steps: [{parallel: [fail.R]}]}"
      ),
      "_projr.yml"
    )
    expect_error(
      projr_build_patch(
        "child cleanup test",
        project = root,
        clear_output = "never"
      ),
      "worker failed"
    )
    held <- filelock::lock("grandchild.lock", timeout = 0)
    expect_false(is.null(held))
    if (!is.null(held)) {
      filelock::unlock(held)
    }
    expect_identical(readLines("managed/stable.txt"), "original")
  }
})
