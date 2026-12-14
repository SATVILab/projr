test_that("groups preserve selection order, exclusions and sequential barriers", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  file.create("init.R", "a.R", "a.py", "tail.R", "report.qmd")
  config <- list(
    directories = list(cache = list(path = "cache")),
    pipelines = list(
      fit = list(
        steps = list(
          list(parallel = c("a.R", "a.py", "tail.R")),
          list(exclude = "tail.R")
        )
      )
    ),
    build = list(steps = list("init.R", list(pipeline = "fit")))
  )
  yaml::write_yaml(config, "_projr.yml")
  engines <- .engines_get(.scripts_get(NULL, "patch", NULL))
  expect_identical(names(engines), c("r", "r", "python"))
  groups <- lapply(engines, attr, "parallel_group")
  expect_null(groups[[1L]])
  expect_identical(groups[[2L]], groups[[3L]])
  expect_type(groups[[2L]], "character")
  expect_false(identical(
    attr(engines[[2L]], "parallel_branch"),
    attr(engines[[3L]], "parallel_branch")
  ))
  expect_identical(.parallel_settings(), 1L)
  file.create("draft.typ")
  config$pipelines$fit$steps <- list(list(
    parallel = c("draft.typ", "init.R")
  ))
  yaml::write_yaml(config, "_projr.yml")
  expect_error(
    .engines_get(.scripts_get(NULL, "patch", NULL)),
    "standalone R Markdown or Quarto documents"
  )
  config$pipelines$fit$steps <- list(list(parallel = c("a.R", "./a.R")))
  yaml::write_yaml(config, "_projr.yml")
  expect_error(
    .engines_get(.scripts_get(NULL, "patch", NULL)),
    "repeats script"
  )
  expect_error(
    .yml_scripts_normalize(list(list(parallel = list())), "steps"),
    "parallel"
  )
  expect_error(
    .yml_scripts_normalize(
      list(list(parallel = list("a.R", character()))),
      "steps"
    ),
    "branch"
  )
  expect_error(
    .yml_scripts_normalize(
      list(list(parallel = list(list(c("a.R", "a.py"))))),
      "steps"
    ),
    "branch"
  )
  config$directories[["output-a"]] <- list(path = "_out")
  config$directories[["cache-b"]] <- list(path = "_out/nested")
  config$pipelines$fit$steps <- list(list(
    parallel = list(
      list(steps = "a.R", writes = "output-a"),
      list(steps = "a.py", writes = "cache-b")
    )
  ))
  yaml::write_yaml(config, "_projr.yml")
  expect_error(.scripts_get(NULL, "patch", NULL), "Overlapping exclusive")
  config$directories[["cache-b"]]$path <- "_elsewhere"
  yaml::write_yaml(config, "_projr.yml")
  expect_length(.engines_get(.scripts_get(NULL, "patch", NULL)), 3)
  file.create("_quarto.yml", "intro.qmd")
  config$pipelines$fit$steps <- list(
    "intro.qmd",
    list(parallel = c("a.R", "a.py")),
    "report.qmd"
  )
  yaml::write_yaml(config, "_projr.yml")
  expect_error(
    .engines_get(.scripts_get(NULL, "patch", NULL)),
    "split across a parallel group"
  )
  config$settings <- list(parallel = list(enabled = TRUE, workers = 0))
  yaml::write_yaml(config, "_projr.yml")
  expect_error(.parallel_settings(), "workers")
  config$settings$parallel <- list(enabled = TRUE, backend = "fork")
  yaml::write_yaml(config, "_projr.yml")
  expect_error(.parallel_settings(), "backend")
})

test_that("explicit groups run serially or with bounded R and Python children", {
  skip_if(!nzchar(.python_find(c("python3", "python"))))
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  withr::local_dir(project)
  config <- .yml_get("default")
  config$settings$r$session <- "shared"
  config$build$steps <- list(
    "prepare.R",
    list(
      parallel = list(
        c("first.R", "primary-summary.R"),
        c("second.py", "secondary-summary.R"),
        "third.R"
      )
    ),
    "finish.R"
  )
  writeLines(
    c(
      'writeLines("ready", "ready.txt")',
      'writeLines(as.character(Sys.getpid()), "prepare.pid")',
      'Sys.setenv(WORKER_TEST_ENV = "present")'
    ),
    "prepare.R"
  )
  writeLines(
    c(
      'stopifnot(file.exists("ready.txt"), Sys.getenv("WORKER_TEST_ENV") == "present")',
      'writeLines(as.character(Sys.getpid()), "first.pid")',
      'if (Sys.getenv("OVERLAP") == "yes") {',
      '  deadline <- Sys.time() + 12',
      '  while (!file.exists("second.pid") && Sys.time() < deadline) Sys.sleep(0.02)',
      '  stopifnot(file.exists("second.pid"))',
      '} else stopifnot(!file.exists("second.pid"))',
      'writeLines(.libPaths(), "libraries.txt")',
      'writeLines("ok", "first.done")'
    ),
    "first.R"
  )
  writeLines(
    c(
      "import os, time",
      "from pathlib import Path",
      "assert Path('ready.txt').exists() and os.environ['WORKER_TEST_ENV'] == 'present'",
      "Path('second.pid').write_text(str(os.getpid()))",
      "if os.getenv('OVERLAP') == 'yes':",
      "    deadline = time.monotonic() + 12",
      "    while not Path('primary-summary.done').exists() and time.monotonic() < deadline: time.sleep(.02)",
      "assert Path('primary-summary.done').exists()",
      "Path('second.done').write_text('ok')"
    ),
    "second.py"
  )
  writeLines(
    c(
      'stopifnot(file.exists("first.done"))',
      'writeLines("primary", "primary-summary.done")'
    ),
    "primary-summary.R"
  )
  writeLines(
    c(
      'stopifnot(file.exists("second.done"))',
      'writeLines("secondary", "secondary-summary.done")'
    ),
    "secondary-summary.R"
  )
  writeLines(
    c(
      'stopifnot(file.exists("primary-summary.done") || file.exists("secondary-summary.done"))',
      'writeLines("ok", "third.done")'
    ),
    "third.R"
  )
  writeLines(
    c(
      'stopifnot(all(file.exists(c("primary-summary.done", "secondary-summary.done", "third.done"))))',
      'writeLines(c(readLines("primary-summary.done"),readLines("secondary-summary.done")), "finished")'
    ),
    "finish.R"
  )
  withr::local_envvar(c(WORKER_TEST_ENV = "caller"))
  expected <- NULL
  for (policy in list(
    NULL,
    list(enabled = TRUE, workers = 1),
    list(enabled = TRUE, workers = 2)
  )) {
    config$settings$parallel <- policy
    .yml_set(config)
    overlap <- identical(policy$workers, 2)
    withr::with_envvar(c(OVERLAP = if (overlap) "yes" else "no"), {
      projr_build_dev(project = project)
    })
    hash <- unname(tools::md5sum("finished"))
    expected <- expected %||% hash
    expect_identical(hash, expected)
    expect_false(as.integer(readLines("prepare.pid")) == Sys.getpid())
    expect_identical(
      readLines("first.pid") == readLines("prepare.pid"),
      FALSE
    )
    expect_identical(Sys.getenv("WORKER_TEST_ENV"), "caller")
    expect_identical(readLines("libraries.txt"), .libPaths())
    unlink(c(
      "ready.txt",
      "finished",
      "libraries.txt",
      Sys.glob("*.pid"),
      Sys.glob("*.done")
    ))
  }
  withr::with_envvar(c(OVERLAP = "yes"), .reproduce_render("v0.1.0"))
  expect_identical(unname(tools::md5sum("finished")), expected)
})

test_that("failed workers stop the group and terminate siblings before returning", {
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  withr::local_dir(project)
  config <- .yml_get("default")
  config$directories$output$path <- "managed"
  fs::dir_create("managed")
  config$dev$steps <- list(
    list(parallel = list(c("fail.R", "later.R"), "waiting.R")),
    "after.R"
  )
  writeLines(
    c(
      'if (Sys.getenv("OVERLAP") == "yes") {',
      '  deadline <- Sys.time() + 12',
      '  while (!file.exists("grandchild.ready") && Sys.time() < deadline) Sys.sleep(0.02)',
      '  stopifnot(file.exists("grandchild.ready"))',
      '}',
      'stop("worker diagnostic")'
    ),
    "fail.R"
  )
  writeLines(
    c(
      'held <- filelock::lock("worker.lock")',
      'writeLines("partial", "managed/stable.txt")',
      'r <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")',
      'env <- Sys.getenv(c("PATH", "R_HOME", "HOME", "R_USER", "R_LIBS", "R_LIBS_USER",',
      '                    "R_LIBS_SITE", "SystemRoot", "WINDIR", "TEMP", "TMP", "LANG"), unset = NA)',
      'env <- env[!is.na(env)]',
      'child <- processx::process$new(r, c("--vanilla", "grandchild.R"), env = env, cleanup = FALSE)',
      'Sys.sleep(30)'
    ),
    "waiting.R"
  )
  writeLines(
    c(
      'held <- filelock::lock("grandchild.lock")',
      'file.create("grandchild.ready")',
      'Sys.sleep(30)',
      'writeLines("late", "managed/stable.txt")'
    ),
    "grandchild.R"
  )
  writeLines('file.create("unexpected")', "later.R")
  writeLines('file.create("unexpected")', "after.R")
  for (policy in list(
    NULL,
    list(enabled = TRUE, workers = 1),
    list(enabled = TRUE, workers = 2)
  )) {
    config$settings$parallel <- policy
    .yml_set(config)
    overlap <- identical(policy$workers, 2)
    withr::with_envvar(c(OVERLAP = if (overlap) "yes" else "no"), {
      expect_error(
        projr_build_dev(project = project),
        "fail.R.*failed(.|\n)*worker diagnostic"
      )
    })
    expect_identical(file.exists("grandchild.ready"), overlap)
    expect_false(file.exists("unexpected"))
    if (overlap) {
      for (path in c("worker.lock", "grandchild.lock")) {
        held <- filelock::lock(path, timeout = 0)
        expect_false(is.null(held))
        if (!is.null(held)) filelock::unlock(held)
      }
    }
  }
  config$build$steps <- config$dev$steps
  .yml_set(config)
  unlink("grandchild.ready")
  writeLines("original", "managed/stable.txt")
  withr::with_envvar(c(OVERLAP = "yes"), {
    expect_error(
      projr_build_patch(
        "Parallel fixture",
        clear_output = "never",
        project = project
      ),
      "fail.R.*failed(.|\n)*worker diagnostic"
    )
  })
  expect_true(file.exists("grandchild.ready"))
  expect_identical(readLines("managed/stable.txt"), "original")
  expect_false(file.exists("unexpected"))
})
