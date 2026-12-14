test_that("pipeline groups expand in place and validate siblings before hooks", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines("file.create('started')", "pre.R")
  file.create("one.R", "two.R", "report.qmd", "report.Rmd")
  writeLines("old", "stale")
  dir.create("a")
  file.copy("stale", "a/model")
  config <- yaml::yaml.load(
    "
directories:
  cache-a: {path: a}
  cache-b: {path: b}
build:
  git: false
  hooks: {pre: pre.R}
  steps: [{parallel: [{pipeline: 'model-*'}]}]
pipelines:
  model-a:
    stages:
      fit: {steps: one.R, output: cache-a}
  model-b:
    hooks: {pre: pre.R}
    stages:
      fit: {steps: two.R, output: cache-b, hooks: {pre: pre.R}}
"
  )
  yaml::write_yaml(config, "_projr.yml")
  plan <- .pipeline_plan("build")
  group <- list(
    parallel = list(list(pipeline = "model-a"), list(pipeline = "model-b"))
  )
  expect_identical(plan$steps, list(group))
  expect_identical(plan$pre, "pre.R")
  expect_identical(.pipeline_groups(plan$stages), rep("build.steps:1", 2L))
  expect_length(.pipeline_plan("dev")$pre, 0L)
  expect_null(.pipeline_plan("dev")$stages[[2L]]$pre)
  expect_identical(.pipeline_plan("dev", list(group))$stages[[2L]]$pre, "pre.R")
  expect_null(.pipeline_plan("dev", list()))
  withr::with_envvar(
    c(
      PROJR_REPRODUCE_PIPELINE = as.character(jsonlite::toJSON(
        plan$steps,
        auto_unbox = TRUE
      ))
    ),
    {
      expect_identical(.pipeline_plan("build")$steps, plan$steps)
    }
  )
  expect_error(
    .pipeline_plan(
      "dev",
      list(list(parallel = list("one.R", list(pipeline = "model-b"))))
    ),
    "pipeline entries"
  )
  expect_error(
    .pipeline_plan(
      "dev",
      list(list(parallel = list(list(pipeline = "missing"))))
    ),
    "matches no pipeline"
  )

  check <- function(other, error) {
    config$pipelines[["model-b"]] <- other
    yaml::write_yaml(config, "_projr.yml")
    expect_error(projr_build_patch(project = root), error)
    expect_false(file.exists("started"))
    expect_false(file.exists(".projr/build.lock"))
  }
  fit <- function(...) list(stages = list(fit = list(steps = "two.R", ...)))
  check(fit(raw = "cache-a"), "model-b:fit.*cache-a.*model-a:fit.*sibling")
  check(fit(raw = list(files = "a/model")), "cache-a.*sibling")
  check(fit(output = "cache-a"), "Multiple stages produce cache-a")
  check(
    list(
      steps = list(list(
        parallel = list(list(steps = "two.R", writes = "cache-a"))
      ))
    ),
    "Exclusive writes"
  )
  config$pipelines[["model-a"]] <- list(steps = "report.qmd")
  check(list(steps = "report.Rmd"), "colliding intermediate")
  writeLines("project: {type: default}", "_quarto.yml")
  check(list(steps = "two.R"), "standalone")
  unlink("_quarto.yml")
  config$pipelines[["model-a"]] <- list(steps = "report.Rmd")
  writeLines("book_filename: book", "_bookdown.yml")
  check(list(steps = "two.R"), "standalone")
})

test_that("pipeline branches share one worker limit and resume the outer session", {
  skip_if(.is_test_cran())
  root <- withr::local_tempdir()
  withr::local_dir(root)
  config <- yaml::yaml.load(
    "
settings:
  r: {session: shared}
directories:
  cache-seed: {path: seed}
  cache-a: {path: a}
  cache-b: {path: b}
build: {git: false, r-packages: {snapshot: false}}
dev:
  steps:
    - pipeline: preparation
    - parallel:
        - pipeline: primary
        - pipeline: sensitivity
        - pipeline: demographics
    - pipeline: reporting
pipelines:
  preparation:
    stages:
      start: {steps: prepare.R, output: cache-seed}
  primary:
    hooks: {pre: before.R, post-output: collected.R}
    stages:
      setup: {raw: cache-seed, steps: setup.R, hooks: {pre: stage-pre.R}}
      fit:
        steps:
          - parallel: [left.R, right.R]
          - combine.R
        hooks: {post: stage-post.R}
        output: cache-a
  sensitivity:
    stages:
      fit: {raw: cache-seed, steps: sensitivity.R, output: cache-b}
  demographics:
    steps: demo.R
  reporting:
    stages:
      finish: {raw: [cache-a, cache-b], steps: report.R}
"
  )
  writeLines("outer_pid <- Sys.getpid()", "before.R")
  writeLines(
    c(
      'stopifnot(outer_pid == Sys.getpid())',
      'dir.create("seed")',
      'Sys.setenv(PIPELINE_TRACE = "outer")'
    ),
    "prepare.R"
  )
  writeLines(
    c(
      'stopifnot(!exists("outer_pid"), dir.exists("seed"), Sys.getenv("PIPELINE_TRACE") == "outer")',
      'worker <- Sys.getpid()'
    ),
    "stage-pre.R"
  )
  writeLines(
    c(
      'stopifnot(worker == Sys.getpid())',
      'Sys.setenv(PIPELINE_TRACE = "inner")'
    ),
    "setup.R"
  )
  for (name in c("left", "right")) {
    writeLines(
      c(
        'stopifnot(!exists("worker"), Sys.getenv("PIPELINE_TRACE") == "inner")',
        'Sys.setenv(PIPELINE_TRACE = "changed")',
        'if (Sys.getenv("OVERLAP") == "yes") {',
        '  deadline <- Sys.time() + 20',
        '  while (!file.exists("b.ready") && Sys.time() < deadline) Sys.sleep(.02)',
        '  stopifnot(file.exists("b.ready"))',
        '} else stopifnot(!file.exists("b.ready"))',
        sprintf('file.create("%s.done")', name)
      ),
      paste0(name, ".R")
    )
  }
  writeLines(
    c(
      'stopifnot(worker == Sys.getpid(), Sys.getenv("PIPELINE_TRACE") == "inner")',
      'stopifnot(all(file.exists(c("left.done", "right.done"))))',
      'dir.create("a")',
      'writeLines("primary", "a/result")'
    ),
    "combine.R"
  )
  writeLines(
    'stopifnot(worker == Sys.getpid(), file.exists("a/result")); file.create("a.done")',
    "stage-post.R"
  )
  writeLines(
    c(
      'stopifnot(!exists("worker"), Sys.getenv("PIPELINE_TRACE") == "outer")',
      'stopifnot(Sys.getenv("PROJR_PARALLEL_WORKER") == "true", dir.exists("seed"))',
      'owner <- readLines(".projr/build.lock", warn = FALSE)',
      'refused <- tryCatch(projr::projr_build_dev(project = "."), projr_build_locked = identity)',
      'stopifnot(inherits(refused, "projr_build_locked"), identical(readLines(".projr/build.lock", warn = FALSE), owner))',
      'stopifnot(nzchar(projr::projr_path_get_dir("cache-b", create = FALSE)))',
      'file.create("b.ready")',
      'if (Sys.getenv("OVERLAP") == "yes") {',
      '  deadline <- Sys.time() + 20',
      '  while (!file.exists("left.done") && Sys.time() < deadline) Sys.sleep(.02)',
      '  stopifnot(file.exists("left.done"))',
      '} else stopifnot(file.exists("a.done"))',
      'dir.create("b")',
      'writeLines("sensitivity", "b/result")'
    ),
    "sensitivity.R"
  )
  writeLines(
    'if (Sys.getenv("OVERLAP") != "yes") stopifnot(file.exists("b/result")); file.create("demo.done")',
    "demo.R"
  )
  writeLines(
    c(
      'stopifnot(outer_pid == Sys.getpid(), Sys.getenv("PIPELINE_TRACE") == "outer")',
      'stopifnot(file.exists("demo.done"), file.exists("a.done"))',
      'writeLines(c(readLines("a/result"), readLines("b/result")), "report")'
    ),
    "report.R"
  )
  writeLines(
    'stopifnot(file.exists("report")); cat("collected", file="trace", append=TRUE)',
    "collected.R"
  )
  submit <- .analysis_submit
  collect <- .analysis_collect
  active <- 0L
  local_mocked_bindings(
    .analysis_submit = function(...) {
      active <<- active + 1L
      peak <<- max(peak, active)
      submit(...)
    },
    .analysis_collect = function(...) {
      active <<- active - 1L
      collect(...)
    }
  )
  for (policy in list(
    NULL,
    list(enabled = TRUE, workers = 1),
    list(enabled = TRUE, workers = 2)
  )) {
    peak <- 0L
    config$settings$parallel <- policy
    yaml::write_yaml(config, "_projr.yml")
    withr::with_envvar(
      c(OVERLAP = if (identical(policy$workers, 2)) "yes" else "no"),
      {
        expect_true(projr_build_dev(project = root))
      }
    )
    expect_identical(active, 0L)
    expect_identical(peak, as.integer(policy$workers %||% 1L))
    expect_identical(readLines("report"), c("primary", "sensitivity"))
    expect_identical(readLines("trace", warn = FALSE), "collected")
    expect_false(file.exists(".projr/build.lock"))
    unlink(
      c("seed", "a", "b", "report", "trace", "*.done", "b.ready"),
      recursive = TRUE
    )
  }
})

test_that("failed pipeline workers stop siblings before production recovery", {
  skip_if(.is_test_cran())
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines(
    c(
      "directories: {output: {path: managed}}",
      "settings: {parallel: {enabled: true, workers: 2}}",
      "build:",
      "  git: false",
      "  r-packages: {snapshot: false}",
      "  steps: [{parallel: [{pipeline: bad}, {pipeline: slow}]}, report.R]",
      "  hooks: {post-output: report.R, post: report.R}",
      "pipelines:",
      "  bad: {steps: [fail.R, report-later.R]}",
      "  slow: {stages: {hold: {steps: wait.R}}}"
    ),
    "_projr.yml"
  )
  dir.create("managed")
  writeLines("0.1.0", "VERSION")
  writeLines("original", "managed/stable")
  writeLines(
    c(
      'deadline <- Sys.time() + 20',
      'while (!file.exists("ready") && Sys.time() < deadline) Sys.sleep(.02)',
      'stopifnot(file.exists("ready"))',
      'stop("failed analysis")'
    ),
    "fail.R"
  )
  writeLines(
    c(
      'held <- filelock::lock("sibling.lock")',
      'writeLines("partial", "managed/stable")',
      'file.create("ready")',
      'Sys.sleep(40)',
      'writeLines("too late", "managed/stable")'
    ),
    "wait.R"
  )
  writeLines('file.create("unexpected")', "report.R")
  file.copy("report.R", "report-later.R")
  expect_error(
    projr_build_patch("Failure fixture", project = root),
    "fail.R.*failed analysis"
  )
  expect_false(file.exists("unexpected"))
  expect_true(file.exists("ready"))
  expect_identical(readLines("managed/stable"), "original")
  expect_identical(readLines("VERSION"), "0.1.0")
  expect_false(file.exists(".projr/build.lock"))
  expect_length(list.files(".projr/builds"), 0L)
  held <- filelock::lock("sibling.lock", timeout = 0)
  expect_false(is.null(held))
  if (!is.null(held)) filelock::unlock(held)
})

test_that("parallel pipelines collect standalone documents once at every worker count", {
  skip_if(.is_test_cran())
  skip_if_not_installed("rmarkdown")
  skip_if(!rmarkdown::pandoc_available(), "pandoc not available")
  root <- withr::local_tempdir()
  withr::local_dir(root)
  config <- yaml::yaml.load(
    "
directories: {docs: {path: reports}}
settings: {self-contained-html: false}
build:
  git: false
  steps: [{parallel: [{pipeline: a}, {pipeline: b}]}]
pipelines:
  a: {steps: a.Rmd}
  b: {stages: {report: {steps: b.Rmd}}}
"
  )
  for (name in c("a", "b")) {
    writeLines(
      c(
        "---",
        paste("title:", name),
        "output: html_document",
        "params: {tag: default}",
        "---",
        "",
        "`r params$tag`"
      ),
      paste0(name, ".Rmd")
    )
  }
  collected <- 0L
  copy <- .build_copy_docs
  local_mocked_bindings(.build_copy_docs = function(...) {
    collected <<- collected + 1L
    copy(...)
  })
  for (policy in list(
    NULL,
    list(enabled = TRUE, workers = 1),
    list(enabled = TRUE, workers = 2)
  )) {
    config$settings$parallel <- policy
    yaml::write_yaml(config, "_projr.yml")
    collected <- 0L
    expect_true(projr_build_dev(
      project = root,
      args_engine = list(params = list(tag = "pipeline-result"))
    ))
    expect_identical(collected, 1L)
    docs <- projr_path_get_dir("docs", staged = TRUE)
    for (name in c("a", "b")) {
      html <- readLines(file.path(docs, paste0(name, ".html")), warn = FALSE)
      expect_true(any(grepl("pipeline-result", html, fixed = TRUE)))
      expect_true(any(grepl(paste0(name, "_files/"), html, fixed = TRUE)))
      expect_true(dir.exists(file.path(docs, paste0(name, "_files"))))
    }
    unlink(docs, recursive = TRUE)
  }
})

test_that("isolated pipeline stages can reuse completed outputs and supply a later stage", {
  skip_if(.is_test_cran())
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines('{"R":{"Version":"4.1.0"},"Packages":{}}', "renv.lock")
  writeLines(
    c(
      "directories: {cache-model: {path: model}}",
      "settings: {parallel: {enabled: true, workers: 2}}",
      "build:",
      "  git: false",
      "  r-packages: {snapshot: false}",
      "  steps: [{parallel: [{pipeline: fit}, {pipeline: diagnostics}]}]",
      "pipelines:",
      "  fit:",
      "    stages:",
      "      produce: {steps: model.R, output: cache-model, reuse: true}",
      "      consume: {steps: use.R, raw: cache-model}",
      "  diagnostics: {steps: diagnostics.R}"
    ),
    "_projr.yml"
  )
  writeLines(
    c(
      'dir.create("model", showWarnings = FALSE)',
      'writeLines("ready", "model/result")',
      'file.create("ran")',
      'Sys.setenv(PROJR_TEST_PRIVATE = "private")'
    ),
    "model.R"
  )
  writeLines(
    c(
      'stopifnot(Sys.getenv("PROJR_TEST_PRIVATE") == "", readLines("model/result") == "ready")',
      'file.create("consumed")'
    ),
    "use.R"
  )
  writeLines('file.create("checked")', "diagnostics.R")
  for (pass in 1:3) {
    unlink(c("ran", "consumed", "checked"))
    expect_true(projr_build_dev(project = root, force_stages = pass == 3L))
    expect_identical(file.exists("ran"), pass != 2L)
    expect_true(all(file.exists(c("consumed", "checked"))))
  }
})

test_that("a shared pipeline stays alive for its final nested group", {
  skip_if(.is_test_cran())
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines(
    c(
      "settings: {r: {session: shared}, parallel: {enabled: true, workers: 2}}",
      "build: {git: false, steps: [{parallel: [{pipeline: analysis}]}]}",
      "pipelines:",
      "  analysis: {steps: [prepare.R, {parallel: [a.R, b.R]}]}"
    ),
    "_projr.yml"
  )
  writeLines('Sys.setenv(TERMINAL_TEST = "from prepare")', "prepare.R")
  for (name in c("a", "b")) {
    writeLines(
      c(
        'stopifnot(Sys.getenv("TERMINAL_TEST") == "from prepare")',
        'Sys.sleep(.25)',
        sprintf('file.create("%s.done")', name)
      ),
      paste0(name, ".R")
    )
  }
  expect_true(projr_build_dev(project = root))
  expect_true(all(file.exists(c("a.done", "b.done"))))
})

test_that("exclusive pipeline writes cannot overlap a sibling file group", {
  withr::local_dir(withr::local_tempdir())
  writeLines("file.create('hooked')", "hook.R")
  file.create("a.R", "b.R")
  for (workers in 1:2) {
    for (file in c(
      "results/table.csv",
      "results/*.csv",
      "res*/*.csv",
      "**/table.csv",
      "**.csv"
    )) {
      writeLines(
        c(
          "directories: {output: {path: results}}",
          sprintf("files: {output-table: ['%s']}", file),
          sprintf(
            "settings: {parallel: {enabled: true, workers: %s}}",
            workers
          ),
          "dev:",
          "  hooks: {pre: hook.R}",
          "  steps: [{parallel: [{pipeline: one}, {pipeline: two}]}]",
          "pipelines:",
          "  one: {steps: [{parallel: [{steps: a.R, writes: output}]}]}",
          "  two: {stages: {fit: {steps: b.R, output: {files: output-table}}}}"
        ),
        "_projr.yml"
      )
      expect_error(
        projr_build_dev(project = getwd()),
        "Exclusive writes.*two:fit"
      )
      expect_false(file.exists("hooked"))
    }
  }
})

test_that("stage outputs cannot create the first match for a sibling file group", {
  withr::local_dir(withr::local_tempdir())
  writeLines("file.create('hooked')", "hook.R")
  for (name in c("a", "b")) {
    writeLines(
      c(
        "dir.create('results', showWarnings = FALSE)",
        sprintf("writeLines('%s', 'results/table.csv')", name)
      ),
      paste0(name, ".R")
    )
  }
  config <- yaml::yaml.load(
    "
files: {output-table: ['results/*.csv']}
dev:
  hooks: {pre: hook.R}
  steps: [{parallel: [{pipeline: one}, {pipeline: two}]}]
pipelines:
  one: {stages: {make: {steps: a.R, output: output}}}
  two: {stages: {fit: {steps: b.R, output: {files: output-table}}}}
"
  )
  for (literal in c(FALSE, TRUE)) {
    if (literal) {
      config$directories <- NULL
      config$files[["output-a"]] <- "results/table.csv"
      config$pipelines$one$stages$make$output <- list(files = "output-a")
    } else {
      config$directories <- list(output = list(path = "results"))
    }
    for (workers in 1:2) {
      config$settings$parallel <- list(enabled = TRUE, workers = workers)
      config$dev$steps[[1]]$parallel <- rev(config$dev$steps[[1]]$parallel)
      yaml::write_yaml(config, "_projr.yml")
      expect_error(projr_build_dev(project = getwd()), "one:make.*two:fit")
      expect_false(file.exists("hooked"))
      expect_false(file.exists("results/table.csv"))
    }
  }
  for (other in c("results/table.txt", "results/.hidden.csv")) {
    config$files[["output-a"]] <- other
    yaml::write_yaml(config, "_projr.yml")
    expect_length(.stage_plan(.pipeline_plan("dev")), 2L)
  }
})

test_that("exclusive writes respect the depth of a file group wildcard", {
  withr::local_dir(withr::local_tempdir())
  writeLines("directories: {output: {path: results}}", "_projr.yml")
  results <- file.path(.test_path_real(getwd()), "results")
  nested <- file.path(results, "deep")
  expect_length(.pipeline_write_matches(results, "*.csv"), 0L)
  expect_length(.pipeline_write_matches(nested, "res*/*.csv"), 0L)
  expect_identical(.pipeline_write_matches(nested, "res*/**/table.csv"), nested)
  expect_identical(
    .pipeline_write_matches(results, "res*/deep/data.csv"),
    results
  )
})
