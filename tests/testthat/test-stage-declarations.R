.stage_fixture <- function(env = parent.frame()) {
  project <- withr::local_tempdir(.local_envir = env)
  withr::local_dir(project, .local_envir = env)
  writeLines("0.1.0-1", "VERSION")
  writeLines("file.create('ran')", "prepare.R")
  writeLines("cat('fit\\n', file = 'runs', append = TRUE)", "fit.R")
  dir.create("raw")
  writeLines("seed", "raw/input.csv")
  writeLines("parameter", "params.txt")
  writeLines("other", "raw-settings")
  list(
    directories = list(
      `raw-data` = list(path = "raw"),
      `cache-fit` = list(path = "fit"),
      docs = list(path = "reports")
    ),
    files = list(`raw-settings` = "params.txt", `output-fit` = "summary.csv"),
    build = list(
      git = FALSE,
      `r-packages` = list(snapshot = FALSE),
      steps = list(list(pipeline = "study"))
    )
  )
}

test_that("stage order is checked even when earlier results already exist", {
  config <- .stage_fixture()
  config$build$hooks <- list(pre = "prepare.R")
  dir.create("fit")
  writeLines("old result", "fit/model")
  writeLines("old result", "summary.csv")
  for (selection in list("cache-fit", list(files = "output-fit"))) {
    config$pipelines <- list(
      study = list(
        stages = list(
          report = list(steps = "fit.R", raw = selection),
          fit = list(steps = "fit.R", output = selection, reuse = TRUE)
        )
      )
    )
    yaml::write_yaml(config, "_projr.yml")
    expect_error(
      projr_build_patch(project = getwd()),
      "study:report needs .* from study:fit"
    )
    expect_false(file.exists("ran"))
    expect_identical(readLines("VERSION"), "0.1.0-1")
  }
  config$pipelines$study$stages <- list(
    bad = list(
      steps = "fit.R",
      output = list(files = "unknown.csv")
    )
  )
  yaml::write_yaml(config, "_projr.yml")
  expect_error(projr_build_dev(project = getwd()), "unknown output file group")
})

test_that("file groups, explicit literals and producer files resolve at consumption", {
  config <- .stage_fixture()
  config$pipelines <- list(
    study = list(
      stages = list(
        fit = list(
          steps = "fit.R",
          raw = list(directories = "raw-data", files = "raw-settings"),
          output = list(directories = "cache-fit", files = "output-fit"),
          reuse = TRUE
        ),
        report = list(
          steps = "report.R",
          raw = list(files = c("output-fit", "./raw-settings", "fit/model"))
        )
      )
    )
  )
  cat(
    "dir.create('fit', showWarnings = FALSE)\nwriteLines('model', 'fit/model')\nwriteLines(readLines('params.txt'), 'summary.csv')\n",
    file = "fit.R",
    append = TRUE
  )
  writeLines("writeLines(readLines('summary.csv'), 'observed')", "report.R")
  yaml::write_yaml(config, "_projr.yml")
  local_mocked_bindings(.stage_software = function(...) list(pinned = TRUE))
  for (i in 1:2) {
    expect_true(projr_build_dev(project = getwd()))
  }
  expect_identical(readLines("runs"), "fit")
  expect_identical(readLines("observed"), "parameter")
  sources <- basename(.reproduce_sources())
  expect_true("raw-settings" %in% sources)
  expect_false("model" %in% sources)
  writeLines("changed", "params.txt")
  expect_true(projr_build_dev(project = getwd()))
  expect_identical(readLines("observed"), "changed")
  unlink("summary.csv")
  expect_true(projr_build_dev(project = getwd()))
  expect_length(readLines("runs"), 3L)
  expect_true(projr_build_dev(project = getwd(), force_stages = "study:fit"))
  expect_length(readLines("runs"), 4L)
})

test_that("only a real earlier step, pre-hook or matching fetch defers missing input checks", {
  config <- .stage_fixture()
  config$files <- NULL
  config$pipelines <- list(
    study = list(
      stages = list(
        empty = list(steps = list()),
        fit = list(steps = "fit.R", raw = list(files = "params.yml"))
      )
    )
  )
  yaml::write_yaml(config, "_projr.yml")
  source <- list(list(cue = "always", content = "raw-data", mode = "copy"))
  expect_error(
    .stage_plan(.pipeline_plan("build"), sources = source),
    "missing declared file"
  )
  config$pipelines$study$stages$fit$raw$files <- "raw/new.csv"
  yaml::write_yaml(config, "_projr.yml")
  expect_length(.stage_plan(.pipeline_plan("build"), sources = source), 2)
  config$pipelines$study$stages$fit$raw$files <- "raw/*.csv"
  unlink("raw/input.csv")
  source[[1]]$select <- list(`raw-data` = list(files = "new.csv"))
  yaml::write_yaml(config, "_projr.yml")
  expect_length(.stage_plan(.pipeline_plan("build"), sources = source), 2)
  config$pipelines$study$stages$fit$raw$files <- "params.yml"
  config$dev <- list(hooks = list(pre = "prepare.R"))
  writeLines("writeLines('yes', 'params.yml')", "prepare.R")
  yaml::write_yaml(config, "_projr.yml")
  expect_true(projr_build_dev(project = getwd()))
  expect_identical(readLines("runs"), "fit")
  unlink("params.yml")
  writeLines("file.create('ran')", "prepare.R")
  expect_error(
    projr_build_dev(project = getwd()),
    "study:fit.*missing declared file"
  )
  expect_identical(readLines("runs"), "fit")
})

test_that("post clearing keeps a downstream report when the model is reused or forced", {
  skip_if(.is_test_cran())
  withr::local_envvar(PROJR_CLEAR_OUTPUT = NA)
  config <- .stage_fixture()
  config$files <- NULL
  config$pipelines <- list(
    study = list(
      stages = list(
        fit = list(steps = "fit.R", output = "cache-fit"),
        report = list(steps = "report.R", raw = "cache-fit", output = "docs")
      )
    )
  )
  config$remotes <- list(local = list(store = list(path = "archive")))
  config$build$dest <- list(store = list(content = "docs"))
  config$build[["clear-output"]] <- "post"
  writeLines('{"R":{"Version":"4.1.0"},"Packages":{}}', "renv.lock")
  cat(
    "dir.create('fit', showWarnings = FALSE)\nwriteLines('correct', 'fit/model')\n",
    file = "fit.R",
    append = TRUE
  )
  writeLines(
    c(
      "cat('report\\n', file = 'report-runs', append = TRUE)",
      "dir.create('reports', showWarnings = FALSE)",
      "writeLines(paste(readLines('fit/model'), 'report'), 'reports/report.txt')"
    ),
    "report.R"
  )
  for (i in seq_len(5)) {
    if (i == 3L) {
      config$pipelines$study$stages$fit$reuse <- TRUE
      config$pipelines$study$stages$report$reuse <- TRUE
    }
    yaml::write_yaml(config, "_projr.yml")
    expect_true(projr_build_patch(project = getwd(), force_stages = i == 5L))
    expect_length(readLines("runs"), c(1, 2, 3, 3, 4)[i])
    expect_length(readLines("report-runs"), i)
    expect_identical(readLines("reports/report.txt"), "correct report")
    archived <- projr_get_local(
      remote = "store",
      label = "docs",
      version = projr_version_get(),
      out = tempfile()
    )
    expect_identical(
      unname(tools::md5sum(file.path(archived[["docs"]], "report.txt"))),
      unname(tools::md5sum("reports/report.txt"))
    )
  }
})

test_that("cache file dependencies respect producer order with or without old files", {
  config <- .stage_fixture()
  config$build$hooks <- list(pre = "prepare.R")
  config$pipelines <- list(
    study = list(
      stages = list(
        report = list(steps = "fit.R", raw = list(files = "fit/model")),
        model = list(steps = "fit.R", output = "cache-fit")
      )
    )
  )
  yaml::write_yaml(config, "_projr.yml")
  for (old in c(FALSE, TRUE)) {
    if (old) {
      dir.create("fit")
      writeLines("old result", "fit/model")
    }
    expect_error(
      projr_build_patch(project = getwd()),
      "study:report needs cache-fit from study:model"
    )
    expect_false(file.exists("ran"))
  }
})

test_that("producer checks compare actual group members and keep directory labels separate", {
  config <- .stage_fixture()
  config$files <- list(
    `output-first` = "summary.csv",
    `output-second` = "summary.csv"
  )
  config$pipelines <- list(
    study = list(
      stages = list(
        one = list(steps = "fit.R", output = list(files = "output-first")),
        two = list(steps = "fit.R", output = list(files = "output-second"))
      )
    )
  )
  yaml::write_yaml(config, "_projr.yml")
  expect_error(
    .stage_plan(.pipeline_plan("build")),
    "Overlapping stage output.*summary.csv"
  )
  config$directories$output <- list(path = "out")
  config$files <- list(output = "summary.csv")
  config$pipelines$study$stages <- list(
    fit = list(
      steps = "fit.R",
      output = list(directories = "output", files = "output")
    )
  )
  yaml::write_yaml(config, "_projr.yml")
  expect_length(.stage_plan(.pipeline_plan("build")), 1)
})

test_that("changing a file alias invalidates an opted-in result", {
  config <- .stage_fixture()
  writeLines("B", "second.txt")
  settings <- function(names) {
    config$files <- list(
      raw = list(
        paths = stats::setNames(list("params.txt", "second.txt"), names)
      ),
      output = "result.csv"
    )
    config$pipelines <- list(
      study = list(
        stages = list(
          fit = list(
            steps = "fit.R",
            raw = list(files = "raw"),
            output = list(files = "output"),
            reuse = TRUE
          )
        )
      )
    )
    yaml::write_yaml(config, "_projr.yml")
  }
  writeLines(
    "writeLines(readLines(projr::projr_path_get_files('files-raw')[['chosen']]), 'result.csv')",
    "fit.R"
  )
  local_mocked_bindings(.stage_software = function(...) list(pinned = TRUE))
  settings(c("chosen", "other"))
  expect_true(projr_build_dev(project = getwd()))
  expect_identical(readLines("result.csv"), "parameter")
  settings(c("other", "chosen"))
  expect_true(projr_build_dev(project = getwd()))
  expect_identical(readLines("result.csv"), "B")
})

test_that("reusable stages see wildcard members added by an earlier step", {
  config <- .stage_fixture()
  config$files <- list(`raw-options` = "options/*.txt")
  dir.create("options")
  writeLines("first", "options/first.txt")
  writeLines(
    "if (file.exists('extend')) writeLines('more', 'options/second.txt')",
    "prepare.R"
  )
  cat(
    "dir.create('fit', showWarnings = FALSE)\nwriteLines('fit', 'fit/model')\n",
    file = "fit.R",
    append = TRUE
  )
  config$build$steps <- list("prepare.R", list(pipeline = "study"))
  config$pipelines <- list(
    study = list(
      stages = list(
        fit = list(
          steps = "fit.R",
          raw = list(files = "raw-options"),
          output = "cache-fit",
          reuse = TRUE
        )
      )
    )
  )
  yaml::write_yaml(config, "_projr.yml")
  local_mocked_bindings(.stage_software = function(...) list(pinned = TRUE))
  for (i in 1:2) {
    expect_true(projr_build_dev(project = getwd()))
  }
  expect_identical(readLines("runs"), "fit")
  file.create("extend")
  expect_true(projr_build_dev(project = getwd()))
  expect_identical(readLines("runs"), c("fit", "fit"))
})

test_that("a literal stage input can arrive through a wildcard source group", {
  withr::local_dir(withr::local_tempdir())
  dir.create("producer/data", recursive = TRUE)
  writeLines("files: {output: data/survey.csv}", "producer/_projr.yml")
  writeLines("survey", "producer/data/survey.csv")
  dir.create("consumer")
  withr::local_dir("consumer")
  writeLines(
    "writeLines(readLines('data/survey.csv'), 'observed.txt')",
    "fit.R"
  )
  writeLines(
    c(
      "files: {raw: 'data/*.csv'}",
      "remotes: {project: {survey: {path: ../producer, stage: dev}}}",
      "build: {git: false, source: {survey: {content: {files-raw: files-output}}}, steps: [{pipeline: study}]}",
      "pipelines: {study: {stages: {fit: {steps: fit.R, raw: {files: data/survey.csv}}}}}"
    ),
    "_projr.yml"
  )
  expect_true(projr_build_dev(project = getwd()))
  expect_identical(readLines("observed.txt"), "survey")
})

test_that("new wildcard matches cannot be overwritten by a second producer", {
  withr::local_dir(withr::local_tempdir())
  config <- c(
    "files: {output-first: 'stats-*.csv', output-second: 'stats-*.csv'}",
    "build: {git: false, steps: [{pipeline: study}]}",
    "pipelines: {study: {stages:",
    "  {first: {steps: fit.R, output: {files: output-first}},",
    "   second: {steps: fit2.R, output: {files: output-second}}}}}"
  )
  writeLines(config, "_projr.yml")
  writeLines("writeLines('first', 'stats-a.csv')", "fit.R")
  writeLines("writeLines('second', 'stats-a.csv')", "fit2.R")
  expect_error(projr_build_dev(project = getwd()), "Overlapping stage output")
  expect_false(file.exists("stats-a.csv"))
  writeLines(
    sub("output-second: 'stats-", "output-second: 'stat", config, fixed = TRUE),
    "_projr.yml"
  )
  expect_error(projr_build_dev(project = getwd()), "Overlapping stage output")
  expect_identical(readLines("stats-a.csv"), "first")
})

test_that("wildcard stage files cannot take a directory producer's output", {
  config <- .stage_fixture()
  config$directories[["output-stats"]] <- list(path = "stats")
  config$files <- list(output = "stats/*.csv")
  config$pipelines <- list(
    study = list(
      stages = list(
        one = list(steps = "fit.R", output = list(files = "output")),
        two = list(steps = "prepare.R", output = "output-stats")
      )
    )
  )
  writeLines(
    c(
      "dir.create('stats', showWarnings = FALSE)",
      "writeLines('first', 'stats/a.csv')"
    ),
    "fit.R"
  )
  yaml::write_yaml(config, "_projr.yml")
  expect_error(projr_build_dev(project = getwd()), "Overlapping stage output")
  expect_identical(readLines("stats/a.csv"), "first")
  expect_false(file.exists("ran"))
})
