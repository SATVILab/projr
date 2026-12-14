.test_stage_config <- function(
  pipelines,
  selected = names(pipelines),
  env = parent.frame()
) {
  root <- withr::local_tempdir(.local_envir = env)
  withr::local_dir(root, .local_envir = env)
  writeLines("0.0.1-1", "VERSION")
  directories <- list(
    "raw-data" = list(path = "raw"),
    "cache-a" = list(path = "a"),
    "cache-b" = list(path = "b"),
    "cache-c" = list(path = "c"),
    docs = list(path = "docs")
  )
  config <- list(
    directories = directories,
    pipelines = pipelines,
    build = list(steps = lapply(selected, function(p) list(pipeline = p)))
  )
  yaml::write_yaml(config, "_projr.yml")
  config
}

test_that("the stage planner preserves a declared fork and join and keeps plain pipelines in place", {
  stages <- list(
    prepare = list(
      steps = "prepare.R",
      raw = "raw-data",
      output = "cache-a"
    ),
    second = list(
      steps = "second.py",
      raw = "cache-a",
      output = "cache-c"
    ),
    first = list(
      steps = list("*.R", list(exclude = "prepare.R")),
      raw = list(directories = "cache-a", files = "parameters.*"),
      output = "cache-b",
      hooks = list(both = "check.py")
    ),
    join = list(
      steps = "report.qmd",
      raw = c("cache-c", "cache-b"),
      output = "docs"
    )
  )
  config <- .test_stage_config(list(
    before = list(steps = "old.py"),
    analysis = list(stages = stages),
    after = list(steps = "last.py")
  ))
  config$build$steps <- c(config$build$steps, list("inline.py"))
  yaml::write_yaml(config, "_projr.yml")
  file.create(
    "report.qmd",
    "prepare.R",
    "first.R",
    "second.py",
    "check.py",
    "old.py",
    "last.py",
    "inline.py",
    "parameters.yml"
  )
  nodes <- .stage_plan(.pipeline_plan("build"))
  expect_identical(
    vapply(nodes, `[[`, character(1), "id"),
    c(
      "before",
      "analysis:prepare",
      "analysis:second",
      "analysis:first",
      "analysis:join",
      "after",
      ":inline"
    )
  )
  expect_identical(
    vapply(nodes, `[[`, logical(1), "barrier"),
    c(TRUE, FALSE, FALSE, FALSE, FALSE, TRUE, TRUE)
  )
  first <- nodes[[4L]]
  expect_identical(basename(first$scripts), "first.R")
  expect_identical(basename(first$pre), "check.py")
  expect_identical(first$post, first$pre)
  expect_identical(basename(first$files), "parameters.yml")
  expect_false("check.py" %in% basename(.scripts_get_inc_all_code()))
  expect_false(dir.exists(".projr"))
})

test_that("invalid stage graphs fail read-only preflight", {
  stage <- function(inputs, output, files = NULL) {
    list(
      steps = "run.R",
      raw = list(directories = inputs, files = files),
      output = output
    )
  }
  config <- .test_stage_config(list(
    p = list(stages = list(x = stage("raw-data", "cache-a")))
  ))
  file.create("run.R")
  check <- function(stages) {
    config$pipelines$p$stages <- stages
    yaml::write_yaml(config, "_projr.yml")
    .stage_plan(.pipeline_plan("build"))
  }
  expect_error(
    check(list(x = stage("unknown", "cache-a"))),
    "Unknown stage directory labels: unknown"
  )
  expect_error(
    check(list(
      x = stage("cache-b", "cache-a"),
      y = stage("cache-a", "cache-b")
    )),
    "p:x needs cache-b from p:y.*cycle"
  )
  expect_error(
    check(list(
      x = stage("raw-data", "cache-a"),
      y = stage("raw-data", "cache-a")
    )),
    "Multiple stages produce cache-a"
  )
  expect_error(
    check(list(x = stage("raw-data", "cache-a", "absent.*"))),
    "missing declared file"
  )
  config$directories[["cache-b"]]$path <- "a/nested"
  expect_error(
    check(list(
      x = stage("raw-data", "cache-a"),
      y = stage("raw-data", "cache-b")
    )),
    "Overlapping stage directory paths"
  )
  config$pipelines$p$steps <- "run.R"
  expect_error(
    check(list(x = stage("raw-data", "cache-a"))),
    "either steps or stages"
  )
  expect_false(dir.exists(".projr"))
})

test_that("stages retain whole project renders and ordered barriers", {
  stage <- function(script, inputs, output) {
    list(
      stages = list(
        s = list(steps = script, raw = inputs, output = output)
      )
    )
  }
  config <- .test_stage_config(list(
    earlier = stage("first.qmd", "raw-data", "cache-a"),
    later = stage("second.qmd", "cache-a", "docs")
  ))
  file.create("first.qmd", "second.qmd", "barrier.R")
  writeLines("project: {type: default}", "_quarto.yml")
  expect_error(
    .stage_plan(.pipeline_plan("build")),
    "cannot be split.*earlier:s, later:s"
  )
  config$pipelines$middle <- list(steps = "barrier.R")
  config$build$steps <- list(
    list(pipeline = "later"),
    list(pipeline = "middle"),
    list(pipeline = "earlier")
  )
  yaml::write_yaml(config, "_projr.yml")
  expect_error(
    .stage_plan(.pipeline_plan("build")),
    "later:s needs cache-a from earlier:s"
  )
  config$pipelines$consumer <- stage("barrier.R", "docs", "cache-b")
  config$build$steps <- list(
    list(pipeline = "later"),
    list(pipeline = "consumer")
  )
  yaml::write_yaml(config, "_projr.yml")
  expect_error(
    .stage_plan(.pipeline_plan("build")),
    "later:s produces rendered docs"
  )
  config$pipelines$later$stages$s$steps <- c("first.qmd", "second.qmd")
  config$build$steps <- list(list(pipeline = "later"))
  yaml::write_yaml(config, "_projr.yml")
  node <- .stage_plan(.pipeline_plan("build"))[[1L]]
  expect_identical(
    node$engines,
    list(quarto_project = c("first.qmd", "second.qmd"))
  )
})

test_that("a renderer also owns docs when selected from a plain pipeline", {
  stage <- list(steps = "run.R", output = "docs")
  config <- .test_stage_config(list(
    p = list(stages = list(generate = stage)),
    render = list(steps = "report.qmd")
  ))
  file.create("run.R", "report.qmd")
  expect_error(.stage_plan(.pipeline_plan("build")), "both write docs")
  config$pipelines$p$stages$generate <- list(
    steps = "run.R",
    raw = "docs",
    output = "cache-a"
  )
  yaml::write_yaml(config, "_projr.yml")
  expect_error(.stage_plan(.pipeline_plan("build")), "cannot consume")
  config$directories$`docs-report` <- list(
    path = "reports",
    documents = "report.qmd"
  )
  config$pipelines$p$stages$generate$raw <- "docs-report"
  yaml::write_yaml(config, "_projr.yml")
  expect_error(
    .stage_plan(.pipeline_plan("build")),
    "produces rendered docs-report"
  )
  config$pipelines$p$stages$generate <- list(
    steps = "run.R",
    output = "raw-data"
  )
  yaml::write_yaml(config, "_projr.yml")
  expect_error(.stage_plan(.pipeline_plan("build")), "Raw inputs")
})

test_that("profile stage script selections replace the base sequence", {
  stage <- list(steps = c("one.R", "two.R"), output = "cache-a")
  .test_stage_config(list(p = list(stages = list(s = stage))))
  writeLines(
    "pipelines: {p: {stages: {s: {steps: [three.R, {exclude: one.R}]}}}}",
    "_projr-fast.yml"
  )
  file.create("one.R", "two.R", "three.R")
  withr::local_envvar(c(PROJR_PROFILE = "fast"))
  expect_identical(
    basename(.stage_plan(.pipeline_plan("build"))[[1L]]$scripts),
    "three.R"
  )
})
