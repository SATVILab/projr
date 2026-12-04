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
    build = list(pipeline = selected)
  )
  yaml::write_yaml(config, "_projr.yml")
  config
}

test_that("the stage planner orders a fork and join and keeps plain pipelines in place", {
  skip_if(.is_test_select())
  stages <- list(
    join = list(
      scripts = "report.qmd",
      inputs = c("cache-c", "cache-b"),
      outputs = "docs"
    ),
    prepare = list(
      scripts = "prepare.R",
      inputs = "raw-data",
      outputs = "cache-a"
    ),
    second = list(
      scripts = "second.py",
      inputs = "cache-a",
      outputs = "cache-c"
    ),
    first = list(
      scripts = list("*.R", list(exclude = "prepare.R")),
      inputs = "cache-a",
      outputs = "cache-b",
      files = "parameters.*",
      hooks = list(both = "check.py")
    )
  )
  config <- .test_stage_config(list(
    before = list(scripts = "old.py"),
    analysis = list(stages = stages),
    after = list(scripts = "last.py")
  ))
  config$build$scripts <- "inline.py"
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
  skip_if(.is_test_select())
  stage <- function(inputs, output, files = NULL) {
    list(scripts = "run.R", inputs = inputs, outputs = output, files = files)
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
    "cycle.*p:x, p:y"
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
  config$pipelines$p$scripts <- "run.R"
  expect_error(
    check(list(x = stage("raw-data", "cache-a"))),
    "either scripts or stages"
  )
  expect_false(dir.exists(".projr"))
})

test_that("stages retain whole project renders and ordered barriers", {
  skip_if(.is_test_select())
  stage <- function(script, inputs, output) {
    list(
      stages = list(
        s = list(scripts = script, inputs = inputs, outputs = output)
      )
    )
  }
  config <- .test_stage_config(list(
    later = stage("second.qmd", "cache-a", "docs"),
    earlier = stage("first.qmd", "raw-data", "cache-a")
  ))
  file.create("first.qmd", "second.qmd", "barrier.R")
  writeLines("project: {type: default}", "_quarto.yml")
  expect_error(
    .stage_plan(.pipeline_plan("build")),
    "cannot be split.*earlier:s, later:s"
  )
  config$pipelines$middle <- list(scripts = "barrier.R")
  config$build$pipeline <- c("later", "middle", "earlier")
  yaml::write_yaml(config, "_projr.yml")
  expect_error(.stage_plan(.pipeline_plan("build")), "ordered barrier")
  config$pipelines$consumer <- stage("barrier.R", "docs", "cache-b")
  config$build$pipeline <- c("later", "consumer")
  yaml::write_yaml(config, "_projr.yml")
  expect_error(
    .stage_plan(.pipeline_plan("build")),
    "later:s produces rendered docs"
  )
  config$pipelines$later$stages$s$scripts <- c("first.qmd", "second.qmd")
  config$build$pipeline <- "later"
  yaml::write_yaml(config, "_projr.yml")
  node <- .stage_plan(.pipeline_plan("build"))[[1L]]
  expect_identical(
    node$engines,
    list(quarto_project = c("first.qmd", "second.qmd"))
  )
})

test_that("a renderer also owns docs when selected from a plain pipeline", {
  skip_if(.is_test_select())
  stage <- list(scripts = "run.R", outputs = "docs")
  config <- .test_stage_config(list(
    p = list(stages = list(generate = stage)),
    render = list(scripts = "report.qmd")
  ))
  file.create("run.R", "report.qmd")
  expect_error(.stage_plan(.pipeline_plan("build")), "both write docs")
  config$pipelines$p$stages$generate <- list(
    scripts = "run.R",
    inputs = "docs",
    outputs = "cache-a"
  )
  yaml::write_yaml(config, "_projr.yml")
  expect_error(.stage_plan(.pipeline_plan("build")), "cannot consume")
  config$directories$`docs-report` <- list(
    path = "reports",
    documents = "report.qmd"
  )
  config$pipelines$p$stages$generate$inputs <- "docs-report"
  yaml::write_yaml(config, "_projr.yml")
  expect_error(
    .stage_plan(.pipeline_plan("build")),
    "produces rendered docs-report"
  )
  config$pipelines$p$stages$generate <- list(
    scripts = "run.R",
    outputs = "raw-data"
  )
  yaml::write_yaml(config, "_projr.yml")
  expect_error(.stage_plan(.pipeline_plan("build")), "Raw inputs")
})

test_that("profile stage script selections replace the base sequence", {
  skip_if(.is_test_select())
  stage <- list(scripts = c("one.R", "two.R"), outputs = "cache-a")
  .test_stage_config(list(p = list(stages = list(s = stage))))
  writeLines(
    "pipelines: {p: {stages: {s: {scripts: [three.R, {exclude: one.R}]}}}}",
    "_projr-fast.yml"
  )
  file.create("one.R", "two.R", "three.R")
  withr::local_envvar(c(PROJR_PROFILE = "fast"))
  expect_identical(
    basename(.stage_plan(.pipeline_plan("build"))[[1L]]$scripts),
    "three.R"
  )
})
