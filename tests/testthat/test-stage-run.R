test_that("stage reuse follows verified files and completed builds", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines(
    c(
      "directories:",
      "  raw-data: {path: raw}",
      "  cache-model: {path: model}",
      "  cache-report: {path: report}",
      "build: {r-packages: {snapshot: false}}"
    ),
    "_projr.yml"
  )
  dir.create("raw")
  writeLines("seed", "raw/.seed")
  for (path in c(
    "fit.R",
    "report.R",
    "hook.R",
    "helper.R",
    "params.yml",
    "renv.lock"
  )) {
    writeLines("# fixture", path)
  }
  model <- list(
    id = "analysis:fit",
    barrier = FALSE,
    inputs = "raw-data",
    outputs = "cache-model",
    scripts = "fit.R",
    engines = list(r = "fit.R"),
    pre = "hook.R",
    post = character(),
    files = c("helper.R", "params.yml"),
    reuse = TRUE
  )
  report <- model
  report$id <- "analysis:report"
  report$scripts <- "report.R"
  report$engines <- list(r = "report.R")
  report$inputs <- model$outputs
  report$outputs <- "cache-report"
  report$files <- report$pre <- character()
  fit <- function() {
    fs::dir_create("model/empty")
    writeLines("stable", "model/fit")
  }
  render <- function() fs::dir_create("report")
  build <- function(
    force = FALSE,
    mode = "build",
    profile = "base",
    context = list()
  ) {
    state <- .stage_state(mode, profile, root)
    .stage_run(model, state, fit, context = context, force = force)
    .stage_run(report, state, render)
    .stage_save(state)
    unname(vapply(state$decisions, `[[`, character(1), "action"))
  }
  expect_equal(build(), c("run", "run"))
  expect_equal(build(), c("skip", "skip"))
  withr::with_envvar(c(PROJR_BUILD_UUID = "another-build"), {
    expect_equal(build(), c("skip", "skip"))
  })
  writeLines("STAGE_DECLARED_PARAM", "_environment.required")
  withr::with_envvar(c(STAGE_DECLARED_PARAM = "a"), {
    expect_equal(build(), c("run", "run"))
    expect_equal(build(), c("skip", "skip"))
  })
  withr::with_envvar(c(STAGE_DECLARED_PARAM = "b"), {
    expect_equal(build(), c("run", "run"))
  })
  unlink("_environment.required")
  expect_equal(build(), c("run", "run"))
  writeLines("updated", "report.R")
  expect_equal(build(), c("skip", "run"))
  writeLines("new raw", "raw/.seed")
  expect_equal(build(), c("run", "skip"))
  for (path in c("fit.R", "hook.R", "helper.R", "params.yml")) {
    writeLines("updated", path)
    expect_equal(build(), c("run", "skip"), info = path)
  }
  expect_equal(build(context = list(params = 2)), c("run", "skip"))
  expect_equal(build(), c("run", "skip"))
  unlink("model/fit")
  expect_equal(build(), c("run", "skip"))
  fs::dir_delete("model/empty")
  expect_equal(build(), c("run", "skip"))
  expect_equal(build(force = TRUE), c("run", "skip"))
  expect_equal(build(mode = "dev"), c("run", "run"))
  expect_equal(build(profile = "other"), c("run", "run"))
  writeLines("changed", "renv.lock")
  expect_equal(build(), c("run", "run"))

  writeLines("later edit", "params.yml")
  abandoned <- .stage_state("build", "base", root)
  .stage_run(model, abandoned, fit)
  expect_error(
    .stage_run(report, abandoned, function() stop("failure"), force = TRUE),
    "failure"
  )
  expect_equal(build(), c("run", "skip"))

  unlink("renv.lock")
  expect_equal(build(), c("run", "run"))
  expect_equal(build(), c("run", "run"))
  fs::dir_delete("raw")
  expect_error(build(), "missing input.*raw-data")
})

test_that("physical staging paths and configured outputs are verified independently", {
  withr::local_dir(withr::local_tempdir())
  writeLines(c("directories:", "  output-model: {path: results}"), "_projr.yml")
  writeLines("0.1.0", "VERSION")
  writeLines("# fixture", "fit.R")
  writeLines("{}", "renv.lock")
  stage <- list(
    id = "fit:model",
    barrier = FALSE,
    scripts = "fit.R",
    inputs = character(),
    outputs = "output-model",
    engines = list(r = "fit.R"),
    reuse = TRUE
  )
  execute <- function(staged, clear_output = "never") {
    state <- .stage_state("build")
    .stage_run(
      stage,
      state,
      function() {
        dest <- projr_path_get_dir(
          "output-model",
          staged = staged,
          create = FALSE
        )
        fs::dir_create(dest)
        writeLines("payload", file.path(dest, "result"))
      },
      clear_output = clear_output
    )
    .stage_save(state)
    state$decisions[[stage$id]]$action
  }
  expect_equal(execute(FALSE), "run")
  writeLines("0.1.1", "VERSION")
  expect_equal(execute(FALSE), "skip")
  expect_equal(execute(FALSE, clear_output = "post"), "run")
  expect_identical(readLines("results/result"), "payload")
  fs::dir_delete("results")
  expect_equal(execute(TRUE), "run")
  expect_equal(execute(TRUE), "skip")
  writeLines("0.1.2", "VERSION")
  expect_equal(execute(TRUE), "run")
  close <- .build_user_start(r = .r_interpreter(list(session = "shared")))
  tryCatch(
    {
      expect_equal(execute(TRUE), "run")
      expect_equal(execute(TRUE), "run")
    },
    finally = close()
  )
  stage$reuse <- FALSE
  expect_equal(execute(TRUE), "run")
  expect_equal(execute(TRUE), "run")
})
