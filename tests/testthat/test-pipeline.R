# Write `_projr.yml` from YAML lines so key order is exactly as written.
.test_pipeline_config <- function(lines) {
  writeLines(
    c(
      "directories:",
      "  raw-data: {path: _raw_data}",
      "  output: {path: _output}",
      "  cache: {path: _tmp}",
      "  docs: {path: docs}",
      lines
    ),
    "_projr.yml"
  )
}

.test_pipeline_project <- function(env = parent.frame()) {
  project <- withr::local_tempdir(.local_envir = env)
  writeLines("0.0.1-1", file.path(project, "VERSION"))
  writeLines("directories: {}", file.path(project, "_projr.yml"))
  project
}

test_that("ordered steps expand each matching pipeline once at its first reference", {
  project <- .test_pipeline_project()
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    definitions <- c(
      "pipelines:",
      "  model-b: {steps: b.R, hooks: {both: check.R}}",
      "  model-a: {steps: a.R, hooks: {pre: [check.R, a-pre.R]}}",
      "  report: {steps: report.qmd, hooks: {post: done.R}}"
    )
    settings <- c(
      "  steps: [first.R, {pipeline: 'model-*'}, middle.R, {pipeline: [model-a, report]}, last.R]",
      "  hooks: {pre: [pre.R, check.R], post: final.R}"
    )
    for (fields in list(settings, rev(settings))) {
      .test_pipeline_config(c(definitions, "build:", fields))
      plan <- .pipeline_plan("build")
      expect_identical(plan$name, c("model-b", "model-a", "report"))
      expect_identical(
        unname(plan$scripts),
        c("first.R", "b.R", "a.R", "middle.R", "report.qmd", "last.R")
      )
      expect_identical(plan$pre, c("pre.R", "check.R", "a-pre.R"))
      expect_identical(plan$post, c("final.R", "check.R", "done.R"))
      expect_identical(.pipeline_plan("dev")$scripts, plan$scripts)
      expect_length(.pipeline_plan("dev")$pre, 0L)
      expect_null(.pipeline_plan("build", character()))
      expect_null(.pipeline_plan("dev", "override.R"))
    }

    writeLines("build: {steps: [{pipeline: model-b}]}", "_projr-local.yml")
    writeLines("pipelines: {model-b: {steps: quick.R}}", "_projr-fast.yml")
    withr::with_envvar(c(PROJR_PROFILE = "fast"), {
      expect_identical(.pipeline_plan("build")$scripts, "quick.R")
    })
    writeLines("dev: {steps: []}", "_projr-local.yml")
    expect_null(.pipeline_plan("dev"))
    expect_identical(.scripts_get_specified(NULL, "dev", NULL), character())
    writeLines("dev: {steps: ['!scratch.R']}", "_projr-local.yml")
    expect_identical(.scripts_get_specified(NULL, "dev", NULL), "!scratch.R")
  })
})

test_that("invalid selections fail before any hook or step", {
  project <- .test_pipeline_project()
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    writeLines("file.create('started')", "start.R")
    for (entry in c(
      "pipeline: bad",
      "scripts: start.R",
      "steps: [{pipeline: absent}]"
    )) {
      .test_pipeline_config(c(
        "build:",
        "  hooks: {pre: start.R}",
        paste0("  ", entry)
      ))
      expect_error(projr_yml_check())
      expect_error(projr_build_dev(project = project))
      expect_false(file.exists("started"))
    }
    .test_pipeline_config(c("pipelines:", "  a: {steps: [{pipeline: a}]}"))
    expect_error(projr_yml_check(), "pipelines.a.steps")
    .test_pipeline_config("build: {steps: []}")
    expect_error(
      projr_build_dev(project = project, pipeline = "missing"),
      "matches no pipeline"
    )
    expect_error(
      projr_build_dev(project = project, steps = list(), pipeline = "a"),
      "either steps or pipeline"
    )
    expect_false(file.exists("started"))
  })
})

test_that("exclusions stay inside their own selection with and without stages", {
  project <- .test_pipeline_project()
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    for (name in c("fit", "scratch", "other")) {
      writeLines(
        sprintf("cat('%s\\n', file='ran', append=TRUE)", name),
        paste0(name, ".R")
      )
    }
    for (extra in c("", ", {pipeline: empty}")) {
      for (inside in c(FALSE, TRUE)) {
        unlink("ran")
        .test_pipeline_config(c(
          "pipelines:",
          paste0(
            "  study: {steps: [fit.R, scratch.R",
            if (inside) ", '!scratch.R'" else "",
            "]}"
          ),
          "  empty: {stages: {nothing: {steps: [], always-run: true}}}",
          paste0(
            "build: {git: false, steps: [{pipeline: study}",
            extra,
            if (!inside) ", ' !scratch.R'" else "",
            "]}"
          )
        ))
        expect_true(projr_build_dev(project = project))
        expect_identical(
          readLines("ran"),
          if (inside) "fit" else c("fit", "scratch")
        )
      }
    }
  })
})

test_that("dev replacement, inheritance and one-off selections keep hooks independent", {
  skip_if(.is_test_cran())
  project <- .test_pipeline_project()
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    files <- c(
      "begin",
      "first",
      "fit",
      "between",
      "plot",
      "last",
      "dev",
      "pre",
      "post",
      "stage",
      "finish"
    )
    for (name in files) {
      writeLines(
        sprintf("cat('%s\\n', file='trace', append=TRUE)", name),
        paste0(name, ".R")
      )
    }
    .test_pipeline_config(c(
      "pipelines:",
      "  analysis:",
      "    hooks: {pre: pre.R, post: post.R}",
      "    stages:",
      "      model: {steps: fit.R, always-run: true, hooks: {pre: stage.R}}",
      "  report: {steps: plot.R}",
      "build:",
      "  git: false",
      "  hooks: {pre: begin.R, post: finish.R}",
      "  steps: [first.R, {pipeline: analysis}, between.R, {pipeline: report}, last.R]",
      "dev: {hooks: {pre: dev.R}}"
    ))
    trace <- function(expr, expected) {
      unlink("trace")
      expect_true(expr)
      expect_identical(readLines("trace"), expected)
    }
    trace(
      projr_build_dev(project = project),
      c("dev", "first", "fit", "between", "plot", "last")
    )
    trace(
      projr_build_dev(project = project, pipeline = "analysis"),
      c("dev", "pre", "stage", "fit", "post")
    )
    trace(projr_build_dev(project = project, steps = character()), "dev")
    trace(
      projr_build_dev(
        project = project,
        steps = list("last.R", list(pipeline = "report"))
      ),
      c("dev", "last", "plot")
    )
    writeLines("dev: {steps: [{pipeline: analysis}]}", "_projr-local.yml")
    trace(
      projr_build_dev(project = project),
      c("dev", "pre", "stage", "fit", "post")
    )
    trace(
      projr_build_patch(project = project),
      c(
        "begin",
        "pre",
        "first",
        "stage",
        "fit",
        "between",
        "plot",
        "last",
        "finish",
        "post"
      )
    )
    expect_identical(projr_buildlog()$pipeline$name, c("analysis", "report"))
    trace(
      projr_build_patch(project = project, steps = character()),
      c("begin", "finish")
    )
    expect_length(projr_buildlog()$pipeline$name, 0L)
  })
})

test_that("outer globs share matches across pipelines and keep explicit repeats", {
  project <- .test_pipeline_project()
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    file.create("a.R", "b.R", "c.R")
    .test_pipeline_config(c(
      "pipelines:",
      "  middle: {steps: [b.R, a.R]}",
      "build: {steps: ['a*.R', c.R, {pipeline: middle}, '*a.R', c.R]}"
    ))
    nodes <- .stage_plan(.pipeline_plan("build"))
    expect_identical(
      basename(unlist(lapply(nodes, `[[`, "scripts"), use.names = FALSE)),
      c("a.R", "c.R", "b.R", "a.R", "c.R")
    )
  })
})

test_that("replay preserves parallel branch vectors and explicit empty steps", {
  project <- .test_pipeline_project()
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    .test_pipeline_config("build: {steps: old.R}")
    branch <- list(steps = c("a.R", "b.R"), writes = c("cache", "output"))
    steps <- list(list(parallel = list(branch, "c.R")))
    replay <- function(value) {
      text <- jsonlite::toJSON(
        list(
          version = "v1",
          pipeline = list(name = character(), steps = value)
        ),
        auto_unbox = TRUE,
        null = "null"
      )
      .reproduce_steps(.buildlog_for_consumer(.buildlog_parse_record(
        text,
        "v1"
      )))
    }
    withr::local_envvar(c(PROJR_REPRODUCE_PIPELINE = replay(steps)))
    expect_identical(.steps_selection("build"), steps)
    expect_identical(
      unname(.scripts_get_specified(NULL, "patch", NULL)),
      c("a.R", "b.R", "c.R")
    )
    expect_identical(.reproduce_steps(list()), NA_character_)
    withr::local_envvar(c(PROJR_REPRODUCE_PIPELINE = replay(NULL)))
    expect_null(.steps_selection("build"))
    withr::local_envvar(c(PROJR_REPRODUCE_PIPELINE = replay(character())))
    expect_identical(.scripts_get_specified(NULL, "patch", NULL), character())
  })
})

test_that("plain pipelines keep a project render at its last selected chapter", {
  project <- .test_pipeline_project()
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    file.create("first.qmd", "second.qmd", "fit.R", "scratch.R")
    writeLines("project: {type: default}", "_quarto.yml")
    .test_pipeline_config(c(
      "pipelines:",
      "  middle: {steps: fit.R}",
      "build: {steps: [first.qmd, {pipeline: middle}, second.qmd]}"
    ))
    plan <- function(steps = NULL) {
      nodes <- .stage_plan(.pipeline_plan("build", steps))
      .build_planned_engines(nodes, NULL, "patch", NULL)
    }
    expect_identical(
      plan(),
      list(
        r = as.character(.path_get("fit.R")),
        quarto_project = c("first.qmd", "second.qmd")
      )
    )
    expect_identical(
      plan(list(
        list(pipeline = "middle"),
        list(parallel = "scratch.R"),
        "!scratch.R"
      )),
      list(r = as.character(.path_get("fit.R")))
    )
  })
})
