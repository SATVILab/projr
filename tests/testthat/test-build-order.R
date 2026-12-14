.test_order_project <- function(env = parent.frame()) {
  project <- normalizePath(
    withr::local_tempdir(.local_envir = env),
    winslash = "/"
  )
  withr::local_dir(project, .local_envir = env)
  yaml::write_yaml(
    list(
      directories = list(
        output = list(path = "_output"),
        docs = list(path = "docs")
      ),
      build = list(
        git = FALSE,
        `r-packages` = list(snapshot = FALSE),
        steps = list("analysis.R")
      )
    ),
    "_projr.yml"
  )
  writeLines("0.0.1", "VERSION")
  writeLines(
    'writeLines("new", projr::projr_path_get("output", "new.txt"))',
    "analysis.R"
  )
  project
}

test_that("a missing Git repo stops installation, downloads and hooks", {
  project <- .test_order_project()
  config <- yaml::read_yaml("_projr.yml")
  config$build$git <- list(commit = TRUE, push = FALSE)
  config$build$hooks <- list(pre = "pre.R")
  config$build$source <- "src"
  config$directories[["raw-data"]] <- list(path = "raw")
  payload <- charToRaw("data")
  config$remotes$url$src <- list(
    url = "https://example.org/data.csv",
    sha256 = digest::digest(payload, algo = "sha256", serialize = FALSE)
  )
  yaml::write_yaml(config, "_projr.yml")
  writeLines('writeLines("ran", "hook-marker")', "pre.R")
  dir.create("_output")
  writeLines("old", "_output/old.txt")
  downloads <- 0L
  prepared <- FALSE
  local_mocked_bindings(
    .download_file = function(url, dest, ...) {
      downloads <<- downloads + 1L
      writeBin(payload, dest)
    },
    .build_check_packages_available = function(...) {
      prepared <<- TRUE
    }
  )

  expect_error(
    projr_build_patch(project = project, clear_output = "pre"),
    "Git commits requested but no Git directory found"
  )
  expect_false(prepared)
  expect_identical(downloads, 0L)
  expect_false(file.exists("hook-marker"))
  expect_false(file.exists(".git"))
  expect_identical(readLines("VERSION"), "0.0.1")
  expect_identical(list.files("_output"), "old.txt")
  expect_identical(readLines("_output/old.txt"), "old")

  config$build$git <- FALSE
  yaml::write_yaml(config, "_projr.yml")
  expect_true(projr_build_patch(project = project))
  expect_true(prepared)
  expect_identical(downloads, 1L)
  expect_true(file.exists("hook-marker"))
})

test_that("a first production build outside Git disables commits", {
  project <- withr::local_tempdir()
  withr::local_dir(project)
  expect_true(projr_build_patch(project = project))
  expect_false(yaml::read_yaml("_projr.yml")$build$git)
  expect_false(file.exists(".git"))
})

test_that("Git preflight uses validated settings and the selected library", {
  project <- .test_order_project()
  config <- yaml::read_yaml("_projr.yml")
  config$build$git <- list(commmit = FALSE)
  yaml::write_yaml(config, "_projr.yml")
  expect_error(
    projr_build_patch(project = project),
    class = "projr_config_error"
  )

  skip_if_not(nzchar(Sys.which("git")))
  processx::run("git", c("init", "--quiet"))
  config$build$git <- TRUE
  yaml::write_yaml(config, "_projr.yml")
  selected <- FALSE
  local_mocked_bindings(
    .build_renv_library_start = function(...) {
      selected <<- TRUE
      function() NULL
    },
    .git_publication_target = function(...) {
      if (!selected) {
        stop("project library unavailable")
      }
      stop("push lookup with selected library")
    }
  )
  expect_error(
    projr_build_patch(project = project),
    "push lookup with selected library"
  )
})

test_that("a configured push requires an upstream before the pre-hook", {
  skip_if_not(nzchar(Sys.which("git")))
  project <- .test_order_project()
  processx::run("git", c("init", "--quiet"))
  config <- yaml::read_yaml("_projr.yml")
  config$build$git <- TRUE
  config$build$hooks <- list(pre = "pre.R")
  yaml::write_yaml(config, "_projr.yml")
  writeLines('writeLines("ran", "hook-marker")', "pre.R")
  expect_error(projr_build_patch(project = project), "No upstream remote")
  expect_false(file.exists("hook-marker"))
})

test_that("Git checks the committer identity before the pre-hook", {
  skip_if_not(nzchar(Sys.which("git")))
  project <- .test_order_project()
  withr::local_envvar(
    PROJR_GIT_USE_GERT = "false",
    GIT_COMMITTER_NAME = NA,
    GIT_COMMITTER_EMAIL = NA
  )
  processx::run("git", c("init", "--quiet"))
  processx::run("git", c("config", "user.useConfigOnly", "true"))
  config <- yaml::read_yaml("_projr.yml")
  config$build$git <- list(commit = TRUE, push = FALSE)
  config$build$hooks <- list(pre = "pre.R")
  yaml::write_yaml(config, "_projr.yml")
  writeLines('writeLines("ran", "hook-marker")', "pre.R")

  expect_error(projr_build_patch(project = project), "GIT_COMMITTER_IDENT")
  expect_false(file.exists("hook-marker"))
})

test_that("a duplicate production version stops before hooks and scripts", {
  project <- .test_order_project()
  config <- yaml::read_yaml("_projr.yml")
  config$build$hooks <- list(pre = "pre.R")
  yaml::write_yaml(config, "_projr.yml")
  writeLines('writeLines("ran", "hook-marker")', "pre.R")
  writeLines('writeLines("ran", "script-marker")', "analysis.R")
  expect_true(projr_build_patch(project = project))
  record <- ".projr/builds/v0.0.2.json"
  markers <- c("hook-marker", "script-marker")
  expect_true(all(file.exists(markers)))
  unlink(markers)
  writeLines("0.0.1", "VERSION")
  version <- .pub_file_bytes("VERSION")

  for (path in c(record, .buildlog_legacy_paths)) {
    if (path != record) {
      fs::dir_create(dirname(path))
      writeLines("## v0.0.2: Old build", path)
    }
    original <- .pub_file_bytes(path)
    expect_error(
      projr_build_patch(project = project),
      "A build record already exists for v0.0.2",
      fixed = TRUE
    )
    expect_false(any(file.exists(markers)))
    expect_identical(file.exists(record), path == record)
    expect_identical(.pub_file_bytes(path), original)
    expect_identical(.pub_file_bytes("VERSION"), version)
    unlink(path)
  }
})

test_that("source and destination conflicts stop package preparation", {
  project <- .test_order_project()
  config <- yaml::read_yaml("_projr.yml")
  config$directories[["raw-data"]] <- list(path = "raw")
  config$remotes$local$src <- list(path = "upstream")
  config$build$source <- "src"
  yaml::write_yaml(config, "_projr.yml")
  writeLines("keep", "raw")
  local_mocked_bindings(.build_check_packages_available = function(...) {
    stop("unexpected package preparation")
  })

  expect_error(projr_build_patch(project = project), "is a file or link")
  config$build$source <- list(src = list(cue = "never"))
  config$remotes$local$store <- list(path = "_output/archive")
  config$build$dest <- list(store = list(content = "output"))
  yaml::write_yaml(config, "_projr.yml")
  expect_error(projr_build_patch(project = project), "directories[.]output")
  expect_identical(readLines("raw"), "keep")
  expect_false(dir.exists("_output/archive"))
})

test_that("a missing prerequisite fails before raw inputs are fetched", {
  project <- .test_order_project()
  planned <- FALSE
  local_mocked_bindings(
    .build_check_packages_available = function(...) {
      stop("Missing package: example", call. = FALSE)
    },
    .source_plan = function(...) {
      planned <<- TRUE
      list()
    }
  )
  expect_error(
    projr_build_patch(msg = "Missing", project = project),
    "Missing package: example"
  )
  expect_false(planned)
  expect_identical(projr_version_get(), "0.0.1")
})

test_that("missing credentials fail before raw inputs are fetched", {
  project <- .test_order_project()
  planned <- FALSE
  local_mocked_bindings(
    .build_pre_remotes_prepare = function(...) {
      stop("Publishing a GitHub release requires a token", call. = FALSE)
    },
    .source_plan = function(...) {
      planned <<- TRUE
      list()
    }
  )
  expect_error(
    projr_build_patch(msg = "No token", project = project),
    "requires a token"
  )
  expect_false(planned)
})

test_that("the output package is built after help and citation files", {
  project <- .test_order_project()
  steps <- character()
  local_mocked_bindings(
    .build_roxygenise = function(output_run) {
      steps <<- c(steps, "roxygen")
    },
    .build_cite = function(output_run) {
      steps <<- c(steps, "cite")
    },
    .build_copy_pkg = function(output_run) {
      steps <<- c(steps, "package")
    },
    .build_manifest_post = function(...) {
      steps <<- c(steps, "manifest")
    }
  )
  expect_true(projr_build_patch(msg = "Order", project = project))
  expect_identical(steps, c("roxygen", "cite", "package", "manifest"))
})

test_that("post-output hooks change outputs before they are hashed", {
  project <- .test_order_project()
  writeLines(
    'cat("added by hook\\n", file = projr::projr_path_get("output", "new.txt"), append = TRUE)',
    "hook-output.R"
  )
  config <- yaml::read_yaml("_projr.yml")
  config$build$hooks <- list(`post-output` = "hook-output.R")
  yaml::write_yaml(config, "_projr.yml")
  expect_true(projr_build_patch(msg = "Hooked", project = project))
  expect_identical(readLines("_output/new.txt"), c("new", "added by hook"))
  recorded <- .manifest_read_project("output", "v0.0.2", "new.txt")
  expect_identical(
    recorded$hash,
    unname(.hash_file("_output/new.txt"))
  )
})

test_that("post hooks run on the completed build with the released version", {
  project <- .test_order_project()
  writeLines(
    c(
      'writeLines(c(projr::projr_version_get(), Sys.getenv("PROJR_BUILD_VERSION")), "seen.txt")'
    ),
    "hook-post.R"
  )
  config <- yaml::read_yaml("_projr.yml")
  config$build$hooks <- list(post = "hook-post.R")
  yaml::write_yaml(config, "_projr.yml")
  expect_true(projr_build_patch(msg = "Hooked", project = project))
  expect_identical(readLines("seen.txt"), c("0.0.2", "v0.0.2"))
})

test_that("a failing post hook keeps the completed build", {
  project <- .test_order_project()
  writeLines('stop("notification failed")', "hook-post.R")
  config <- yaml::read_yaml("_projr.yml")
  config$build$hooks <- list(post = "hook-post.R")
  yaml::write_yaml(config, "_projr.yml")
  expect_error(
    projr_build_patch(msg = "Hooked", project = project),
    "The build completed, but a post-build hook failed: .*notification failed"
  )
  expect_identical(projr_version_get(), "0.0.2")
  expect_identical(readLines("_output/new.txt"), "new")
  expect_identical(.buildlog_last_version(), "v0.0.2")
})

test_that("clear-output post keeps files scripts write to final outputs", {
  project <- .test_order_project()
  config <- yaml::read_yaml("_projr.yml")
  config$build$`clear-output` <- "post"
  yaml::write_yaml(config, "_projr.yml")
  fs::dir_create(c("_output/old", "_output/kept"))
  writeLines("stale", "_output/old/stale.txt")
  writeLines("before", "_output/kept/rewritten.txt")
  writeLines(
    c(
      'writeLines("staged", projr::projr_path_get("output", "staged.txt"))',
      'writeLines("direct", file.path("_output", "direct.txt"))',
      'Sys.sleep(1.1)',
      'writeLines("after", file.path("_output", "kept", "rewritten.txt"))'
    ),
    "analysis.R"
  )
  expect_true(projr_build_patch(msg = "Post", project = project))
  expect_setequal(
    list.files("_output", recursive = TRUE),
    c("staged.txt", "direct.txt", "kept/rewritten.txt")
  )
  expect_false(dir.exists("_output/old"))
  expect_identical(readLines("_output/kept/rewritten.txt"), "after")
})

test_that("post clearing runs once after hooks see staged and previous outputs", {
  project <- .test_order_project()
  fs::dir_create(c("_output", "docs"))
  writeLines("previous", "_output/old.txt")
  writeLines("previous", "docs/old.txt")
  writeLines(
    c(
      "stopifnot(identical(readLines('_output/old.txt'), 'previous'))",
      "stopifnot(identical(readLines('docs/old.txt'), 'previous'))",
      "stopifnot(identical(readLines(projr::projr_path_get('output', 'new.txt')), 'new'))",
      "writeLines('hook', projr::projr_path_get('docs', 'hook.txt'))"
    ),
    "hook-output.R"
  )
  config <- yaml::read_yaml("_projr.yml")
  config$build$hooks <- list(`post-output` = "hook-output.R")
  yaml::write_yaml(config, "_projr.yml")
  expect_true(projr_build_patch(project = project, clear_output = "post"))
  expect_identical(list.files("_output"), "new.txt")
  expect_identical(list.files("docs"), "hook.txt")
  expect_identical(readLines("docs/hook.txt"), "hook")
})

test_that("lifecycle hooks run once per phase, even when the step list is empty", {
  project <- .test_order_project()
  entries <- c("before", "both", "script", "collect", "after", "pipeline")
  for (name in entries) {
    writeLines(
      sprintf("cat('%s\\n', file='trace', append=TRUE)", name),
      paste0(name, ".R")
    )
  }
  config <- yaml::read_yaml("_projr.yml")
  hooks <- list(
    pre = c("before.R", "both.R", "before.R"),
    both = "both.R",
    `post-output` = "collect.R",
    post = "after.R"
  )
  config$build$hooks <- hooks
  config$build$steps <- list(list(pipeline = "study"))
  config$dev <- list(hooks = hooks)
  config$pipelines <- list(
    study = list(
      steps = "script.R",
      hooks = list(pre = c("pipeline.R", "both.R"))
    )
  )
  yaml::write_yaml(config, "_projr.yml")
  run <- function(build, middle, ...) {
    unlink("trace")
    expect_true(build(project = project, ...))
    expect_identical(
      readLines("trace"),
      c("before", "both", middle, "collect", "after", "both")
    )
  }
  run(projr_build_dev, "script")
  run(projr_build_dev, c("pipeline", "script"), pipeline = "study")
  run(projr_build_patch, character(), steps = character())
  run(projr_build_patch, c("pipeline", "script"))
  writeLines("stop('hook failed')", "before.R")
  unlink("trace")
  expect_error(projr_build_dev(project = project), "hook failed")
  expect_false(file.exists("trace"))
})

test_that("unsupported hook structures are rejected without executing their paths", {
  project <- .test_order_project()
  writeLines('file.create("unexpected")', "unwanted.R")
  for (key in c("script", "hooks", "sequence", "pipeline")) {
    config <- list(
      directories = list(output = list(path = "results")),
      build = list(git = FALSE, steps = list())
    )
    legacy <- list(path = "unwanted.R", stage = "pre")
    if (key == "pipeline") {
      config$build$steps <- list(list(pipeline = "study"))
      config$pipelines <- list(
        study = list(steps = list(), hooks = list(pre = legacy))
      )
    } else if (key == "sequence") {
      config$build$hooks <- list(legacy)
    } else {
      config$build[[key]] <- list(action = legacy)
    }
    yaml::write_yaml(config, "_projr.yml")
    expect_error(projr_yml_check())
    expect_error(projr_build_patch(project = project))
    expect_false(file.exists("unexpected"))
    expect_identical(readLines("VERSION"), "0.0.1")
  }
})
