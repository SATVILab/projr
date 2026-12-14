test_that("build folders live in .projr unless a cache sets projr: true", {
  project <- normalizePath(withr::local_tempdir(), winslash = "/")
  withr::local_dir(project)
  config <- list(
    directories = list(
      cache = list(path = "_tmp"),
      "cache-big" = list(path = "scratch"),
      output = list(path = "_output")
    )
  )
  yaml::write_yaml(config, "_projr.yml")
  writeLines("1.2.0-1", "VERSION")

  # By default, build folders sit under .projr/staging/.
  expect_identical(.dir_get_build_root(NULL), ".projr/staging")
  expect_identical(
    projr_path_get_staging_dir("output", profile = NULL),
    ".projr/staging/v1.2.0-1/output"
  )
  expect_no_error(.yml_dir_check(NULL))

  # One cache directory can keep them under <cache>/.projr/staging/.
  config$directories$`cache-big`$projr <- TRUE
  yaml::write_yaml(config, "_projr.yml")
  expect_no_error(.yml_dir_check(NULL))
  expect_identical(.dir_get_build_root(NULL), "scratch/.projr/staging")
  id <- digest::digest(enc2utf8(project), algo = "sha256", serialize = FALSE)
  scope <- paste0(
    .path_encode_component(basename(project)),
    "-",
    substr(id, 1L, 16L)
  )
  expect_identical(
    projr_path_get_staging_dir("output", profile = NULL),
    file.path("scratch/.projr/staging", scope, "v1.2.0-1/output")
  )

  # Only on cache labels, only once, and only as a flag.
  config$directories$cache$projr <- TRUE
  yaml::write_yaml(config, "_projr.yml")
  expect_error(.yml_dir_check(NULL), "Only one cache directory")
  config$directories$cache$projr <- NULL
  config$directories$`cache-big`$projr <- NULL
  config$directories$output$projr <- TRUE
  yaml::write_yaml(config, "_projr.yml")
  expect_error(.yml_dir_check(NULL), "only allowed on cache directories")
  config$directories$output$projr <- NULL
  config$directories$`cache-big`$projr <- "yes"
  yaml::write_yaml(config, "_projr.yml")
  expect_error(.yml_dir_check(NULL))
})

test_that("clearing old builds in .projr keeps project state", {
  project <- normalizePath(withr::local_tempdir(), winslash = "/")
  withr::local_dir(project)
  yaml::write_yaml(
    list(directories = list(output = list(path = "_output"))),
    "_projr.yml"
  )
  writeLines("1.2.0-1", "VERSION")
  state <- file.path(
    ".projr",
    c(
      "config",
      "manifests",
      "logs",
      "source",
      "builds",
      "legacy",
      "v1-notes",
      "v1.2.0-1",
      "dev"
    )
  )
  builds <- file.path(
    ".projr/staging",
    c("v1.0.0", "v1.1.0-1", "dev", "v1.2.0-1")
  )
  fs::dir_create(c(state, builds))
  writeLines("log", file.path(".projr", "BUILDLOG.md"))

  for (directory in file.path(".projr", c("builds", "legacy"))) {
    expect_error(.dir_clear_build(directory), "overlapping project state")
  }

  .build_clear_old_dev()
  expect_true(all(dir.exists(state)))
  expect_true(file.exists(file.path(".projr", "BUILDLOG.md")))
  expect_identical(dir.exists(builds), c(FALSE, FALSE, FALSE, TRUE))

  .build_clear_old_output()
  expect_true(all(dir.exists(state)))
  expect_true(file.exists(file.path(".projr", "BUILDLOG.md")))
  expect_false(dir.exists(file.path(".projr/staging", "v1.2.0-1")))
})

test_that("Git ignores build folders in .projr", {
  withr::local_dir(withr::local_tempdir())
  yaml::write_yaml(list(directories = list()), "_projr.yml")
  rules <- NULL
  local_mocked_bindings(
    .ignore_auto_file_git = function(x) rules <<- x,
    .ignore_auto_dir_rbuild = function(x) invisible(NULL)
  )
  .ignore_project_state()
  expect_true("/.projr/staging/" %in% rules)
  expect_true("/.projr/v*/" %in% rules)
  expect_true("/.projr/dev/" %in% rules)
})

test_that("refreshing Git ignores keeps legacy .projr/dev outputs ignored", {
  project <- withr::local_tempdir()
  withr::local_dir(project)
  gert::git_init(project)
  yaml::write_yaml(list(directories = list()), "_projr.yml")
  legacy <- ".projr/dev/output/private.csv"
  fs::dir_create(dirname(legacy))
  writeLines("secret", legacy)

  projr_ignore_auto()
  status <- gert::git_status()
  expect_false(any(status$file == legacy))
})

test_that("staged paths share the active version and validate arguments before creation", {
  project <- withr::local_tempdir()
  withr::local_dir(project)
  writeLines(
    c(
      "directories:",
      "  output: {path: results}",
      "  docs: {path: reports}",
      "  cache: {path: working}",
      "  raw: {path: inputs}"
    ),
    "_projr.yml"
  )
  for (label in c("output", "docs", "data", "cache", "raw")) {
    final <- c(
      output = "results",
      docs = "reports",
      data = "data",
      cache = "working",
      raw = "inputs"
    )[[label]]
    path <- if (label %in% c("cache", "raw")) {
      final
    } else {
      projr_path_get_staging_dir(label)
    }
    expect_identical(projr_path_get_dir(label, create = FALSE), path)
    expect_identical(
      projr_path_get(label, "x", staged = TRUE, create = FALSE),
      file.path(path, "x")
    )
    expect_identical(
      projr_path_get_dir(label, staged = FALSE, create = FALSE),
      final
    )
    expect_identical(
      projr_path_get(label, "x", staged = FALSE, create = FALSE),
      file.path(final, "x")
    )
  }
  expect_error(projr_path_get("output", "file", wrong = FALSE), "unnamed")
  expect_error(projr_path_get_dir("output", staged = 1), "staged")
  expect_false(dir.exists(".projr"))
  file <- projr_path_get_staging("output", "file", create = TRUE)
  expect_false(file.exists(file))
  expect_true(dir.exists(dirname(file)))
})

test_that("main cleanup preserves branches including version-like names", {
  skip_if(Sys.which("git") == "")
  project <- withr::local_tempdir()
  withr::local_dir(project)
  writeLines("directories: {output: {path: results}}", "_projr.yml")
  writeLines("1.2.3", "VERSION")
  git <- function(...) processx::run("git", c(...))
  git("init", "--quiet")
  branches <- c("x/y", "x-y", "x_2fy", "v1", "v1-2", "dev", "main")
  paths <- vapply(
    branches,
    function(branch) {
      git("symbolic-ref", "HEAD", paste0("refs/heads/", branch))
      projr_path_get_staging_dir("output", create = TRUE)
    },
    ""
  )
  expect_identical(paths[["main"]], ".projr/staging/v1.2.3/output")
  expect_identical(paths[["x/y"]], ".projr/staging/x_2fy/v1.2.3/output")
  expect_false(anyDuplicated(paths) > 0L)
  .build_clear_old_output()
  expect_false(dir.exists(paths[["main"]]))
  expect_true(all(dir.exists(paths[names(paths) != "main"])))
})

test_that("interleaved checkouts sharing a cache publish and clear only their own files", {
  skip_if(.is_test_cran())
  skip_if(Sys.which("git") == "")
  root <- withr::local_tempdir()
  withr::local_dir(root)
  fs::dir_create(c("a", "b", "cache/projr/v0.0.2"))
  writeLines("keep", "cache/projr/v0.0.2/legacy")
  writeLines("user", "cache/notes")
  for (checkout in c("a", "b")) {
    withr::with_dir(checkout, {
      processx::run("git", c("init", "--quiet"))
      processx::run("git", c("symbolic-ref", "HEAD", "refs/heads/main"))
      writeLines(
        c(
          "directories:",
          "  output: {path: results}",
          "  cache: {path: ../cache, projr: true}",
          "remotes: {local: {archive: {path: archive}}}",
          "build: {git: false, r-packages: {snapshot: false}, steps: run.R, dest: archive}"
        ),
        "_projr.yml"
      )
    })
  }
  writeLines("0.0.1", "a/VERSION")
  # The production script waits for B's development build in another R
  # session before returning control to A's output collection.
  writeLines(
    c(
      "writeLines(paste('A', projr::projr_version_get()), projr::projr_path_get('output', 'result'))",
      "setwd('../b')",
      "projr::projr_build_dev(project = getwd())"
    ),
    "a/run.R"
  )
  writeLines(
    c(
      "path <- projr::projr_path_get('output', 'result', format = 'absolute')",
      "writeLines('B', path)",
      "writeLines(path, 'observed')"
    ),
    "b/run.R"
  )
  previous <- character()
  for (version in c("0.0.2", "0.0.8", "0.0.4")) {
    if (version == "0.0.4") {
      for (checkout in c("a", "b")) {
        processx::run(
          "git",
          c("-C", checkout, "symbolic-ref", "HEAD", "refs/heads/analysis/alt")
        )
      }
    }
    writeLines(version, "b/VERSION")
    withr::with_dir("a", {
      expect_true(projr_build_patch(project = getwd()))
      path <- file.path("archive/output", .version_get_v(), "result")
      expect_identical(readLines(path), paste("A", projr_version_get()))
      expect_identical(
        readLines("results/result"),
        paste("A", projr_version_get())
      )
      expect_false(dir.exists(projr_path_get_staging_dir()))
    })
    withr::with_dir("b", {
      observed <- readLines("observed")
      expect_identical(
        observed,
        as.character(projr_path_get(
          "output",
          "result",
          format = "absolute",
          create = FALSE
        ))
      )
      previous <- c(previous, observed)
      expect_true(all(vapply(previous, readLines, "") == "B"))
    })
  }
  expect_identical(readLines("cache/notes"), "user")
  expect_identical(readLines("cache/projr/v0.0.2/legacy"), "keep")
})

test_that("a final directory cannot clear a different branch's staging", {
  withr::local_dir(withr::local_tempdir())
  writeLines(
    "directories: {output: {path: .projr/staging/elsewhere}}",
    "_projr.yml"
  )
  expect_error(.dir_check_overlaps(), "overlaps the build staging directory")
})
