test_that("reproduction validates cache labels before cloning", {
  testthat::local_mocked_bindings(
    .reproduce_checkout = function(...) stop("Unexpected clone")
  )
  for (cache in list(NULL, NA_character_, "", 1, character())) {
    expect_error(
      projr_reproduce("fixture/project", cache = cache),
      "cache must"
    )
  }
  for (cache in list(
    "raw-data",
    c("none", "cache"),
    "cache/../other",
    "cache-empty"
  )) {
    expect_error(
      projr_reproduce("fixture/project", cache = cache),
      "cache directory labels|distinct directory name"
    )
  }
})

test_that("reproduction restores selected caches from the requested local or GitHub build", {
  skip_if(.is_test_select())
  skip_if(!nzchar(Sys.which("git")))
  .test_local_github_releases("published")
  base <- withr::local_tempdir()
  producer <- file.path(base, "analysis")
  archive <- file.path(base, "archive")
  fs::dir_create(producer)
  withr::local_dir(producer)
  git <- function(...) {
    .git_run_write(c(...), stdout = TRUE, stderr = TRUE)
  }
  git("init", "-q", "-b", "analysis")
  git("config", "user.name", "projr fixture")
  git("config", "user.email", "projr@example.org")
  yaml::write_yaml(
    list(
      directories = list(
        output = list(path = "results"),
        "cache-model" = list(path = "model", hash = TRUE),
        "cache-blank" = list(path = "empty", hash = TRUE),
        "cache-unpublished" = list(path = "unused", hash = TRUE)
      ),
      remotes = list(
        local = list(archive = list(path = archive)),
        github = list(published = list(repo = "fixture/project"))
      ),
      build = list(
        scripts = "calculate.R",
        hooks = list(pre = "pre.R"),
        git = list(commit = TRUE, push = FALSE),
        dest = list(
          content = c("output", "cache-model", "cache-blank"),
          archive = list(),
          published = list()
        )
      )
    ),
    "_projr.yml"
  )
  writeLines("/hook-ran", ".gitignore")
  writeLines("writeLines('ran', 'hook-ran')", "pre.R")
  writeLines(
    c(
      "path <- 'model/value.txt'",
      "value <- if (file.exists(path)) readLines(path) else 'recomputed'",
      "writeLines(value, 'results/answer.txt')"
    ),
    "calculate.R"
  )
  fs::dir_create(c("model", "empty", "unused"))
  writeLines("first", "model/value.txt")
  projr_build_patch("First build", project = producer)
  first <- .buildlog_last_version()
  writeLines("second", "model/value.txt")
  projr_build_patch("Second build", project = producer)

  default <- projr_reproduce(producer, version = first)
  expect_false(default$exact)
  expect_identical(
    readLines(file.path(default$path, "results", "answer.txt")),
    "recomputed"
  )
  for (destination in c("archive", "published")) {
    replay <- projr_reproduce(
      producer,
      version = first,
      destination = destination,
      cache = c("cache-model", "cache-blank")
    )
    expect_true(replay$exact)
    expect_identical(
      readLines(file.path(replay$path, "model", "value.txt")),
      "first"
    )
    expect_true(dir.exists(file.path(replay$path, "empty")))
    expect_false(file.exists(file.path(replay$path, "unused", "value.txt")))
  }

  missing <- file.path(base, "missing-cache")
  expect_error(
    projr_reproduce(
      producer,
      version = first,
      path = missing,
      cache = "cache-unpublished"
    ),
    "Could not restore archived cache cache-unpublished for build"
  )
  expect_false(file.exists(file.path(missing, "hook-ran")))

  writeLines("corrupt", file.path(archive, "cache-model", first, "value.txt"))
  corrupt <- file.path(base, "corrupt-cache")
  expect_error(
    projr_reproduce(
      producer,
      version = first,
      path = corrupt,
      cache = "cache-model"
    ),
    "Could not restore archived cache cache-model for build"
  )
  expect_false(file.exists(file.path(corrupt, "hook-ran")))
})
