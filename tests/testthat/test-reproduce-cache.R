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
  expect_identical(default$replay_mode, "cold")
  expect_identical(
    default$restored_cache,
    data.frame(label = character(), snapshot = character())
  )
  expect_identical(
    readLines(file.path(default$path, "results", "answer.txt")),
    "recomputed"
  )
  labels <- c("cache-model", "cache-blank")
  snapshots <- vapply(
    labels,
    function(label) {
      .restore_build_snapshot(
        file.path(archive, "manifests"),
        NULL,
        label,
        first
      )$id
    },
    "",
    USE.NAMES = FALSE
  )
  for (destination in c("archive", "published")) {
    replay <- projr_reproduce(
      producer,
      version = first,
      destination = destination,
      cache = labels
    )
    expect_true(replay$exact)
    expect_identical(replay$replay_mode, "cache-assisted")
    expect_identical(
      replay$restored_cache,
      data.frame(label = labels, snapshot = snapshots)
    )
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


test_that("reproduction refuses managed content in a legacy analysis cache archive", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    writeLines("remotes: {local: {archive: {path: archive}}}", "_projr.yml")
    version <- "v1.0.0"
    file <- ".projr/content/cache/object"
    archived <- file.path("archive", "cache", version, file)
    fs::dir_create(dirname(archived))
    writeLines("managed object", archived)
    .manifest_store_write(
      data.frame(
        label = "cache",
        version = version,
        fn = file,
        hash = unname(tools::md5sum(archived))
      ),
      "archive/manifests"
    )
    expect_error(
      .reproduce_cache_stage(
        "cache",
        version,
        "archive",
        withr::local_tempdir()
      ),
      "reserved content cache"
    )
  })
})

test_that("replay provenance identifies the CAS tree that supplied the cache", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    writeLines(
      "remotes: {local: {archive: {path: archive, structure: cas}}}",
      "_projr.yml"
    )
    fs::dir_create("source/empty")
    writeLines("cached", "source/answer")
    version <- "v1.0.0"
    id <- .cas_store_publish("archive", c(cache = "source"), version)
    tree <- .cas_store_list("archive")[[id]]$directories[[1L]]$tree
    cached <- .reproduce_cache_stage(
      "cache",
      version,
      "archive",
      withr::local_tempdir()
    )
    expect_identical(
      .reproduce_cache_report(cached)$restored_cache,
      data.frame(label = "cache", snapshot = tree)
    )
    expect_true(dir.exists(file.path(cached[["cache"]], "empty")))
  })
})
