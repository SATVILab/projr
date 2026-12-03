# A producer with one completed production build of `output` (x.txt = "built"),
# a dev build of `output` and a profile that moves its raw data.
.test_project_producer <- function(base) {
  producer <- file.path(base, "producer")
  fs::dir_create(file.path(producer, "_output"))
  writeLines(
    c(
      "directories:",
      "  output: {path: _output}",
      "  raw-data: {path: _raw}"
    ),
    file.path(producer, "_projr.yml")
  )
  writeLines(
    c("directories:", "  raw-data: {path: _raw_alt}"),
    file.path(producer, "_projr-alt.yml")
  )
  writeLines("0.1.0-1", file.path(producer, "VERSION"))
  built <- file.path(producer, "_output", "x.txt")
  writeLines("built", built)
  .manifest_store_write(
    data.frame(
      label = "output",
      version = "v0.1.0",
      hash = unname(tools::md5sum(built)),
      fn = "x.txt"
    ),
    file.path(producer, ".projr", "manifests"),
    legacy_path = NULL
  )
  writeLines("#### v0.1.0: build", file.path(producer, ".projr", "BUILDLOG.md"))
  dev <- file.path(producer, ".projr", "v0.1.0-1", "output")
  fs::dir_create(dev)
  writeLines("dev", file.path(dev, "x.txt"))
  fs::dir_create(file.path(producer, "_raw_alt"))
  writeLines("alt", file.path(producer, "_raw_alt", "y.txt"))
  producer
}

.test_project_consumer <- function(base, remote, content) {
  consumer <- file.path(base, "consumer")
  fs::dir_create(file.path(consumer, "inputs"))
  yaml::write_yaml(
    list(
      directories = list(`raw-data` = list(path = "inputs")),
      remotes = list(project = list(analysis = remote)),
      build = list(source = list(analysis = list(content = content)))
    ),
    file.path(consumer, "_projr.yml")
  )
  writeLines("0.0.1-1", file.path(consumer, "VERSION"))
  consumer
}

.test_project_fetch <- function() {
  .source_install(.source_plan(withr::local_tempdir()))
}

test_that("a project remote maps a producer's output build into our raw data", {
  skip_if(.is_test_select())
  base <- withr::local_tempdir()
  .test_project_producer(base)
  consumer <- .test_project_consumer(
    base,
    list(path = "../producer"),
    list(`raw-data` = "output")
  )
  usethis::with_project(consumer, quiet = TRUE, force = TRUE, {
    .test_project_fetch()
    expect_identical(readLines(file.path("inputs", "x.txt")), "built")
    record <- .source_record_read("raw-data")
    expect_identical(record$remote, "project:analysis")
    expect_identical(record$from, "output")
    expect_identical(record$version, "v0.1.0")
    expect_match(
      paste(.buildlog_get_sources(), collapse = "\n"),
      "from: output"
    )
  })
})

test_that("a dev-stage project remote copies the producer's dev build", {
  skip_if(.is_test_select())
  base <- withr::local_tempdir()
  producer <- .test_project_producer(base)
  consumer <- .test_project_consumer(
    base,
    list(path = "../producer", stage = "dev"),
    list(`raw-data` = "output")
  )
  usethis::with_project(consumer, quiet = TRUE, force = TRUE, {
    withr::local_envvar(PROJR_PROFILE = "")
    .test_project_fetch()
    expect_identical(readLines(file.path("inputs", "x.txt")), "dev")
    record <- .source_record_read("raw-data")
    expect_identical(record$version, "v0.1.0-1")
    expect_match(record$snapshot, "^[0-9a-f]{64}$")
    expect_true(file.exists(file.path(
      producer,
      ".projr",
      "v0.1.0-1",
      "output",
      "x.txt"
    )))

    # The remote's profile selects the producer's configuration.
    config <- .yml_get("default")
    config$remotes$project$analysis$profile <- "alt"
    config$build$source$analysis$content <- list(`raw-data` = "raw-data")
    config$build$source$analysis$conflict <- "remote"
    config$build$source$analysis$cue <- "if-change"
    .yml_set(config)
    .test_project_fetch()
    expect_identical(readLines(file.path("inputs", "y.txt")), "alt")
    expect_identical(Sys.getenv("PROJR_PROFILE"), "")

    # A missing dev build is an error, not a fallback.
    unlink(file.path(producer, "_raw_alt"), recursive = TRUE)
    expect_error(
      .source_plan(withr::local_tempdir()),
      "no dev build of raw-data"
    )
  })
})

test_that("a dev-stage copy that no longer matches its hashes is not installed", {
  skip_if(.is_test_select())
  base <- withr::local_tempdir()
  .test_project_producer(base)
  consumer <- .test_project_consumer(
    base,
    list(path = "../producer", stage = "dev"),
    list(`raw-data` = "output")
  )
  usethis::with_project(consumer, quiet = TRUE, force = TRUE, {
    withr::local_envvar(PROJR_PROFILE = "")
    # As if x.txt changed between hashing the source and copying it.
    snapshot <- .source_dir_snapshot
    local_mocked_bindings(
      .source_dir_snapshot = function(path) {
        out <- snapshot(path)
        out$files[["x.txt"]] <- strrep("0", 32)
        out
      }
    )
    expect_error(
      .source_plan(withr::local_tempdir()),
      "changed while projr copied them"
    )
    expect_false(file.exists(file.path("inputs", "x.txt")))
  })
})

test_that("a compendium consumer can fetch a producer's first development build", {
  skip_if(.is_test_select())
  base <- withr::local_tempdir()
  producer <- .test_project_producer(base)
  unlink(file.path(producer, "VERSION"))
  path <- file.path(producer, ".projr", "dev", "output")
  fs::dir_create(path)
  writeLines("first dev output", file.path(path, "x.txt"))
  consumer <- .test_project_consumer(
    base,
    list(path = "../producer", stage = "dev"),
    list(`raw-data` = "output")
  )
  usethis::with_project(consumer, quiet = TRUE, force = TRUE, {
    .test_project_fetch()
    expect_identical(
      readLines(file.path("inputs", "x.txt")),
      "first dev output"
    )
    record <- .source_record_read("raw-data")
    expect_identical(record$version, "dev")
    expect_match(record$snapshot, "^[a-f0-9]{64}$")
  })
})

test_that("project remotes are validated and read-only", {
  skip_if(.is_test_select())
  base <- withr::local_tempdir()
  consumer <- .test_project_consumer(
    base,
    list(repo = "owner/producer", stage = "dev"),
    "raw-data"
  )
  usethis::with_project(consumer, quiet = TRUE, force = TRUE, {
    expect_error(.yml_build_check_dest(NULL), "stage dev requires path")
    config <- .yml_get("default")
    config$remotes$project$analysis <- list(path = "../p", repo = "o/r")
    .yml_set(config)
    expect_error(.yml_build_check_dest(NULL), "exactly one of path and repo")
    config$remotes$project$analysis <- list(path = "../p")
    config$build$dest <- "analysis"
    .yml_set(config)
    expect_error(.yml_build_dest_resolve(.yml_get("default")), "read-only")
  })
})
