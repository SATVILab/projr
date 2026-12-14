test_that("exact pins use the producer identity with and without caching", {
  base <- withr::local_tempdir()
  project <- fs::dir_create(file.path(base, "project"))
  for (producer in c("first", "second")) {
    archive <- file.path(base, producer)
    dir <- fs::dir_create(file.path(archive, "raw-data/v1.0.0"))
    files <- file.path(dir, c("a", "b"))
    writeLines(producer, files[[1L]])
    writeLines(paste(producer, "b"), files[[2L]])
    .manifest_store_write(
      data.frame(
        label = "raw-data",
        version = "v1.0.0",
        fn = basename(files),
        hash = unname(tools::md5sum(files))
      ),
      file.path(archive, "manifests"),
      NULL
    )
    writeLines("v1.0.0", file.path(archive, "VERSION"))
  }
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    conf <- function(producer, cached, label_cache = TRUE) {
      config <- list(
        settings = list(`cache-content` = cached),
        directories = list(
          cache = list(path = "_tmp", `cache-store` = TRUE),
          `raw-data` = list(path = "inputs", cache = label_cache)
        ),
        remotes = list(
          local = list(upstream = list(path = file.path("..", producer)))
        ),
        build = list(source = "upstream")
      )
      yaml::write_yaml(config, "_projr.yml")
    }
    conf("first", TRUE)
    writeLines("v1.0.0", "VERSION")
    resolved <- .get_resolve
    calls <- 0L
    local_mocked_bindings(.get_resolve = function(...) {
      calls <<- calls + 1L
      resolved(...)
    })
    fetch <- function(...) {
      projr_source(version = "1.0.0", conflict = "error", ...)
    }
    expect_true(fetch())
    first_key <- .source_record_read("raw-data")$source_key
    expect_match(first_key, "^[0-9a-f]{64}$")
    expect_identical(readLines("inputs/a"), "first")

    previous_record <- list(
      version = "v1.0.0",
      yml = .yml_get(NULL),
      destinations = list(
        local = list(upstream = list(destination = "../first"))
      )
    )
    local_mocked_bindings(.buildlog_record = function(...) previous_record)
    # Disabling cache reads and writes leaves the same valid pin offline.
    conf("first", TRUE, label_cache = FALSE)
    expect_true(fetch())
    expect_identical(calls, 1L)
    # The title and version stay the same, but the resolved producer changes.
    conf("second", FALSE)
    expect_true(fetch())
    expect_identical(calls, 2L)
    expect_identical(readLines("inputs/a"), "second")
    second_key <- .source_record_read("raw-data")$source_key
    expect_false(identical(first_key, second_key))

    # Changing the selection also invalidates a pin.
    expect_true(fetch(label = "raw-data", files = "b"))
    expect_identical(calls, 3L)
    expect_identical(readLines("inputs/b"), "second b")
    expect_false(identical(
      .source_record_read("raw-data")$source_key,
      second_key
    ))

    # Old baselines still protect edits but need one online identity check.
    record_path <- .source_record_path("raw-data")
    legacy <- jsonlite::read_json(record_path)
    legacy$source_key <- NULL
    jsonlite::write_json(legacy, record_path, auto_unbox = TRUE)
    writeLines("edit", "inputs/b")
    expect_error(fetch(label = "raw-data", files = "b"), "local changes")
    expect_identical(readLines("inputs/b"), "edit")
    writeLines("second b", "inputs/b")
    expect_true(fetch(label = "raw-data", files = "b"))
    expect_identical(calls, 5L)
    expect_true(fetch(label = "raw-data", files = "b"))
    expect_identical(calls, 5L)
  })
})

test_that("a renamed GitHub producer and an unresolved identity invalidate a pin", {
  usethis::with_project(withr::local_tempdir(), quiet = TRUE, force = TRUE, {
    remote <- function(repo) {
      yaml::write_yaml(
        list(
          directories = list(`raw-data` = list(path = "inputs")),
          remotes = list(
            github = list(upstream = list(repo = repo, tag = "archive"))
          ),
          build = list(
            source = list(upstream = list(version = "1.0.0", cue = "if-change"))
          )
        ),
        "_projr.yml"
      )
      .yml_build_source_get(NULL)[["github:upstream"]]
    }
    fs::dir_create("inputs")
    writeLines("unchanged", "inputs/a")
    writeLines("v1.0.0", "VERSION")
    source <- remote("first/study")
    local <- .source_hashes(source)
    key <- .source_identity_key(source, "raw-data", "v1.0.0")
    .source_record_write(list(
      label = "raw-data",
      remote = "github:upstream",
      version = "v1.0.0",
      source_key = key,
      identity = .source_origin_key(source, "raw-data"),
      write = "a",
      files = local[["raw-data"]]
    ))
    expect_identical(
      .source_offline_status(source, "github:upstream", local),
      "pinned"
    )
    expect_null(.source_offline_status(
      remote("second/study"),
      "github:upstream",
      local
    ))
    renamed <- remote("second/study")
    renamed$cue <- "never"
    expect_match(
      .source_reuse(list(`github:upstream` = renamed))$`raw-data`$mismatch,
      "different location"
    )
    local_mocked_bindings(.source_identity_key = function(...) NULL)
    expect_null(.source_offline_status(
      remote("first/study"),
      "github:upstream",
      local
    ))
  })
})

test_that("unsafe cache object links fail closed before archive fallback", {
  skip_on_os("windows")
  usethis::with_project(withr::local_tempdir(), quiet = TRUE, force = TRUE, {
    writeLines("settings: {cache-content: true}", "_projr.yml")
    writeLines("input", "seed")
    files <- c(seed = unname(tools::md5sum("seed")))
    root <- .content_cache_root()
    .content_cache_put(root, ".", files)
    object <- .content_cache_object(root, files[[1L]])
    unlink(object)
    expect_true(file.symlink(.path_get("seed"), object))
    expect_error(
      .content_cache_stage(root, tempfile(), files),
      class = "projr_content_cache_unsafe"
    )
  })
})
