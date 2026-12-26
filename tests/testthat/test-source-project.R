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
  dev <- file.path(producer, ".projr/staging", "v0.1.0-1", "output")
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
    expect_identical(.buildlog_get_sources()[["raw-data"]]$from, "output")
  })
})

test_that("a local project ignores a regular file at an implicit archive path", {
  base <- withr::local_tempdir()
  producer <- .test_project_producer(base)
  archive <- file.path(producer, "_archive")
  writeLines("ordinary file", archive)
  consumer <- .test_project_consumer(
    base,
    list(path = "../producer"),
    list(`raw-data` = "output")
  )
  usethis::with_project(consumer, quiet = TRUE, force = TRUE, {
    fetch <- function(pin) projr_source(version = pin, cue = "always")
    for (pin in c("0.1.0", "latest")) {
      unlink("inputs/x.txt")
      expect_true(fetch(pin))
      expect_identical(readLines("inputs/x.txt"), "built")
      expect_identical(.source_record_read("raw-data")$version, "v0.1.0")
    }
    # A recorded or configured destination at the same path must be checked.
    record <- file.path(producer, ".projr", "builds", "v0.1.0.json")
    fs::dir_create(dirname(record))
    jsonlite::write_json(
      list(
        version = "v0.1.0",
        destinations = list(
          local = list(archive = list(destination = "_archive"))
        )
      ),
      record,
      auto_unbox = TRUE
    )
    expect_error(fetch("0.1.0"), "Cannot access archive")
    unlink(record)
    cat(
      "remotes: {local: {archive: {path: _archive}}}\n",
      file = file.path(producer, "_projr.yml"),
      append = TRUE
    )
    expect_error(fetch("0.1.0"), "Cannot access archive")
    expect_identical(readLines("inputs/x.txt"), "built")
    expect_identical(readLines(archive), "ordinary file")
  })
})

test_that("a local project pin can reuse a directory from an earlier build", {
  base <- withr::local_tempdir()
  producer <- .test_project_producer(base)
  writeLines(
    c(
      "#### v0.2.0: unchanged output",
      "#### v0.1.0: build",
      "**`projr` config**",
      "",
      "```yaml",
      "directories:",
      "  output: {path: _original}",
      "```"
    ),
    file.path(producer, ".projr", "BUILDLOG.md")
  )
  consumer <- .test_project_consumer(
    base,
    list(path = "../producer"),
    list(`raw-data` = "output")
  )
  usethis::with_project(consumer, quiet = TRUE, force = TRUE, {
    for (pin in c("0.2", "0.2.0", "latest")) {
      unlink("inputs/x.txt")
      expect_true(projr_source(version = pin, cue = "always"))
      expect_identical(readLines("inputs/x.txt"), "built")
      expect_identical(.source_record_read("raw-data")$version, "v0.2.0")
    }
    store <- file.path(producer, ".projr", "manifests")
    repeated <- .manifest_store_read(store, version = "v0.1.0")
    repeated$version <- "v0.2.0"
    .manifest_store_write(repeated, store, legacy_path = NULL)
    for (pin in c("0.1", "0.1.0")) {
      unlink("inputs/x.txt")
      expect_true(projr_source(version = pin, cue = "always"))
      expect_identical(readLines("inputs/x.txt"), "built")
      expect_identical(.source_record_read("raw-data")$version, "v0.1.0")
    }
    unlink("inputs/x.txt")
    writeLines("changed", file.path(producer, "_output", "x.txt"))
    expect_error(
      projr_source(version = "0.1.0", cue = "always"),
      "No matching files"
    )
    expect_false(file.exists("inputs/x.txt"))
    writeLines("built", file.path(producer, "_output", "x.txt"))
    expect_true(file.rename(
      file.path(producer, "_output"),
      file.path(producer, "_original")
    ))
    unlink("inputs/x.txt")
    expect_true(projr_source(version = "0.2.0", cue = "always"))
    expect_identical(readLines("inputs/x.txt"), "built")
    expect_error(projr_source(version = "0.3.0"), "no completed build matching")
  })
})

test_that("a local project uses each candidate's version for paths and overlap checks", {
  base <- withr::local_tempdir()
  producer <- .test_project_producer(base)
  writeLines(
    "directories: {output: {path: _output/@version}}",
    file.path(producer, "_projr.yml")
  )
  writeLines(
    c("#### v0.2.0: unchanged output", "#### v0.1.0: build"),
    file.path(producer, ".projr", "BUILDLOG.md")
  )
  output <- file.path(producer, "_output")
  first <- file.path(output, "v0.1.0")
  second <- file.path(output, "v0.2.0")
  fs::dir_create(second)
  fs::file_move(file.path(output, "x.txt"), file.path(second, "x.txt"))
  consumer <- .test_project_consumer(
    base,
    list(path = "../producer"),
    list(`raw-data` = "output")
  )
  usethis::with_project(consumer, quiet = TRUE, force = TRUE, {
    check <- function() {
      for (pin in c("0.2.0", "latest")) {
        unlink("inputs/x.txt")
        expect_true(projr_source(version = pin, cue = "always"))
        expect_identical(readLines("inputs/x.txt"), "built")
        expect_identical(.source_record_read("raw-data")$version, "v0.2.0")
      }
    }
    # The label row is older than the path carrying the payload.
    check()
    workspace <- withr::local_tempdir()
    resolved <- .get_resolve_project(
      "analysis",
      "output",
      "0.2.0",
      workspace,
      TRUE,
      new.env()
    )
    expect_error(
      .get_install(
        resolved$sources,
        "output",
        "v0.1.0",
        resolved$producer,
        file.path(second, "nested"),
        TRUE,
        workspace
      ),
      "overlaps the source"
    )
    # The newer row repeats the old snapshot, still served at the old path.
    expect_true(file.rename(second, first))
    store <- file.path(producer, ".projr", "manifests")
    repeated <- .manifest_store_read(store, version = "v0.1.0")
    repeated$version <- "v0.2.0"
    .manifest_store_write(repeated, store, legacy_path = NULL)
    check()
    writeLines(
      c(
        "#### v0.2.0: unchanged output",
        "#### v0.1.0: build",
        "**`projr` config**",
        "",
        "```yaml",
        "directories: {output: {path: _original/@version}}",
        "```"
      ),
      file.path(producer, ".projr", "BUILDLOG.md")
    )
    for (pin in c("0.1", "0.1.0")) {
      unlink("inputs/x.txt")
      expect_true(projr_source(version = pin, cue = "always"))
      expect_identical(readLines("inputs/x.txt"), "built")
    }
    resolved <- .get_resolve_project(
      "analysis",
      "output",
      "0.1.0",
      workspace,
      TRUE,
      new.env()
    )
    expect_error(
      .get_install(
        resolved$sources,
        "output",
        "v0.1.0",
        resolved$producer,
        file.path(first, "nested"),
        TRUE,
        workspace
      ),
      "overlaps the source"
    )
  })
})

test_that("a local project finds its moved archive only after a missing payload", {
  base <- withr::local_tempdir()
  producer <- .test_project_producer(base)
  current <- file.path(base, "archive")
  previous <- file.path(base, "former-archive")
  fs::dir_create(file.path(current, "output"))
  fs::file_move(
    file.path(producer, "_output"),
    file.path(current, "output", "v0.1.0")
  )
  fs::dir_copy(
    file.path(producer, ".projr", "manifests"),
    file.path(current, "manifests")
  )
  writeLines(
    c(
      "directories: {output: {path: _output}}",
      "remotes: {local: {share: {path: ../archive}}}"
    ),
    file.path(producer, "_projr.yml")
  )
  writeLines(
    c(
      "#### v0.2.0: second output",
      "#### v0.1.0: build",
      "**`projr` config**",
      "",
      "```yaml",
      "directories: {output: {path: _output}}",
      "remotes: {local: {share: {path: ../former-archive}}}",
      "```"
    ),
    file.path(producer, ".projr", "BUILDLOG.md")
  )
  consumer <- .test_project_consumer(
    base,
    list(path = "../producer"),
    list(`raw-data` = "output")
  )
  usethis::with_project(consumer, quiet = TRUE, force = TRUE, {
    fetch <- function(pin) {
      projr_source(version = pin, cue = "always", inspect = "file")
    }
    expect_true(fetch("0.1.0"))
    expect_identical(readLines("inputs/x.txt"), "built")
    fs::dir_copy(current, previous)
    old <- file.path(previous, "output", "v0.1.0", "x.txt")
    unlink(old)
    unlink("inputs/x.txt")
    expect_true(fetch("0.1"))
    expect_identical(readLines("inputs/x.txt"), "built")
    record <- .source_record_read("raw-data")
    if (.Platform$OS.type == "unix") {
      locked <- file.path(previous, "output")
      withr::defer(Sys.chmod(locked, "0700"))
      Sys.chmod(locked, "0000")
      if (file.access(locked, 5L) != 0L) {
        expect_error(fetch("0.1.0"), "Cannot access archive")
        expect_identical(.source_record_read("raw-data"), record)
      }
      Sys.chmod(locked, "0700")
    }
    writeLines("corrupt", old)
    expect_error(fetch("0.1.0"), "hashes do not match")
    expect_identical(readLines("inputs/x.txt"), "built")
    expect_identical(.source_record_read("raw-data"), record)
    writeLines("built", old)
    writeLines("corrupt", file.path(current, "output", "v0.1.0", "x.txt"))
    unlink("inputs/x.txt")
    expect_true(fetch("0.1.0"))
    expect_identical(readLines("inputs/x.txt"), "built")
  })
})

test_that("a local project pin finds the same snapshot after layout and version changes", {
  for (layout in c(
    "flat",
    "latest",
    "content",
    "later",
    "later-docs",
    "legacy",
    "consolidated",
    "csv",
    "cas"
  )) {
    base <- withr::local_tempdir()
    producer <- .test_project_producer(base)
    store <- file.path(producer, ".projr", "manifests")
    consolidated <- layout %in% c("consolidated", "csv", "cas")
    later <- consolidated || layout %in% c("later", "later-docs", "legacy")
    dest <- if (later) "../archive/@version" else "../archive"
    original <- current <- list(path = dest)
    if (layout == "cas") {
      original$structure <- current$structure <- "cas"
    }
    if (layout == "flat") {
      current[["path-append-label"]] <- FALSE
    }
    if (layout == "latest") {
      current$structure <- "latest"
    }
    if (layout == "content") {
      original$content <- "docs"
      current$content <- "output"
    }
    config <- function(def) {
      list(
        directories = list(output = list(path = "_output")),
        remotes = list(local = list(share = def))
      )
    }
    yaml::write_yaml(config(current), file.path(producer, "_projr.yml"))
    writeLines(
      c(
        "#### v0.2.0: second",
        "#### v0.1.0: first",
        "**`projr` config**",
        "",
        "```yaml",
        yaml::as.yaml(config(original)),
        "```"
      ),
      file.path(producer, ".projr", "BUILDLOG.md")
    )
    archive <- file.path(base, "archive")
    row <- .manifest_store_read(store, version = "v0.1.0")
    if (later) {
      archive <- file.path(archive, "v0.2.0")
      first <- row
      row$version <- "v0.2.0"
      if (consolidated) {
        newer <- file.path(
          if (layout == "cas") base else archive,
          "output",
          "v0.2.0",
          "x.txt"
        )
        fs::dir_create(dirname(newer))
        writeLines("second", newer)
        row$hash <- unname(tools::md5sum(newer))
      }
      if (layout == "legacy") {
        .manifest_write(rbind(first, row), file.path(producer, "manifest.csv"))
        fs::dir_delete(store)
      } else if (layout == "later-docs") {
        # Only the destination records output at the newer version.
        .manifest_store_write(
          data.frame(label = "docs", version = "v0.2.0", fn = "", hash = ""),
          store,
          legacy_path = NULL
        )
      } else {
        .manifest_store_write(row, store, legacy_path = NULL)
      }
      if (consolidated) row <- rbind(first, row)
    }
    output <- file.path(producer, "_output")
    if (layout == "cas") {
      .cas_store_publish(archive, c(output = output), "v0.1.0")
      .cas_store_publish(archive, c(output = dirname(newer)), "v0.2.0")
      fs::dir_delete(output)
    } else {
      payload <- file.path(
        archive,
        switch(
          layout,
          flat = "v0.1.0",
          latest = "output",
          later = ,
          `later-docs` = ,
          legacy = "output/v0.2.0",
          "output/v0.1.0"
        )
      )
      fs::dir_create(dirname(payload))
      fs::file_move(output, payload)
      if (layout == "csv") {
        .manifest_write(row, file.path(archive, "manifest.csv"))
      } else {
        .manifest_store_write(
          row,
          file.path(archive, "manifests"),
          legacy_path = NULL
        )
      }
    }
    consumer <- .test_project_consumer(
      base,
      list(path = "../producer"),
      list(`raw-data` = "output")
    )
    usethis::with_project(consumer, quiet = TRUE, force = TRUE, {
      fetch <- function(pin) {
        projr_source(version = pin, cue = "always", inspect = "file")
      }
      for (pin in c("0.1", "0.1.0")) {
        unlink("inputs/x.txt")
        expect_true(fetch(pin))
        expect_identical(readLines("inputs/x.txt"), "built")
        expect_identical(.source_record_read("raw-data")$version, "v0.1.0")
      }
      if (consolidated) {
        unlink("inputs/x.txt")
        expect_true(fetch("0.2.0"))
        expect_identical(readLines("inputs/x.txt"), "second")
      }
      if (layout == "cas") {
        # A valid tree at the requested version must still agree with the producer.
        fs::dir_delete(archive)
        .cas_store_publish(archive, c(output = dirname(newer)), "v0.1.0")
        expect_error(fetch("0.1.0"), "Sources disagree")
        expect_identical(readLines("inputs/x.txt"), "second")
        expect_identical(.source_record_read("raw-data")$version, "v0.2.0")
      }
      if (layout %in% c("later", "later-docs")) {
        record <- .source_record_read("raw-data")
        writeLines("bad", file.path(payload, "x.txt"))
        expect_error(fetch("0.1.0"), "hashes do not match")
        row$hash <- unname(tools::md5sum(file.path(payload, "x.txt")))
        unlink(file.path(payload, "x.txt"))
        expect_error(fetch("0.1.0"), "No matching files")
        # Right bytes, wrong archive evidence.
        writeLines("built", file.path(payload, "x.txt"))
        fs::dir_delete(file.path(archive, "manifests"))
        .manifest_store_write(
          row,
          file.path(archive, "manifests"),
          legacy_path = NULL
        )
        expect_error(fetch("0.1.0"), "No matching files")
        expect_identical(readLines("inputs/x.txt"), "built")
        expect_identical(.source_record_read("raw-data"), record)
      }
    })
  }
})

test_that("a dev-stage project remote copies the producer's dev build", {
  base <- withr::local_tempdir()
  producer <- .test_project_producer(base)
  consumer <- .test_project_consumer(
    base,
    list(path = "../producer", stage = "dev"),
    list(`raw-data` = "output")
  )
  usethis::with_project(consumer, quiet = TRUE, force = TRUE, {
    withr::local_envvar(PROJR_PROFILE = "")
    projr_source(version = "latest")
    expect_identical(readLines(file.path("inputs", "x.txt")), "dev")
    record <- .source_record_read("raw-data")
    expect_identical(record$version, "v0.1.0-1")
    expect_match(record$snapshot, "^[0-9a-f]{64}$")
    expect_true(file.exists(file.path(
      producer,
      ".projr",
      "staging",
      "v0.1.0-1",
      "output",
      "x.txt"
    )))

    # The remote's profile selects the producer's configuration.
    config <- .yml_get("default")
    config$remotes$project$analysis$profile <- "alt"
    config$build$source$analysis$mode <- "copy"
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

test_that("a versioned raw label cannot shadow another fetch record", {
  base <- withr::local_tempdir()
  .test_project_producer(base)
  consumer <- .test_project_consumer(
    base,
    list(path = "../producer", stage = "dev"),
    list(`raw-data` = "output", `raw-data.json` = "output")
  )
  usethis::with_project(consumer, quiet = TRUE, force = TRUE, {
    config <- .yml_get("default")
    config$directories[["raw-data.json"]] <- list(path = "versioned/@version")
    .yml_set(config)

    expect_true(projr_source())
    expect_identical(readLines("inputs/x.txt"), "dev")
    expect_identical(readLines("versioned/v0.0.1-1/x.txt"), "dev")
    expect_identical(.source_record_read("raw-data")$label, "raw-data")
    expect_identical(
      .source_record_read("raw-data.json")$label,
      "raw-data.json"
    )
  })
})

test_that("development builds read a producer's selected run directly", {
  base <- withr::local_tempdir()
  producer <- .test_project_producer(base)
  yaml::write_yaml(
    list(
      directories = list(cache = list(path = "../profile-cache", projr = TRUE))
    ),
    file.path(producer, "_projr-alt.yml")
  )
  outputs <- file.path(
    withr::with_dir(
      producer,
      fs::path_abs(dirname(projr_path_get_staging_dir(profile = "alt")))
    ),
    c("v0.1.0-1", "v0.1.0-2"),
    "output"
  )
  fs::dir_create(outputs)
  writeLines("first run", file.path(outputs[[1L]], "x.txt"))
  writeLines("second run", file.path(outputs[[2L]], "x.txt"))
  consumer <- .test_project_consumer(
    base,
    list(path = "../producer", stage = "dev", profile = "alt"),
    list(`raw-data` = "output")
  )
  usethis::with_project(consumer, quiet = TRUE, force = TRUE, {
    withr::local_envvar(PROJR_PROFILE = "")
    unlink("inputs", recursive = TRUE)
    config <- .yml_get("default")
    config$directories$`raw-data`$license <- "CC-BY"
    config$build$git <- FALSE
    config$build$source$analysis$mode <- "direct"
    config$dev <- list(hooks = list(pre = "pre-hook.R"), steps = "report.R")
    .yml_set(config)
    writeLines(
      c(
        "input <- projr::projr_path_get('raw-data', 'x.txt')",
        "writeLines(readLines(input), 'from-hook.txt')",
        # Simulate the producer switching runs after the inputs were resolved.
        "writeLines('0.1.0-2', '../producer/VERSION')"
      ),
      "pre-hook.R"
    )
    writeLines(
      c(
        "input <- projr::projr_path_get('raw-data', 'x.txt')",
        "writeLines(readLines(input), 'from-script.txt')"
      ),
      "report.R"
    )

    expect_true(projr_build_dev(project = consumer))
    expect_identical(readLines("from-hook.txt"), "first run")
    expect_identical(readLines("from-script.txt"), "first run")
    expect_identical(projr_path_get_dir("raw-data", create = FALSE), "inputs")

    expect_true(projr_build_dev(project = consumer))
    expect_identical(readLines("from-hook.txt"), "second run")
    expect_identical(readLines("from-script.txt"), "second run")
    expect_false(dir.exists("inputs"))
    expect_false(fs::link_exists("inputs"))
    expect_null(.source_record_read("raw-data"))
    expect_false(any(file.exists(file.path(outputs, "LICENSE"))))

    expect_error(
      projr_build_patch("Release", project = consumer),
      "direct is for development builds"
    )
    expect_identical(readLines("VERSION"), "0.0.1-1")

    unlink("from-hook.txt")
    writeLines("file blocks the cache directory", "blocked")
    config$directories$cache <- list(path = "blocked/cache", projr = TRUE)
    .yml_set(config)
    expect_error(
      projr_build_dev(project = consumer),
      "Cannot .*blocked.*not a writable directory"
    )
    expect_false(file.exists("from-hook.txt"))
    config$directories$cache <- NULL
    .yml_set(config)

    history <- file.path(".projr", "logs", "dev", "history")
    unlink(c(history, "from-script.txt"), recursive = TRUE)
    writeLines("file blocks the build history directory", history)
    withr::with_envvar(c(PROJR_LOG_DETAILED = "FALSE"), {
      expect_error(
        projr_build_dev(project = consumer),
        "Cannot .*history.*not a writable directory"
      )
    })
    expect_false(file.exists("from-hook.txt"))
    expect_false(file.exists("from-script.txt"))
    unlink(history)

    unlink(outputs[[2L]], recursive = TRUE)
    expect_error(projr_build_dev(project = consumer), "no dev build of output")
    expect_false(file.exists("from-hook.txt"))
  })
})

test_that("standalone fetches require a copy setting for direct inputs", {
  base <- withr::local_tempdir()
  .test_project_producer(base)
  consumer <- .test_project_consumer(
    base,
    list(path = "../producer", stage = "dev"),
    list(`raw-data` = "output")
  )
  withr::local_dir(consumer)
  withr::local_envvar(PROJR_PROFILE = "")
  config <- .yml_get("default")
  config$build$source$analysis$mode <- "direct"
  .yml_set(config)

  expect_error(projr_source(), "Set mode: copy for project:analysis")
  expect_error(projr_source(remote = "analysis"), "Set mode: copy")
  expect_true(projr_source(cue = "never"))
  expect_length(list.files("inputs"), 0L)
  expect_null(.source_record_read("raw-data"))

  config$build$source$analysis$mode <- "copy"
  .yml_set(config)
  expect_true(projr_source())
  expect_identical(readLines(file.path("inputs", "x.txt")), "dev")
})

test_that("a dev-stage copy that no longer matches its hashes is not installed", {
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
  base <- withr::local_tempdir()
  producer <- .test_project_producer(base)
  unlink(file.path(producer, "VERSION"))
  path <- file.path(producer, ".projr/staging", "v0.0.0-1", "output")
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

test_that("dev sync-diff stages and verifies only the files it installs", {
  base <- withr::local_tempdir()
  producer <- .test_project_producer(base)
  output <- file.path(producer, ".projr/staging", "v0.1.0-1", "output")
  changed <- file.path(output, "x.txt")
  writeLines("untouched", file.path(output, "y.txt"))
  consumer <- .test_project_consumer(
    base,
    list(path = "../producer", stage = "dev"),
    list(`raw-data` = "output")
  )
  withr::local_dir(consumer)
  withr::local_envvar(PROJR_PROFILE = "")
  config <- .yml_get("default")
  config$build$source$analysis$cue <- "if-change"
  config$build$source$analysis$inspect <- "manifest"
  config$build$source$analysis$strategy <- "sync-diff"
  config$settings[["cache-content"]] <- TRUE
  config$remotes$local$archive <- list(path = "../offline-archive")
  .yml_set(config)

  inputs <- fs::path_real("inputs")
  empty_counts <- list(
    staged = character(),
    verified = character(),
    installed = character()
  )
  counts <- empty_counts
  hash <- .restore_build_hashes
  move <- .source_move
  record <- .source_record_write
  fail_record <- FALSE
  local_mocked_bindings(
    .restore_build_hashes = function(path, ...) {
      hashes <- hash(path, ...)
      if (startsWith(basename(dirname(path)), ".projr-source-")) {
        counts$staged <<- c(counts$staged, sort(.hash_dir_files(path)))
        counts$verified <<- c(counts$verified, names(hashes))
      }
      hashes
    },
    .source_move = function(from, to) {
      if (fs::path_has_parent(fs::path_abs(to), inputs)) {
        counts$installed <<- c(counts$installed, basename(to))
      }
      move(from, to)
    },
    .source_record_write = function(plan) {
      if (fail_record) {
        stop("planned record failure")
      }
      record(plan)
    }
  )

  both <- c("x.txt", "y.txt")
  expect_true(projr_source())
  expect_identical(
    counts,
    list(staged = both, verified = both, installed = both)
  )
  untouched <- file.path(inputs, "y.txt")
  Sys.setFileTime(untouched, as.POSIXct("2000-01-01", tz = "UTC"))
  original_mtime <- file.mtime(untouched)

  counts <- empty_counts
  expect_true(projr_source())
  expect_identical(counts, empty_counts)

  cache <- .content_cache_root()
  untouched_hash <- .source_record_read("raw-data")$files[["y.txt"]]
  untouched_object <- .content_cache_object(cache, untouched_hash)
  expect_true(file.exists(untouched_object))
  unlink(untouched_object)
  expect_false(file.exists(untouched_object))

  counts <- empty_counts
  writeLines("second version", changed)
  expect_true(projr_source())
  expect_identical(
    counts,
    list(staged = "x.txt", verified = "x.txt", installed = "x.txt")
  )
  expect_identical(readLines(file.path(inputs, "x.txt")), "second version")
  expect_identical(readLines(untouched), "untouched")
  expect_identical(file.mtime(untouched), original_mtime)
  snapshot <- .source_dir_snapshot(output)
  fetch_record <- .source_record_read("raw-data")
  expect_identical(fetch_record$files, snapshot$files)
  expect_identical(fetch_record$snapshot, snapshot$id)
  expect_true(.content_cache_matches(untouched_object, untouched_hash))

  record_path <- .source_record_path("raw-data")
  record_before <- .pub_file_bytes(record_path)
  counts <- empty_counts
  writeLines("third version", changed)
  writeLines("local edit", file.path(inputs, "x.txt"))
  expect_error(projr_source(), "local changes", class = "projr_source_conflict")
  expect_identical(counts, empty_counts)
  expect_identical(readLines(file.path(inputs, "x.txt")), "local edit")
  expect_identical(.pub_file_bytes(record_path), record_before)

  writeLines("second version", file.path(inputs, "x.txt"))
  fail_record <- TRUE
  expect_error(projr_source(), "planned record failure")
  expect_identical(readLines(file.path(inputs, "x.txt")), "second version")
  expect_identical(file.mtime(untouched), original_mtime)
  expect_identical(.pub_file_bytes(record_path), record_before)

  # The consumer's checked-out build records the second snapshot.
  .manifest_store_write(
    data.frame(
      label = "raw-data",
      version = "v0.0.1",
      fn = names(fetch_record$files),
      hash = unname(fetch_record$files)
    ),
    .manifest_project_dir(),
    legacy_path = NULL
  )
  unlink(c(inputs, producer), recursive = TRUE)
  archive_calls <- 0L
  local_mocked_bindings(.get_resolve = function(...) {
    archive_calls <<- archive_calls + 1L
    stop("archive is offline")
  })
  expect_true(projr_restore(version = "0.0.1", destination = "local:archive"))
  expect_identical(.restore_build_hashes(inputs), snapshot$files)
  expect_identical(archive_calls, 0L)
})

test_that("fetch changes only copy sources in a mixed development build", {
  base <- withr::local_tempdir()
  .test_project_producer(base)
  consumer <- .test_project_consumer(
    base,
    list(path = "../producer", stage = "dev"),
    list(`raw-data` = "output")
  )
  withr::local_dir(consumer)
  config <- .yml_get("default")
  config$directories$`raw-copy` <- list(path = "other")
  config$remotes$local$copy <- list(path = "offline")
  config$build$git <- FALSE
  config$build$source$analysis$mode <- "direct"
  config$build$source$copy <- list(content = "raw-copy", cue = "always")
  .yml_set(config)
  writeLines(
    "writeLines(readLines(projr::projr_path_get('raw-data', 'x.txt')), 'read.txt')",
    "report.R"
  )
  local_mocked_bindings(.get_resolve = function(...) {
    stop("unexpected discovery")
  })
  expect_true(projr_build_dev(project = consumer, fetch = FALSE))
  expect_identical(readLines("read.txt"), "dev")
  expect_error(projr_build_dev(project = consumer), "unexpected discovery")

  config$build$source$copy <- NULL
  config$build$source$analysis$cue <- "never"
  config$remotes$project$analysis$path <- "../offline"
  .yml_set(config)
  expect_true(projr_build_dev(
    project = consumer,
    steps = character(),
    fetch = "always"
  ))
})
