.test_direct_local_publish <- function(archive, version, payload) {
  .manifest_store_write(
    data.frame(
      label = "output",
      version = version,
      hash = unname(tools::md5sum(file.path(payload, "value.txt"))),
      fn = "value.txt"
    ),
    file.path(archive, "manifests"),
    legacy_path = NULL
  )
  writeLines(version, file.path(archive, "VERSION"))
}

.test_direct_local_report <- function(base, mode, structure, version) {
  root <- file.path(base, mode)
  fs::dir_create(root)
  yaml::write_yaml(
    list(
      directories = list(`raw-data` = list(path = "inputs", license = "CC-BY")),
      remotes = list(
        local = list(
          upstream = list(path = "../archive", structure = structure)
        )
      ),
      build = list(
        git = FALSE,
        source = list(
          upstream = list(
            mode = mode,
            version = version,
            content = list(`raw-data` = "output"),
            cue = "if-change"
          )
        )
      ),
      dev = list(scripts = "report.R", hooks = list(pre = "hook.R"))
    ),
    file.path(root, "_projr.yml")
  )
  writeLines(
    c(
      "path <- projr::projr_path_get('raw-data', 'value.txt', format = 'absolute')",
      "writeLines(as.character(fs::path_real(path)), 'report-path.txt')",
      "writeLines(readLines(path), 'result.txt')"
    ),
    file.path(root, "report.R")
  )
  writeLines(
    "writeLines(projr::projr_path_get_dir('raw-data', format = 'absolute'), 'hook-path.txt')",
    file.path(root, "hook.R")
  )
  root
}

.test_direct_local_inventory <- function(archive) {
  paths <- fs::dir_ls(archive, all = TRUE, recurse = TRUE)
  list(
    paths = paths,
    hashes = tools::md5sum(paths[fs::is_file(paths)]),
    permissions = file.info(paths)$mode
  )
}

test_that("direct local archives resolve a pinned build with an older payload", {
  skip_if(.is_test_select())
  withr::local_envvar(c(PROJR_LOG_DETAILED = "TRUE"))
  base <- withr::local_tempdir()
  archive <- file.path(base, "archive")
  first <- file.path(archive, "output", "v0.1.0")
  latest <- file.path(archive, "output", "v0.3.0")
  fs::dir_create(c(first, latest))
  writeLines("unchanged in v0.2.0", file.path(first, "value.txt"))
  writeLines("new publication", file.path(latest, "value.txt"))
  .test_direct_local_publish(archive, "v0.1.0", first)
  .test_direct_local_publish(archive, "v0.2.0", first)
  .test_direct_local_publish(archive, "v0.3.0", latest)
  before <- .test_direct_local_inventory(archive)

  copy <- .test_direct_local_report(base, "copy", "archive", "0.2.0")
  direct <- .test_direct_local_report(base, "direct", "archive", "0.2.0")
  expect_true(projr_build_dev(project = copy))
  expect_true(projr_build_dev(project = direct))
  expect_identical(
    readLines(file.path(direct, "result.txt")),
    "unchanged in v0.2.0"
  )
  expect_identical(
    tools::md5sum(file.path(direct, "result.txt")) |> unname(),
    tools::md5sum(file.path(copy, "result.txt")) |> unname()
  )
  expect_identical(
    readLines(file.path(direct, "hook-path.txt")),
    as.character(fs::path_real(first))
  )
  expect_identical(
    readLines(file.path(direct, "report-path.txt")),
    as.character(fs::path_real(file.path(first, "value.txt")))
  )
  withr::with_dir(direct, {
    expect_true(any(grepl(
      "Reading raw-data directly from local:upstream at v0.2.0:",
      readLines(.log_file_get_current("dev")),
      fixed = TRUE
    )))
  })
  expect_true(file.exists(file.path(copy, "inputs", "value.txt")))
  expect_false(file.exists(file.path(direct, "inputs")))
  expect_identical(.test_direct_local_inventory(archive), before)

  unlink(first, recursive = TRUE)
  markers <- file.path(direct, c("hook-path.txt", "result.txt"))
  unlink(markers)
  expect_error(
    projr_build_dev(project = direct),
    "Cannot read direct input output"
  )
  expect_false(any(file.exists(markers)))
})

test_that("direct latest sources must use an unpinned label directory", {
  skip_if(.is_test_select())
  base <- withr::local_tempdir()
  report <- .test_direct_local_report(base, "direct", "latest", "latest")
  withr::local_dir(report)
  config <- .yml_get("default")
  config$remotes$local$upstream$"path-append-label" <- FALSE
  .yml_set(config)
  expect_error(.yml_build_source_get(), "requires path-append-label: true")

  config$remotes$local$upstream$"path-append-label" <- TRUE
  config$build$source$upstream$version <- "0.2.0"
  .yml_set(config)
  expect_error(.yml_build_source_get(), "requires version: latest")

  config$remotes$local$upstream$structure <- "archive"
  .yml_set(config)
  expect_identical(.yml_build_source_get()[["local:upstream"]]$version, "0.2.0")
})

test_that("direct latest sources follow each completed local publication", {
  skip_if(.is_test_select())
  base <- withr::local_tempdir()
  archive <- file.path(base, "archive")
  payload <- file.path(archive, "output")
  fs::dir_create(payload)
  file <- file.path(payload, "value.txt")
  writeLines("first publication", file)
  .test_direct_local_publish(archive, "v0.1.0", payload)
  before <- .test_direct_local_inventory(archive)

  copy <- .test_direct_local_report(base, "copy", "latest", "latest")
  direct <- .test_direct_local_report(base, "direct", "latest", "latest")
  expect_true(projr_build_dev(project = copy))
  expect_true(projr_build_dev(project = direct))
  expect_identical(
    readLines(file.path(direct, "result.txt")),
    "first publication"
  )
  expect_identical(
    tools::md5sum(file.path(direct, "result.txt")) |> unname(),
    tools::md5sum(file.path(copy, "result.txt")) |> unname()
  )
  expect_identical(.test_direct_local_inventory(archive), before)

  writeLines("second publication", file)
  .test_direct_local_publish(archive, "v0.2.0", payload)
  before <- .test_direct_local_inventory(archive)
  expect_true(projr_build_dev(project = direct))
  expect_true(projr_build_dev(project = copy))
  expect_identical(
    readLines(file.path(direct, "result.txt")),
    "second publication"
  )
  expect_identical(
    tools::md5sum(file.path(direct, "result.txt")) |> unname(),
    tools::md5sum(file.path(copy, "result.txt")) |> unname()
  )
  expect_true(file.exists(file.path(copy, "inputs", "value.txt")))
  expect_false(file.exists(file.path(direct, "inputs")))
  expect_identical(.test_direct_local_inventory(archive), before)

  markers <- file.path(direct, c("hook-path.txt", "result.txt"))
  unlink(markers)
  claim <- file.path(archive, ".projr", "build.lock")
  fs::dir_create(dirname(claim))
  writeLines("ongoing publication", claim)
  expect_error(projr_build_dev(project = direct), "publication claim")
  expect_false(any(file.exists(markers)))
  unlink(claim)

  unlink(payload, recursive = TRUE)
  expect_error(
    projr_build_dev(project = direct),
    "Cannot read direct input output"
  )
  expect_false(any(file.exists(markers)))
})

test_that("direct local file inspection rejects changed bytes before building", {
  skip_if(.is_test_select())
  for (structure in c("archive", "latest")) {
    base <- withr::local_tempdir()
    archive <- file.path(base, "archive")
    payload <- file.path(archive, "output")
    if (structure == "archive") {
      payload <- file.path(payload, "v0.1.0")
    }
    fs::dir_create(payload)
    path <- file.path(payload, "value.txt")
    writeLines("original", path)
    .test_direct_local_publish(archive, "v0.1.0", payload)
    writeLines("modified", path)

    direct <- .test_direct_local_report(base, "direct", structure, "latest")
    expect_true(projr_build_dev(project = direct))
    expect_identical(readLines(file.path(direct, "result.txt")), "modified")

    withr::with_dir(direct, {
      config <- .yml_get("default")
      config$build$source$upstream$inspect <- "file"
      .yml_set(config)
    })
    markers <- file.path(
      direct,
      c("hook-path.txt", "report-path.txt", "result.txt")
    )
    unlink(markers)
    expect_error(projr_build_dev(project = direct), "hash_mismatch: 1")
    expect_false(any(file.exists(markers)))
  }
})

.test_direct_local_pair <- function(base, structure, versions) {
  report <- .test_direct_local_report(base, "direct", structure, versions[[1L]])
  withr::with_dir(report, {
    config <- .yml_get("default")
    config$directories[["raw-second"]] <- list(path = "second-inputs")
    config$remotes$local$second <- config$remotes$local$upstream
    config$remotes$local$second$path <- file.path(base, "archive")
    config$build$source$upstream$inspect <- "file"
    config$build$source$second <- config$build$source$upstream
    config$build$source$second$version <- versions[[2L]]
    config$build$source$second$content <- list(`raw-second` = "output")
    .yml_set(config)
    writeLines(
      c(
        "read_input <- function(label) {",
        "  readLines(projr::projr_path_get(label, 'value.txt', format = 'absolute'))",
        "}",
        "writeLines(c(read_input('raw-data'), read_input('raw-second')), 'result.txt')"
      ),
      "report.R"
    )
  })
  report
}

test_that("direct inputs reject a publication between reads of the same latest archive", {
  skip_if(.is_test_select())
  base <- withr::local_tempdir()
  archive <- file.path(base, "archive")
  payload <- file.path(archive, "output")
  fs::dir_create(payload)
  publish <- function(version, value) {
    release <- .pub_claim("local", archive)
    on.exit(release())
    .pub_advance_generation("local", archive)
    writeLines(value, file.path(payload, "value.txt"))
    .test_direct_local_publish(archive, version, payload)
  }
  publish("v0.1.0", "first publication")
  report <- .test_direct_local_pair(base, "latest", c("latest", "latest"))
  report_before <- .test_direct_local_inventory(report)

  archive_after_publish <- NULL
  versions <- character()
  resolve <- .source_direct_local
  local_mocked_bindings(.source_direct_local = function(source, ref) {
    plan <- resolve(source, ref)
    versions <<- c(versions, plan$version)
    if (length(versions) == 1L) {
      publish("v0.2.0", "second publication")
      archive_after_publish <<- .test_direct_local_inventory(archive)
    }
    plan
  })

  expect_error(
    projr_build_dev(project = report),
    "archive changed while it was being read",
    class = "projr_publication_conflict"
  )
  expect_identical(versions, c("v0.1.0", "v0.2.0"))
  expect_identical(.test_direct_local_inventory(report), report_before)
  expect_false(any(file.exists(file.path(
    report,
    c("hook-path.txt", "result.txt", "inputs", "second-inputs")
  ))))
  expect_identical(.test_direct_local_inventory(archive), archive_after_publish)

  expect_true(projr_build_dev(project = report))
  expect_identical(
    readLines(file.path(report, "result.txt")),
    rep("second publication", 2L)
  )
  expect_false(any(file.exists(file.path(
    report,
    c("inputs", "second-inputs")
  ))))
  expect_identical(.test_direct_local_inventory(archive), archive_after_publish)
})

test_that("direct inputs can pin different retained versions of one archive", {
  skip_if(.is_test_select())
  base <- withr::local_tempdir()
  archive <- file.path(base, "archive")
  first <- file.path(archive, "output", "v0.1.0")
  second <- file.path(archive, "output", "v0.2.0")
  fs::dir_create(c(first, second))
  writeLines("first publication", file.path(first, "value.txt"))
  writeLines("second publication", file.path(second, "value.txt"))
  .test_direct_local_publish(archive, "v0.1.0", first)
  .test_direct_local_publish(archive, "v0.2.0", second)
  fs::dir_create(file.path(archive, ".projr"))
  .pub_advance_generation("local", archive)
  archive_before <- .test_direct_local_inventory(archive)
  report <- .test_direct_local_pair(base, "archive", c("0.1.0", "0.2.0"))

  expect_true(projr_build_dev(project = report))
  expect_identical(
    readLines(file.path(report, "result.txt")),
    c("first publication", "second publication")
  )
  expect_false(any(file.exists(file.path(
    report,
    c("inputs", "second-inputs")
  ))))
  expect_identical(.test_direct_local_inventory(archive), archive_before)

  markers <- file.path(report, c("hook-path.txt", "result.txt"))
  unlink(markers)
  second_value <- file.path(second, "value.txt")
  for (invalid in c("missing", "hash_mismatch: 1")) {
    if (invalid == "missing") {
      unlink(second_value)
    } else {
      writeLines("modified", second_value)
    }
    archive_before <- .test_direct_local_inventory(archive)
    expect_error(projr_build_dev(project = report), invalid)
    expect_false(any(file.exists(c(
      markers,
      file.path(report, c("inputs", "second-inputs"))
    ))))
    expect_identical(.test_direct_local_inventory(archive), archive_before)
  }
})
