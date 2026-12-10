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
  list(paths = paths, hashes = tools::md5sum(paths[fs::is_file(paths)]))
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
