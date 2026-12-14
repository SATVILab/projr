.test_reuse_project <- function(cache = FALSE, group = TRUE) {
  root <- withr::local_tempdir(.local_envir = parent.frame())
  withr::local_dir(root, .local_envir = parent.frame())
  for (name in c("first", "second")) {
    dir <- fs::dir_create(file.path(name, "output/v1.0.0/bundle"))
    files <- file.path(dir, c("a.csv", "b.csv"))
    writeLines(paste(name, "a"), files[1])
    writeLines(paste(name, "b"), files[2])
    .manifest_store_write(
      data.frame(
        label = "output",
        version = "v1.0.0",
        fn = file.path("bundle", basename(files)),
        hash = unname(tools::md5sum(files))
      ),
      file.path(name, "manifests"),
      NULL
    )
    writeLines("v1.0.0", file.path(name, "VERSION"))
  }
  label <- if (group) "files-raw" else "raw-data"
  selection <- list(
    version = "1.0.0",
    content = stats::setNames(
      list(list(from = "output", root = "bundle")),
      label
    )
  )
  config <- list(
    remotes = list(
      local = list(
        sample = list(path = "first"),
        full = list(path = "second"),
        archive = list(path = "published")
      )
    ),
    settings = list(`cache-content` = cache),
    build = list(
      git = FALSE,
      steps = list(),
      source = list(sample = selection),
      dest = "archive"
    )
  )
  if (group) {
    config$files <- list(raw = "a.csv")
  } else {
    config$directories <- list(`raw-data` = list(path = "inputs"))
  }
  yaml::write_yaml(config, "_projr.yml")
  config
}

.test_reuse_pin <- function(cache) {
  config <- .test_reuse_project(cache)
  projr_source()
  expect_identical(readLines("a.csv"), "first a")
  expect_false(file.exists("b.csv"))
  config$files$raw <- c("a.csv", "b.csv")
  .yml_set(config)
  if (cache) {
    expect_true(file.rename("first", "offline"))
  }
  projr_source()
  expect_identical(readLines("b.csv"), "first b")
  record <- .source_record_read("files-raw")
  expect_identical(unlist(record$receiver), c("a.csv", "b.csv"))
  expect_identical(unlist(record$written), "b.csv")
  expect_setequal(names(record$files), config$files$raw)
  if (!cache) {
    expect_true(file.rename("first", "offline"))
  }
  expect_true(projr_source())
  expect_true(file.rename("offline", "first"))

  config$files$raw <- "a.csv"
  .yml_set(config)
  projr_source()
  expect_identical(readLines("b.csv"), "first b")
  expect_identical(names(.source_record_read("files-raw")$files), "a.csv")
  config$files$raw <- c("a.csv", "b.csv")
  config$build$source$sample$content$`files-raw`$files <- c("*.csv", "!a.csv")
  config$build$source$sample$cue <- "if-change"
  .yml_set(config)
  writeLines("local edit", "a.csv")
  if (cache) {
    expect_true(file.rename("first", "offline"))
  }
  projr_build_patch(project = getwd())
  expect_identical(readLines("a.csv"), "local edit")
  expect_identical(list.files("published/files-raw/v0.0.1"), "b.csv")
  first <- projr_manifest_file_history("b.csv", label = "files-raw")
  expect_identical(first$fn, "b.csv")
  config$build$source$sample$content$`files-raw`$files <- "a*.csv"
  .yml_set(config)
  expect_error(projr_source(), "local changes")
  projr_source(conflict = "remote")
  expect_identical(readLines("a.csv"), "first a")
  expect_identical(readLines("b.csv"), "first b")
  projr_build_patch(project = getwd())
  expect_identical(list.files("published/files-raw/v0.0.2"), "a.csv")
  expect_identical(list.files("published/files-raw/v0.0.1"), "b.csv")
}

test_that("a pinned file group tracks both selectors and publishes only selected files", {
  .test_reuse_pin(FALSE)
})

test_that("cached source manifests can fill an expanded group offline", {
  .test_reuse_pin(TRUE)
})

test_that("partial fetches preserve the previous origin and baseline for kept files", {
  config <- .test_reuse_project()
  projr_source()
  writeLines("local edit", "a.csv")
  config$files$raw <- c("a.csv", "b.csv")
  names(config$build$source) <- "full"
  .yml_set(config)
  read_label <- .get_local_label
  fetched <- NULL
  local_mocked_bindings(.get_local_label = function(
    source,
    producer,
    label,
    version,
    snap,
    ...
  ) {
    fetched <<- snap$fetch
    read_label(source, producer, label, version, snap, ...)
  })
  expect_warning(
    projr_build_patch(project = getwd()),
    "a.csv.*local:sample.*local:full.*if-empty"
  )
  expect_identical(readLines("a.csv"), "local edit")
  expect_identical(readLines("b.csv"), "second b")
  expect_identical(fetched, "bundle/b.csv")
  fetch <- .source_record_read("files-raw")
  expect_identical(unlist(fetch$written), "b.csv")
  sources <- projr_buildlog()$raw_sources$`files-raw`
  expect_true(sources$fetched)
  expect_identical(unlist(sources$written), "b.csv")
  expect_identical(unlist(sources$reused), "a.csv")
  expect_identical(sources$configured_remote, "local:full")
  expect_identical(sources$file_sources$a.csv$remote, "local:sample")
  expect_identical(sources$file_sources$b.csv$remote, "local:full")
  expect_match(sources$mismatch, "a.csv")
  record <- .pub_file_bytes(.source_record_path("files-raw"))
  expect_warning(
    projr_build_dev(project = getwd()),
    "a.csv.*local:sample.*local:full"
  )
  expect_identical(.pub_file_bytes(.source_record_path("files-raw")), record)
  expect_error(projr_source(), "local changes")
  writeLines("first a", "a.csv")
  expect_true(projr_source())
  expect_identical(readLines("a.csv"), "second a")
})

test_that("a manual group member has unknown history after a partial fetch", {
  config <- .test_reuse_project()
  config$files$raw <- c("a.csv", "b.csv")
  .yml_set(config)
  writeLines("manual", "a.csv")
  expect_no_warning(projr_build_dev(project = getwd()))
  expect_identical(readLines("a.csv"), "manual")
  expect_identical(readLines("b.csv"), "first b")
  config$build$source$sample$cue <- "never"
  config$build$source$sample$version <- "2.0.0"
  .yml_set(config)
  expect_warning(
    projr_build_patch(project = getwd()),
    "b.csv.*v1.0.0.*2.0.0.*never"
  )
  sources <- projr_buildlog()$raw_sources$`files-raw`
  expect_false(sources$fetched)
  expect_identical(sources$skip_reason, "never")
  expect_identical(sources$requested_version, "2.0.0")
  expect_null(sources$file_sources$a.csv)
  expect_false(any(grepl("a.csv", sources$mismatch)))
})

test_that("profile changes warn only for the same resolved input location", {
  config <- .test_reuse_project(group = FALSE)
  expect_no_warning(projr_build_dev(project = getwd()))
  writeLines("edit", "inputs/a.csv")
  expect_no_warning(projr_build_patch(project = getwd()))
  record <- .pub_file_bytes(.source_record_path("raw-data"))
  writeLines("remotes: {local: {sample: {path: second}}}", "_projr-other.yml")
  writeLines(
    c(
      "directories: {raw-data: {path: manual}}",
      "remotes: {local: {sample: {path: second}}}"
    ),
    "_projr-manual.yml"
  )
  dir.create("manual")
  writeLines("untracked", "manual/a.csv")
  expect_no_warning(projr_build_dev(
    project = getwd(),
    profile = "manual"
  ))
  expect_output(
    preview <- projr_build_plan("dev", profile = "other"),
    "different location.*if-empty"
  )
  expect_match(preview$sources[["raw-data"]]$mismatch, "different location")
  expect_warning(
    projr_build_dev(project = getwd(), profile = "other"),
    "different location.*if-empty"
  )
  expect_warning(
    projr_build_patch(project = getwd(), profile = "other"),
    "different location.*if-empty"
  )
  expect_identical(readLines("inputs/a.csv"), "edit")
  expect_identical(.pub_file_bytes(.source_record_path("raw-data")), record)
  expect_identical(
    projr_buildlog()$raw_sources$`raw-data`$skip_reason,
    "if-empty"
  )
  config$build$source$sample$version <- "1.2"
  .yml_set(config)
  local_mocked_bindings(
    .get_resolve = function(...) stop("unexpected remote read"),
    .hash_file = function(...) stop("unexpected hash"),
    .source_local_hashes = function(...) stop("unexpected hashes")
  )
  source <- .yml_build_source_get()
  expect_match(.source_reuse(source)$`raw-data`$mismatch, "v1.0.0.*1.2")
  expect_identical(
    .source_plan(withr::local_tempdir())$`raw-data`$status,
    "present"
  )
})

test_that("if-empty leaves a file created after planning intact", {
  .test_reuse_project()
  plan <- .source_plan(withr::local_tempdir())
  writeLines("arrived", "a.csv")
  expect_error(.source_install(plan), "appeared during the fetch")
  expect_identical(readLines("a.csv"), "arrived")
  expect_null(.source_record_read("files-raw"))
})

test_that("disabled alternatives cannot filter a different source's published inputs", {
  config <- .test_reuse_project()
  config$files$raw <- c("a.csv", "b.csv")
  sample <- config$build$source$sample
  full <- sample
  sample$cue <- "never"
  sample$content[["files-raw"]]$files <- "a.csv"
  full$cue <- "if-change"
  full$content[["files-raw"]]$files <- "b.csv"
  config$build$source <- list(sample = sample, full = full)
  .yml_set(config)
  expect_identical(
    .source_reuse(.build_sources(FALSE))[["files-raw"]]$configured_remote,
    "local:full"
  )
  expect_true(projr_build_patch(project = getwd()))
  expect_identical(
    readLines("published/files-raw/v0.0.1/b.csv"),
    "second b"
  )
  expect_false(file.exists("published/files-raw/v0.0.1/a.csv"))
  config$build$source <- rev(config$build$source)
  .yml_set(config)
  expect_identical(
    .source_reuse(.yml_build_source_get())[["files-raw"]]$configured_remote,
    "local:full"
  )
  expect_identical(
    unname(.build_file_groups("raw")[["files-raw"]]$paths),
    "b.csv"
  )
})

test_that("kept directory files retain their actual source in the build record", {
  config <- .test_reuse_project(group = FALSE)
  projr_source()
  names(config$build$source) <- "full"
  .yml_set(config)
  for (path in c("inputs/a.csv", "inputs/b.csv")) {
    writeLines("edited", path)
  }
  projr_source(conflict = "local", cue = "if-change")
  expect_warning(
    projr_build_patch(project = getwd()),
    "local:sample.*local:full"
  )
  entry <- projr_buildlog()$raw_sources[["raw-data"]]
  expect_identical(entry$configured_remote, "local:full")
  expect_identical(entry$file_sources$a.csv$remote, "local:sample")
  expect_identical(entry$file_sources$b.csv$remote, "local:sample")
  expect_null(entry$snapshot)
})

test_that("late edits made during a transfer survive installation and rollback", {
  config <- .test_reuse_project(group = FALSE)
  projr_source()
  names(config$build$source) <- "full"
  config$build$source$full$cue <- "if-change"
  .yml_set(config)
  record <- .pub_file_bytes(.source_record_path("raw-data"))
  plan <- .source_plan(withr::local_tempdir())
  writeLines("late edit", "inputs/b.csv")
  expect_error(.source_install(plan), "changed during the fetch")
  expect_identical(readLines("inputs/a.csv"), "first a")
  expect_identical(readLines("inputs/b.csv"), "late edit")
  expect_identical(.pub_file_bytes(.source_record_path("raw-data")), record)
})

test_that("development fetch overrides preserve pinned selections and local edits", {
  config <- .test_reuse_project()
  config$directories <- list(`raw-data` = list(path = "inputs"))
  archived <- config$build
  archived$source$sample$content[["files-raw"]]$files <- "a.csv"
  archived$source$full <- list(
    version = "1.0.0",
    content = list(`raw-data` = list(from = "output", root = "bundle"))
  )
  config$build$source <- list()
  .yml_set(config)
  yaml::write_yaml(list(build = archived), "_projr-archived.yml")
  run <- function(...) {
    projr_build_dev(project = getwd(), profile = "archived", ...)
  }
  expect_true(run())
  expect_identical(readLines("inputs/b.csv"), "second b")
  expect_identical(readLines("a.csv"), "first a")
  expect_false(file.exists("b.csv"))

  writeLines("edited", "a.csv")
  unlink("inputs/a.csv")
  config$files$raw <- c("a.csv", "b.csv")
  .yml_set(config)
  archived$source$sample$content[["files-raw"]]$files <- "*.csv"
  archived$source$sample$cue <- "never"
  yaml::write_yaml(list(build = archived), "_projr-archived.yml")
  expect_true(run(fetch = "if-empty"))
  expect_identical(readLines("a.csv"), "edited")
  expect_identical(readLines("b.csv"), "first b")
  expect_false(file.exists("inputs/a.csv"))
  expect_error(run(fetch = "always"), "local changes")
  expect_identical(readLines("a.csv"), "edited")
  writeLines("first a", "a.csv")
  expect_true(run(fetch = "if-change"))
  expect_identical(readLines("inputs/a.csv"), "second a")

  local_mocked_bindings(.get_resolve = function(...) {
    stop("unexpected discovery")
  })
  expect_true(run(fetch = TRUE))
  expect_true(run())
  archived$source$sample$version <- "2.0.0"
  archived$source$sample$cue <- "always"
  yaml::write_yaml(list(build = archived), "_projr-archived.yml")
  expect_warning(
    expect_warning(run(fetch = FALSE), "a.csv.*v1.0.0.*2.0.0.*never"),
    "b.csv.*v1.0.0.*2.0.0.*never"
  )
  expect_error(run(), "unexpected discovery")
})

test_that("fetch overrides leave pre-hooks active with an empty source selection", {
  config <- .test_reuse_project(group = FALSE)
  config$build$source <- list()
  config$dev <- list(hooks = list(pre = "restore.R"))
  .yml_set(config)
  writeLines("writeLines('restored', 'ran.txt')", "restore.R")
  expect_true(projr_build_dev(project = getwd(), fetch = FALSE))
  expect_identical(readLines("ran.txt"), "restored")
  expect_false(file.exists("inputs/a.csv"))
})

test_that("fetch rejects remote names and invalid cues before build writes", {
  project <- withr::local_tempdir()
  for (invalid in list("sample", "never", NULL, NA, 1, c(TRUE, FALSE))) {
    expect_error(
      projr_build_dev(project = project, fetch = invalid),
      "fetch must"
    )
  }
  expect_length(list.files(project, all.files = TRUE, no.. = TRUE), 0L)
})

test_that("a failed install keeps concurrent edits and its rollback backup", {
  config <- .test_reuse_project(group = FALSE)
  projr_source()
  names(config$build$source) <- "full"
  config$build$source$full$cue <- "if-change"
  .yml_set(config)
  plan <- .source_plan(withr::local_tempdir())
  local_mocked_bindings(.source_record_write = function(plan) {
    writeLines("edited during install", "inputs/a.csv")
    stop("record failed")
  })
  expect_warning(
    expect_error(.source_install(plan), "record failed"),
    "Original retained"
  )
  expect_identical(readLines("inputs/a.csv"), "edited during install")
  expect_identical(readLines("inputs/b.csv"), "first b")
  .source_stages_reclaim(".projr/staging")
  backups <- list.files(
    ".projr/staging",
    all.files = TRUE,
    recursive = TRUE,
    full.names = TRUE
  )
  expect_length(backups, 1L)
  expect_identical(readLines(backups), "first a")
})

test_that("saves during input verification survive both install and rollback", {
  for (phase in c("install", "rollback")) {
    local({
      config <- .test_reuse_project(group = FALSE)
      projr_source()
      names(config$build$source) <- "full"
      config$build$source$full$cue <- "if-change"
      .yml_set(config)
      plan <- .source_plan(withr::local_tempdir())
      check <- .source_file_matches
      trigger <- if (phase == "install") "first a" else "second a"
      local_mocked_bindings(
        .source_file_matches = function(path, expected) {
          matches <- check(path, expected)
          if (identical(readLines(path), trigger)) {
            writeLines("saved meanwhile", "inputs/a.csv")
          }
          matches
        },
        .source_record_write = function(plan) stop("record failed")
      )
      expect_warning(
        expect_error(
          .source_install(plan),
          if (phase == "install") "inputs/a.csv" else "record failed"
        ),
        "Original retained"
      )
      expect_identical(readLines("inputs/a.csv"), "saved meanwhile")
      expect_identical(readLines("inputs/b.csv"), "first b")
      backups <- list.files(
        ".projr/staging",
        all.files = TRUE,
        recursive = TRUE,
        full.names = TRUE
      )
      expect_length(backups, 1L)
      expect_identical(readLines(backups), "first a")
    })
  }
})

test_that("a replaced input directory cannot redirect installation or rollback", {
  skip_on_os("windows")
  config <- .test_reuse_project(group = FALSE)
  elsewhere <- withr::local_tempdir()
  plan <- .source_plan(withr::local_tempdir())
  expect_true(file.symlink(elsewhere, "inputs"))
  expect_error(.source_install(plan), "link")
  expect_length(list.files(elsewhere), 0L)
  unlink("inputs")

  projr_source()
  names(config$build$source) <- "full"
  config$build$source$full$cue <- "if-change"
  .yml_set(config)
  plan <- .source_plan(withr::local_tempdir())
  local_mocked_bindings(.source_record_write = function(plan) {
    expect_true(file.rename("inputs", "previous"))
    expect_true(all(file.copy(
      list.files("previous", full.names = TRUE),
      elsewhere
    )))
    expect_true(file.symlink(elsewhere, "inputs"))
    stop("record failed")
  })
  expect_warning(
    expect_warning(
      expect_error(.source_install(plan), "record failed"),
      "Original retained"
    ),
    "Original retained"
  )
  expect_identical(readLines(file.path(elsewhere, "a.csv")), "second a")
  expect_identical(readLines(file.path(elsewhere, "b.csv")), "second b")
})

test_that("a new parent link during archive discovery cannot redirect a fetch", {
  skip_on_os("windows")
  config <- .test_reuse_project(group = FALSE)
  config$directories$`raw-data`$path <- "nested/inputs"
  .yml_set(config)
  elsewhere <- withr::local_tempdir()
  resolve <- .source_archive_resolve
  local_mocked_bindings(.source_archive_resolve = function(...) {
    expect_true(file.symlink(elsewhere, "nested"))
    resolve(...)
  })
  expect_error(projr_source(), "link")
  expect_length(list.files(elsewhere, all.files = TRUE, no.. = TRUE), 0L)
})

test_that("a failed journal rename leaves the public input untouched", {
  withr::local_dir(withr::local_tempdir())
  writeLines("original", "input.csv")
  # A missing directory forces rename failure without a second mount.
  local_mocked_bindings(.source_move = function(...) {
    stop("unsafe copy fallback")
  })
  expect_error(.source_save("input.csv", "missing/backup"), "recovery journal")
  expect_identical(readLines("input.csv"), "original")
  expect_false(file.exists("missing/backup"))
})

.test_pattern_pin <- function(cache) {
  config <- .test_reuse_project(cache)
  config$files$raw <- "a*.csv"
  .yml_set(config)
  projr_source()
  expect_identical(readLines("a.csv"), "first a")
  expect_false(file.exists("b.csv"))
  writeLines("local edit", "a.csv")
  config$files$raw <- "*.csv"
  .yml_set(config)
  if (cache) {
    expect_true(file.rename("first", "offline"))
  }
  projr_source(cue = "if-empty")
  expect_identical(readLines("a.csv"), "local edit")
  expect_identical(readLines("b.csv"), "first b")
  record <- .source_record_read("files-raw")
  expect_identical(unlist(record$receiver), "*.csv")
  expect_identical(unlist(record$written), "b.csv")
  expect_setequal(names(record$files), c("a.csv", "b.csv"))
  if (!cache) {
    expect_true(file.rename("first", "offline"))
  }
  expect_true(projr_source(cue = "if-empty"))
  if (!cache) {
    expect_true(file.rename("offline", "first"))
  }
  config$files$raw <- "b*.csv"
  config$build$source$sample$cue <- "if-change"
  .yml_set(config)
  expect_true(projr_build_patch(project = getwd()))
  expect_identical(readLines("a.csv"), "local edit")
  expect_identical(list.files("published/files-raw/v0.0.1"), "b.csv")
  expect_identical(names(.source_record_read("files-raw")$files), "b.csv")
}

test_that("receiving patterns resolve against mapped pins with and without a cache", {
  .test_pattern_pin(FALSE)
  .test_pattern_pin(TRUE)
})

test_that("incoming wildcard matches cannot overwrite protected paths", {
  config <- .test_reuse_project()
  config$files <- list(raw = "*.csv", output = "b*.csv")
  .yml_set(config)
  expect_error(projr_source(), "both raw and output")
  expect_false(any(file.exists(c("a.csv", "b.csv"))))
})

test_that("a pinned wildcard can reuse a complete listing without claiming local files", {
  config <- .test_reuse_project()
  config$files$raw <- "*.csv"
  .yml_set(config)
  writeLines("manual a", "a.csv")
  writeLines("manual b", "b.csv")
  expect_true(projr_source(cue = "if-empty"))
  expect_true(file.rename("first", "offline"))
  expect_true(projr_source(cue = "if-empty"))
  record <- .source_record_read("files-raw")
  expect_length(.source_origins(record, c("a.csv", "b.csv")), 0)
  expect_identical(readLines("a.csv"), "manual a")
  expect_identical(readLines("b.csv"), "manual b")
})
