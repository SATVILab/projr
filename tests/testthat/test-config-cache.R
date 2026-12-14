test_that("merged reads notice content, file location and profile changes", {
  withr::local_dir(withr::local_tempdir())
  withr::local_envvar(PROJR_PROFILE = NA, PROJR_RUN_CONFIG = NA)
  dir.create(".projr/config", recursive = TRUE)
  writeLines("profile: first", "_projr.yml")
  nested <- ".projr/config/first.yml"
  writeLines("directories: {output: {path: one}}", nested)
  path <- function() projr_path_get("output", staged = FALSE, create = FALSE)
  expect_identical(path(), "one")
  old_time <- file.mtime(nested)
  writeLines("directories: {output: {path: two}}", nested)
  Sys.setFileTime(nested, old_time)
  expect_identical(path(), "two")
  writeLines("directories: {output: {path: three}}", "_projr-first.yml")
  expect_identical(path(), "three")
  writeLines("directories: {output: {path: four}}", "_projr-second.yml")
  withr::local_envvar(PROJR_PROFILE = "second,first")
  expect_identical(path(), "four")
  writeLines("directories: {output: {path: five}}", "_projr-local.yml")
  expect_identical(path(), "five")
  projr_profile_delete_local()
  expect_identical(path(), "four")

  writeLines("1.2.3", "VERSION")
  expect_identical(
    projr_path_get("output", create = FALSE),
    ".projr/staging/v1.2.3/output"
  )
  writeLines("Package: pkg\nVersion: 1.2.4", "DESCRIPTION")
  old_time <- file.mtime("DESCRIPTION")
  expect_identical(projr_version_get(), "1.2.4")
  writeLines("Package: pkg\nVersion: 1.2.5", "DESCRIPTION")
  Sys.setFileTime("DESCRIPTION", old_time)
  expect_identical(projr_version_get(), "1.2.5")
})

test_that("the build snapshot is readable from a renderer directory and isolated by checkout", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  withr::local_envvar(PROJR_PROFILE = NA, PROJR_RUN_CONFIG = NA)
  writeLines("directories: {output: {path: from-build}}", "_projr.yml")
  done <- .template_context_start("v1.2.3")
  withr::defer(done())
  finish <- .config_start_run()
  snapshot <- Sys.getenv("PROJR_RUN_CONFIG")
  withr::defer(finish())
  writeLines("directories: {output: {path: edited}}", "_projr.yml")
  expect_identical(projr_yml_get()$directories$output$path, "from-build")
  expect_identical(projr_yml_get("default")$directories$output$path, "edited")
  # Startup's own Git change must reach children without incorporating
  # unrelated edits to the default layer.
  .config_update_run(list(build = list(git = FALSE)))
  expect_identical(projr_yml_get()$build$git, FALSE)
  # Drop the in-memory copy to exercise the reader used in a fresh R process.
  dir.create("report")
  withr::with_dir("report", {
    .config_state$run <- NULL
    expect_identical(projr_yml_get()$directories$output$path, "from-build")
    expect_identical(
      projr_path_get("output", create = FALSE),
      "../.projr/staging/v1.2.3/output"
    )
  })
  dir.create("other")
  writeLines("directories: {output: {path: other}}", "other/_projr.yml")
  withr::with_dir("other", {
    expect_identical(projr_yml_get()$directories$output$path, "other")
    expect_identical(
      projr_path_get("output", create = FALSE),
      ".projr/staging/v0.0.0-1/output"
    )
  })
  withr::with_envvar(c(PROJR_BUILD_UUID = "other-run"), {
    expect_identical(projr_yml_get()$directories$output$path, "edited")
  })
  withr::with_envvar(c(PROJR_RUN_CONFIG = tempfile()), {
    expect_identical(projr_yml_get()$directories$output$path, "edited")
  })
  finish()
  expect_false(file.exists(snapshot))
  expect_identical(projr_yml_get()$directories$output$path, "edited")
})

test_that("a failed development build releases its configuration snapshot", {
  root <- withr::local_tempdir()
  scratch <- withr::local_tempdir()
  withr::local_dir(root)
  withr::local_envvar(c(
    PROJR_RUN_CONFIG = NA,
    TMPDIR = scratch,
    TMP = scratch,
    TEMP = scratch
  ))
  writeLines("build: {git: false}", "_projr.yml")
  writeLines(
    c(
      "writeLines(Sys.getenv('PROJR_RUN_CONFIG'), 'snapshot.txt')",
      "stop('script failed')"
    ),
    "analysis.R"
  )
  expect_error(projr_build_dev(project = root), "script failed")
  expect_length(list.files(scratch, "^Rscript"), 0L)
  expect_false(file.exists(readLines("snapshot.txt")))
  expect_identical(Sys.getenv("PROJR_RUN_CONFIG"), "")
})

test_that("only another checkout can start a build with its own profile", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  withr::local_envvar(PROJR_PROFILE = "outer", PROJR_RUN_CONFIG = NA)
  writeLines("build: {git: false}", "_projr.yml")
  writeLines("dev: {steps: [outer.R]}", "_projr-outer.yml")
  writeLines("dev: {steps: [inner.R]}", "_projr-inner.yml")
  writeLines("stop('ran outer script')", "outer.R")
  writeLines("writeLines('inner', 'ran.txt')", "inner.R")

  release <- .build_lock_acquire(root)
  withr::defer(release())
  restore <- .template_context_start()
  withr::defer(restore())
  finish <- .config_start_run()
  withr::defer(finish())
  snapshot <- Sys.getenv("PROJR_RUN_CONFIG")
  writeLines("dev: {steps: []}", "_projr-outer.yml")

  expect_error(
    projr_build_dev(project = root, profile = "inner"),
    class = "projr_build_locked"
  )
  expect_false(file.exists("ran.txt"))
  other <- withr::local_tempdir()
  fs::file_copy(c("_projr.yml", "_projr-inner.yml", "inner.R"), other)
  projr_build_dev(project = other, profile = "inner")
  expect_identical(readLines(file.path(other, "ran.txt")), "inner")
  expect_true(.build_lock_is_own(.build_lock_path(root)))
  expect_identical(Sys.getenv("PROJR_RUN_CONFIG"), snapshot)
  expect_identical(projr_profile_get(), "outer")
  expect_identical(projr_yml_get()$dev$steps, "outer.R")
})

test_that("the cache can be disabled between independent reads", {
  withr::local_dir(withr::local_tempdir())
  withr::local_envvar(PROJR_PROFILE = NA, PROJR_RUN_CONFIG = NA)
  writeLines("{}", "_projr.yml")
  original <- .config_parse
  count <- 0L
  local_mocked_bindings(.config_parse = function(inputs) {
    count <<- count + length(inputs$paths)
    original(inputs)
  })
  projr_yml_get()
  parsed <- count
  expect_true(parsed > 0L)
  projr_yml_get()
  expect_identical(count, parsed)
  withr::local_options(projr.cache = FALSE)
  projr_yml_get()
  expect_gt(count, parsed)
})

test_that("configuration files without a final newline read silently", {
  withr::local_dir(withr::local_tempdir())
  withr::local_envvar(PROJR_PROFILE = NA, PROJR_RUN_CONFIG = NA)
  dir.create(".projr/config", recursive = TRUE)
  writeChar(
    "settings:\n  version-format: major.minor.patch-dev",
    "_projr.yml",
    eos = NULL
  )
  writeChar(
    "directories:\n  output:\n    path: _out",
    ".projr/config/directories.yml",
    eos = NULL
  )
  writeChar(
    "directories:\n  output:\n    path: _local",
    "_projr-local.yml",
    eos = NULL
  )
  expect_no_warning(
    path <- projr_path_get_dir("output", staged = FALSE, create = FALSE)
  )
  expect_identical(basename(path), "_local")
  expect_no_warning(nested <- .yml_get_profile_ind_raw("directories"))
  expect_identical(nested$directories$output$path, "_out")
  expect_no_warning(.yml_get_default_raw())
  expect_no_warning(.yml_get_profile_ind_raw("local"))
})
