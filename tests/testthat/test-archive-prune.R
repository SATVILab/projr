test_that("local retention previews protect shared and inherited payloads", {
  skip_if(.is_test_select())
  skip_if(.is_test_cran())
  project <- normalizePath(withr::local_tempdir(), winslash = "/")
  archive <- normalizePath(withr::local_tempdir(), winslash = "/")
  withr::local_dir(project)
  config <- list(
    directories = list(
      "raw-data" = list(path = "inputs"),
      "raw-inherited" = list(path = "inherited"),
      output = list(path = "outputs"),
      "output-blank" = list(path = "empty")
    ),
    remotes = list(local = list(store = list(path = archive))),
    build = list(git = FALSE, scripts = list("analysis.R"), dest = "store")
  )
  yaml::write_yaml(config, "_projr.yml")
  writeLines("1.9.8", "VERSION")
  dir.create("inputs")
  dir.create("inherited")
  writeLines("shared", "inputs/data")
  writeLines("inherited", "inherited/data")
  writeLines(
    'writeLines(projr::projr_version_get(), projr::projr_path_get("output", "result"))',
    "analysis.R"
  )
  projr_build_patch(msg = "First", project = project)
  config$build$dest <- list(
    store = list(content = c("raw-data", "output", "output-blank"))
  )
  yaml::write_yaml(config, "_projr.yml")
  projr_build_minor(msg = "Second", project = project)
  projr_build_patch(msg = "Third", project = project)

  writeLines("unowned", file.path(archive, "output", "notes"))
  before <- .restore_build_hashes(archive)
  checkout <- .restore_build_hashes(project)
  plan <- projr_archive_prune("local:store", keep_last = 1L)
  expect_identical(plan$retained$build_version, "1.10.1")
  expect_identical(plan$retiring$build_version, c("1.10.0", "1.9.9"))
  expect_setequal(plan$removals$path, c("output/v1.9.9", "output/v1.10.0"))
  expect_true(all(
    c("raw-data/v1.9.9", "raw-inherited/v1.9.9") %in% plan$protected$path
  ))
  expect_false(any(grepl("^output-blank/", plan$removals$path)))
  expect_true("output/notes" %in% plan$skipped$path)
  expect_gt(plan$bytes, 0)
  expect_identical(
    plan$token,
    projr_archive_prune("store", keep = "v1.10.1")$token
  )
  expect_identical(.restore_build_hashes(archive), before)
  expect_identical(.restore_build_hashes(project), checkout)
  expect_equal(nrow(projr_archive_prune("store", keep_last = 3)$removals), 0L)
  expect_identical(
    projr_archive_prune("store", keep = c("1.9.9", "1.10.1"))$removals$path,
    "output/v1.10.0"
  )
  expect_error(projr_archive_prune("store", keep = "1.10.0"), "current build")
  expect_error(projr_archive_prune("store", keep = "1.2.3"), "unknown")
  expect_error(
    projr_archive_prune("store", keep = c("v1.10.1", "1.10.1")),
    "distinct"
  )
  expect_error(projr_archive_prune("store", keep_last = 0), "whole number")

  simulated <- withr::local_tempdir()
  fs::dir_copy(archive, simulated, overwrite = TRUE)
  unlink(file.path(simulated, plan$removals$path), recursive = TRUE)
  config$remotes$local$projected <- list(path = simulated)
  yaml::write_yaml(config, "_projr.yml")
  restored <- projr_get_local(
    remote = "projected",
    version = "1.10.1",
    label = c("raw-data", "output"),
    out = "verified"
  )
  expect_identical(
    readLines(file.path(restored[["output"]], "result")),
    "1.10.1"
  )
  expect_identical(
    readLines(file.path(restored[["raw-data"]], "data")),
    "shared"
  )
  unlink("inherited/data")
  projr_source(
    label = "raw-inherited",
    remote = "projected",
    version = "1.10.1",
    conflict = "remote"
  )
  expect_identical(readLines("inherited/data"), "inherited")

  dir.create(file.path(archive, "output", "v1.9.9", "unowned"))
  changed <- projr_archive_prune("store", keep_last = 1L)
  expect_identical(changed$removals$path, "output/v1.10.0")
  expect_false(identical(changed$token, plan$token))

  writeLines("active", .build_lock_path(archive))
  expect_error(
    projr_archive_prune("store", keep_last = 1L),
    class = "projr_build_locked"
  )
  unlink(.build_lock_path(archive))

  writeLines("changed", file.path(archive, "raw-data", "v1.9.9", "data"))
  expect_error(
    projr_archive_prune("store", keep_last = 1L),
    "unverified payloads"
  )
})

test_that("the retention ledger matches completed run identities", {
  skip_if(.is_test_select())
  archive <- withr::local_tempdir()
  dir.create(file.path(archive, ".projr"))
  path <- file.path(archive, ".projr", "retention.json")
  builds <- data.frame(run_id = "run", build_version = "1.0.0")
  rows <- data.frame(
    run_id = "run",
    build_version = "1.0.0",
    retired_at = "2026-12-07T10:00:00Z",
    operation_id = "operation"
  )
  jsonlite::write_json(
    list(format = 1L, retired = rows),
    path,
    auto_unbox = TRUE
  )
  expect_identical(.prune_retired(archive, builds), rows)
  expect_error(
    .prune_retired(archive, transform(builds, run_id = "other")),
    "Invalid archive retirement ledger"
  )
})
