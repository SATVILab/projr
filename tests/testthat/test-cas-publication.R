test_that("Hub CAS batches new objects and publishes one completed snapshot", {
  skip_if(.is_test_select())
  fake <- .test_hf_fake()
  project <- .test_hf_project(list(
    repo = "ns/data",
    prefix = "study",
    structure = "cas"
  ))
  withr::local_envvar(PROJR_HF_COMMIT_FILES = "10")
  fs::dir_create("_raw_data/empty-child")
  writeLines("b", "_raw_data/b.txt")
  projr_build_patch(project = project, msg = "first")
  objects <- function() {
    grep("^study/objects/", names(fake$trees[[fake$head]]), value = TRUE)
  }
  refs <- function() {
    grep(
      "^study/tree-snapshots/v1/",
      names(fake$trees[[fake$head]]),
      value = TRUE
    )
  }
  first <- objects()
  expect_gte(length(first), 2L)
  expect_length(refs(), 1L)
  expect_true(
    "study/.projr/publication/VERSION" %in% names(fake$trees[[fake$head]])
  )
  output <- withr::local_tempdir()
  result <- projr_get(
    "hf",
    remote = "hub",
    label = "raw-data",
    version = "0.0.2",
    out = output
  )
  expect_equal(readLines(file.path(result, "a.txt")), "a")
  expect_true(dir.exists(file.path(result, "empty-child")))
  count <- length(fake$calls)
  projr_build_patch(project = project, msg = "same")
  downloads <- Filter(
    function(call) call$cmd == "download",
    fake$calls[-seq_len(count)]
  )
  entries <- unlist(lapply(downloads, function(call) {
    vapply(call$args$files, `[[`, "", "path_in_repo")
  }))
  expect_false(any(startsWith(entries, "study/objects/")))
  expect_setequal(objects(), first)
  expect_length(refs(), 2L)
  writeLines("changed", "_raw_data/a.txt")
  projr_build_patch(project = project, msg = "changed")
  expect_length(setdiff(objects(), first), 1L)
  expect_length(refs(), 3L)
  restored <- projr_get(
    "hf",
    remote = "hub",
    label = "raw-data",
    out = output,
    overwrite = TRUE
  )
  expect_equal(readLines(file.path(restored, "a.txt")), "changed")
  expect_equal(
    readLines(file.path(
      projr_get(
        "hf",
        remote = "hub",
        label = "raw-data",
        version = "0.0.2",
        out = output,
        overwrite = TRUE
      ),
      "a.txt"
    )),
    "a"
  )
})

test_that("local CAS publishes through a production build and reads by version", {
  skip_if(.is_test_select())
  project <- .test_hf_project(list(repo = "ns/data"))
  store <- withr::local_tempdir()
  yml <- yaml::read_yaml("_projr.yml")
  yml$remotes <- list(
    local = list(
      hub = list(path = store, structure = "cas", "manifest-style" = "tree")
    )
  )
  yaml::write_yaml(yml, "_projr.yml")
  fs::dir_create("_raw_data/an empty directory")
  backup <- "_raw_data/nested/.projr-source-abandoned/original.txt"
  fs::dir_create(dirname(backup))
  writeLines("rollback bytes", backup)
  projr_build_patch(project = project, msg = "first")
  expect_length(.cas_store_list(store), 1L)
  expect_true(file.exists(file.path(
    store,
    ".projr/publication/BUILD-history.csv"
  )))
  yml$remotes$local$hub$path <- "_raw_data/store"
  yaml::write_yaml(yml, "_projr.yml")
  expect_error(
    projr_build_patch(project = project, msg = "overlap"),
    "overlaps"
  )
  expect_false(file.exists("_raw_data/store"))
  yml$remotes$local$hub$path <- store
  yaml::write_yaml(yml, "_projr.yml")
  out <- withr::local_tempdir()
  result <- projr_get_local(remote = "hub", label = "raw-data", out = out)
  expect_equal(readLines(file.path(result, "a.txt")), "a")
  expect_true(dir.exists(file.path(result, "an empty directory")))
  expected <- .restore_build_snapshot(
    .manifest_project_dir(),
    NULL,
    "raw-data",
    "v0.0.2"
  )$files
  expect_identical(.restore_build_hashes(result[[1L]]), expected)
  expect_false(dir.exists(file.path(
    result,
    "nested",
    ".projr-source-abandoned"
  )))
  expect_identical(readLines(backup), "rollback bytes")
  expect_true(projr_restore("raw-data", destination = "hub"))
  writeLines("edited", "_raw_data/a.txt")
  expect_true(projr_restore("raw-data", destination = "hub", clear = TRUE))
  expect_identical(readLines("_raw_data/a.txt"), "a")
  expect_identical(readLines(backup), "rollback bytes")
})

test_that("GitHub CAS builds retain an exact old snapshot and a verified locator", {
  skip_if(.is_test_select())
  skip_if(
    .Platform$OS.type == "windows" && getRversion() < "4.2",
    "Windows R < 4.2 has a 260-character path limit"
  )
  skip_if_not_installed("zip", "3.0.0")
  .test_local_github_releases("archive")
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  usethis::with_project(project, {
    .yml_set(
      list(
        directories = list(`raw-data` = list(path = "_raw_data")),
        remotes = list(
          github = list(
            archive = list(structure = "cas", "manifest-style" = "tree")
          )
        ),
        build = list(
          git = FALSE,
          scripts = list(),
          dest = list(archive = list(content = "raw-data"))
        )
      ),
      "default"
    )
    projr_version_set("0.1.0-1")
    path <- projr_path_get("raw-data", "one.txt")
    writeLines("first", path)
    projr_build_patch(project = project, msg = "First")
    writeLines("second", path)
    projr_build_patch(project = project, msg = "Second")
    expect_true(file.exists(.cas_gh_locator(project, "archive")))
    restored <- projr_get_github(
      remote = "archive",
      label = "raw-data",
      version = "0.1.1",
      out = withr::local_tempdir()
    )
    expect_equal(readLines(file.path(restored, "one.txt")), "first")
  })
})

test_that("a CAS store and a purged destination cannot contain one another", {
  skip_if(.is_test_select())
  project <- .test_hf_project(list(repo = "ns/data"))
  settings <- yaml::read_yaml("_projr.yml")
  settings$build$dest <- list(
    one = list(content = "raw-data"),
    two = list(content = "output")
  )
  for (type in c("local", "s3", "hf")) {
    address <- switch(
      type,
      local = list(),
      s3 = list(bucket = "research"),
      hf = list(repo = "ns/data")
    )
    field <- if (type == "local") "path" else "prefix"
    tracker <- c(address, list(structure = "cas"))
    tracker[[field]] <- "store"
    latest <- c(address, list(structure = "latest"))
    latest[[field]] <- "store/sub"
    settings$remotes <- stats::setNames(
      list(list(one = tracker, two = latest)),
      type
    )
    yaml::write_yaml(settings, "_projr.yml")
    expect_error(
      .dest_check_overlap("patch", FALSE, FALSE, FALSE),
      "overlaps another"
    )
    settings$remotes[[type]]$two[[field]] <- "store2"
    yaml::write_yaml(settings, "_projr.yml")
    expect_true(.dest_check_overlap("patch", FALSE, FALSE, FALSE))
  }
})
