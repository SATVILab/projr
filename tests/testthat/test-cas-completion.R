test_that("numeric CAS reads ignore abandoned runs and preserve standalone CLI snapshots", {
  skip_if(.is_test_select())
  skip_if(
    .Platform$OS.type == "windows" && getRversion() < "4.2",
    "Windows R < 4.2 has a 260-character path limit"
  )
  root <- withr::local_tempdir()
  store <- file.path(root, "store")
  project <- function(name, bytes) {
    path <- file.path(root, name)
    fs::dir_create(file.path(path, "input"))
    writeLines(bytes, file.path(path, "input", "value.txt"))
    writeLines("1.2.3", file.path(path, "VERSION"))
    yaml::write_yaml(
      list(
        directories = list(raw = list(path = "input")),
        remotes = list(
          local = list(archive = list(path = store, structure = "cas"))
        ),
        build = list(git = FALSE, scripts = list(), dest = "archive")
      ),
      file.path(path, "_projr.yml")
    )
    path
  }
  cli <- project("standalone", "published by CLI")
  first <- .cas_store_publish(store, c(raw = file.path(cli, "input")), "v1.0")
  original <- .pub_upload
  fail <- TRUE
  testthat::local_mocked_bindings(.pub_upload = function(
    type,
    remote_pre,
    workspace,
    fn,
    df,
    seen
  ) {
    if (fn == "BUILD-history.csv" && fail) {
      stop("injected build-row failure")
    }
    original(type, remote_pre, workspace, fn, df, seen)
  })
  failed <- project("interrupted", "uncommitted")
  usethis::with_project(
    failed,
    {
      expect_error(
        projr_build_patch(project = failed),
        "injected build-row failure"
      )
    },
    force = TRUE
  )

  unfiltered <- .cas_store_list(store)
  orphan <- setdiff(names(unfiltered), first)
  expect_length(orphan, 1L)
  # An explicit digest remains usable for inspecting and recovering these files.
  read <- function(...) {
    paths <- projr_get_local(
      store,
      label = "raw",
      out = tempfile(tmpdir = root),
      ...
    )
    readLines(file.path(paths, "value.txt"))
  }
  expect_identical(read(), "published by CLI")
  expect_error(read(version = "v1.2.4"), "No published|No CAS")
  expect_identical(read(snapshot = orphan), "uncommitted")

  # A retry from the original base can publish a different verified graph.
  # Rewriting the ledger must never expose the abandoned snapshot as a CLI run.
  fail <- FALSE
  retry <- project("retry", "committed")
  usethis::with_project(retry, projr_build_patch(project = retry), force = TRUE)
  expect_identical(read(version = "v1.2.4"), "committed")
  expect_identical(read(), "committed")
  access <- .cas_completion_store(store, "local", list(id = store), root)
  expect_setequal(
    names(.cas_store_list(access)),
    setdiff(names(.cas_store_list(store)), orphan)
  )

  # Even if the process exits immediately after the build row is written, a
  # retained pending marker can be reconciled from the committed records.
  current <- .cas_store_select(access, "v1.2.4")
  clear <- .cas_completion_begin("local", list(id = store), current, root)
  expect_identical(read(), "committed")
  clear()
})

test_that("GitHub CAS hides interrupted builds until a build row reaches the release", {
  skip_if(.is_test_select())
  skip_if(
    .Platform$OS.type == "windows" && getRversion() < "4.2",
    "Windows R < 4.2 has a 260-character path limit"
  )
  skip_if_not_installed("zip", "3.0.0")
  .test_local_github_releases("archive")
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  original <- .pub_upload
  fail <- FALSE
  testthat::local_mocked_bindings(.pub_upload = function(
    type,
    remote_pre,
    workspace,
    fn,
    df,
    seen
  ) {
    if (fn == "BUILD-history.csv" && fail) {
      stop("injected GitHub build-row failure")
    }
    original(type, remote_pre, workspace, fn, df, seen)
  })
  usethis::with_project(
    project,
    {
      .yml_set(
        list(
          directories = list(`raw-data` = list(path = "_raw_data")),
          remotes = list(github = list(archive = list(structure = "cas"))),
          build = list(
            git = FALSE,
            scripts = list(),
            dest = list(archive = list(content = "raw-data"))
          )
        ),
        "default"
      )
      projr_version_set("0.1.0-1")
      path <- projr_path_get("raw-data", "input")
      writeLines("published", path)
      projr_build_patch(project = project)
      fail <- TRUE
      writeLines("abandoned", path)
      expect_error(
        projr_build_patch(project = project),
        "injected GitHub build-row failure"
      )
      # The checkout already has the new export locator. A numeric read uses the
      # previous completed build while an explicit digest can inspect the orphan.
      read <- function(...) {
        result <- projr_get_github(
          remote = "archive",
          label = "raw-data",
          out = tempfile(),
          ...
        )
        readLines(file.path(result, "input"))
      }
      expect_identical(read(), "published")
      marker <- .cas_pending_markers(
        "github",
        list(id = "archive", repo = "fixture/project")
      )
      orphan <- marker$list()
      expect_length(orphan, 1L)
      expect_identical(read(snapshot = orphan), "abandoned")
      fail <- FALSE
      writeLines("latest", path)
      projr_build_patch(project = project)
      expect_identical(read(), "latest")
      expect_error(read(version = "0.1.2"), "No published|No CAS")
    },
    force = TRUE
  )
})

test_that("the publishing checkout recovers an interrupted first GitHub CAS upload", {
  skip_if(.is_test_select())
  skip_if(
    .Platform$OS.type == "windows" && getRversion() < "4.2",
    "Windows R < 4.2 has a 260-character path limit"
  )
  skip_if_not_installed("zip", "3.0.0")
  .test_local_github_releases("archive")
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  download <- .cas_gh_download
  failed_id <- NULL
  local_mocked_bindings(.cas_gh_download = function(
    repo,
    api,
    token,
    release,
    reference,
    ...
  ) {
    if (is.null(failed_id)) {
      failed_id <<- names(reference$snapshots)
      stop("injected first readback failure")
    }
    download(repo, api, token, release, reference, ...)
  })
  usethis::with_project(
    project,
    {
      .yml_set(
        list(
          directories = list(`raw-data` = list(path = "_raw_data")),
          remotes = list(github = list(archive = list(structure = "cas"))),
          build = list(
            git = FALSE,
            scripts = list(),
            dest = list(archive = list(content = "raw-data"))
          )
        ),
        "default"
      )
      projr_version_set("0.1.0-1")
      path <- projr_path_get("raw-data", "input")
      writeLines("first", path)
      expect_error(
        projr_build_patch(project = project),
        "first readback failure"
      )
      target <- list(id = "archive", repo = "fixture/project")
      scratch <- withr::local_tempdir()
      expect_error(
        .cas_github_store(target, "archive", scratch, withr::local_tempdir()),
        "without a trusted"
      )
      first <- projr_get_github(
        remote = "archive",
        label = "raw-data",
        snapshot = failed_id,
        out = withr::local_tempdir()
      )
      expect_identical(readLines(file.path(first, "input")), "first")
      expect_false(file.exists(.cas_gh_locator(project, "archive")))
      writeLines("retry", path)
      projr_build_patch(project = project)
      result <- projr_get_github(
        remote = "archive",
        label = "raw-data",
        out = scratch
      )
      expect_identical(readLines(file.path(result, "input")), "retry")
      expect_true(file.exists(.cas_gh_locator(project, "archive", failed_id)))
      expect_length(fs::dir_ls(".projr/recovery/cas-github"), 0L)
    },
    force = TRUE
  )
})
