test_that("a build sends its labels and metadata to a Zenodo draft", {
  skip_if(.is_test_select())
  skip_if(.is_test_cran())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  zenodo <- .test_local_zenodo()
  usethis::with_project(project, {
    config <- .yml_get("default")
    config$build$scripts <- character()
    config$build$local <- NULL
    config$build$dest <- list(deposit = list(content = "raw-data"))
    config$remotes$zenodo <- list(
      deposit = list(concept = 100L, prefix = "team-a")
    )
    .yml_set(config)
    projr_version_set("1.2.2-1")
    raw <- config$directories[["raw-data"]]$path
    dir.create(raw, showWarnings = FALSE)
    writeLines("sample", file.path(raw, "sample.txt"))
    projr_build_patch("to zenodo", project = project)
    expect_identical(zenodo$draft, "102")
    expect_setequal(
      names(zenodo$files[["102"]]),
      c("team-a-raw-data-v1.2.3.zip", "team-a-projr.zip")
    )
    # The published record is untouched until someone publishes the draft.
    expect_length(zenodo$files[["101"]], 0L)
    writeLines("changed", file.path(raw, "sample.txt"))
    projr_build_patch("again", project = project)
    expect_setequal(
      names(zenodo$files[["102"]]),
      c(
        "team-a-raw-data-v1.2.3.zip",
        "team-a-raw-data-v1.2.4.zip",
        "team-a-projr.zip"
      )
    )
  })
})

test_that("a checkout restores its inputs from the published Zenodo record", {
  skip_if(.is_test_select())
  skip_if(.is_test_cran())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  zenodo <- .test_local_zenodo()
  usethis::with_project(project, {
    config <- .yml_get("default")
    config$build$scripts <- character()
    config$build$local <- NULL
    config$build$dest <- list(deposit = list(content = "raw-data"))
    config$remotes$zenodo <- list(
      deposit = list(concept = 100L, prefix = "team-a")
    )
    .yml_set(config)
    projr_version_set("1.2.2-1")
    raw <- config$directories[["raw-data"]]$path
    dir.create(raw, showWarnings = FALSE)
    writeLines("sample", file.path(raw, "sample.txt"))
    projr_build_patch("to zenodo", project = project)
    # Publish the draft on "Zenodo's website".
    zenodo$record <- zenodo$draft
    zenodo$draft <- NULL
    unlink(raw, recursive = TRUE)
    projr_restore(destination = "deposit")
    expect_identical(readLines(file.path(raw, "sample.txt")), "sample")
  })
})

test_that("a Zenodo destination's version and quota are checked", {
  skip_if(.is_test_select())
  skip_if(.is_test_cran())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  zenodo <- .test_local_zenodo()
  usethis::with_project(project, {
    config <- .yml_get("default")
    config$build$scripts <- character()
    config$build$local <- NULL
    config$build$dest <- list(deposit = list(content = "raw-data"))
    config$remotes$zenodo <- list(
      deposit = list(concept = 100L, prefix = "team-a")
    )
    .yml_set(config)
    projr_version_set("1.2.2-1")
    raw <- config$directories[["raw-data"]]$path
    dir.create(raw, showWarnings = FALSE)
    writeLines("sample", file.path(raw, "sample.txt"))
    projr_build_patch("first", project = project)
    expect_identical(
      .remote_shown(
        "github",
        "deposit",
        .yml_zenodo_as_github(
          config$remotes$zenodo$deposit,
          "deposit"
        )
      ),
      "zenodo destination 'deposit' (concept 100)"
    )
    # Publish, so no draft is open: the published record's version counts.
    zenodo$record <- zenodo$draft
    zenodo$draft <- NULL
    rm(list = ls(.zen_state), envir = .zen_state)
    projr_version_set("1.2.0-1")
    expect_error(
      projr_build_patch("behind", project = project),
      "zenodo.deposit: v1.2.3, proposed version must be newer"
    )
    projr_version_set("1.2.3-1")
    zenodo$quota <- 10
    expect_error(
      projr_build_patch("too big", project = project),
      "Zenodo draft's remaining quota"
    )
  })
})

test_that("an upload over GitHub's asset limit stops before sending", {
  skip_if(.is_test_select())
  path <- withr::local_tempfile()
  con <- file(path, "wb")
  seek(con, 2^31, rw = "write")
  writeBin(as.raw(1L), con)
  close(con)
  expect_error(
    .gh_upload_size_check(path, "output-v1.zip", "tag"),
    "over GitHub's 2 GiB limit.*split max-size"
  )
})
