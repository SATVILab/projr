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
