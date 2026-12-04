test_that("the projr directory label is reserved for release metadata", {
  skip_if(.is_test_select())
  expect_error(.yml_dir_check_not_project("projr"), "projr is reserved")
})

test_that("a release lists its bundle's members and hides superseded assets", {
  skip_if(.is_test_select())
  .test_local_github_releases("meta")
  repo <- .gh_repo_get()
  stage <- withr::local_tempdir()
  writeLines("old", file.path(stage, "VERSION-history.csv"))
  .gh_release_asset_upload_httr(
    repo,
    "meta",
    file.path(stage, "VERSION-history.csv")
  )
  writeLines("new", file.path(stage, "new.csv"))
  .gh_bundle_put(
    repo,
    "meta",
    "VERSION-history.csv",
    file.path(stage, "new.csv")
  )
  raw <- names(.gh_read_release_all(repo, "meta", NULL)$assets)
  expect_setequal(raw, c("VERSION-history.csv", "projr.zip"))
  listed <- .remote_ls_final_github_httr(repo, "meta")
  expect_setequal(listed, c("projr.zip", "VERSION-history.csv"))
  path <- .remote_file_get_all_github_httr(
    repo,
    "meta",
    "VERSION-history.csv",
    withr::local_tempdir()
  )
  expect_identical(readLines(path), "new")
  # The second bundle write removes the superseded separate asset.
  .gh_bundle_put(repo, "meta", "BUILD-history.csv", file.path(stage, "new.csv"))
  raw <- names(.gh_read_release_all(repo, "meta", NULL)$assets)
  expect_identical(raw, "projr.zip")
  expect_setequal(
    .remote_ls_final_github_httr(repo, "meta"),
    c("projr.zip", "VERSION-history.csv", "BUILD-history.csv")
  )
  expect_error(
    .gh_release_asset_upload_httr(
      repo,
      "meta",
      file.path(stage, "VERSION-history.csv")
    ),
    "through .gh_bundle_put"
  )
})
