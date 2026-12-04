test_that("a GitHub prefix sees only its own assets and the shared ones", {
  skip_if(.is_test_select())
  assets <- list(
    "a-output-v1.zip" = list(name = "a-output-v1.zip"),
    "a-b-output-v1.zip" = list(name = "a-b-output-v1.zip"),
    "c-output-v1.zip" = list(name = "c-output-v1.zip"),
    "projr-manifest.lock" = list(name = "projr-manifest.lock"),
    "pkg_1.0.tar.gz" = list(name = "pkg_1.0.tar.gz")
  )
  expect_identical(.with_gh_prefix(NULL, .gh_asset_view(assets)), assets)
  view <- .with_gh_prefix("a", .gh_asset_view(assets))
  expect_named(
    view,
    c(
      "output-v1.zip",
      "b-output-v1.zip",
      "projr-manifest.lock",
      "pkg_1.0.tar.gz"
    )
  )
  expect_identical(view[["output-v1.zip"]]$name, "output-v1.zip")
  expect_identical(
    .with_gh_prefix("a", .gh_asset_name("manifest.zip")),
    "a-manifest.zip"
  )
  expect_identical(
    .with_gh_prefix("a", .gh_asset_name("projr-manifest.lock")),
    "projr-manifest.lock"
  )
  expect_null(.gh_prefix_detect(c("manifest.zip", "a-manifest.zip"), "t"))
  expect_identical(.gh_prefix_detect(c("a-manifest.zip", "x.zip"), "t"), "a")
  expect_error(
    .gh_prefix_detect(c("a-manifest.zip", "b-manifest.zip"), "t"),
    "several projects \\(prefixes a, b\\)"
  )
})

test_that("a GitHub prefix must be a portable name and not a CAS store", {
  skip_if(.is_test_select())
  expect_error(
    .yml_check_github_prefix(list(prefix = "a/b"), "remotes.github.x"),
    "remotes.github.x.prefix must use"
  )
  expect_error(
    .yml_check_github_prefix(list(prefix = "a-"), "remotes.github.x"),
    "prefix must use"
  )
  expect_error(
    .yml_check_github_prefix(
      list(prefix = "a", structure = "cas"),
      "remotes.github.x"
    ),
    "CAS remote cannot use a prefix"
  )
  expect_true(.yml_check_github_prefix(list(prefix = "Org-repo.1"), "x"))
})

test_that("prefixed projects share a GitHub release", {
  skip_if(.is_test_select())
  skip_if(.is_test_cran())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  .test_local_github_releases(
    "published",
    repo = "fixture/destination",
    checkout_repo = "fixture/source"
  )
  # Another project's payload and metadata already in the release.
  other <- withr::local_tempfile(fileext = ".zip")
  writeLines("other", sub("[.]zip$", ".txt", other))
  utils::zip(other, sub("[.]zip$", ".txt", other), flags = "-jq")
  .with_gh_prefix("team-b", {
    for (name in c("raw-data-v9.9.9.zip", "manifest.zip")) {
      .gh_release_asset_upload_httr(
        "fixture/destination",
        "published",
        other,
        asset_name = name
      )
    }
  })
  usethis::with_project(project, {
    config <- .yml_get("default")
    config$build$scripts <- character()
    config$build$local <- NULL
    config$build$dest <- list(share = list(content = "raw-data"))
    config$remotes$github <- list(
      share = list(
        repo = "fixture/destination",
        tag = "published",
        prefix = "team-a"
      )
    )
    .yml_set(config)
    projr_version_set("1.2.2-1")
    dir.create(config$directories[["raw-data"]]$path, showWarnings = FALSE)
    writeLines(
      "sample",
      file.path(config$directories[["raw-data"]]$path, "sample.txt")
    )
    projr_build_patch("shared release", project = project)
    assets <- .with_gh_prefix(
      NULL,
      .remote_ls_final_github_httr("fixture/destination", "published")
    )
    expect_setequal(
      assets,
      c(
        "team-b-raw-data-v9.9.9.zip",
        "team-b-manifest.zip",
        paste0(
          "team-a-",
          c(
            "raw-data-v1.2.3.zip",
            "manifest.zip",
            "VERSION.zip",
            "CHANGELOG.zip",
            "VERSION-history.csv",
            "BUILD-history.csv"
          )
        )
      )
    )
    expect_error(
      projr_get_github(repo = "fixture/destination", tag = "published"),
      "several projects"
    )
    result <- projr_get_github(remote = "share", out = "out")
    expect_named(result, "raw-data")
    expect_identical(
      readLines(file.path(result[["raw-data"]], "sample.txt")),
      "sample"
    )
  })
})
