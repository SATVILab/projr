test_that("a three-label GitHub publication batches metadata and release lookups", {
  skip_if(.is_test_select())
  .test_local_github_releases("archive")
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  usethis::with_project(project, {
    dirs <- list(
      `raw-one` = list(path = "first"),
      `raw-two` = list(path = "second"),
      `raw-three` = list(path = "third"),
      cache = list(path = "_cache")
    )
    .yml_set(
      list(
        directories = dirs,
        remotes = list(github = list(archive = list(structure = "archive"))),
        build = list(
          git = FALSE,
          scripts = list(),
          dest = list(
            archive = list(
              content = names(dirs)[1:3],
              strategy = "sync-diff",
              inspect = "manifest",
              cue = "if-change"
            )
          )
        )
      ),
      "default"
    )
    paths <- vapply(
      names(dirs)[1:3],
      function(label) projr_path_get(label, "input.txt"),
      character(1)
    )
    projr_version_set("0.1.0-1")
    for (path in paths) {
      writeLines("first", path)
    }
    projr_build_minor()
    for (path in paths) {
      writeLines("second", path)
    }

    methods <- uploads <- downloads <- character()
    listings <- 0L
    previous <- get(".gh_request", envir = asNamespace("projr"))
    local_mocked_bindings(.gh_request = function(method, url, ...) {
      methods <<- c(methods, method)
      if (method == "POST") {
        uploads <<- c(uploads, .test_url_query(url, "name"))
      }
      dest <- list(...)[["dest_file"]]
      if (!is.null(dest)) {
        downloads <<- c(downloads, basename(dest))
      }
      if (grepl("/releases/tags/", url, fixed = TRUE)) {
        listings <<- listings + 1L
      }
      previous(method, url, ...)
    })
    projr_build_minor()
    expect_identical(sum(uploads == "manifest.zip"), 1L)
    expect_identical(sum(uploads == "VERSION.zip"), 1L)
    expect_identical(sum(downloads == "CHANGELOG.zip"), 0L)
    expect_lte(listings, 6L)
    expect_lte(length(methods), 25L)
    methods <- uploads <- downloads <- character()
    listings <- 0L
    projr_build_minor()
    expect_false(any(startsWith(uploads, "raw-")))
    expect_false(any(startsWith(downloads, "raw-")))
    expect_lte(length(methods), 25L)
    expect_false(dir.exists(file.path(
      tools::R_user_dir("projr", "cache"),
      "github"
    )))
  })
})

test_that("a retried latest sync verifies a payload replaced by an interrupted publication", {
  skip_if(.is_test_select())
  fail_upload <- .test_local_github_releases("share")
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  usethis::with_project(project, {
    .yml_set(
      list(
        directories = list(
          `raw-one` = list(path = "first"),
          `raw-two` = list(path = "second")
        ),
        remotes = list(github = list(share = list(structure = "latest"))),
        build = list(
          git = FALSE,
          scripts = list(),
          dest = list(
            share = list(
              content = c("raw-one", "raw-two"),
              strategy = "sync-diff",
              inspect = "manifest",
              cue = "if-change"
            )
          )
        )
      ),
      "default"
    )
    first <- projr_path_get("raw-one", "sample")
    second <- projr_path_get("raw-two", "sample")
    writeLines("original", first)
    writeLines("original", second)
    projr_build_minor()
    writeLines("changed", first)
    writeLines("changed", second)
    fail_upload("raw-two.zip", times = 2L)
    expect_error(projr_build_minor(), "503")
    projr_restore(version = "v0.1.0", destination = "share", clear = TRUE)
    expect_identical(readLines(first), "original")
    expect_identical(readLines(second), "original")
    writeLines("changed", second)
    projr_build_minor()
    dest <- withr::local_tempdir()
    .remote_file_get_all_github(c(tag = "share", fn = "raw-one.zip"), dest)
    expect_identical(readLines(file.path(dest, "sample")), "original")
    lines <- .remote_get_version_file("github", c(tag = "share"))
    expect_true(any(startsWith(lines, "# GitHub asset raw-one ")))
    # Legacy VERSION files do not carry IDs. Verify the payload once when
    # upgrading even though the local and remote manifests match.
    .remote_write_version_file(
      "github",
      c(tag = "share"),
      lines[!startsWith(lines, "# GitHub asset ")]
    )
    hashed <- character()
    hash <- .dsl_gmr_hash
    local_mocked_bindings(.dsl_gmr_hash = function(
      remote_comp,
      type,
      version_comp,
      label
    ) {
      hashed <<- c(hashed, label)
      hash(remote_comp, type, version_comp, label)
    })
    projr_build_minor()
    expect_setequal(hashed, c("raw-one", "raw-two"))
  })
})

test_that("a changed changelog stops publication before payload writes", {
  skip_if(.is_test_select())
  .test_local_github_releases("archive")
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  usethis::with_project(project, {
    .yml_set(
      list(
        directories = list(`raw-data` = list(path = "inputs")),
        build = list(git = FALSE, scripts = list())
      ),
      "default"
    )
    path <- projr_path_get("raw-data", "sample")
    writeLines("first", path)
    projr_build_minor(archive_github = TRUE)
    writeLines("second", path)
    claim <- .pub_claim
    local_mocked_bindings(.pub_claim = function(type, remote_pre, ...) {
      # A second writer replaces CHANGELOG after our pre-build observation.
      .gh_release_asset_upload_httr(
        .gh_repo_get(),
        "archive",
        path,
        "CHANGELOG.zip"
      )
      claim(type, remote_pre, ...)
    })
    before <- .remote_ls_final_github_httr(.gh_repo_get(), "archive")
    expect_error(
      projr_build_minor(archive_github = TRUE),
      "CHANGELOG.zip changed"
    )
    expect_setequal(
      .remote_ls_final_github_httr(.gh_repo_get(), "archive"),
      before
    )
  })
})

test_that("a failed local latest publication retains the previous build", {
  skip_if(.is_test_select())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  usethis::with_project(project, {
    archive <- withr::local_tempdir()
    .yml_set(list(
      directories = list(
        `raw-one` = list(path = "first"),
        `raw-two` = list(path = "second")
      ),
      remotes = list(
        local = list(share = list(path = archive, structure = "latest"))
      ),
      build = list(
        git = FALSE,
        scripts = list(),
        dest = list(
          share = list(
            content = c("raw-one", "raw-two"),
            strategy = "sync-diff"
          )
        )
      )
    ))
    first <- projr_path_get("raw-one", "sample")
    second <- projr_path_get("raw-two", "sample")
    writeLines("original", first)
    writeLines("original", second)
    projr_build_minor(project = project)
    version <- .buildlog_last_version()
    writeLines("changed", first)
    writeLines("changed", second)
    local_mocked_bindings(.pub_finish = function(...) {
      stop("Mock publication failure")
    })
    expect_error(
      projr_build_minor(project = project),
      "Mock publication failure"
    )
    projr_restore(version = version, destination = "share", clear = TRUE)
    expect_identical(readLines(first), "original")
    expect_identical(readLines(second), "original")
    expect_length(
      list.files(file.path(archive, ".projr"), pattern = "^publication-"),
      0
    )
  })
})

test_that("an absent GitHub release has an empty read-only publication baseline", {
  skip_if(.is_test_select())
  .test_local_github_releases("existing")
  .with_github_repo("fixture/project", {
    prepared <- .pub_prepare("github", c(tag = "absent"))
    withr::defer(unlink(prepared$workspace, recursive = TRUE))
    expect_length(prepared$history$seen, 0L)
    expect_equal(nrow(prepared$history$builds), 0L)
    expect_null(.gh_read_release("fixture/project", "absent", "fixture-token"))
  })
})
