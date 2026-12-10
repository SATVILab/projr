test_that("a versioned GitHub release can publish package and archive labels together", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  skip_if(Sys.which("git") == "")
  project <- withr::local_tempdir()
  upstream <- withr::local_tempdir()
  withr::local_envvar(PROJR_GIT_USE_GERT = "false")
  git <- function(...) trimws(processx::run("git", c(...))$stdout)
  hub <- .test_hf_fake()
  fail_upload <- .test_local_github_releases(
    character(),
    tag_commit = function(tag) {
      ref <- paste0("refs/tags/", tag)
      result <- processx::run(
        "git",
        c("-C", upstream, "rev-parse", "--verify", ref),
        error_on_status = FALSE
      )
      if (result$status == 0L) trimws(result$stdout)
    }
  )

  usethis::with_project(
    project,
    {
      git("init", "--initial-branch=main")
      .test_setup_project_git_config()
      git("init", "--bare", "--initial-branch=main", upstream)
      config <- list(
        directories = list(
          `raw-data` = list(path = "inputs"),
          cache = list(path = "cache")
        ),
        remotes = list(github = list(release = list(tag = "@version"))),
        build = list(
          git = TRUE,
          scripts = "datasets.R",
          renv = "never",
          dest = "release"
        )
      )
      yaml::write_yaml(config, "_projr.yml")
      expect_identical(.dest_send_title_get_content_auto(), "raw-data")
      config$remotes$content <- c("code", "package", "raw-data")
      config$remotes$hf <- list(hub = list(repo = "ns/data", prefix = "study"))
      config$remotes$local <- list(disk = list(path = "_archive"))
      config$build$dest <- c("release", "hub", "disk")
      yaml::write_yaml(config, "_projr.yml")
      writeLines(
        c(
          "Package: releasedata",
          "Title: Test Package",
          "Description: Generated data for a release fixture.",
          "Version: 1.0.0",
          "Author: Test Author",
          "Maintainer: Test Author <test@example.org>",
          "License: MIT",
          "LazyData: true"
        ),
        "DESCRIPTION"
      )
      writeLines(character(), "NAMESPACE")
      writeLines("1.0.0", "VERSION")
      writeLines(
        c("sample_data <- 1:3", "projr::projr_use_data(sample_data)"),
        "datasets.R"
      )
      dir.create("inputs")
      writeLines("fixture", "inputs/sample")
      git("add", ".")
      git("commit", "-m", "Analysis")
      git("remote", "add", "origin", upstream)
      git("push", "-u", "origin", "main")

      package <- "releasedata_1.0.1.tar.gz"
      fail_upload("raw-data-v1.0.1.zip", times = 2L)
      expect_error(projr_build_patch(project = project, msg = "Release"), "503")
      partial <- .gh_read_release("fixture/project", "v1.0.1", "fixture-token")
      expect_named(partial$assets, package)
      expect_true(projr_publish_retry(project = project))

      complete <- .gh_read_release("fixture/project", "v1.0.1", "fixture-token")
      expect_true("raw-data-v1.0.1.zip" %in% names(complete$assets))
      expect_identical(
        complete$assets[[package]]$id,
        partial$assets[[package]]$id
      )
      download <- .remote_file_get_all_github_httr(
        "fixture/project",
        "v1.0.1",
        package,
        withr::local_tempdir(),
        token = "fixture-token"
      )
      expect_true(
        "releasedata/data/sample_data.rda" %in%
          utils::untar(download, list = TRUE)
      )
      lib <- withr::local_tempdir()
      processx::run(
        file.path(R.home("bin"), "R"),
        c("CMD", "INSTALL", "-l", lib, download)
      )
      data <- new.env(parent = emptyenv())
      utils::data(
        "sample_data",
        package = "releasedata",
        lib.loc = lib,
        envir = data
      )
      expect_identical(data$sample_data, 1:3)

      archived_package <- file.path("package/v1.0.1", package)
      archived_code <- file.path("code/v1.0.1", "source-v1.0.1.tar.gz")
      expect_true(all(file.exists(file.path(
        "_archive",
        c(archived_package, archived_code)
      ))))
      expect_true(all(
        file.path("study", c(archived_package, archived_code)) %in% hub$files()
      ))
      expect_identical(
        unname(tools::md5sum(download)),
        unname(tools::md5sum(file.path("_archive", archived_package)))
      )
      restored <- projr_get(
        "hf",
        remote = "hub",
        label = "package",
        out = withr::local_tempdir()
      )
      expect_identical(
        unname(tools::md5sum(file.path(restored[["package"]], package))),
        unname(tools::md5sum(download))
      )
      expect_true(
        "datasets.R" %in%
          utils::untar(file.path("_archive", archived_code), list = TRUE)
      )

      config$build$dest <- list(release = list(content = "code"))
      yaml::write_yaml(config, "_projr.yml")
      expect_true(projr_build_patch(project = project, msg = "Source release"))
      source <- .gh_read_release("fixture/project", "v1.0.2", "fixture-token")
      expect_length(source$assets, 0L)

      config$build$dest$release$content <- "package"
      config$remotes$github$release$tag <- "archive"
      config$build$package <- FALSE
      yaml::write_yaml(config, "_projr.yml")
      expect_false("package" %in% names(projr_yml_get()$build))
      expect_true(projr_build_patch(project = project, msg = "Package release"))
      package_only <- .gh_read_release(
        "fixture/project",
        "archive",
        "fixture-token"
      )
      expect_named(package_only$assets, "releasedata_1.0.3.tar.gz")
    },
    force = TRUE,
    quiet = TRUE
  )
})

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
    # All metadata goes up once, in the bundle.
    expect_identical(sum(uploads == "projr.zip"), 1L)
    expect_false(any(uploads %in% .gh_bundle_member_names))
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
      .gh_bundle_put(.gh_repo_get(), "archive", "CHANGELOG.zip", path)
      claim(type, remote_pre, ...)
    })
    before <- .remote_ls_final_github_httr(.gh_repo_get(), "archive")
    expect_error(
      projr_build_minor(archive_github = TRUE),
      "changed while this build was publishing|changed"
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
    expect_setequal(
      list.files(file.path(archive, ".projr"), pattern = "^(p-|publication-)"),
      basename(.pub_generation_key)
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

test_that("GitHub verifies saved assets before replacement and fences rollback", {
  skip_if(.is_test_select())
  scope <- new.env(parent = emptyenv())
  scope$backups <- list()
  scope$workspace <- withr::local_tempdir()
  scope$repo <- "sample/project"
  scope$tag <- "share"
  scope$api <- "https://example.invalid"
  scope$claim_id <- 4L
  asset <- list(
    id = 3L,
    name = "sample.zip",
    size = 3L,
    digest = paste0("sha256:", strrep("0", 64L))
  )
  scope$release <- list(id = 1L, assets = list(sample.zip = asset))
  local_mocked_bindings(.remote_file_get_all_github_httr = function(
    repo,
    tag,
    fn,
    dest_dir,
    api_url,
    max_bytes,
    ...
  ) {
    expect_identical(api_url, scope$api)
    expect_identical(max_bytes, asset$size)
    fs::dir_create(dest_dir)
    path <- file.path(dest_dir, fn)
    writeBin(charToRaw("abc"), path)
    path
  })
  expect_error(.pub_github_backup(scope, "sample.zip"), "do not match")
  expect_length(scope$backups, 0L)
  scope$release$assets$sample.zip$digest <- paste0(
    "sha256:",
    digest::digest(charToRaw("abc"), "sha256", serialize = FALSE)
  )
  .pub_github_backup(scope, "sample.zip")
  expect_true(file.exists(scope$backups$sample.zip$path))

  old <- .pub_state$github
  withr::defer(.pub_state$github <- old)
  .pub_state$github <- scope
  local_mocked_bindings(.gh_release_for_upload = function(...) {
    list(id = 1L, assets = list())
  })
  expect_error(.pub_github_rollback(), "claim changed")
})

test_that("a missing local backup leaves the destination in place", {
  skip_if(.is_test_select())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  usethis::with_project(project, {
    root <- withr::local_tempdir()
    fs::dir_create(file.path(root, ".projr"))
    writeLines("original", file.path(root, "file"))
    backup <- .pub_local_backup(
      root,
      list(`path-append-label` = FALSE),
      "output"
    )
    expect_lte(nchar(basename(backup$path)), 16L)
    writeLines("current", file.path(root, "file"))
    unlink(file.path(backup$path, "file"))
    expect_error(
      backup$restore(),
      "Missing or changed local publication backup"
    )
    expect_identical(readLines(file.path(root, "file")), "current")
  })
})

test_that("branch-aware Git tags match versioned GitHub releases and survive retries", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  skip_if(Sys.which("git") == "")
  project <- withr::local_tempdir()
  upstream <- withr::local_tempdir()
  withr::local_envvar(PROJR_GIT_USE_GERT = "false")
  git <- function(...) trimws(processx::run("git", c(...))$stdout)
  fail_upload <- .test_local_github_releases(
    "archive",
    tag_commit = function(tag) {
      ref <- paste0("refs/tags/", tag)
      result <- processx::run(
        "git",
        c("-C", upstream, "rev-parse", "--verify", ref),
        error_on_status = FALSE
      )
      if (result$status == 0L) trimws(result$stdout)
    }
  )

  usethis::with_project(
    project,
    {
      git("init", "--initial-branch=feature/foo")
      .test_setup_project_git_config()
      git("init", "--bare", "--initial-branch=feature/foo", upstream)
      writeLines(
        c(
          "Package: branchrelease",
          "Title: Test Package",
          "Description: Branch-aware release fixture.",
          "Version: 1.0.0",
          "Author: Test Author",
          "Maintainer: Test Author <test@example.org>",
          "License: MIT",
          "LazyData: true"
        ),
        "DESCRIPTION"
      )
      writeLines(character(), "NAMESPACE")
      writeLines("1.0.0", "VERSION")
      writeLines(
        c("sample_data <- 1:3", "projr::projr_use_data(sample_data)"),
        "datasets.R"
      )
      dir.create("inputs")
      writeLines("fixture", "inputs/sample")

      # Mismatched @version release tag with build.git.tag: true on a feature branch fails
      config <- list(
        directories = list(`raw-data` = list(path = "inputs")),
        remotes = list(
          github = list(
            release = list(tag = "@version"),
            archive = list(tag = "archive")
          )
        ),
        build = list(
          git = list(tag = TRUE),
          scripts = "datasets.R",
          renv = "never",
          dest = list(
            release = list(content = c("code", "package", "raw-data")),
            archive = list(content = "raw-data")
          )
        )
      )
      yaml::write_yaml(config, "_projr.yml")
      git("add", ".")
      git("commit", "-m", "Analysis")
      git("remote", "add", "origin", upstream)
      git("push", "-u", "origin", "feature/foo")

      expect_error(
        projr_build_patch(project = project, msg = "Mismatch"),
        "does not match the build Git tag"
      )

      # Matching @git-tag creates v1.0.1-feature_2ffoo while preserving rolling archive
      config$remotes$github$release$tag <- "@git-tag"
      yaml::write_yaml(config, "_projr.yml")
      archive_before <- .gh_read_release(
        "fixture/project",
        "archive",
        "fixture-token"
      )

      package <- "branchrelease_1.0.1.tar.gz"
      fail_upload("raw-data-v1.0.1.zip", times = 2L)
      expect_error(
        projr_build_patch(project = project, msg = "Branch release"),
        "503"
      )

      built_commit <- git("-C", upstream, "rev-parse", "refs/heads/feature/foo")
      expect_identical(
        git("-C", upstream, "rev-parse", "refs/tags/v1.0.1-feature_2ffoo"),
        built_commit
      )
      partial <- .gh_read_release(
        "fixture/project",
        "v1.0.1-feature_2ffoo",
        "fixture-token"
      )
      expect_named(partial$assets, package)

      # Pending receipt stores the resolved branch-aware tag
      runs <- list.files(.pub_pending_root(), full.names = TRUE)
      expect_length(runs, 1L)
      receipt <- .pub_pending_read(runs[[1L]])
      expect_identical(receipt$target$version_tag, "v1.0.1-feature_2ffoo")

      # Even if build.git.tag changes before retry, retry uses the original saved tag
      config$build$git$tag <- "changed-@version"
      yaml::write_yaml(config, "_projr.yml")
      expect_true(projr_publish_retry(project = project))

      complete <- .gh_read_release(
        "fixture/project",
        "v1.0.1-feature_2ffoo",
        "fixture-token"
      )
      expect_true(all(
        c(package, "raw-data-v1.0.1.zip") %in% names(complete$assets)
      ))
      expect_identical(
        projr_buildlog()$destinations$github$release$destination,
        "v1.0.1-feature_2ffoo"
      )
      archive_after <- .gh_read_release(
        "fixture/project",
        "archive",
        "fixture-token"
      )
      expect_identical(archive_after$id, archive_before$id)
      expect_true("raw-data-v1.0.1.zip" %in% names(archive_after$assets))

      # Preserves existing versioned GitHub release behavior when build.git.tag is false
      config$build$git <- list(tag = FALSE)
      config$remotes$github$release$tag <- "@version"
      config$build$dest <- list(release = list(content = "code"))
      yaml::write_yaml(config, "_projr.yml")
      expect_true(projr_build_patch(project = project, msg = "Legacy release"))
      expect_identical(
        git("-C", upstream, "rev-parse", "refs/tags/v1.0.2"),
        git("-C", upstream, "rev-parse", "refs/heads/feature/foo")
      )
      legacy_release <- .gh_read_release(
        "fixture/project",
        "v1.0.2",
        "fixture-token"
      )
      expect_false(is.null(legacy_release))
      expect_length(legacy_release$assets, 0L)
    },
    force = TRUE,
    quiet = TRUE
  )
})
