test_that("a build sends its labels and metadata to a Zenodo draft", {
  skip_if(.is_test_cran())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  zenodo <- .test_local_zenodo()
  usethis::with_project(project, {
    config <- .yml_get("default")
    config$build$steps <- character()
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
    backups <- grep(
      "/publication-recovery/[^/]+/assets/",
      gsub("\\", "/", zenodo$downloads, fixed = TRUE),
      value = TRUE
    )
    expect_gt(length(backups), 0L)
    expect_true(all(nchar(basename(dirname(backups))) <= 16L))
    expect_true(all(nchar(basename(backups)) <= 16L))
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
  skip_if(.is_test_cran())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  zenodo <- .test_local_zenodo()
  usethis::with_project(project, {
    config <- .yml_get("default")
    config$build$steps <- character()
    config$build$local <- NULL
    config$build$dest <- list(
      deposit = list(
        content = "raw-data",
        split = list(`max-size` = 128, mode = "even")
      )
    )
    config$remotes$zenodo <- list(
      deposit = list(concept = 100L, prefix = "team-a")
    )
    .yml_set(config)
    projr_version_set("1.2.2-1")
    raw <- config$directories[["raw-data"]]$path
    dir.create(raw, showWarnings = FALSE)
    writeLines("sample", file.path(raw, "sample.txt"))
    writeBin(as.raw(0:255), file.path(raw, "sample.bin"))
    local_mocked_bindings(.pub_transfer_stage = function() {
      stop("unexpected copy")
    })
    projr_build_patch("to zenodo", project = project)
    # Publish the draft on "Zenodo's website".
    zenodo$record <- zenodo$draft
    zenodo$draft <- NULL
    unlink(raw, recursive = TRUE)
    projr_restore(destination = "deposit")
    expect_identical(readLines(file.path(raw, "sample.txt")), "sample")
    expect_identical(
      readBin(file.path(raw, "sample.bin"), "raw", 257),
      as.raw(0:255)
    )
  })
})

test_that("a Zenodo destination's version and quota are checked", {
  skip_if(.is_test_cran())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  zenodo <- .test_local_zenodo()
  usethis::with_project(project, {
    config <- .yml_get("default")
    config$build$steps <- character()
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
      "has room for"
    )
  })
})

test_that("an upload over GitHub's asset limit stops before sending", {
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

test_that("a Zenodo write stops once another build takes the lock", {
  zenodo <- .test_local_zenodo()
  zenodo$draft <- "102"
  zenodo$files[["102"]] <- list()
  withr::local_options(projr.github.transport = "zenodo")
  lock <- withr::local_tempfile(lines = "a")
  claim <- .zen_upload("draft-102", lock, "projr-manifest.lock", FALSE)
  previous <- .pub_state$github
  withr::defer(.pub_state$github <- previous)
  .pub_state$github <- list2env(list(tag = "draft-102", claim_id = claim$id))
  expect_no_error(.zen_upload("draft-102", lock, "x.zip", FALSE))
  # Another build replaces the lock.
  .pub_state$github$claim_id <- "someone-else"
  expect_error(
    .zen_upload("draft-102", lock, "y.zip", FALSE),
    "Another build has claimed Zenodo deposition draft 102"
  )
  expect_error(
    .zen_delete(.zen_release("draft-102")$assets[["x.zip"]]$id),
    "Another build has claimed"
  )
})

test_that("a build after publishing continues the record's history", {
  skip_if(.is_test_cran())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  zenodo <- .test_local_zenodo()
  usethis::with_project(project, {
    config <- .yml_get("default")
    config$build$steps <- character()
    config$build$local <- NULL
    config$build$dest <- list(deposit = list(content = "raw-data"))
    config$remotes$zenodo <- list(
      deposit = list(concept = 100L, prefix = "team-a")
    )
    .yml_set(config)
    projr_version_set("1.2.2-1")
    raw <- config$directories[["raw-data"]]$path
    dir.create(raw, showWarnings = FALSE)
    writeLines("one", file.path(raw, "sample.txt"))
    projr_build_patch("first", project = project)
    # Publish; the next build opens a new version that copies the files.
    zenodo$record <- zenodo$draft
    zenodo$draft <- NULL
    rm(list = ls(.zen_state), envir = .zen_state)
    writeLines("two", file.path(raw, "sample.txt"))
    projr_build_patch("second", project = project)
    expect_identical(zenodo$draft, "103")
    expect_true(all(
      c("team-a-raw-data-v1.2.3.zip", "team-a-raw-data-v1.2.4.zip") %in%
        names(zenodo$files[["103"]])
    ))
    # The new version's history holds both builds.
    bundle <- withr::local_tempfile(fileext = ".zip")
    writeBin(zenodo$files[["103"]][["team-a-projr.zip"]], bundle)
    dir <- withr::local_tempdir()
    utils::unzip(bundle, "BUILD-history.csv", exdir = dir)
    history <- utils::read.csv(file.path(dir, "BUILD-history.csv"))
    expect_identical(
      sub("^v", "", history$build_version),
      c("1.2.3", "1.2.4")
    )
  })
})

test_that("Zenodo requests wait and retry after HTTP 429", {
  calls <- 0L
  local_mocked_bindings(
    .gh_request = function(...) {
      calls <<- calls + 1L
      if (calls == 1L) {
        return(list(status = 429L, headers = list(`retry-after` = "0")))
      }
      list(status = 200L, headers = list(), body_raw = charToRaw("{}"))
    }
  )
  withr::local_envvar(PROJR_OUTPUT_LEVEL = "none")
  expect_identical(.zen_call("GET", "deposit/depositions/1", "x")$status, 200L)
  expect_identical(calls, 2L)
})

# A project sending raw-data to concept 100, whose open draft 102 already
# holds a file from outside projr.
.test_zenodo_shared_draft <- function(zenodo, foreign = 40000L, size = 20000L) {
  zenodo$draft <- "102"
  zenodo$files[["102"]] <- list(other.dat = as.raw(seq_len(foreign) %% 256))
  config <- .yml_get("default")
  config$build$steps <- character()
  config$build$local <- NULL
  config$build$dest <- list(deposit = list(content = "raw-data"))
  config$remotes$zenodo <- list(
    deposit = list(concept = 100L, prefix = "team-a")
  )
  .yml_set(config)
  projr_version_set("1.2.2-1")
  raw <- config$directories[["raw-data"]]$path
  dir.create(raw, showWarnings = FALSE)
  for (name in c("a.bin", "b.bin")) {
    writeBin(as.raw(sample.int(256L, size, TRUE) - 1L), file.path(raw, name))
  }
  config
}

test_that("a draft with files from outside projr takes a first build", {
  skip_if(.is_test_cran())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  zenodo <- .test_local_zenodo()
  usethis::with_project(project, {
    .test_zenodo_shared_draft(zenodo)
    projr_build_patch("first", project = project)
    expect_setequal(
      names(zenodo$files[["102"]]),
      c("other.dat", "team-a-raw-data-v1.2.3.zip", "team-a-projr.zip")
    )
  })
})

test_that("a build that would overfill a Zenodo draft sends nothing", {
  skip_if(.is_test_cran())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  zenodo <- .test_local_zenodo()
  usethis::with_project(project, {
    config <- .test_zenodo_shared_draft(zenodo)
    # Each part fits on its own; together they do not.
    config$build$dest$deposit$split <- list(`max-files` = 1L)
    .yml_set(config)
    withr::local_envvar(PROJR_ZENODO_QUOTA = "100KB")
    expect_error(
      projr_build_patch("too big", project = project),
      "has room for .* Nothing was sent"
    )
    expect_identical(names(zenodo$files[["102"]]), "other.dat")
    # Zenodo's default file limit applies when the size fits.
    withr::local_envvar(
      PROJR_ZENODO_QUOTA = "1GB",
      PROJR_ZENODO_MAX_FILES = "4"
    )
    expect_error(
      projr_build_patch("too many", project = project),
      "and 3 files, but this build would add about .* in 4 files"
    )
    expect_identical(names(zenodo$files[["102"]]), "other.dat")
  })
})

test_that("projr assumes Zenodo's default quota", {
  withr::local_envvar(PROJR_ZENODO_QUOTA = NA, PROJR_ZENODO_MAX_FILES = NA)
  expect_identical(.zen_quota(), list(size = 50e9, files = 100, assumed = TRUE))
  expect_false(.zen_quota(list(quota_size = 1e11))$assumed)
  withr::local_envvar(PROJR_ZENODO_MAX_FILES = "many")
  expect_error(.zen_quota(), "whole number")
})

test_that("an unchanged label does not count against the Zenodo quota", {
  skip_if(.is_test_cran())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  zenodo <- .test_local_zenodo()
  usethis::with_project(project, {
    .test_zenodo_shared_draft(zenodo, size = 200000L)
    # Room for raw-data once, not twice.
    withr::local_envvar(PROJR_ZENODO_QUOTA = "700KB")
    projr_build_patch("first", project = project)
    projr_build_patch("unchanged", project = project)
    expect_false("team-a-raw-data-v1.2.4.zip" %in% names(zenodo$files[["102"]]))
  })
})

test_that("a Zenodo draft receives the build's code and package as files", {
  skip_if(.is_test_cran())
  skip_if(Sys.which("git") == "")
  project <- withr::local_tempdir()
  upstream <- withr::local_tempdir()
  withr::local_envvar(PROJR_GIT_USE_GERT = "false")
  git <- function(...) trimws(processx::run("git", c(...))$stdout)
  zenodo <- .test_local_zenodo()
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
        remotes = list(
          zenodo = list(deposit = list(concept = 100L, prefix = "team-a"))
        ),
        build = list(
          git = TRUE,
          steps = "analysis.R",
          `r-packages` = list(snapshot = FALSE),
          dest = list(deposit = list(content = c("code", "package")))
        )
      )
      yaml::write_yaml(config, "_projr.yml")
      writeLines(
        c(
          "Package: zenododata",
          "Title: Test Package",
          "Description: A package for a Zenodo fixture.",
          "Version: 1.0.0",
          "Author: Test Author",
          "Maintainer: Test Author <test@example.org>",
          "License: MIT"
        ),
        "DESCRIPTION"
      )
      writeLines(character(), "NAMESPACE")
      writeLines("1.0.0", "VERSION")
      writeLines("x <- 1", "analysis.R")
      dir.create("inputs")
      writeLines("fixture", "inputs/sample")
      git("add", ".")
      git("commit", "-m", "Analysis")
      git("remote", "add", "origin", upstream)
      git("push", "-u", "origin", "main")

      # No GitHub tag check: the draft is not a release of this repository.
      expect_true(projr_build_patch(project = project, msg = "Release"))
      expect_identical(zenodo$draft, "102")
      expect_setequal(
        names(zenodo$files[["102"]]),
        c(
          "team-a-code-v1.0.1.zip",
          "team-a-package-v1.0.1.zip",
          "team-a-projr.zip"
        )
      )
      code_zip <- withr::local_tempfile(fileext = ".zip")
      writeBin(zenodo$files[["102"]][["team-a-code-v1.0.1.zip"]], code_zip)
      expect_true(
        "source-v1.0.1.tar.gz" %in%
          basename(utils::unzip(code_zip, list = TRUE)$Name)
      )
      package_zip <- withr::local_tempfile(fileext = ".zip")
      writeBin(
        zenodo$files[["102"]][["team-a-package-v1.0.1.zip"]],
        package_zip
      )
      expect_true(
        "zenododata_1.0.1.tar.gz" %in%
          basename(utils::unzip(package_zip, list = TRUE)$Name)
      )
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("Zenodo quota counts the parts of a new empty marker", {
  skip_if(.is_test_cran())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  zenodo <- .test_local_zenodo()
  usethis::with_project(project, {
    config <- .yml_get("default")
    config$build$steps <- character()
    config$build$local <- NULL
    config$build$dest <- list(
      deposit = list(
        content = "raw-data",
        cue = "always",
        split = list(`max-size` = 4)
      )
    )
    config$remotes$zenodo <- list(
      deposit = list(concept = 100L, prefix = "team-a")
    )
    .yml_set(config)
    fs::dir_create(config$directories[["raw-data"]]$path)
    withr::local_envvar(PROJR_ZENODO_MAX_FILES = "3")
    expect_error(
      projr_build_patch("empty", project = project),
      "in 5 files.*Nothing was sent"
    )
    expect_length(zenodo$files[["102"]], 0L)
  })
})

test_that("Zenodo quota counts every retained part on a removal-only latest sync", {
  skip_if(.is_test_cran())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  zenodo <- .test_local_zenodo()
  usethis::with_project(project, {
    config <- .test_zenodo_shared_draft(zenodo, size = 512L)
    config$remotes$zenodo$deposit$structure <- "latest"
    .yml_set(config)
    projr_build_patch("first", project = project)
    before <- zenodo$files[["102"]]
    unlink(file.path(config$directories[["raw-data"]]$path, "b.bin"))
    config$build$dest$deposit$split <- list(`max-size` = 128)
    .yml_set(config)
    withr::local_envvar(PROJR_ZENODO_MAX_FILES = "5")
    expect_error(
      projr_build_patch("remove", project = project),
      "and 4 files, but .* in 7 files.*Nothing was sent"
    )
    expect_identical(zenodo$files[["102"]], before)
  })
})

.test_zenodo_latest <- function(strategy = "sync-diff", limit = 128) {
  config <- .yml_get("default")
  config$build$steps <- character()
  config$build$local <- NULL
  config$build$dest <- list(
    deposit = list(
      content = "raw-data",
      strategy = strategy,
      split = list(`max-size` = limit)
    )
  )
  config$remotes$zenodo <- list(
    deposit = list(concept = 100L, prefix = "team-a", structure = "latest")
  )
  .yml_set(config)
  dir <- config$directories[["raw-data"]]$path
  fs::dir_create(dir)
  dir
}

test_that("Zenodo keeps the marker and lock in the peak count until replacement", {
  skip_if(.is_test_cran())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  zenodo <- .test_local_zenodo()
  usethis::with_project(project, {
    dir <- .test_zenodo_latest()
    projr_build_patch("empty", project = project)
    before <- zenodo$files[["102"]]
    expect_true("team-a-raw-data-empty.zip" %in% names(before))
    writeBin(as.raw(0:255), file.path(dir, "x"))
    withr::local_envvar(PROJR_ZENODO_MAX_FILES = "5")
    local_mocked_bindings(.zen_upload = function(...) stop("unexpected upload"))
    expect_error(
      projr_build_patch("full", project = project),
      "publication lock is 6 files.*Nothing was sent"
    )
    expect_identical(zenodo$files[["102"]], before)
  })
})

test_that("Zenodo quota uses each title's split settings in either order", {
  skip_if(.is_test_cran())
  check <- function(reverse) {
    project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
    zenodo <- .test_local_zenodo()
    usethis::with_project(project, {
      config <- .yml_get("default")
      config$build$steps <- character()
      config$build$local <- NULL
      config$directories[["raw-other"]] <- list(path = "other")
      config$build$dest <- list(
        deposit = list(content = "raw-data"),
        second = list(content = "raw-other", split = list(`max-size` = 128))
      )
      remote <- list(concept = 100L, prefix = "team-a")
      config$remotes$zenodo <- list(deposit = remote, second = remote)
      if (reverse) {
        config$build$dest <- rev(config$build$dest)
        config$remotes$zenodo <- rev(config$remotes$zenodo)
      }
      .yml_set(config)
      dir <- config$directories[["raw-data"]]$path
      fs::dir_create(c(dir, "other"))
      writeBin(raw(3), file.path(dir, "small"))
      writeBin(raw(512), file.path("other", "x.bin"))
      withr::local_envvar(PROJR_ZENODO_MAX_FILES = "4")
      expect_error(
        projr_build_patch("shared", project = project),
        "in 8 files.*Nothing was sent"
      )
      expect_length(zenodo$files[["102"]], 0L)
    })
  }
  check(FALSE)
  check(TRUE)
})

test_that("Zenodo merges retained split files under the publication claim", {
  skip_if(.is_test_cran())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  zenodo <- .test_local_zenodo()
  usethis::with_project(project, {
    dir <- .test_zenodo_latest("upload-all")
    withr::local_envvar(PROJR_ZENODO_MAX_FILES = "8")
    writeBin(as.raw(0:255), file.path(dir, "x.bin"))
    projr_build_patch("first", project = project)
    unlink(file.path(dir, "x.bin"))
    writeBin(as.raw(255:0), file.path(dir, "y.bin"))
    expect_true(projr_build_patch("append", project = project))
    files <- zenodo$files[["102"]]
    piece <- function(i) files[[sprintf("team-a-raw-data-part%02dof06.bin", i)]]
    expect_identical(c(piece(1), piece(2)), as.raw(0:255))
    expect_identical(c(piece(4), piece(5)), as.raw(255:0))
  })
})

test_that("a Zenodo retry counts the saved prefix only once", {
  skip_if(.is_test_cran())
  skip_if(Sys.which("git") == "")
  project <- .test_setup_project(git = TRUE, rm_engine = TRUE, base_name = "")
  zenodo <- .test_local_zenodo()
  usethis::with_project(project, {
    origin <- withr::local_tempdir()
    .test_git_init_branch("main", origin, bare = TRUE)
    git <- function(...) processx::run("git", c(...))
    git("branch", "-M", "main")
    git("remote", "add", "origin", origin)
    git("push", "-u", "origin", "main")
    dir <- .test_zenodo_latest()
    config <- .yml_get("default")
    config$remotes$zenodo$deposit$structure <- "archive"
    config$build$git <- TRUE
    .yml_set(config)
    writeBin(as.raw(0:255), file.path(dir, "x.bin"))
    withr::local_envvar(PROJR_ZENODO_MAX_FILES = "5")
    upload <- .zen_upload
    interrupt <- TRUE
    sent <- character()
    local_mocked_bindings(.zen_upload = function(
      tag,
      file_path,
      asset_name,
      overwrite
    ) {
      sent <<- c(sent, asset_name)
      if (interrupt && endsWith(asset_name, "part02of03.bin")) {
        stop("interrupted")
      }
      upload(tag, file_path, asset_name, overwrite)
    })
    expect_error(projr_build_patch("split", project = project), "interrupted")
    saved <- names(zenodo$files[["102"]])
    expect_length(saved, 1L)
    interrupt <- FALSE
    sent <- character()
    expect_true(projr_publish_retry(project = project))
    expect_false(any(saved %in% sent))
    expect_length(zenodo$files[["102"]], 4L)
  })
})

test_that("Zenodo credits a complete group when replacing it with one ZIP", {
  skip_if(.is_test_cran())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  zenodo <- .test_local_zenodo()
  usethis::with_project(project, {
    dir <- .test_zenodo_latest(limit = "128KB")
    path <- file.path(dir, "x.bin")
    writeBin(raw(192 * 1024), path)
    projr_build_patch("split", project = project)
    withr::local_seed(236)
    writeBin(as.raw(sample.int(256, 112 * 1024, TRUE) - 1L), path)
    withr::local_envvar(PROJR_ZENODO_QUOTA = "280KB")
    expect_true(projr_build_patch("single", project = project))
    expect_setequal(
      names(zenodo$files[["102"]]),
      c("team-a-raw-data.zip", "team-a-projr.zip")
    )
  })
})

test_that("disabling Zenodo splitting still counts retained remote files before upload", {
  skip_if(.is_test_cran())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  zenodo <- .test_local_zenodo()
  usethis::with_project(project, {
    dir <- .test_zenodo_latest("upload-all", "128KB")
    path <- file.path(dir, "x.bin")
    writeBin(raw(192 * 1024), path)
    projr_build_patch("split", project = project)
    before <- zenodo$files[["102"]]
    unlink(path)
    writeBin(raw(112 * 1024), file.path(dir, "y.bin"))
    config <- .yml_get("default")
    config$build$dest$deposit$split <- FALSE
    .yml_set(config)
    withr::local_envvar(PROJR_ZENODO_QUOTA = "280KB")
    local_mocked_bindings(.zen_upload = function(...) stop("unexpected upload"))
    expect_error(
      projr_build_patch("merge", project = project),
      "Nothing was sent"
    )
    expect_identical(zenodo$files[["102"]], before)
  })
})
