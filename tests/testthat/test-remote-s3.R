# These tests need an S3-compatible server. Set PROJR_TEST_S3_ENDPOINT (for
# example a moto or MinIO server); they create their own buckets.
.test_s3_bucket <- function(env = parent.frame()) {
  endpoint <- Sys.getenv("PROJR_TEST_S3_ENDPOINT")
  testthat::skip_if(!nzchar(endpoint), "PROJR_TEST_S3_ENDPOINT is not set")
  testthat::skip_if_not_installed("paws.storage")
  withr::local_envvar(
    AWS_ACCESS_KEY_ID = Sys.getenv("PROJR_TEST_S3_KEY", "test"),
    AWS_SECRET_ACCESS_KEY = Sys.getenv("PROJR_TEST_S3_SECRET", "test"),
    .local_envir = env
  )
  bucket <- paste0("projr-", gsub("-", "", uuid::UUIDgenerate()))
  target <- list(bucket = bucket, endpoint = endpoint, region = "us-east-1")
  .s3_client(target)$create_bucket(Bucket = bucket)
  target
}

.test_s3_keys <- function(target, prefix = "") {
  .with_s3_target(target, sort(.s3_list_rel(prefix)))
}

test_that("S3 primitives list, read, write, delete and claim", {
  skip_if(.is_test_select())
  target <- .test_s3_bucket()
  path <- withr::local_tempfile()
  writeLines("a", path)
  .with_s3_target(target, {
    .s3_put(path, "root/raw-data/v0.0.1/a.txt")
    .s3_put(path, "root/raw-data/v0.0.1/sub/b.txt")
    .s3_put(path, "root/VERSION")
    expect_identical(
      sort(.s3_list_rel("root/raw-data")),
      c("v0.0.1/a.txt", "v0.0.1/sub/b.txt")
    )
    expect_true(.s3_dir_exists("root/raw-data"))
    expect_false(.s3_dir_exists("root/output"))
    expect_identical(.remote_ls_final_s3("root"), "raw-data")
    out <- withr::local_tempfile()
    .s3_get("root/VERSION", out)
    expect_identical(readLines(out), "a")
    expect_null(.s3_etag("root/missing"))

    # The claim is exclusive and released only by its owner.
    release <- .s3_claim("root")
    expect_error(.s3_claim("root"), class = "projr_build_locked")
    release()
    expect_false(.s3_exists("root/.projr/build.lock"))

    .s3_delete_prefix("root/raw-data")
    expect_identical(.s3_list_rel("root"), "VERSION")
  })
})

.test_s3_project <- function(target, dest, env = parent.frame()) {
  project <- normalizePath(
    withr::local_tempdir(.local_envir = env),
    winslash = "/"
  )
  withr::local_dir(project, .local_envir = env)
  yaml::write_yaml(
    list(
      directories = list(
        "raw-data" = list(path = "_raw_data"),
        output = list(path = "_output")
      ),
      remotes = list(s3 = list(store = c(target, dest))),
      build = list(
        git = FALSE,
        scripts = list(),
        dest = list(store = list(content = list("raw-data", "output")))
      )
    ),
    "_projr.yml"
  )
  writeLines("0.0.1", "VERSION")
  fs::dir_create("_raw_data")
  writeLines("a", file.path("_raw_data", "a.txt"))
  .build_project_approve(project)
  project
}

test_that("production builds publish to an S3 archive", {
  skip_if(.is_test_select())
  target <- .test_s3_bucket()
  project <- .test_s3_project(target, list(prefix = "study"))
  expect_true(projr_yml_check())

  projr_build_patch(msg = "First", project = project)
  keys <- .test_s3_keys(target, "study")
  expect_true("raw-data/v0.0.2/a.txt" %in% keys)
  # Nothing is uploaded for the empty output directory; its history row says so.
  expect_false(any(startsWith(keys, "output/")))
  expect_true(all(
    c(
      "VERSION",
      "VERSION-history.csv",
      "BUILD-history.csv",
      "manifests/FORMAT"
    ) %in%
      keys
  ))
  expect_false(any(startsWith(keys, ".projr/")))
  version <- .with_s3_target(target, .remote_get_version_file("s3", "study"))
  expect_true("Project: 0.0.2" %in% version)

  # Unchanged raw data reuses its copy; a change publishes a new one.
  projr_build_patch(msg = "Second", project = project)
  expect_false(any(startsWith(
    .test_s3_keys(target, "study"),
    "raw-data/v0.0.3"
  )))
  writeLines("b", file.path("_raw_data", "a.txt"))
  projr_build_patch(msg = "Third", project = project)
  keys <- .test_s3_keys(target, "study")
  expect_true("raw-data/v0.0.4/a.txt" %in% keys)
  manifest <- .with_s3_target(
    target,
    .remote_get_manifest("s3", "study", "raw-data")
  )
  # Every build is recorded; v0.0.3 reuses v0.0.2's files.
  expect_setequal(manifest$version, c("v0.0.2", "v0.0.3", "v0.0.4"))
  history <- .with_s3_target(target, {
    path <- withr::local_tempfile()
    .s3_get("study/BUILD-history.csv", path)
    utils::read.csv(path)
  })
  expect_identical(nrow(history), 3L)
})

test_that("a latest S3 destination replaces its files", {
  skip_if(.is_test_select())
  target <- .test_s3_bucket()
  project <- .test_s3_project(target, list(structure = "latest"))
  writeLines("x", file.path("_raw_data", "old.txt"))
  projr_build_patch(msg = "First", project = project)
  expect_true(all(
    c("raw-data/a.txt", "raw-data/old.txt") %in% .test_s3_keys(target)
  ))
  unlink(file.path("_raw_data", "old.txt"))
  projr_build_patch(msg = "Second", project = project)
  keys <- .test_s3_keys(target)
  expect_true("raw-data/a.txt" %in% keys)
  expect_false("raw-data/old.txt" %in% keys)
})

test_that("S3 remote settings are validated", {
  skip_if(.is_test_select())
  withr::local_dir(withr::local_tempdir())
  writeLines("0.0.1", "VERSION")
  write <- function(settings) {
    yaml::write_yaml(
      list(directories = list(), remotes = list(s3 = list(store = settings))),
      "_projr.yml"
    )
  }
  write(list(bucket = "b", endpoint = "https://ns.s3.hf.co", prefix = "p"))
  expect_true(projr_yml_check())
  write(list(endpoint = "https://ns.s3.hf.co"))
  expect_error(projr_yml_check(), "bucket")
  write(list(bucket = "b", endpoint = "ns.s3.hf.co"))
  expect_error(projr_yml_check(), "http")
  write(list(bucket = "b", secret = "x"))
  expect_error(projr_yml_check(), class = "projr_config_error")
})

test_that("projr_get, projr_restore and projr_source read from S3", {
  skip_if(.is_test_select())
  target <- .test_s3_bucket()
  project <- .test_s3_project(target, list(prefix = "study"))
  projr_build_patch(msg = "First", project = project)
  writeLines("b", file.path("_raw_data", "a.txt"))
  projr_build_patch(msg = "Second", project = project)

  # Latest and an earlier version, verified against the manifest.
  out <- withr::local_tempdir()
  projr_get("s3", remote = "store", label = "raw-data", out = out)
  expect_identical(readLines(file.path(out, "raw-data", "a.txt")), "b")
  old <- withr::local_tempdir()
  projr_get(
    "s3",
    remote = "store",
    label = "raw-data",
    version = "0.0.2",
    out = old
  )
  expect_identical(readLines(file.path(old, "raw-data", "a.txt")), "a")

  # Restore the checkout's inputs from the S3 archive.
  unlink("_raw_data", recursive = TRUE)
  projr_restore("raw-data", destination = "s3:store")
  expect_identical(readLines(file.path("_raw_data", "a.txt")), "b")

  # And fetch them as a source.
  unlink("_raw_data", recursive = TRUE)
  projr_source("raw-data", remote = "store", conflict = "remote")
  expect_identical(readLines(file.path("_raw_data", "a.txt")), "b")
})

test_that("large S3 uploads go in parts and downloads stream to disk", {
  skip_if(.is_test_select())
  target <- .test_s3_bucket()
  # Parts of 5 MiB, the S3 minimum, so a 12 MiB file uses three.
  withr::local_envvar(PROJR_S3_PART_SIZE = as.character(5 * 1024^2))
  path <- withr::local_tempfile()
  bytes <- as.raw(sample.int(256L, 12 * 1024^2, replace = TRUE) - 1L)
  writeBin(bytes, path)
  .with_s3_target(target, {
    .s3_put(path, "big/file.bin")
    out <- withr::local_tempfile()
    .s3_get("big/file.bin", out)
    expect_identical(
      unname(tools::md5sum(out)),
      unname(tools::md5sum(path))
    )
  })
})
