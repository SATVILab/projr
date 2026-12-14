test_that("an S3 journal inventories once and batches first-touch backups", {
  journal <- withr::local_tempdir()
  keys <- c("root/old-1", "root/old-2", "root/new")
  listings <- 0L
  gets <- list()
  local_mocked_bindings(
    .s3_list = function(prefix) {
      expect_identical(prefix, "root")
      listings <<- listings + 1L
      keys[1:2]
    },
    .s3_exists = function(...) stop("unexpected HEAD request"),
    .s3_get_many_enabled = function() TRUE,
    .s3_get_many = function(keys, paths) {
      expect_length(list.files(journal, pattern = "[.]rds$"), 0L)
      gets[[length(gets) + 1L]] <<- keys
      for (i in seq_along(keys)) {
        writeLines(keys[[i]], paths[[i]])
      }
    }
  )
  previous <- .pub_state$s3_journal
  withr::defer(.pub_state$s3_journal <- previous)
  .pub_state$s3_journal <- .pub_s3_journal(journal, "root")
  .pub_s3_backup(keys)
  .pub_s3_backup(rev(keys))
  expect_identical(listings, 1L)
  expect_identical(gets, list(keys[1:2]))
  for (i in seq_along(keys)) {
    path <- file.path(journal, paste0("object-", .stage_digest(keys[[i]])))
    record <- readRDS(paste0(path, ".rds"))
    expect_identical(record$key, keys[[i]])
    if (i < 3L) {
      expect_identical(
        record$checksum,
        digest::digest(file = path, algo = "sha256")
      )
    } else {
      expect_null(record$checksum)
      expect_false(file.exists(path))
    }
  }
})

test_that("S3 primitives list, read, write, delete and claim", {
  target <- .test_s3_bucket()
  path <- withr::local_tempfile()
  writeLines("a", path)
  .with_s3_target(target, {
    .s3_put(path, .test_s3_k(target, "root/raw-data/v0.0.1/a.txt"))
    .s3_put(path, .test_s3_k(target, "root/raw-data/v0.0.1/sub/b.txt"))
    .s3_put(path, .test_s3_k(target, "root/VERSION"))
    expect_identical(
      sort(.s3_list_rel(.test_s3_k(target, "root/raw-data"))),
      c("v0.0.1/a.txt", "v0.0.1/sub/b.txt")
    )
    expect_true(.s3_dir_exists(.test_s3_k(target, "root/raw-data")))
    expect_false(.s3_dir_exists(.test_s3_k(target, "root/output")))
    expect_identical(
      .remote_ls_final_s3(.test_s3_k(target, "root")),
      "raw-data"
    )
    out <- withr::local_tempfile()
    .s3_get(.test_s3_k(target, "root/VERSION"), out)
    expect_identical(readLines(out), "a")
    expect_null(.s3_etag(.test_s3_k(target, "root/missing")))

    # The claim is exclusive and released only by its owner.
    release <- .s3_claim(.test_s3_k(target, "root"))
    expect_error(
      .s3_claim(.test_s3_k(target, "root")),
      class = "projr_build_locked"
    )
    release()
    expect_false(.s3_exists(.test_s3_k(target, "root/.projr/build.lock")))

    .s3_delete_prefix(.test_s3_k(target, "root/raw-data"))
    expect_identical(.s3_list_rel(.test_s3_k(target, "root")), "VERSION")
  })
})

.test_s3_project <- function(target, dest, env = parent.frame()) {
  # Leave room for both SHA-256 digests in the Windows publication journal path.
  project <- normalizePath(
    withr::local_tempdir(pattern = "", .local_envir = env),
    winslash = "/"
  )
  withr::local_dir(project, .local_envir = env)
  yaml::write_yaml(
    list(
      directories = list(
        "raw-data" = list(path = "_raw_data"),
        output = list(path = "_output")
      ),
      remotes = list(
        s3 = list(store = c(target[setdiff(names(target), "scope")], dest))
      ),
      build = list(
        git = FALSE,
        steps = list(),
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
  target <- .test_s3_bucket()
  project <- .test_s3_project(
    target,
    list(prefix = .test_s3_k(target, "study"))
  )
  expect_true(projr_yml_check())

  projr_build_patch(msg = "First", project = project)
  keys <- .test_s3_keys(target, .test_s3_k(target, "study"))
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
  expect_identical(
    keys[startsWith(keys, ".projr/")],
    ".projr/publication-generation"
  )
  version <- .with_s3_target(
    target,
    .remote_get_version_file("s3", .test_s3_k(target, "study"))
  )
  expect_true("Project: 0.0.2" %in% version)

  # Unchanged raw data reuses its copy; a change publishes a new one.
  projr_build_patch(msg = "Second", project = project)
  expect_false(any(startsWith(
    .test_s3_keys(target, .test_s3_k(target, "study")),
    "raw-data/v0.0.3"
  )))
  writeLines("b", file.path("_raw_data", "a.txt"))
  projr_build_patch(msg = "Third", project = project)
  keys <- .test_s3_keys(target, .test_s3_k(target, "study"))
  expect_true("raw-data/v0.0.4/a.txt" %in% keys)
  manifest <- .with_s3_target(
    target,
    .remote_get_manifest("s3", .test_s3_k(target, "study"), "raw-data")
  )
  # Every build is recorded; v0.0.3 reuses v0.0.2's files.
  expect_setequal(manifest$version, c("v0.0.2", "v0.0.3", "v0.0.4"))
  history <- .with_s3_target(target, {
    path <- withr::local_tempfile()
    .s3_get(.test_s3_k(target, "study/BUILD-history.csv"), path)
    utils::read.csv(path)
  })
  expect_identical(nrow(history), 3L)
})

test_that("S3 retries a shared latest publication after payload and close failures", {
  skip_if(Sys.which("git") == "")
  target <- .test_s3_bucket()
  prefix <- .test_s3_k(target, "shared")
  project <- .test_s3_project(
    target,
    list(prefix = prefix, structure = "latest")
  )
  config <- yaml::read_yaml("_projr.yml")
  config$remotes$s3$alias <- config$remotes$s3$store
  config$build$git <- TRUE
  config$build$dest <- list(
    store = list(content = "raw-data"),
    alias = list(content = "output")
  )
  yaml::write_yaml(config, "_projr.yml")
  writeLines(
    'writeLines(readLines("_raw_data/a.txt"), projr::projr_path_get("output", "result"))',
    "analysis.R"
  )
  config$build$steps <- "analysis.R"
  yaml::write_yaml(config, "_projr.yml")
  git <- function(...) processx::run("git", c(...))
  upstream <- withr::local_tempdir()
  git("init", "--quiet", "--bare", "-b", "main", upstream)
  git("init", "--quiet", "-b", "main")
  .test_setup_project_git_config()
  git("add", ".")
  git("commit", "-qm", "fixture")
  git("remote", "add", "origin", upstream)
  git("push", "-u", "origin", "main")

  projr_build_patch(project = project)
  before <- .with_s3_target(target, .pub_seen("s3", prefix))
  out <- withr::local_tempdir()
  get <- function() {
    projr_get(
      "s3",
      remote = "store",
      label = c("raw-data", "output"),
      out = out,
      overwrite = TRUE
    )
  }
  lock <- function() {
    .with_s3_target(target, .s3_exists(.s3_key(prefix, ".projr/build.lock")))
  }
  get()
  read_label <- .get_s3_label
  interleave <- TRUE
  local_mocked_bindings(.get_s3_label = function(...) {
    found <- read_label(...)
    if (interleave) {
      interleave <<- FALSE
      .with_s3_target(target, {
        release <- .s3_claim(prefix)
        on.exit(release())
        .pub_advance_generation("s3", prefix)
      })
    }
    found
  })
  writeLines("local edit", file.path(out, "raw-data", "a.txt"))
  expect_error(get(), "archive changed while it was being read")
  expect_identical(readLines(file.path(out, "raw-data", "a.txt")), "local edit")
  get()
  writeLines("b", file.path("_raw_data", "a.txt"))
  send <- .dest_send_label
  upload <- .pub_upload
  restore <- .pub_s3_restore
  point <- "payload"
  local_mocked_bindings(
    .dest_send_label = function(label, ...) {
      if (point == "payload" && label == "output") {
        expect_identical(
          .with_s3_target(target, .pub_seen("s3", prefix)),
          before
        )
        stop("interrupted second S3 title")
      }
      send(label, ...)
    },
    .pub_upload = function(type, remote_pre, workspace, fn, ...) {
      upload(type, remote_pre, workspace, fn, ...)
      if (point == "metadata" && type == "s3" && fn == "VERSION-history.csv") {
        stop("interrupted S3 close")
      }
    },
    .pub_s3_restore = function(journal, remote) {
      if (point == "metadata" && !is.null(.pub_state$transfer)) {
        stop("rollback temporarily unavailable")
      }
      restore(journal, remote)
    }
  )
  expect_error(
    projr_build_patch(project = project),
    "interrupted second S3 title"
  )
  expect_false(lock())
  expect_true(projr_get_check("s3", remote = "store", verify = TRUE)$ok)
  expect_identical(.with_s3_target(target, .pub_seen("s3", prefix)), before)

  point <- "metadata"
  expect_error(projr_publish_retry(project = project), "interrupted S3 close")
  expect_true(lock())
  expect_error(get(), "publication claim")
  expect_identical(readLines(file.path(out, "raw-data", "a.txt")), "a")
  point <- ""
  expect_true(projr_publish_retry(project = project))
  expect_false(lock())
  get()
  expect_identical(readLines(file.path(out, "raw-data", "a.txt")), "b")
  expect_identical(readLines(file.path(out, "output", "result")), "b")
  history <- .with_s3_target(
    target,
    .pub_read("s3", prefix, withr::local_tempdir())
  )
  expect_identical(history$builds$build_version, c("0.0.2", "0.0.3"))
  run <- history$builds$run_id[[2L]]
  expect_setequal(
    history$dirs$directory[history$dirs$run_id == run],
    c("raw-data", "output")
  )
})

test_that("a latest S3 destination replaces its files", {
  target <- .test_s3_bucket()
  project <- .test_s3_project(
    target,
    c(
      list(structure = "latest"),
      if (nzchar(target$scope)) list(prefix = target$scope)
    )
  )
  writeLines("x", file.path("_raw_data", "old.txt"))
  projr_build_patch(msg = "First", project = project)
  expect_true(all(
    c("raw-data/a.txt", "raw-data/old.txt") %in%
      .test_s3_keys(target, target$scope)
  ))
  unlink(file.path("_raw_data", "old.txt"))
  projr_build_patch(msg = "Second", project = project)
  keys <- .test_s3_keys(target, target$scope)
  expect_true("raw-data/a.txt" %in% keys)
  expect_false("raw-data/old.txt" %in% keys)
})

test_that("S3 remote settings are validated", {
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
  target <- .test_s3_bucket()
  project <- .test_s3_project(
    target,
    list(prefix = .test_s3_k(target, "study"))
  )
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
  target <- .test_s3_bucket()
  # Parts of 5 MiB, the S3 minimum, so a 12 MiB file uses three.
  withr::local_envvar(PROJR_S3_PART_SIZE = as.character(5 * 1024^2))
  source <- withr::local_tempdir()
  out <- withr::local_tempdir()
  files <- c("file.bin", "spaces + percent %.txt", "empty")
  bytes <- as.raw(sample.int(256L, 12 * 1024^2, replace = TRUE) - 1L)
  writeBin(bytes, file.path(source, files[[1L]]))
  writeLines("small", file.path(source, files[[2L]]))
  file.create(file.path(source, files[[3L]]))
  .with_s3_target(target, {
    prefix <- .test_s3_k(target, "big")
    .remote_file_add_s3(files, source, prefix)
    .remote_file_get_all_s3(prefix, out)
    expect_setequal(.remote_file_ls_s3(prefix), files)
    expect_identical(
      unname(tools::md5sum(file.path(out, files))),
      unname(tools::md5sum(file.path(source, files)))
    )
  })
})

test_that("S3 clients distinguish effective settings within an operation", {
  restore <- .s3_client_scope()
  withr::defer(restore())
  local_mocked_bindings(
    .s3_new_client = function(config) list(id = new.env(), config = config),
    .s3_profile_credentials = function(profile) list(access_key_id = "fake")
  )
  target <- list(bucket = "b", endpoint = "https://s3.example.org")
  client <- .s3_client(target)
  expect_true(client$config$s3_force_path_style)
  expect_identical(
    .s3_client(c(target, list("path-style" = TRUE, region = "us-east-1"))),
    client
  )
  virtual <- .s3_client(c(target, list("path-style" = FALSE)))
  expect_false(virtual$config$s3_force_path_style)
  expect_false(identical(client, virtual))
  .s3_client(c(target, list(region = "eu-west-2")))
  .s3_client(list(bucket = "b", endpoint = "https://other.example.org"))
  .s3_client(c(target, list("aws-profile" = "first")))
  .s3_client(c(target, list("aws-profile" = "second")))
  expect_length(.s3_state$clients, 6L)

  nested <- function() {
    reset <- .s3_client_scope()
    on.exit(reset())
    .s3_client(target)
  }
  expect_false(identical(nested(), client))
  expect_identical(.s3_client(target), client)
})

test_that("S3 clients refresh between standalone reads and failed builds", {
  skip_if(.is_test_cran())
  project <- .test_s3_project(
    list(bucket = "b", "aws-profile" = "study"),
    list()
  )
  path <- withr::local_tempfile()
  withr::local_envvar(AWS_SHARED_CREDENTIALS_FILE = path)
  rotate <- function(key) {
    writeLines(
      c(
        "[study]",
        paste("aws_access_key_id =", key),
        "aws_secret_access_key = fake-secret"
      ),
      path
    )
  }
  used <- character()
  local_mocked_bindings(.s3_new_client = function(config) {
    used <<- c(used, config$credentials$creds$access_key_id)
    list(
      put_object = function(IfNoneMatch, ...) stop("unexpected upload"),
      head_bucket = function(...) list(),
      head_object = function(...) stop("NoSuchKey"),
      list_objects_v2 = function(...) stop("simulated list failure")
    )
  })
  rotate("one")
  check <- projr_get_check("s3", remote = "store", label = "raw-data")
  expect_match(check$directories$detail, "simulated list failure")
  expect_null(.s3_state$clients)
  rotate("two")
  expect_error(
    projr_get("s3", remote = "store", label = "raw-data"),
    "simulated list failure"
  )
  expect_null(.s3_state$clients)
  rotate("three")
  expect_error(projr_build_patch(project = project), "simulated list failure")
  expect_null(.s3_state$clients)
  expect_identical(used, c("one", "two", "three"))
})

test_that("S3 honors the requested addressing mode when signing for a custom endpoint", {
  skip_if_not_installed("paws.storage")
  withr::local_envvar(
    AWS_ACCESS_KEY_ID = "fake",
    AWS_SECRET_ACCESS_KEY = "fake",
    AWS_SESSION_TOKEN = "",
    AWS_CONFIG_FILE = tempfile(),
    AWS_SHARED_CREDENTIALS_FILE = tempfile()
  )
  .test_s3_project(list(bucket = "sample-bucket"), list())
  address <- function(path_style, endpoint = "https://objects.example.org") {
    projr_yml_remote_add_s3(
      "store",
      bucket = "sample-bucket",
      endpoint = endpoint,
      path_style = path_style,
      overwrite = TRUE,
      dest = FALSE
    )
    target <- projr_yml_get()$remotes$s3$store
    url <- .with_s3_target(target, .s3_presign("get_object", "folder/file"))
    sub("[?].*$", "", url)
  }
  path <- "https://objects.example.org/sample-bucket/folder/file"
  expect_identical(address(NULL), path)
  expect_identical(address(TRUE), path)
  expect_identical(
    address(FALSE),
    if ("s3_virtual_address" %in% names(formals(paws.storage::config))) {
      "https://sample-bucket.objects.example.org/folder/file"
    } else {
      path
    }
  )
  expect_identical(
    address(FALSE, "http://127.0.0.1:9"),
    "http://127.0.0.1:9/sample-bucket/folder/file"
  )
  expect_match(address(NULL, NULL), "^https://sample-bucket[.]s3[.]")
  expect_match(address(TRUE, NULL), "/sample-bucket/folder/file$")
})

test_that("S3 presigning uses the remote profile and signs PUT checksums", {
  skip_if_not_installed("paws.storage")
  dir <- withr::local_tempdir()
  writeLines(
    c(
      "[other]",
      "aws_access_key_id = OTHERKEY",
      "aws_secret_access_key = othersecret",
      "",
      "[hf]",
      "aws_access_key_id = PROFILEKEY",
      "aws_secret_access_key = profilesecret"
    ),
    file.path(dir, "credentials")
  )
  withr::local_envvar(
    AWS_SHARED_CREDENTIALS_FILE = file.path(dir, "credentials"),
    AWS_ACCESS_KEY_ID = "ENVKEY",
    AWS_SECRET_ACCESS_KEY = "envsecret"
  )
  key_used <- function(target) {
    url <- .with_s3_target(target, .s3_presign("get_object", "k"))
    expect_true(startsWith(url, "http://localhost:9/b/k?"))
    sub(".*(?:X-Amz-Credential|AWSAccessKeyId)=([A-Z]+).*", "\\1", url)
  }
  base <- list(
    bucket = "b",
    endpoint = "http://localhost:9",
    region = "us-east-1"
  )
  expect_identical(key_used(base), "ENVKEY")
  target <- c(base, list("aws-profile" = "hf"))
  target$region <- "eu-west-2"
  expect_identical(key_used(target), "PROFILEKEY")
  url <- .with_s3_target(
    target,
    .s3_presign(
      "put_object",
      "payload/k",
      content_md5 = "1B2M2Y8AsgTpgAmY7PhCfg=="
    )
  )
  expect_identical(sub("[?].*$", "", url), "http://localhost:9/b/payload/k")
  expect_match(
    .test_url_query(url, "X-Amz-Credential"),
    "^PROFILEKEY/[0-9]{8}/eu-west-2/s3/aws4_request$"
  )
  signed <- strsplit(
    .test_url_query(url, "X-Amz-SignedHeaders"),
    ";",
    fixed = TRUE
  )
  expect_true("content-md5" %in% signed[[1L]])
  expect_error(
    .s3_profile_credentials("missing"),
    "needs aws_access_key_id"
  )
})

test_that("S3 CAS uploads each distinct object and restores historical labels", {
  target <- .test_s3_bucket()
  prefix <- .test_s3_k(target, "tree-store")
  project <- .test_s3_project(target, list(prefix = prefix, structure = "cas"))
  fs::dir_create("_raw_data/nested-empty")
  projr_build_patch(project = project, msg = "First")
  keys <- function() .test_s3_keys(target, prefix)
  objects <- grep("^objects/", keys(), value = TRUE)
  expect_gte(length(objects), 1L)
  projr_build_patch(project = project, msg = "Same")
  expect_setequal(grep("^objects/", keys(), value = TRUE), objects)
  writeLines("changed", "_raw_data/a.txt")
  projr_build_patch(project = project, msg = "Changed")
  expect_length(setdiff(grep("^objects/", keys(), value = TRUE), objects), 1L)
  expect_length(grep("^tree-snapshots/v1/", keys()), 3L)
  path <- projr_get(
    "s3",
    remote = "store",
    label = "raw-data",
    version = "0.0.2",
    out = withr::local_tempdir()
  )
  expect_identical(readLines(file.path(path, "a.txt")), "a")
  expect_true(dir.exists(file.path(path, "nested-empty")))
})

test_that("S3 listings and deletes enforce their requested scope and completion", {
  client <- list(list_objects_v2 = function(...) {
    list(Contents = list(list(Key = "other/file")))
  })
  local_mocked_bindings(
    .s3_client = function() client,
    .s3_bucket = function() "bucket"
  )
  expect_error(.s3_delete_prefix("project"), "outside the requested prefix")
  client$list_objects_v2 <- function(...) {
    list(IsTruncated = TRUE, NextContinuationToken = "same")
  }
  expect_error(.s3_list("project"), "invalid pagination")
  client$delete_objects <- function(...) {
    list(Errors = list(list(Code = "AccessDenied")))
  }
  expect_error(.s3_delete("project/file"), "failed to delete")
})

test_that("concurrent downloads report failures and keep the size limit", {
  dir <- withr::local_tempdir()
  sources <- file.path(dir, c("a", "b", "empty"))
  writeLines("A", sources[[1L]])
  writeBin(raw(5000), sources[[2L]])
  file.create(sources[[3L]])
  urls <- paste0("file://", sources)
  paths <- file.path(dir, c("out-a", "out-b", "out-empty"))
  .download_many(urls, paths, c("a", "b", "empty"), 2L)
  expect_identical(unname(tools::md5sum(paths)), unname(tools::md5sum(sources)))
  expect_error(
    .download_many(
      c(urls[[1L]], paste0("file://", file.path(dir, "missing"))),
      file.path(dir, c("x", "y")),
      c("first", "second-object"),
      2L
    ),
    "Could not download second-object"
  )
  withr::local_envvar(PROJR_MAX_DOWNLOAD_SIZE = "1KB")
  if (.download_many_supported()) {
    expect_error(
      .download_many(urls[1:2], file.path(dir, c("p", "q")), c("a", "big"), 2L),
      "download of big is larger"
    )
  }
})

test_that("S3 CAS prefetches verified objects and skips HEAD for new objects", {
  dir <- withr::local_tempdir()
  input <- file.path(dir, "input")
  fs::dir_create(input)
  files <- sprintf("%02d.txt", 1:40)
  for (file in files) {
    writeLines(file, file.path(input, file))
  }
  ids <- vapply(file.path(input, files), .cas_hash_file, "", USE.NAMES = FALSE)
  stored <- new.env()
  heads <- character()
  puts <- character()
  local_mocked_bindings(
    .s3_list_rel = function(prefix) {
      if (grepl("/objects/", prefix)) {
        # The first object already exists remotely.
        key <- .cas_key("file", ids[[1L]])
        if (dirname(key) == sub("^store/", "", prefix)) {
          return(basename(key))
        }
      }
      character()
    },
    .s3_cas_head = function(key) {
      heads <<- c(heads, key)
      if (!is.null(stored[[key]])) list(ETag = "x")
    },
    .s3_put = function(path, key, ...) {
      puts <<- c(puts, key)
      stored[[key]] <- readBin(path, "raw", file.size(path))
      TRUE
    },
    .s3_get = function(key, path) {
      writeBin(stored[[key]], path)
      invisible(path)
    }
  )
  stored[[.s3_key("store", .cas_key("file", ids[[1L]]))]] <-
    readBin(file.path(input, files[[1L]]), "raw", 100)
  target <- list(id = "store", bucket = "bucket")
  writer <- .cas_object_remote("s3", target, dir, write = TRUE)
  id <- .cas_store_publish(writer, c(raw = input), "v1")
  # New objects stop sending HEADs once a publication has found 32 of them.
  existing <- .s3_key("store", .cas_key("file", ids[[1L]]))
  object_heads <- grep("/objects/", heads, value = TRUE)
  expect_true(existing %in% object_heads)
  expect_lte(length(object_heads), 33L)
  expect_setequal(
    grep("/objects/", puts, value = TRUE),
    paste0("store/", vapply(ids[-1L], .cas_key, "", kind = "file"))
  )

  calls <- 0L
  local_mocked_bindings(
    .s3_get_many_enabled = function() TRUE,
    .s3_get_many = function(keys, paths) {
      calls <<- calls + 1L
      for (i in seq_along(keys)) {
        writeBin(stored[[keys[[i]]]], paths[[i]])
      }
      invisible(paths)
    }
  )
  reader <- .cas_object_remote("s3", target, dir, write = FALSE)
  stage <- file.path(dir, "stage")
  .cas_store_read(reader, id, "raw", stage)
  expect_gte(calls, 1L)
  expect_identical(
    unname(tools::md5sum(file.path(stage, files))),
    unname(tools::md5sum(file.path(input, files)))
  )

  # A corrupt object names its key and leaves no partial file behind.
  local_mocked_bindings(
    .s3_get_many = function(keys, paths) {
      for (path in paths) {
        writeLines("corrupt", path)
      }
      invisible(paths)
    }
  )
  reader <- .cas_object_remote("s3", target, dir, write = FALSE)
  keys <- vapply(ids, .cas_key, "", kind = "file", USE.NAMES = FALSE)
  expect_error(reader$prefetch(keys), "Corrupt CAS file object")
  scratch <- list.files(dir, "^cas-", full.names = TRUE)
  left <- list.files(scratch, recursive = TRUE, all.files = TRUE)
  expect_false(any(grepl("^objects/", left) & !grepl("[0-9a-f]{62}$", left)))
})

.test_s3_server <- function(env = parent.frame()) {
  skip_if(.is_test_cran())
  python <- .python_find(c("python3", "python"))
  skip_if(!nzchar(python), "Python 3 is required for the local HTTP fixture")
  errors <- withr::local_tempfile(.local_envir = env)
  server <- processx::process$new(
    python,
    test_path("fixtures", "s3-transfers.py"),
    stdout = "|",
    stderr = errors,
    cleanup_tree = TRUE
  )
  withr::defer(server$kill(), envir = env)
  # A readable pipe need not contain a complete line yet.
  deadline <- Sys.time() + 30
  port <- character()
  while (!length(port) && server$is_alive() && Sys.time() < deadline) {
    Sys.sleep(0.05)
    server$poll_io(0)
    port <- server$read_output_lines(n = 1)
  }
  if (!length(port)) {
    stop(
      "Local S3 server did not report its port: ",
      paste(readLines(errors, warn = FALSE), collapse = "\n")
    )
  }
  paste0("http://127.0.0.1:", port)
}

test_that("S3 signing failures settle earlier uploads before rollback", {
  url <- .test_s3_server()
  withr::local_envvar(PROJR_S3_CONCURRENCY = "2")
  local_mocked_bindings(
    .s3_client = function() {
      list(generate_presigned_url = function(client_method, params, ...) {
        if (params$Key == "fail") {
          stop("sign failed")
        }
        paste0(
          url,
          "/",
          params$Key,
          "?signature=",
          curl::curl_escape(params$ContentMD5)
        )
      })
    },
    .s3_bucket = function() "bucket"
  )
  source <- withr::local_tempfile()
  writeLines("new", source)
  expect_error(
    .s3_put_many(rep(source, 2L), c("unsent", "fail")),
    "sign failed"
  )
  expect_error(
    .s3_put_many(rep(source, 3L), c("slow", "quick", "fail")),
    "sign failed"
  )
  stats <- curl::curl_fetch_memory(paste0(url, "/stats"))
  state <- jsonlite::fromJSON(rawToChar(stats$content))
  expect_identical(state$active$PUT, 0L)
  expect_null(state$counts$PUT$unsent)
  writeBin(charToRaw("previous"), source)
  .s3_put_many(source, "slow")
  expect_identical(
    curl::curl_fetch_memory(paste0(url, "/slow"))$content,
    charToRaw("previous")
  )
})

test_that("S3 payload transfers are bounded and retry only transient errors", {
  url <- .test_s3_server()
  local_mocked_bindings(
    .s3_client = function() {
      list(generate_presigned_url = function(client_method, params, ...) {
        signature <- if (client_method == "put_object") {
          curl::curl_escape(params$ContentMD5)
        } else {
          "fixture"
        }
        paste0(url, "/", params$Key, "?signature=", signature)
      })
    },
    .s3_bucket = function() "bucket"
  )
  withr::local_envvar(
    PROJR_S3_CONCURRENCY = "3",
    PROJR_MAX_DOWNLOAD_SIZE = "none"
  )
  source <- withr::local_tempdir()
  dest <- withr::local_tempdir()
  files <- c("ok", "429", "503", "empty")
  for (name in files[1:3]) {
    writeLines(name, file.path(source, name))
  }
  file.create(file.path(source, "empty"))

  keys <- paste0("payload/", files)
  .s3_put_many(file.path(source, files), keys)
  .s3_get_files("payload", files, dest)
  expect_identical(
    unname(tools::md5sum(file.path(dest, files))),
    unname(tools::md5sum(file.path(source, files)))
  )

  expect_error(
    .s3_put_many(
      file.path(source, files[1:2]),
      c("payload/forbidden", "payload/unavailable")
    ),
    "Could not upload payload/forbidden: HTTP 403",
    fixed = TRUE
  )
  writeLines("leave me", file.path(dest, "ok"))
  expect_error(
    .s3_get_files("payload", c("ok", "unavailable"), dest),
    "Could not download payload/unavailable: HTTP 503",
    fixed = TRUE
  )
  expect_identical(readLines(file.path(dest, "ok")), "leave me")
  expect_false(file.exists(file.path(dest, "unavailable")))
  expect_setequal(list.files(dest, all.files = TRUE, no.. = TRUE), files)

  response <- curl::curl_fetch_memory(paste0(url, "/stats"))
  stats <- jsonlite::fromJSON(rawToChar(response$content))
  for (method in c("PUT", "GET")) {
    expect_gt(stats$peak[[method]], 1L)
    expect_lte(stats$peak[[method]], 3L)
    expect_identical(stats$counts[[method]][["429"]], 2L)
    expect_identical(stats$counts[[method]][["503"]], 2L)
    expect_identical(stats$counts[[method]]$unavailable, 4L)
  }
  expect_identical(stats$counts$PUT$forbidden, 1L)
  expect_identical(stats$counts$PUT$ok, 1L)
  expect_identical(stats$counts$GET$ok, 2L)

  withr::local_envvar(PROJR_S3_PART_SIZE = "invalid")
  expect_error(
    .s3_put_many(file.path(source, files), keys),
    "PROJR_S3_PART_SIZE must be positive",
    fixed = TRUE
  )
})

test_that("S3 signs queued payloads and retries when their connection is free", {
  skip_if_not_installed("paws.storage")
  url <- .test_s3_server()
  withr::local_envvar(
    PROJR_S3_CONCURRENCY = "1",
    PROJR_MAX_DOWNLOAD_SIZE = "none"
  )
  project <- .test_s3_project(list(bucket = "bucket", endpoint = url), list())
  writeLines("retry", "_raw_data/503")
  writeLines("queued", "_raw_data/queued")
  # Keep direct SDK writes in memory. TRUE marks keys held by the HTTP server.
  get <- .s3_get
  objects <- new.env(parent = emptyenv())
  local_mocked_bindings(
    .s3_new_client = function(config) {
      list(
        head_bucket = function(...) list(),
        head_object = function(Key, ...) {
          if (is.null(objects[[Key]])) {
            stop("NoSuchKey")
          }
          list(ETag = digest::digest(objects[[Key]]))
        },
        list_objects_v2 = function(Prefix, ...) {
          keys <- names(objects)
          list(
            Contents = lapply(keys[startsWith(keys, Prefix)], function(key) {
              list(Key = key)
            })
          )
        },
        put_object = function(Key, Body, IfNoneMatch, ...) {
          objects[[Key]] <- Body
        },
        delete_objects = function(Delete, ...) {
          for (object in Delete$Objects) {
            rm(list = object$Key, envir = objects)
          }
          list()
        },
        generate_presigned_url = function(client_method, params, expires_in) {
          clock <- curl::curl_fetch_memory(paste0(url, "/clock"))
          expires <- as.numeric(rawToChar(clock$content)) + expires_in
          if (client_method == "put_object") {
            objects[[params$Key]] <- TRUE
          }
          paste0(
            url,
            "/",
            params$Key,
            "?expires=",
            expires,
            "&signature=",
            curl::curl_escape(params$ContentMD5 %||% "fixture")
          )
        }
      )
    },
    .s3_get = function(key, path) {
      if (isTRUE(objects[[key]])) {
        return(get(key, path))
      }
      if (is.null(objects[[key]])) {
        stop("NoSuchKey")
      }
      fs::dir_create(dirname(path))
      writeBin(objects[[key]], path)
    }
  )
  projr_build_patch(project = project)
  out <- projr_get(
    "s3",
    remote = "store",
    label = "raw-data",
    out = withr::local_tempdir()
  )
  stats <- curl::curl_fetch_memory(paste0(url, "/stats"))
  counts <- jsonlite::fromJSON(rawToChar(stats$content))$counts
  expect_identical(counts$PUT[["503"]], 2L)
  expect_identical(counts$GET[["503"]], 2L)
  files <- list.files("_raw_data")
  expect_identical(list.files(out), files)
  expect_identical(
    unname(tools::md5sum(file.path(out, files))),
    unname(tools::md5sum(file.path("_raw_data", files)))
  )
})

test_that("S3 publication retry sends frozen files after a partial payload upload", {
  .test_skip_if_long_windows_path()
  skip_if(.is_test_cran())
  skip_if_not(nzchar(Sys.which("git")))
  target <- .test_s3_bucket()
  prefix <- .test_s3_k(target, "retry")
  project <- .test_s3_project(target, list(prefix = prefix))
  config <- yaml::read_yaml("_projr.yml")
  config$build$git <- TRUE
  yaml::write_yaml(config, "_projr.yml")

  origin <- withr::local_tempdir()
  git <- function(...) processx::run("git", c(...))
  git("init", "--quiet", "--bare", "-b", "main", origin)
  git("init", "--quiet", "-b", "main")
  .test_setup_project_git_config()
  git("remote", "add", "origin", origin)
  git("add", ".")
  git("commit", "--quiet", "-m", "fixture")
  git("push", "-u", "origin", "main")

  projr_build_patch(project = project)
  writeLines("from the accepted build", file.path("_raw_data", "a.txt"))
  writeLines("additional file", file.path("_raw_data", "b.txt"))
  upload <- .s3_put_many
  interrupted <- TRUE
  local_mocked_bindings(.s3_put_many = function(paths, keys) {
    if (interrupted) {
      upload(paths[1L], keys[1L])
      expect_true(.s3_exists(keys[[1L]]))
      stop("interrupted S3 payload")
    }
    upload(paths, keys)
  })
  expect_error(projr_build_patch(project = project), "interrupted S3 payload")
  keys <- .test_s3_keys(target, prefix)
  expect_false(any(grepl("^raw-data/v0[.]0[.]3/", keys)))
  expect_true(
    "Project: 0.0.2" %in%
      .with_s3_target(
        target,
        .remote_get_version_file("s3", prefix)
      )
  )

  writeLines("edited after the build", file.path("_raw_data", "a.txt"))
  interrupted <- FALSE
  expect_true(projr_publish_retry(project = project))
  check <- function() {
    projr_get_check("s3", remote = "store", label = "raw-data", verify = TRUE)
  }
  expect_true(check()$ok)
  out <- withr::local_tempdir()
  projr_get("s3", remote = "store", label = "raw-data", out = out)
  expect_identical(
    readLines(file.path(out, "raw-data", "a.txt")),
    "from the accepted build"
  )
  expect_identical(
    readLines(file.path(out, "raw-data", "b.txt")),
    "additional file"
  )
  edited <- file.path("_raw_data", "a.txt")
  expect_identical(readLines(edited), "edited after the build")
  .with_s3_target(
    target,
    .s3_put(edited, .s3_key(prefix, "raw-data/v0.0.3/b.txt"))
  )
  result <- check()
  expect_false(result$ok)
  expect_identical(
    result$issues$file[result$issues$issue == "hash_mismatch"],
    "b.txt"
  )
})
