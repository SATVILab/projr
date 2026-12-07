test_that("hf bucket configuration uses a bucket address and rejects revisions", {
  target <- list(repo = "lab/data", "repo-type" = "bucket", prefix = "study")
  expect_true(.yml_check_remote_hf(target, "remotes.hf.hub"))
  expect_error(
    .yml_check_remote_hf(c(target, list(revision = "main")), "remotes.hf.hub"),
    "revision is unavailable"
  )
  expect_error(
    .yml_check_remote_hf(c(target, list(structure = "cas")), "remotes.hf.hub"),
    "structure: cas is unavailable"
  )
  expect_identical(.hf_where("study", target), "hf://buckets/lab/data/study")
})

test_that("a bucket publishes grouped payloads and verifies source and restore", {
  skip_if(.is_test_select())
  fake <- .test_hf_fake()
  project <- .test_hf_project(list(
    repo = "ns/data",
    "repo-type" = "bucket",
    prefix = "study"
  ))
  withr::local_envvar(PROJR_HF_COMMIT_FILES = "2")
  files <- c("a.txt", paste0("part-", seq_len(12), ".txt"))
  for (file in files[-1L]) {
    writeLines(file, file.path("_raw_data", file))
  }
  file.create("_raw_data/empty.txt")
  files <- c(files, "empty.txt")
  projr_build_patch(project = project)
  payload <- "study/raw-data/v0.0.2"
  expect_true(all(paste0(payload, "/", files) %in% fake$files()))
  expect_true(all(
    paste0(
      "study/",
      c(
        "VERSION",
        "BUILD-history.csv",
        "VERSION-history.csv",
        "manifests/FORMAT"
      )
    ) %in%
      fake$files()
  ))
  expect_true(any(
    lengths(lapply(fake$commits(), function(x) x$args$operations)) ==
      length(files)
  ))
  expect_false(any(vapply(
    fake$calls,
    function(x) x$cmd %in% c("tags", "tag"),
    TRUE
  )))
  expect_false("study/.projr/publish.json" %in% fake$files())
  published <- unlist(lapply(fake$commits(), function(call) {
    vapply(call$args$operations, `[[`, "", "path_in_repo")
  }))
  expect_identical(
    tail(published, 3L),
    paste0("study/", c("VERSION", ".projr/generation", ".projr/publish.json"))
  )

  unlink("_raw_data", recursive = TRUE)
  projr_restore("raw-data", destination = "hf:hub")
  expect_setequal(list.files("_raw_data", all.files = TRUE, no.. = TRUE), files)
  expect_identical(readLines(file.path("_raw_data", "a.txt")), "a")
  expect_equal(file.size("_raw_data/empty.txt"), 0)
  .test_hf_expect_plain("_raw_data")
  downloads <- Filter(function(x) x$cmd == "download", fake$calls)
  expect_true(any(vapply(
    downloads,
    function(x) {
      length(x$args$files) == length(files) &&
        all(vapply(x$args$files, function(item) nzchar(item$xet_hash), TRUE))
    },
    TRUE
  )))

  unlink("_raw_data", recursive = TRUE)
  config <- yaml::read_yaml("_projr.yml")
  fs::dir_create(".projr/config")
  yaml::write_yaml(list(remotes = config$remotes), ".projr/config/remotes.yml")
  config$remotes <- NULL
  config$profile <- "remotes"
  config$build$source <- "hub"
  config$build$dest <- NULL
  yaml::write_yaml(config, "_projr.yml")
  projr_build_dev(project = project)
  expect_identical(readLines(file.path("_raw_data", "a.txt")), "a")

  fake$commit_outside(paste0(payload, "/a.txt"), "corrupt")
  unlink("_raw_data", recursive = TRUE)
  expect_error(
    projr_restore("raw-data", destination = "hf:hub"),
    "No matching files"
  )
  expect_false(file.exists(file.path("_raw_data", "a.txt")))
})

test_that("bucket retry resumes a partial payload and a partial metadata close", {
  skip_if(.is_test_select())
  skip_if(.is_test_cran())
  skip_if(Sys.which("git") == "")
  fake <- .test_hf_fake()
  project <- .test_hf_project(list(
    repo = "ns/data",
    "repo-type" = "bucket",
    prefix = "study",
    structure = "latest"
  ))
  config <- yaml::read_yaml("_projr.yml")
  config$build$git <- TRUE
  yaml::write_yaml(config, "_projr.yml")
  writeLines("remove in next build", "_raw_data/old.txt")
  withr::local_envvar(c(
    GIT_AUTHOR_NAME = "projr test",
    GIT_COMMITTER_NAME = "projr test",
    GIT_AUTHOR_EMAIL = "fixture@example.org",
    GIT_COMMITTER_EMAIL = "fixture@example.org"
  ))
  origin <- withr::local_tempdir()
  git <- function(...) processx::run("git", c(...))
  git("init", "--quiet", "--bare", "-b", "main", origin)
  git("init", "--quiet", "-b", "main")
  git("remote", "add", "origin", origin)
  git("add", ".")
  git("commit", "--quiet", "-m", "fixture")
  git("push", "-u", "origin", "main")

  projr_build_patch(project = project)
  previous <- fake$read("study/VERSION")
  unlink("_raw_data/old.txt")
  writeLines("b", "_raw_data/b.txt")
  writeLines("c", "_raw_data/c.txt")
  lock <- "study/.projr/publish.json"
  phase <- "payload"
  fake$hook <- function(command, args) {
    if (command != "commit") {
      return()
    }
    keys <- vapply(args$operations, `[[`, "", "path_in_repo")
    if (phase == "payload" && any(startsWith(keys, "study/raw-data/"))) {
      fake$commit(args$operations[1L])
      stop("partial payload batch")
    }
    if (phase == "close" && "study/BUILD-history.csv" %in% keys) {
      fake$commit(args$operations)
      stop("partial metadata close")
    }
  }
  expect_error(projr_build_patch(project = project), "partial payload batch")
  expect_true(lock %in% fake$files())
  expect_identical(fake$read("study/VERSION"), previous)
  expect_error(
    projr_get("hf", remote = "hub", label = "raw-data"),
    "publish.json"
  )

  phase <- "close"
  expect_error(projr_publish_retry(project = project), "partial metadata close")
  expect_true(lock %in% fake$files())
  expect_true("study/BUILD-history.csv" %in% fake$files())
  expect_false("study/raw-data/old.txt" %in% fake$files())
  expect_identical(fake$read("study/VERSION"), previous)

  phase <- "done"
  expect_true(projr_publish_retry(project = project))
  expect_false(lock %in% fake$files())
  expect_identical(
    .pub_version_line(fake$read("study/VERSION"), "Project")$version,
    "0.0.3"
  )
  expect_length(fake$read("study/BUILD-history.csv"), 3L)
  unlink("_raw_data", recursive = TRUE)
  projr_restore("raw-data", destination = "hf:hub")
  expect_identical(readLines("_raw_data/a.txt"), "a")
  expect_identical(readLines("_raw_data/b.txt"), "b")
  expect_identical(readLines("_raw_data/c.txt"), "c")
  expect_false(file.exists("_raw_data/old.txt"))
})

test_that("the Python helper passes one Xet batch and reads by listed hashes", {
  skip_if(.is_test_select())
  python <- .python_find(c("python3", "python"))
  skip_if(!nzchar(python), "Python is not available")
  sdk <- withr::local_tempdir()
  script <- system.file("python", "projr_hf.py", package = "projr")
  expect_true(file.copy(script, sdk))
  stub <- file.path(sdk, "huggingface_hub")
  dir.create(stub)
  writeLines(
    "class EntryNotFoundError(Exception): pass",
    file.path(stub, "errors.py")
  )
  writeLines(
    c(
      "import os",
      "from pathlib import Path",
      "from types import SimpleNamespace",
      "def BucketFile(**info): return SimpleNamespace(**info)",
      "class HfApi:",
      "    def __init__(self, token):",
      "        assert token == 'fixture'",
      "        self.generation = 'before'",
      "    def get_bucket_paths_info(self, repo, keys):",
      "        assert 'p/.projr/publish.json' in keys",
      "        return [SimpleNamespace(path='p/.projr/generation', xet_hash=self.generation)]",
      "    def list_bucket_tree(self, repo, *, prefix, recursive):",
      "        assert recursive and prefix == 'p'",
      "        yield SimpleNamespace(path='p/a', size=1, xet_hash='aa', type='file')",
      "        self.generation = 'after'",
      "        yield SimpleNamespace(path='p/.projr/generation', size=1, xet_hash='after', type='file')",
      "    def batch_bucket_files(self, repo, *, add, delete):",
      "        assert repo == 'lab/data'",
      "        assert [dest for _, dest in add] == ['p/a', 'p/b']",
      "        assert [Path(path).read_bytes() for path, _ in add] == [b'a', b'b']",
      "        assert delete == []",
      "    def download_bucket_files(self, repo, files, *, raise_on_missing_files):",
      "        assert repo == 'lab/data' and raise_on_missing_files",
      "        assert [(f.path, f.xetHash) for f, _ in files] == [('p/a', 'aa'), ('p/b', 'bb')]",
      "        for source, path in files: Path(path).write_bytes(source.path[-1:].encode())",
      "        if os.getenv('PROJR_TEST_BUCKET_INTERLEAVE'): self.generation = 'after'"
    ),
    file.path(stub, "__init__.py")
  )
  runner <- list(
    command = python,
    args = c("-S", file.path(sdk, basename(script)))
  )
  args <- list(repo = "lab/data", repo_type = "bucket", token = "fixture")
  expect_error(
    .hf_helper_run("snapshot", c(args, list(path = "p")), runner),
    "bucket publication changed during the read"
  )
  files <- file.path(withr::local_tempdir(), c("a", "b"))
  for (file in files) {
    writeBin(charToRaw(basename(file)), file)
  }
  keys <- paste0("p/", basename(files))
  expect_no_error(.hf_helper_run(
    "commit",
    c(args, list(operations = unname(Map(.hf_op_add, keys, files)))),
    runner
  ))
  unlink(files)
  download <- c(
    args,
    list(
      path = "p",
      files = lapply(seq_along(keys), function(i) {
        list(
          path_in_repo = keys[[i]],
          dest = files[[i]],
          xet_hash = c("aa", "bb")[[i]],
          size = 1
        )
      })
    )
  )
  guard <- list(
    "p/.projr/generation" = "before",
    "p/.projr/publish.json" = NULL,
    "p/VERSION" = NULL
  )
  args_download <- c(download, list(bucket_state = guard))
  withr::with_envvar(c(PROJR_TEST_BUCKET_INTERLEAVE = "1"), {
    expect_error(
      .hf_helper_run("download", args_download, runner),
      "bucket publication changed during the read"
    )
    expect_false(any(file.exists(files)))
  })
  expect_no_error(.hf_helper_run("download", args_download, runner))
  expect_identical(
    unname(vapply(files, readLines, "", warn = FALSE)),
    c("a", "b")
  )
})

test_that("a restore rejects a completed bucket publication between metadata and payload", {
  skip_if(.is_test_select())
  fake <- .test_hf_fake()
  project <- .test_hf_project(list(
    repo = "ns/data",
    "repo-type" = "bucket",
    prefix = "study"
  ))
  projr_build_patch(project = project)
  writeLines("local edit", "_raw_data/a.txt")
  first <- TRUE
  local_mocked_bindings(.hf_helper_run = function(subcommand, args = list()) {
    out <- fake$run(subcommand, args)
    if (
      first &&
        subcommand == "download" &&
        any(grepl(
          "^study/manifests/",
          vapply(args$files, `[[`, "", "path_in_repo")
        ))
    ) {
      first <<- FALSE
      fake$commit_outside("study/.projr/generation", "next publication")
    }
    out
  })
  expect_error(
    projr_restore("raw-data", destination = "hf:hub", clear = TRUE),
    "bucket publication changed during the read"
  )
  expect_identical(readLines("_raw_data/a.txt"), "local edit")
})

test_that("publication preflight rejects overlapping native and S3 paths to one bucket", {
  skip_if(.is_test_select())
  .test_hf_project(list(
    repo = "ns/data",
    "repo-type" = "bucket",
    prefix = "study"
  ))
  config <- yaml::read_yaml("_projr.yml")
  config$remotes$s3 <- list(
    gateway = list(
      bucket = "data",
      endpoint = "https://ns.s3.hf.co/",
      prefix = "study/child"
    )
  )
  config$build$dest <- list(
    hub = list(content = "raw-data"),
    gateway = list(content = "output")
  )
  check <- function() {
    yaml::write_yaml(config, "_projr.yml")
    .dest_check_overlap("patch", FALSE, FALSE, FALSE)
  }
  expect_error(check(), "overlap in Hugging Face bucket ns/data")
  config$remotes$s3$gateway$prefix <- "study"
  expect_error(check(), "overlap in Hugging Face bucket ns/data")
  config$remotes$s3$gateway$prefix <- "study-other"
  expect_true(check())
  config$remotes$hf$hub$prefix <- NULL
  expect_error(check(), "overlap in Hugging Face bucket ns/data")
  config$remotes$hf$child <- utils::modifyList(
    config$remotes$hf$hub,
    list(prefix = "child")
  )
  config$build$dest <- list(
    hub = list(content = "raw-data"),
    child = list(content = "output")
  )
  expect_error(check(), "overlap in Hugging Face bucket ns/data")
})

test_that("live: a bucket publishes and restores a verified batch", {
  skip_if(.is_test_select())
  repo <- Sys.getenv("PROJR_TEST_HF_BUCKET")
  skip_if(!nzchar(repo), "PROJR_TEST_HF_BUCKET is not set")
  skip_if(!nzchar(Sys.getenv("HF_TOKEN")), "HF_TOKEN is not set")
  prefix <- paste0("projr-test/", uuid::UUIDgenerate())
  target <- list(repo = repo, "repo-type" = "bucket", prefix = prefix)
  .with_hf_target(target, .hf_helper_check())
  withr::defer(.with_hf_target(target, .hf_delete_prefix(prefix)))
  project <- .test_hf_project(target)
  writeLines("b", "_raw_data/b.txt")
  file.create("_raw_data/empty.txt")
  projr_build_patch(project = project)
  unlink("_raw_data", recursive = TRUE)
  projr_restore("raw-data", destination = "hf:hub")
  expect_identical(readLines("_raw_data/a.txt"), "a")
  expect_identical(readLines("_raw_data/b.txt"), "b")
  expect_equal(file.size("_raw_data/empty.txt"), 0)
  .test_hf_expect_plain("_raw_data")
})
