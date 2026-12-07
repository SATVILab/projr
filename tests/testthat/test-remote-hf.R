# Most tests use the fake repository in `helper-hf.R`. The live tests at the
# end need PROJR_TEST_HF_REPO (a repository the token can write to), a token
# (HF_TOKEN), and a Python with huggingface_hub and hf_xet (PROJR_PYTHON).

test_that("hf remote settings are validated and registered", {
  skip_if(.is_test_select())
  withr::local_dir(withr::local_tempdir())
  writeLines("0.0.1", "VERSION")
  write <- function(settings) {
    yaml::write_yaml(
      list(directories = list(), remotes = list(hf = list(hub = settings))),
      "_projr.yml"
    )
  }
  write(list(repo = "ns/data", "repo-type" = "model", prefix = "p"))
  expect_true(projr_yml_check())
  write(list(prefix = "p"))
  expect_error(projr_yml_check(), "repo")
  write(list(repo = "not-a-repo"))
  expect_error(projr_yml_check(), "namespace/name")
  write(list(repo = "ns/data", "repo-type" = "space"))
  expect_error(projr_yml_check())
  write(list(repo = "ns/data", token = "hf_x"))
  expect_error(projr_yml_check(), class = "projr_config_error")

  yaml::write_yaml(
    list(directories = list("raw-data" = list(path = "_raw_data"))),
    "_projr.yml"
  )
  projr_yml_dest_add_hf(
    "hub",
    content = "raw-data",
    repo = "ns/data",
    prefix = "study",
    token = "lab"
  )
  yml <- yaml::read_yaml("_projr.yml")
  expect_identical(
    yml$remotes$hf$hub,
    list(repo = "ns/data", prefix = "study", token = "lab")
  )
  expect_true("hub" %in% names(yml$build$dest))
  target <- .yml_dest_get_title_complete("hub", "hf", NULL, NULL, NULL)
  expect_identical(target$id, "study")
  expect_identical(target$structure, "archive")
})

test_that("the helper check explains how to install huggingface_hub", {
  skip_if(.is_test_select())
  local_mocked_bindings(
    .hf_helper_command = function() list(command = "python3", args = "x.py"),
    .hf_helper_run = function(subcommand, args = list(), ...) {
      list(huggingface_hub = "1.2.0", hf_xet = NULL)
    }
  )
  .hf_state$checked <- NULL
  expect_error(.hf_helper_check(), class = "projr_hf_python")
  expect_error(.hf_helper_check(), "pip install")
  local_mocked_bindings(
    .hf_helper_run = function(subcommand, args = list(), ...) {
      list(huggingface_hub = "0.36.0", hf_xet = "1.0")
    }
  )
  expect_error(.hf_helper_check(), "too old")
  local_mocked_bindings(
    .hf_helper_run = function(subcommand, args = list(), ...) {
      list(huggingface_hub = "2.5.0", hf_xet = "1.0")
    }
  )
  expect_true(.hf_helper_check())
  .hf_state$checked <- NULL
})

test_that("the bundled helper is found and reports a missing package", {
  skip_if(.is_test_select())
  script <- system.file("python", "projr_hf.py", package = "projr")
  expect_true(nzchar(script))
  expect_identical(
    readLines(script, n = 7L),
    c(
      "# /// script",
      "# requires-python = \">=3.10\"",
      "# dependencies = [\"huggingface_hub[hf_xet]>=2.6,<3\"]",
      "#",
      "# [tool.uv]",
      "# exclude-newer = \"2026-12-07T00:00:00Z\"",
      "# ///"
    )
  )
  python <- .python_find(c("python3", "python"))
  skip_if(!nzchar(python), "Python is not available")
  has_hub <- identical(
    suppressWarnings(system2(
      python,
      c("-c", shQuote("import huggingface_hub")),
      stdout = FALSE,
      stderr = FALSE
    )),
    0L
  )
  skip_if(has_hub, "huggingface_hub is installed")
  # No uv either, so neither runner works.
  withr::local_envvar(
    PROJR_PYTHON = python,
    PROJR_UV = file.path(withr::local_tempdir(), "uv"),
    PROJR_AUTO_INSTALL = NA
  )
  .hf_state$checked <- NULL
  .hf_state$runner <- NULL
  withr::defer(.hf_state$runner <- NULL)
  expect_error(.hf_helper_check(), class = "projr_hf_python")
  expect_error(.hf_helper_check(), "uv")
  # Errors from the helper come back as classed conditions.
  expect_error(
    .hf_helper_run("nope", runner = list(command = python, args = script)),
    class = "projr_hf_error"
  )
})

test_that("the Python download helper preserves sibling payloads and cleans failed copies", {
  skip_if(.is_test_select())
  python <- .python_find(c("python3", "python"))
  skip_if(!nzchar(python), "Python is not available")
  sdk <- withr::local_tempdir()
  script <- system.file("python", "projr_hf.py", package = "projr")
  expect_true(file.copy(script, sdk))
  writeLines(
    c(
      "from pathlib import Path",
      "def hf_hub_download(filename, cache_dir, **kwargs):",
      "    cached = Path(cache_dir) / 'blob'",
      "    cached.write_bytes(filename.encode() + b'\\n')",
      "    return cached"
    ),
    file.path(sdk, "huggingface_hub.py")
  )
  runner <- list(
    command = python,
    args = c("-S", file.path(sdk, basename(script)))
  )
  out <- withr::local_tempdir()
  download <- function(names) {
    files <- lapply(names, function(x) {
      list(path_in_repo = x, dest = file.path(out, x))
    })
    .hf_helper_run(
      "download",
      list(repo = "example/data", token = "fixture", files = files),
      runner
    )
  }
  names <- c("report.projr-partial", "report")
  download(names)
  expect_identical(unname(vapply(file.path(out, names), readLines, "")), names)
  dir.create(file.path(out, "occupied"))
  expect_error(download("occupied"), class = "projr_hf_error")
  expect_setequal(
    list.files(out, all.files = TRUE, no.. = TRUE),
    c(names, "occupied")
  )
})

test_that("the helper runs with a ready Python, else with uv", {
  skip_if(.is_test_select())
  ready <- TRUE
  local_mocked_bindings(
    .python_find = function(candidates) "/usr/bin/python3",
    .hf_runner_problem = function(runner, minimum) {
      if (ready) NULL else "missing"
    },
    .uv_ensure = function(reason) "/cache/uv",
    .uv_script_args = function(path) {
      c("run", "--quiet", "--no-config", "--script")
    }
  )
  .hf_state$runner <- NULL
  withr::defer(.hf_state$runner <- NULL)
  runner <- .hf_helper_command()
  expect_identical(runner$command, "/usr/bin/python3")
  expect_identical(runner$args[[1]], "-I")
  expect_match(runner$args[[2]], "projr_hf[.]py$")

  # The choice is kept for the session.
  ready <- FALSE
  expect_identical(.hf_helper_command(), runner)

  .hf_state$runner <- NULL
  runner <- .hf_helper_command()
  expect_identical(runner$command, "/cache/uv")
  expect_identical(
    runner$args[1:4],
    c("run", "--quiet", "--no-config", "--script")
  )
  expect_match(runner$args[[5]], "projr_hf[.]py$")
})

test_that("the helper gets no credentials for other services", {
  skip_if(.is_test_select())
  withr::local_envvar(
    GITHUB_PAT = "gh",
    GH_TOKEN = "gh",
    SSH_AUTH_SOCK = "socket",
    ACTIONS_ID_TOKEN_REQUEST_TOKEN = "fixture",
    AWS_SECRET_ACCESS_KEY = "aws",
    ZENODO_TOKEN_X = "z",
    OSF_PAT = "osf",
    HF_TOKEN_X = "hf"
  )
  env <- .hf_helper_env()
  expect_false(any(
    c(
      "GITHUB_PAT",
      "GH_TOKEN",
      "SSH_AUTH_SOCK",
      "ACTIONS_ID_TOKEN_REQUEST_TOKEN",
      "AWS_SECRET_ACCESS_KEY",
      "ZENODO_TOKEN_X",
      "OSF_PAT"
    ) %in%
      names(env)
  ))
  expect_identical(env[["HF_TOKEN_X"]], "hf")
  expect_identical(env[["HF_HUB_DISABLE_TELEMETRY"]], "1")
})

test_that("a token in the configuration is refused", {
  skip_if(.is_test_select())
  expect_error(
    .yml_check_remote_hf(
      list(repo = "ns/data", token = "hf_abc"),
      "remotes.hf.x"
    ),
    "looks like a token"
  )
  expect_true(
    .yml_check_remote_hf(list(repo = "ns/data", token = "lab"), "remotes.hf.x")
  )
})

test_that("production builds publish to an hf archive with bookend commits", {
  skip_if(.is_test_select())
  fake <- .test_hf_fake()
  withr::local_envvar(PROJR_HF_COMMIT_FILES = "2")
  project <- .test_hf_project(list(repo = "ns/data", prefix = "study"))
  for (i in 1:4) {
    writeLines(as.character(i), file.path("_raw_data", paste0(i, ".txt")))
  }
  expect_true(projr_yml_check())

  projr_build_patch(msg = "First", project = project)
  files <- fake$files()
  expect_true(all(
    c(
      paste0("study/raw-data/v0.0.2/", c("a.txt", paste0(1:4, ".txt"))),
      "study/VERSION",
      "study/VERSION-history.csv",
      "study/BUILD-history.csv",
      "study/manifests/FORMAT"
    ) %in%
      files
  ))
  expect_false(any(grepl("[.]projr/", files)))
  expect_true("Project: 0.0.2" %in% fake$read("study/VERSION"))

  # Opening commit, three data commits of at most two files, closing commit.
  commits <- fake$commits()
  expect_length(commits, 5L)
  ops <- lapply(commits, function(x) x$args$operations)
  expect_identical(ops[[1L]][[1L]]$path_in_repo, "study/.projr/publish.json")
  expect_identical(lengths(ops[2:4]), c(2L, 2L, 1L))
  expect_true(all(vapply(
    unlist(ops[2:4], recursive = FALSE),
    function(op) startsWith(op$path_in_repo, "study/raw-data/v0.0.2/"),
    logical(1L)
  )))
  closing <- ops[[5L]]
  expect_true(any(vapply(
    closing,
    function(op) {
      identical(op$op, "delete") &&
        identical(op$path_in_repo, "study/.projr/publish.json")
    },
    logical(1L)
  )))
  expect_true(all(
    c("study/VERSION", "study/BUILD-history.csv", "study/manifests/FORMAT") %in%
      vapply(closing, `[[`, character(1L), "path_in_repo")
  ))
  # Each commit is on top of the previous one.
  parents <- vapply(commits, function(x) x$args$parent, character(1L))
  expect_identical(parents, paste0("c", 0:4))
  # The closing commit is tagged.
  expect_identical(fake$tags[["study/v0.0.2"]], "c5")

  # Unchanged raw data reuses its copy; a change publishes a new one.
  projr_build_patch(msg = "Second", project = project)
  expect_false(any(startsWith(fake$files(), "study/raw-data/v0.0.3")))
  expect_identical(fake$tags[["study/v0.0.3"]], fake$head)
  writeLines("b", file.path("_raw_data", "a.txt"))
  projr_build_patch(msg = "Third", project = project)
  expect_true("study/raw-data/v0.0.4/a.txt" %in% fake$files())
  manifest <- .with_hf_target(
    list(repo = "ns/data", prefix = "study"),
    .remote_get_manifest("hf", "study", "raw-data")
  )
  expect_setequal(manifest$version, c("v0.0.2", "v0.0.3", "v0.0.4"))
  history <- utils::read.csv(text = fake$read("study/BUILD-history.csv"))
  expect_identical(nrow(history), 3L)
})

test_that("Hugging Face archives an R package without a Git checkout", {
  skip_if(.is_test_select())
  fake <- .test_hf_fake()
  project <- .test_hf_project(list(repo = "ns/data", prefix = "study"))
  config <- yaml::read_yaml("_projr.yml")
  config$build$dest$hub$content <- "package"
  config$remotes$local$tree <- list(path = "_tree", structure = "cas")
  config$build$dest$tree <- list(content = "package")
  yaml::write_yaml(config, "_projr.yml")
  writeLines(
    c(
      "Package: exporteddata",
      "Title: Test Package",
      "Description: Test package archive.",
      "Version: 0.0.1",
      "Author: Test Author",
      "Maintainer: Test Author <test@example.org>",
      "License: MIT"
    ),
    "DESCRIPTION"
  )
  writeLines(character(), "NAMESPACE")

  expect_true(projr_build_patch(project = project, msg = "Archive package"))
  filename <- "exporteddata_0.0.2.tar.gz"
  expect_true(file.path("study/package/v0.0.2", filename) %in% fake$files())
  restored <- projr_get(
    "hf",
    remote = "hub",
    label = "package",
    out = withr::local_tempdir()
  )
  tarball <- file.path(restored[["package"]], filename)
  expect_true(
    "exporteddata/DESCRIPTION" %in% utils::untar(tarball, list = TRUE)
  )
  tree <- projr_get_local(
    remote = "tree",
    label = "package",
    out = withr::local_tempdir()
  )
  expect_identical(
    unname(tools::md5sum(file.path(tree[["package"]], filename))),
    unname(tools::md5sum(tarball))
  )
})

test_that("a latest hf destination replaces its files in one closing commit", {
  skip_if(.is_test_select())
  fake <- .test_hf_fake()
  project <- .test_hf_project(list(repo = "ns/data", structure = "latest"))
  writeLines("x", file.path("_raw_data", "old.txt"))
  projr_build_patch(msg = "First", project = project)
  expect_true(all(c("raw-data/a.txt", "raw-data/old.txt") %in% fake$files()))
  expect_identical(fake$tags[["v0.0.2"]], fake$head)
  unlink(file.path("_raw_data", "old.txt"))
  writeLines("new", file.path("_raw_data", "a.txt"))
  fake$calls <- list()
  projr_build_patch(msg = "Second", project = project)
  expect_true("raw-data/a.txt" %in% fake$files())
  expect_false("raw-data/old.txt" %in% fake$files())
  # The deletion is in the closing commit, with the records.
  closing <- fake$commits()[[length(fake$commits())]]$args$operations
  deleted <- vapply(
    Filter(function(op) identical(op$op, "delete"), closing),
    `[[`,
    character(1L),
    "path_in_repo"
  )
  expect_true("raw-data/old.txt" %in% deleted)
})

test_that("an outside commit stops an hf publication and leaves the marker", {
  skip_if(.is_test_select())
  fake <- .test_hf_fake()
  project <- .test_hf_project(list(repo = "ns/data", prefix = "study"))
  writeLines("b", file.path("_raw_data", "b.txt"))
  withr::local_envvar(PROJR_HF_COMMIT_FILES = "1")
  data_commits <- 0L
  fake$hook <- function(subcommand, args) {
    is_data <- identical(subcommand, "commit") &&
      grepl("upload", args$message %||% "")
    if (is_data) {
      data_commits <<- data_commits + 1L
      if (data_commits == 2L) fake$commit_outside("other.txt")
    }
  }
  expect_error(
    projr_build_patch(msg = "First", project = project),
    class = "projr_publication_conflict"
  )
  # Data had landed, so publish.json stays to mark the partial update.
  expect_true("study/.projr/publish.json" %in% fake$files())
  expect_null(fake$tags[["study/v0.0.2"]])
  fake$hook <- NULL

  # Readers and later publications refuse until it is deleted.
  expect_error(
    projr_get(
      "hf",
      remote = "hub",
      label = "raw-data",
      out = withr::local_tempdir()
    ),
    class = "projr_build_locked"
  )
  expect_error(
    projr_build_patch(msg = "Again", project = project),
    "Hugging Face recovery instructions"
  )
})

test_that("a failure before any data commit removes publish.json again", {
  skip_if(.is_test_select())
  fake <- .test_hf_fake()
  project <- .test_hf_project(list(repo = "ns/data"))
  fake$hook <- function(subcommand, args) {
    if (identical(subcommand, "commit") && grepl("upload", args$message)) {
      .hf_error("commit", "HfHubHTTPError", 500L, "Server error")
    }
  }
  expect_error(projr_build_patch(msg = "First", project = project))
  expect_false(".projr/publish.json" %in% fake$files())
  expect_length(fake$tags, 0L)
  fake$hook <- NULL
  projr_build_patch(msg = "Second", project = project)
  expect_true(any(grepl("^raw-data/v[0-9.]+/a[.]txt$", fake$files())))
})

test_that("a stale parent at the opening commit is a conflict", {
  skip_if(.is_test_select())
  fake <- .test_hf_fake()
  .test_hf_project(list(repo = "ns/data"))
  target <- list(repo = "ns/data", prefix = "", structure = "archive")
  fake$hook <- function(subcommand, args) {
    if (identical(subcommand, "commit") && is.null(fake$raced)) {
      fake$raced <- TRUE
      fake$commit_outside("x.txt")
    }
  }
  .with_hf_target(target, {
    expect_error(
      .hf_publish_open(".", "raw-data"),
      class = "projr_publication_conflict"
    )
  })
  expect_false(".projr/publish.json" %in% fake$files())
})

test_that("leftover publish.json and existing archive tags stop the build early", {
  skip_if(.is_test_select())
  fake <- .test_hf_fake()
  project <- .test_hf_project(list(repo = "ns/data", prefix = "study"))
  fake$commit_outside("study/.projr/publish.json", "{}")
  expect_error(
    projr_build_patch(msg = "First", project = project),
    "Hugging Face recovery instructions"
  )
  # Stopped before the build: the version is unchanged.
  expect_identical(projr_version_get(), "0.0.1")
  expect_length(fake$commits(), 0L)
  fake$commit(list(list(
    op = "delete",
    path_in_repo = "study/.projr/publish.json"
  )))

  # An archive version whose tag exists was already published there; this is
  # found before anything is committed.
  fake$tags[["study/v0.0.2"]] <- fake$head
  head <- fake$head
  expect_error(
    projr_build_patch(msg = "First", project = project),
    class = "projr_hf_tag_exists"
  )
  expect_identical(fake$head, head)
})

test_that("projr_get, projr_restore and projr_source read plain files from hf", {
  skip_if(.is_test_select())
  fake <- .test_hf_fake()
  project <- .test_hf_project(list(repo = "ns/data", prefix = "study"))
  fs::dir_create(file.path("_raw_data", "sub"))
  writeLines("s", file.path("_raw_data", "sub", "s.txt"))
  projr_build_patch(msg = "First", project = project)
  writeLines("b", file.path("_raw_data", "a.txt"))
  projr_build_patch(msg = "Second", project = project)

  out <- withr::local_tempdir()
  projr_get("hf", remote = "hub", label = "raw-data", out = out)
  expect_identical(readLines(file.path(out, "raw-data", "a.txt")), "b")
  .test_hf_expect_plain(out)
  old <- withr::local_tempdir()
  projr_get(
    "hf",
    remote = "hub",
    label = "raw-data",
    version = "0.0.2",
    out = old
  )
  expect_identical(readLines(file.path(old, "raw-data", "a.txt")), "a")

  unlink("_raw_data", recursive = TRUE)
  projr_restore("raw-data", destination = "hf:hub")
  expect_identical(readLines(file.path("_raw_data", "a.txt")), "b")
  expect_identical(readLines(file.path("_raw_data", "sub", "s.txt")), "s")
  expect_setequal(
    list.files("_raw_data", recursive = TRUE, all.files = TRUE),
    c("a.txt", "sub/s.txt")
  )
  .test_hf_expect_plain("_raw_data")

  unlink("_raw_data", recursive = TRUE)
  projr_source("raw-data", remote = "hub", conflict = "remote")
  expect_identical(readLines(file.path("_raw_data", "a.txt")), "b")
  .test_hf_expect_plain("_raw_data")
})

# Live tests
# ----------

.test_hf_live <- function(env = parent.frame()) {
  repo <- Sys.getenv("PROJR_TEST_HF_REPO")
  testthat::skip_if(!nzchar(repo), "PROJR_TEST_HF_REPO is not set")
  testthat::skip_if(!nzchar(Sys.getenv("HF_TOKEN")), "HF_TOKEN is not set")
  .hf_state$checked <- NULL
  ok <- tryCatch(.hf_helper_check(), error = function(e) FALSE)
  testthat::skip_if(!isTRUE(ok), "huggingface_hub is not available")
  prefix <- paste0("projr-test/", gsub("-", "", uuid::UUIDgenerate()))
  target <- list(repo = repo, prefix = prefix)
  withr::defer(
    .with_hf_target(target, {
      tags <- .hf_tags()
      for (tag in tags[startsWith(tags, paste0(prefix, "/"))]) {
        args <- .hf_args()
        args$tag <- tag
        try(.hf_helper_run("untag", args), silent = TRUE)
      }
      try(.hf_writing(.hf_delete_prefix(prefix)), silent = TRUE)
    }),
    envir = env
  )
  target
}

test_that("live: publish to and restore from a Hugging Face repository", {
  skip_if(.is_test_select())
  target <- .test_hf_live()
  project <- .test_hf_project(target)
  projr_build_patch(msg = "First", project = project)
  writeLines("b", file.path("_raw_data", "a.txt"))
  projr_build_patch(msg = "Second", project = project)
  files <- .with_hf_target(target, .hf_list_rel(target$prefix))
  expect_true(all(
    c(
      "raw-data/v0.0.2/a.txt",
      "raw-data/v0.0.3/a.txt",
      "VERSION",
      "BUILD-history.csv",
      "manifests/FORMAT"
    ) %in%
      files
  ))
  expect_false(any(startsWith(files, ".projr/")))
  tags <- .with_hf_target(target, .hf_tags())
  expect_true(all(paste0(target$prefix, c("/v0.0.2", "/v0.0.3")) %in% tags))

  unlink("_raw_data", recursive = TRUE)
  projr_restore("raw-data", destination = "hf:hub")
  expect_identical(readLines(file.path("_raw_data", "a.txt")), "b")
  .test_hf_expect_plain("_raw_data")
  expect_identical(
    list.files("_raw_data", recursive = TRUE, all.files = TRUE),
    "a.txt"
  )
  old <- withr::local_tempdir()
  projr_get(
    "hf",
    remote = "hub",
    label = "raw-data",
    version = "0.0.2",
    out = old
  )
  expect_identical(readLines(file.path(old, "raw-data", "a.txt")), "a")
  .test_hf_expect_plain(old)
})

test_that("live: a stale parent commit is refused with HTTP 412", {
  skip_if(.is_test_select())
  target <- .test_hf_live()
  path <- withr::local_tempfile()
  writeLines("x", path)
  .with_hf_target(target, {
    stale <- .hf_snapshot()$oid
    .hf_writing(.hf_put(path, .hf_key(target$prefix, "one.txt")))
    args <- c(
      .hf_args(),
      list(
        parent = stale,
        message = "projr test",
        operations = list(.hf_op_add(.hf_key(target$prefix, "two.txt"), path))
      )
    )
    expect_error(.hf_helper_run("commit", args), class = "projr_hf_conflict")
  })
})

test_that("HF detects a legacy VERSION change after preflight and before uploading data", {
  skip_if(.is_test_select())
  fake <- .test_hf_fake()
  project <- .test_hf_project(list(repo = "ns/data", structure = "latest"))
  fake$commit_outside("VERSION", "0.0.1")
  acquire <- .pub_claim
  local_mocked_bindings(.pub_claim = function(...) {
    fake$commit_outside("VERSION", "0.0.2")
    acquire(...)
  })
  expect_error(
    projr_build_patch(msg = "Late", project = project),
    "VERSION changed.*archive now records v0.0.2",
    class = "projr_publication_conflict"
  )
  expect_identical(fake$files(), "VERSION")
  expect_identical(fake$read("VERSION"), "0.0.2")
  expect_length(fake$tags, 0L)
})

test_that("HF keeps a shared latest archive unpublished if its second title fails", {
  skip_if(.is_test_select())
  fake <- .test_hf_fake()
  project <- .test_hf_project(list(repo = "ns/data", structure = "latest"))
  config <- yaml::read_yaml("_projr.yml")
  config$remotes$hf$alias <- config$remotes$hf$hub
  config$build$dest <- list(
    hub = list(content = "raw-data"),
    alias = list(content = "output")
  )
  yaml::write_yaml(config, "_projr.yml")
  projr_build_patch(project = project)
  old_version <- fake$read("VERSION")
  old_history <- fake$read("BUILD-history.csv")
  writeLines("b", file.path("_raw_data", "a.txt"))
  send <- .dest_send_label
  local_mocked_bindings(.dest_send_label = function(label, ...) {
    if (label == "output") {
      expect_identical(fake$read("VERSION"), old_version)
      expect_identical(fake$read("BUILD-history.csv"), old_history)
      expect_true(".projr/publish.json" %in% fake$files())
      stop("interrupted second title")
    }
    send(label, ...)
  })
  expect_error(projr_build_patch(project = project), "interrupted second title")
  expect_identical(fake$read("VERSION"), old_version)
  expect_identical(fake$read("BUILD-history.csv"), old_history)
  expect_true(".projr/publish.json" %in% fake$files())
})

test_that("HF closes and tags one publication across all titles", {
  skip_if(.is_test_select())
  fake <- .test_hf_fake()
  project <- .test_hf_project(list(repo = "ns/data", structure = "archive"))
  config <- yaml::read_yaml("_projr.yml")
  config$remotes$hf$alias <- config$remotes$hf$hub
  config$build$dest <- list(
    hub = list(content = "raw-data"),
    alias = list(content = "output")
  )
  yaml::write_yaml(config, "_projr.yml")
  projr_build_patch(msg = "Both labels", project = project)
  expect_identical(fake$tags[["v0.0.2"]], fake$head)
  dirs <- utils::read.csv(
    text = paste(fake$read("VERSION-history.csv"), collapse = "\n")
  )
  expect_setequal(
    dirs$directory[dirs$availability %in% c("available", "empty")],
    c("raw-data", "output")
  )
  expect_length(unique(dirs$run_id), 1L)
})

test_that("Hugging Face helper failures exclude signed URLs and token text", {
  skip_if(.is_test_select())
  local_mocked_bindings(
    run = function(...) {
      list(
        status = 1L,
        stdout = "",
        stderr = "failed https://cdn.invalid/file?signature=fixture hf_fixture"
      )
    },
    .package = "processx"
  )
  err <- tryCatch(
    .hf_helper_run("download", runner = list(command = "mock")),
    error = identity
  )
  expect_s3_class(err, "projr_hf_error")
  expect_false(grepl("fixture", conditionMessage(err)))
  withr::local_envvar(HF_ENDPOINT = "http://hub.invalid")
  expect_error(.hf_helper_env(), "HTTPS")
})

test_that("Hugging Face checks the pinned file size before downloading", {
  skip_if(.is_test_select())
  withr::local_envvar(PROJR_MAX_DOWNLOAD_SIZE = "3")
  fake <- .test_hf_fake()
  fake$commit_outside("data", "sample")
  .with_hf_target(list(repo = "example/data"), {
    expect_error(
      .hf_get_many("data", withr::local_tempfile()),
      "PROJR_MAX_DOWNLOAD_SIZE"
    )
  })
  expect_false(any(vapply(
    fake$calls,
    function(x) identical(x$cmd, "download"),
    logical(1)
  )))
})
