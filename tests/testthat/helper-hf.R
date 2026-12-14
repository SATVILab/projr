# A fake Hugging Face repository for tests without network or Python.
#
# `.test_hf_fake()` replaces the helper seam (`.hf_helper_run()`, and
# `.hf_helper_check()`) with an in-process emulation of the subcommands of
# `inst/python/projr_hf.py`: commits with parent checks (HTTP 412 on a stale
# parent, 404 when deleting a missing file), tags and downloads of regular
# files. `fake$calls` records every call; `fake$hook(subcommand, args)` runs
# before each one, so a test can inject an outside commit or a failure.
.test_hf_fake <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  fake <- new.env(parent = emptyenv())
  fake$dir <- dir
  fake$head <- "c0"
  fake$trees <- list(c0 = character())
  fake$tags <- list()
  fake$calls <- list()
  fake$hook <- NULL
  fake$n <- 0L
  resolve <- function(revision) {
    if (!is.null(fake$trees[[revision %||% "main"]])) {
      return(revision)
    }
    if (!is.null(fake$tags[[revision %||% ""]])) {
      return(fake$tags[[revision]])
    }
    fake$head
  }
  fake$commit <- function(operations, parent = fake$head) {
    if (!identical(parent, fake$head)) {
      .hf_error("commit", "HfHubHTTPError", 412L, "Precondition Failed")
    }
    tree <- fake$trees[[fake$head]]
    for (op in operations) {
      if (identical(op$op, "add")) {
        blob <- file.path(fake$dir, paste0("blob-", uuid::UUIDgenerate()))
        file.copy(op$path, blob)
        tree[[op$path_in_repo]] <- blob
      } else {
        if (!op$path_in_repo %in% names(tree)) {
          .hf_error("commit", "RemoteEntryNotFoundError", 404L, "Not found")
        }
        tree <- tree[names(tree) != op$path_in_repo]
      }
    }
    fake$n <- fake$n + 1L
    oid <- paste0("c", fake$n)
    fake$trees[[oid]] <- tree
    fake$head <- oid
    oid
  }
  # Commit a file as another writer would.
  fake$commit_outside <- function(path_in_repo, text = "outside") {
    path <- tempfile()
    writeLines(text, path)
    fake$commit(list(list(
      op = "add",
      path_in_repo = path_in_repo,
      path = path
    )))
  }
  fake$files <- function(revision = fake$head) {
    sort(names(fake$trees[[resolve(revision)]]) %||% character())
  }
  fake$read <- function(path_in_repo, revision = fake$head) {
    readLines(fake$trees[[resolve(revision)]][[path_in_repo]])
  }
  bucket_state <- function(tree, path = "") {
    keys <- vapply(
      c(".projr/publish.json", ".projr/generation", "VERSION"),
      function(key) .hf_key(path, key),
      ""
    )
    stats::setNames(
      lapply(keys, function(key) {
        if (key %in% names(tree)) unname(tools::md5sum(tree[[key]]))
      }),
      keys
    )
  }
  check_state <- function(args) {
    observed <- bucket_state(fake$trees[[fake$head]], args$path %||% "")
    if (
      !is.null(args$bucket_state) && !identical(observed, args$bucket_state)
    ) {
      stop("Hugging Face bucket publication changed during the read.")
    }
  }
  fake$commits <- function() {
    Filter(function(x) identical(x$cmd, "commit"), fake$calls)
  }
  fake$run <- function(subcommand, args = list()) {
    fake$calls[[length(fake$calls) + 1L]] <- list(cmd = subcommand, args = args)
    if (!is.null(fake$hook)) {
      fake$hook(subcommand, args)
    }
    switch(
      subcommand,
      check = list(huggingface_hub = "2.5.0", hf_xet = "1.0.0"),
      snapshot = {
        oid <- if (identical(args$repo_type, "bucket")) {
          fake$head
        } else {
          resolve(args$revision)
        }
        tree <- fake$trees[[oid]]
        paths <- names(tree) %||% character()
        prefix <- args$path %||% ""
        if (nzchar(prefix)) {
          paths <- paths[startsWith(paths, paste0(prefix, "/"))]
        }
        list(
          oid = if (!identical(args$repo_type, "bucket")) oid,
          bucket_state = if (identical(args$repo_type, "bucket")) {
            bucket_state(tree, prefix)
          },
          files = lapply(paths, function(p) {
            list(
              path = p,
              blob_id = unname(tools::md5sum(tree[[p]])),
              sha256 = digest::digest(file = tree[[p]], algo = "sha256"),
              size = file.size(tree[[p]])
            )
          })
        )
      },
      commit = {
        if (identical(args$repo_type, "bucket")) {
          fake$commit(args$operations)
          list()
        } else {
          list(oid = fake$commit(args$operations, args$parent))
        }
      },
      bucket_check = {
        check_state(args)
        list()
      },
      download = {
        check_state(args)
        oid <- if (identical(args$repo_type, "bucket")) {
          fake$head
        } else {
          resolve(args$revision)
        }
        tree <- fake$trees[[oid]]
        for (item in args$files) {
          dir.create(dirname(item$dest), recursive = TRUE, showWarnings = FALSE)
          file.copy(tree[[item$path_in_repo]], item$dest, overwrite = TRUE)
        }
        list()
      },
      tags = list(
        tags = lapply(names(fake$tags), function(name) {
          list(name = name, target = fake$tags[[name]])
        })
      ),
      tag = {
        if (!is.null(fake$tags[[args$tag]])) {
          .hf_error("tag", "HfHubHTTPError", 409L, "Tag exists")
        }
        fake$tags[[args$tag]] <- resolve(args$revision)
        list()
      },
      untag = {
        fake$tags[[args$tag]] <- NULL
        list()
      },
      stop("Unknown subcommand ", subcommand)
    )
  }
  testthat::local_mocked_bindings(
    .hf_python_runner = function(bucket) list(command = "fake"),
    .hf_helper_run = fake$run,
    .hf_helper_check = function() invisible(TRUE),
    .env = env
  )
  fake
}

# A project publishing raw-data and output to the hf remote `hub`.
.test_hf_project <- function(remote, env = parent.frame()) {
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
      remotes = list(hf = list(hub = remote)),
      build = list(
        git = FALSE,
        steps = list(),
        dest = list(hub = list(content = list("raw-data", "output")))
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

# Every entry under `path` is a regular file or directory: no symbolic
# links, and no Hugging Face cache folder.
.test_hf_expect_plain <- function(path) {
  entries <- list.files(
    path,
    recursive = TRUE,
    all.files = TRUE,
    include.dirs = TRUE,
    full.names = TRUE
  )
  testthat::expect_false(any(fs::is_link(entries)))
  testthat::expect_false(any(basename(entries) == ".cache"))
  testthat::expect_false(any(grepl("huggingface", entries, fixed = TRUE)))
}
