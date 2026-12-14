# Mirror working files into a private directory so even direct relative writes,
# native renderers and failing hooks cannot replace production results.
.reproduce_current <- function(project, branch, version, destination, cache) {
  .assert_string(branch)
  .assert_string(version)
  .assert_detect_single(version, "^v?[0-9]+([.-][0-9]+)*$")
  root <- .build_prepare_project(project, defer_writes = TRUE)
  old <- setwd(root)
  on.exit(setwd(old))
  record <- projr_buildlog(version)
  if (is.null(record)) {
    stop(
      "No completed build ",
      version,
      " recorded in this checkout.",
      call. = FALSE
    )
  }
  version <- record$version
  restore_context <- .template_context_start()
  on.exit(restore_context(), add = TRUE)
  head <- .template_head()
  current <- if (startsWith(head, "ref: refs/heads/")) {
    .template_branch_raw(head)
  }
  if (!is.null(branch) && !identical(current, branch)) {
    stop(
      "Choose the current branch or supply repo to clone another branch.",
      call. = FALSE
    )
  }
  commit <- if (nzchar(head) && nzchar(Sys.which("git"))) {
    tryCatch(
      .git_run_write(
        c("rev-parse", "--verify", "HEAD"),
        stdout = TRUE,
        stderr = FALSE
      ),
      error = function(e) NULL
    )
  }
  build <- list(
    checkout = "current",
    path = root,
    branch = current,
    version = version,
    code_commit = commit
  )
  previous <- .set_envvar(c(
    PROJR_AUTO_INSTALL = "FALSE",
    PROJR_REPRODUCE_PIPELINE = NA_character_,
    PROJR_REPRODUCE_ISOLATED = NA_character_,
    RENV_CONFIG_AUTOLOADER_ENABLED = "FALSE"
  ))
  on.exit(.set_envvar(previous), add = TRUE)
  restore_libraries <- .build_renv_library_start()
  on.exit(restore_libraries(), add = TRUE)
  dirs <- .reproduce_check_dirs()
  .reproduce_cache_check(cache, dirs, "current checkout")
  baseline <- .reproduce_baseline(version, destination, include_raw = TRUE)
  # Resolve the managed interpreter in the real checkout. Never synchronize,
  # recreate or copy its virtual environment.
  python <- if (!is.null(.python_environment_settings())) {
    .build_python_check(list(), phases = character())
  }
  dependencies <- list(
    method = "current",
    pinned = FALSE,
    renv_profile = .profile_renv_record(),
    packages = .reproduce_packages(.libPaths())
  )
  scratch <- .dir_create_private("repro-", tempdir())
  on.exit(unlink(scratch, recursive = TRUE, expand = FALSE), add = TRUE)
  path <- file.path(scratch, "work")
  .reproduce_stage_current(root, path, dirs)
  cached <- .reproduce_cache_stage(cache, version, destination, scratch)
  setwd(path)
  report <- .reproduce_render(
    NULL,
    cached = cached,
    current_python = python,
    input_baseline = baseline[.reproduce_raw(names(baseline))],
    interpreter_versions = record$interpreter_versions
  )
  .reproduce_result(build, baseline, c(dependencies, report), cached)
}

.reproduce_stage_current <- function(root, path, dirs) {
  if (.path_within(path, root)) {
    stop(
      "Choose a session temporary directory outside the checkout.",
      call. = FALSE
    )
  }
  archives <- vapply(
    .yml_get(NULL)$remotes$local,
    function(remote) {
      .path_resolve_root(.template_expand(remote$path %||% "_archive"))
    },
    ""
  )
  skip <- c(
    dirs[!.yml_dir_label_class_detect_raw(names(dirs))],
    archives,
    file.path(root, .build_files_outputs()),
    file.path(root, c(".worktrees", ".comp", ".venv", ".Rproj.user", "_freeze"))
  )
  size <- 0
  limit <- .size_limit()
  copy <- function(from, to) {
    entries <- as.character(fs::dir_ls(from, all = TRUE))
    entries <- setdiff(entries[basename(entries) != ".git"], skip)
    if (from %in% file.path(root, c(".projr", "_projr"))) {
      entries <- entries[basename(entries) == "config"]
    }
    if (from == file.path(root, "renv")) {
      entries <- entries[basename(entries) == "activate.R"]
    }
    info <- fs::file_info(entries, follow = FALSE)
    bad <- which(!info$type %in% c("directory", "file"))
    if (length(bad)) {
      stop(
        "Cannot stage a link or special file for replay: ",
        entries[bad[1L]],
        call. = FALSE
      )
    }
    fs::dir_create(to)
    targets <- file.path(to, basename(entries))
    files <- which(info$type == "file")
    size <<- size + sum(as.numeric(info$size[files]))
    if (size > limit) {
      stop(.size_limit_message("The working copy for replay"), call. = FALSE)
    }
    for (i in files) {
      if (!file_clone_cpp(entries[i], targets[i])) {
        fs::file_copy(entries[i], targets[i])
      }
    }
    for (i in which(info$type == "directory")) {
      copy(entries[i], targets[i])
    }
  }
  copy(root, path)
}
