# Mirror working files into a private directory so even direct relative writes,
# native renderers and failing hooks cannot replace production results.
.reproduce_current <- function(project, branch, version, destination, cache) {
  .assert_string(branch)
  .assert_string(version)
  .assert_detect_single(version, "^v?[0-9]+([.-][0-9]+)*$")
  root <- .build_prepare_project(project, defer_writes = TRUE)
  old <- setwd(root)
  on.exit(setwd(old))
  restore_context <- .template_context_start()
  on.exit(restore_context(), add = TRUE)
  restore_env <- .build_env_start(ignore = FALSE)
  on.exit(restore_env(), add = TRUE, after = FALSE)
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
  on.exit(.set_envvar(previous), add = TRUE, after = FALSE)
  restore_libraries <- .build_renv_library_start()
  on.exit(restore_libraries(), add = TRUE, after = FALSE)
  study <- .analysis_library()
  .analysis_library_check(study)
  dirs <- .reproduce_check_dirs()
  .reproduce_cache_check(cache, dirs, "current checkout")
  baseline <- .reproduce_baseline(version, destination, include_raw = TRUE)
  dependencies <- list(
    method = "current",
    pinned = FALSE,
    renv_profile = .profile_renv_record(),
    packages = .reproduce_packages(.analysis_library_paths(study))
  )
  scratch <- .dir_create_private("repro-", tempdir())
  on.exit(unlink(scratch, recursive = TRUE, expand = FALSE), add = TRUE)
  path <- file.path(scratch, "work")
  .reproduce_stage_current(root, path, dirs, study)
  cached <- .reproduce_cache_stage(cache, version, destination, scratch)
  setwd(path)
  report <- .reproduce_render(
    NULL,
    cached = cached,
    interpreter_root = root,
    study = study,
    input_baseline = baseline[.reproduce_raw(names(baseline))],
    interpreter_versions = record$interpreter_versions
  )
  .reproduce_result(build, baseline, c(dependencies, report), cached)
}

.reproduce_stage_current <- function(root, path, dirs, study = NULL) {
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
  groups <- .yml_files_get()
  classes <- .files_class(names(groups))
  skip <- c(
    dirs[!.yml_dir_label_class_detect_raw(names(dirs))],
    archives,
    study,
    file.path(root, .files_paths(groups[classes == "output"])),
    file.path(root, c(".worktrees", ".comp", ".venv", ".Rproj.user", "_freeze"))
  )
  # Skip earlier generations too, even when the current version is a dev
  # successor. A bare branch or tag could match every top-level folder.
  templates <- c(
    vapply(
      .yml_get(NULL)$remotes$local,
      function(remote) remote$path %||% "_archive",
      ""
    ),
    vapply(
      names(dirs)[!.yml_dir_label_class_detect_raw(names(dirs))],
      .yml_dir_get_path_raw,
      "",
      profile = NULL
    )
  )
  templates <- templates[grepl(.template_token_pattern, templates, perl = TRUE)]
  templates <- unlist(
    lapply(templates, .ignore_project_relative, root),
    use.names = FALSE
  )
  patterns <- vapply(
    setdiff(templates, c("@branch", "@git-tag")),
    .ignore_directory_pattern,
    "",
    type = "rbuild"
  )
  raw <- c(
    dirs[.yml_dir_label_class_detect_raw(names(dirs))],
    file.path(root, .files_paths(groups[classes == "raw"]))
  )
  contains_raw <- function(entry) {
    any(vapply(raw, .path_resolved_overlap, logical(1), other = entry))
  }
  size <- 0
  limit <- .size_limit()
  copy <- function(from, to, raw_only = FALSE) {
    entries <- as.character(fs::dir_ls(from, all = TRUE))
    entries <- setdiff(entries[basename(entries) != ".git"], skip)
    if (raw_only) {
      entries <- entries[vapply(entries, contains_raw, logical(1))]
    }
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
      archive <- raw_only ||
        (length(patterns) &&
          any(vapply(
            patterns,
            grepl,
            logical(1),
            x = .path_force_rel(entries[i], root)
          )))
      # A declared raw file can live beside unrelated historical results.
      if (!archive || contains_raw(entries[i])) {
        copy(entries[i], targets[i], archive)
      }
    }
  }
  copy(root, path)
}
