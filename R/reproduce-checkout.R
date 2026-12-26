# A Git hook may set GIT_DIR or GIT_WORK_TREE. Keep operations in the clone
# even when the caller is already inside another repository's Git process.
.reproduce_git_environment <- function() {
  if (!nzchar(Sys.which("git"))) {
    stop(
      "Install Git to reproduce a build from its commit history.",
      call. = FALSE
    )
  }

  local_vars <- .git_run_write(
    c("rev-parse", "--local-env-vars"),
    stdout = TRUE
  )
  .set_envvar(stats::setNames(
    rep(NA_character_, length(local_vars)),
    local_vars
  ))
}

# Clone first so a later push cannot change the branch or build being selected.
.reproduce_checkout <- function(
  repo,
  branch = NULL,
  commit = NULL,
  version = NULL,
  path
) {
  .assert_string(repo, TRUE)
  .assert_string(branch)
  .assert_string(path, TRUE)
  .assert_string(commit)
  .assert_string(version)
  .assert_detect_single(commit, "^[a-fA-F0-9]{4,64}$")
  .assert_detect_single(version, "^v?[0-9]+([.-][0-9]+)*$")
  path <- as.character(fs::path_abs(fs::path_expand(path)))
  if (
    fs::link_exists(path) ||
      (file.exists(path) &&
        (!dir.exists(path) ||
          length(list.files(path, all.files = TRUE, no.. = TRUE))))
  ) {
    stop(
      "Choose a new or empty directory for the reproduction checkout: ",
      path,
      call. = FALSE
    )
  }
  if (dir.exists(repo)) {
    source <- as.character(fs::path_real(repo))
  } else {
    .assert_detect_single(
      repo,
      "^[A-Za-z0-9][A-Za-z0-9-]*/[A-Za-z0-9_.-]+(@[^[:space:]]+)?$",
      TRUE
    )
    source <- sub("@.*$", "", repo)
    if (basename(source) %in% c(".", "..")) {
      stop("Invalid GitHub repository.", call. = FALSE)
    }
    if (repo != source) {
      inline <- substring(repo, nchar(source) + 2L)
      if (!is.null(branch) && branch != inline) {
        stop(
          "The branch in repo and the branch argument disagree.",
          call. = FALSE
        )
      }
      branch <- inline
    }
    source <- paste0("https://github.com/", source, ".git")
  }

  git <- function(...) {
    .git_run_write(c(...), stdout = TRUE, stderr = TRUE)
  }
  if (!is.null(branch)) {
    git("check-ref-format", paste0("refs/heads/", branch))
  }
  git("clone", "--quiet", "--no-checkout", "--no-local", "--", source, path)
  run <- function(...) git("-C", path, ...)
  if (is.null(branch)) {
    branch <- sub(
      "^refs/remotes/origin/",
      "",
      run("symbolic-ref", "refs/remotes/origin/HEAD")
    )
  }
  tip <- run(
    "rev-parse",
    "--verify",
    paste0("refs/remotes/origin/", branch, "^{commit}")
  )
  if (!is.null(commit)) {
    commit <- run("rev-parse", "--verify", paste0(commit, "^{commit}"))
    if (!identical(run("merge-base", commit, tip), commit)) {
      stop("Commit ", commit, " is outside branch ", branch, ".", call. = FALSE)
    }
  }

  # With both selectors, the version may be newer than the requested code.
  explicit_code <- !is.null(commit) && !is.null(version)
  limit <- if (is.null(version)) commit %||% tip else tip
  record <- .reproduce_json_build(run, limit, version)
  legacy <- is.null(record)
  if (legacy) {
    record <- .reproduce_legacy_build(run, limit, version)
  }
  if (is.null(record)) {
    stop(
      "No completed build",
      if (!is.null(version)) paste0(" ", version),
      " recorded on ",
      branch,
      " at or before ",
      limit,
      ".",
      call. = FALSE
    )
  }
  version <- record$version
  build_commit <- record$commit
  code_commit <- if (explicit_code) commit else build_commit
  if (
    legacy &&
      !explicit_code &&
      grepl(
        "^Snapshot pre-.*build$",
        run("show", "-s", "--format=%s", build_commit)
      )
  ) {
    # Some older builds first committed the previous build's log and manifest
    # when preparing the next one. That later commit can already have changed R code.
    candidates <- run(
      "log",
      "--first-parent",
      "--format=%H",
      "--grep=^Snapshot pre-.*build$",
      build_commit
    )
    code_commit <- NULL
    for (candidate in setdiff(candidates, build_commit)) {
      if (
        "VERSION" %in%
          run("ls-tree", "--name-only", candidate, "--", "VERSION") &&
          identical(
            .version_v_add(run("show", paste0(candidate, ":VERSION"))[1L]),
            version
          )
      ) {
        code_commit <- candidate
        break
      }
    }
    if (is.null(code_commit)) {
      stop(
        "The record for ",
        version,
        " first appears during a later pre-build. ",
        "Supply commit and version to select the code explicitly.",
        call. = FALSE
      )
    }
  }
  run("checkout", "--quiet", "--detach", code_commit)
  list(
    path = path,
    branch = branch,
    version = version,
    build_commit = build_commit,
    metadata_commit = .reproduce_cas_commit(run, build_commit, limit, version),
    code_commit = code_commit
  )
}

.reproduce_json_build <- function(run, limit, version) {
  if (is.null(version)) {
    files <- run(
      "ls-tree",
      "-r",
      "--name-only",
      limit,
      "--",
      paste0(.buildlog_record_dir, "/")
    )
    records <- files[dirname(files) == .buildlog_record_dir]
    version <- .buildlog_sort_versions(basename(records))[1L]
    if (is.na(version)) {
      return(NULL)
    }
  } else {
    version <- .version_v_add(version)
  }
  path <- paste0(.buildlog_record_dir, "/", version, ".json")
  commits <- unique(run(
    "log",
    "--topo-order",
    "--reverse",
    "-m",
    "--format=%H",
    "--no-renames",
    "--diff-filter=A",
    limit,
    "--",
    path
  ))
  if (length(commits) > 1L) {
    # A merge can retain one of several records independently added for this version.
    blob <- function(revision) {
      run("rev-parse", "--revs-only", paste0(revision, ":", path))
    }
    retained <- blob(limit)
    originals <- vapply(commits, blob, character(1L))
    if (length(retained)) {
      matches <- originals == retained
      if (!any(matches)) {
        stop(
          "The retained build record for ",
          version,
          " differs from every original record. Recover an original record to reproduce this build.",
          call. = FALSE
        )
      }
      commits <- commits[matches]
    } else if (length(unique(originals)) > 1L) {
      stop(
        "Ambiguous build history for ",
        version,
        ". Restore the intended build record at ",
        path,
        " or select a branch with a single record.",
        call. = FALSE
      )
    }
  }
  if (length(commits)) {
    list(version = version, commit = commits[[1L]])
  }
}

.reproduce_legacy_build <- function(run, limit, version) {
  pattern <- if (is.null(version)) {
    .buildlog_legacy_pattern
  } else {
    paste0(
      "^#{2,4} ",
      gsub(".", "[.]", .version_v_add(version), fixed = TRUE),
      ":"
    )
  }
  paths <- .buildlog_legacy_paths
  header_at <- function(revision, target = NULL) {
    available <- run("ls-tree", "--name-only", revision, "--", paths)
    for (logfile in intersect(paths, available)) {
      lines <- run("show", paste0(revision, ":", logfile))
      headers <- lines[.buildlog_legacy_headers(lines)]
      header <- if (is.null(target)) {
        grep(pattern, headers, value = TRUE)[1L]
      } else {
        headers[match(target, headers)]
      }
      if (!is.na(header)) {
        return(header)
      }
    }
    NA_character_
  }
  history <- function(...) {
    run(
      "log",
      "--topo-order",
      "-m",
      "--format=%H",
      "--no-renames",
      "--diff-filter=AM",
      ...,
      limit,
      "--",
      paths
    )
  }
  header <- header_at(limit)
  if (is.na(header)) {
    # A typo should not require reading every log that added a YAML block.
    if (!length(history(paste0("-G", pattern)))) {
      return(NULL)
    }
    # A list edit can expose a heading without changing it or its fence.
    for (change in setdiff(history(), limit)) {
      header <- header_at(change)
      if (!is.na(header)) break
    }
  }
  if (is.na(header)) {
    return(NULL)
  }
  # Match the full dated header across both log locations. File moves and
  # later edits to the log do not turn those commits into the original build.
  commit <- history("--reverse", paste0("-S", header))[1L]
  # The first literal occurrence may be an example, even with the same date.
  if (is.na(header_at(commit, header))) {
    for (change in history("--reverse")) {
      if (!is.na(header_at(change, header))) {
        commit <- change
        break
      }
    }
  }
  list(
    version = sub("^#{2,4} (v[0-9.-]+):.*", "\\1", header),
    commit = commit
  )
}


# A build's post-build commit records its results before archives publish. Only
# follow direct, locator-only successors for that same version, within the
# selected branch/commit limit. Analysis code stays at its original commit.
.reproduce_cas_commit <- function(run, build, limit, version) {
  if (identical(build, limit)) {
    return(build)
  }
  pattern <- paste0(
    "^Record CAS snapshot [0-9a-f]{64} for ",
    gsub(".", "[.]", version, fixed = TRUE),
    "$"
  )
  log <- run(
    "log",
    "--ancestry-path",
    "--extended-regexp",
    paste0("--grep=", pattern),
    "--format=%H%x09%P%x09%s",
    paste0(build, "..", limit)
  )
  if (!length(log)) {
    return(build)
  }
  rows <- strsplit(log, "\t")
  rows <- Filter(
    function(row) length(row) == 3L && grepl(pattern, row[3L]),
    rows
  )
  current <- build
  repeat {
    children <- Filter(function(row) row[2L] == current, rows)
    if (!length(children)) {
      return(current)
    }
    if (length(children) > 1L) {
      stop("Ambiguous CAS locator history for ", version, ".", call. = FALSE)
    }
    child <- children[[1L]]
    paths <- run(
      "diff-tree",
      "--no-commit-id",
      "--name-only",
      "--no-renames",
      "-r",
      child[1L]
    )
    id <- strsplit(child[3L], " ", fixed = TRUE)[[1L]][4L]
    if (!.cas_locator_changes(paths, id)) {
      return(current)
    }
    current <- child[1L]
  }
}


.cas_locator_changes <- function(paths, id) {
  shard <- "[a-f0-9]{2}/[a-f0-9]{62}"
  allowed <- paste0(
    "^\\.projr/remotes/",
    shard,
    "/((hf/|s3/)?(references|trees|tree-snapshots)/v1/",
    shard,
    "[.]json|cas-github/v1/(current[.]json|snapshots/",
    shard,
    "[.]json))$"
  )
  exact <- paste0("/", substr(id, 1L, 2L), "/", substring(id, 3L), ".json")
  length(paths) > 0L &&
    all(grepl(allowed, paths)) &&
    any(endsWith(paths, exact))
}
