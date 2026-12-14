#' @title Reconcile projr bookkeeping after a Git merge
#' @description Resolve conflicts in `projr`'s own bookkeeping files
#'   (`VERSION`, `DESCRIPTION`'s `Version` field, `CHANGELOG.md`,
#'   `.projr/builds/`, `.projr/manifests/`, and the projr-managed sections of
#'   `.gitignore` and `.Rbuildignore`) after merging branches.
#'
#'   With `strategy = "merge"`, disjoint production-build histories are
#'   combined: the higher version is kept, each
#'   `.projr/manifests/<label>/versions.csv` is merged and re-sorted through
#'   the manifest-store helpers, and `CHANGELOG.md` is regenerated with
#'   [projr_changelog()]. If both branches recorded different production builds
#'   under the same version number, `projr_reconcile()` stops without modifying
#'   files; use `strategy = "ours"` or `"theirs"` to keep one branch's
#'   bookkeeping and build fresh on the merged code.
#'
#'   The function validates inputs and repository state before changing any
#'   files, refuses when there are uncommitted changes or conflicts outside
#'   `projr`'s own bookkeeping files, and never commits unless `commit = TRUE`.
#'
#' @param strategy Character string: `"merge"` (default), `"ours"`, or
#'   `"theirs"`. `"merge"` combines disjoint version histories. `"ours"` keeps
#'   the current branch's (`HEAD`) bookkeeping and `"theirs"` keeps the
#'   incoming branch's (`MERGE_HEAD`) bookkeeping.
#' @param commit Logical. Whether to create the merge commit after reconciling.
#'   Defaults to `FALSE`.
#' @param msg Optional character string commit message used when
#'   `commit = TRUE`. If `NULL` (default), Git's default merge message is used.
#'
#' @return Invisibly returns a character vector of project-relative paths
#'   updated or removed during reconciliation.
#' @export
#' @examples
#' \dontrun{
#' # Needs a Git merge with conflicts in projr's files
#' projr_reconcile()
#' projr_reconcile(strategy = "ours")
#' projr_reconcile(strategy = "merge", commit = TRUE)
#' }
projr_reconcile <- function(
  strategy = c("merge", "ours", "theirs"),
  commit = FALSE,
  msg = NULL
) {
  if (missing(strategy)) {
    strategy <- "merge"
  }
  .assert_in_single(
    strategy,
    c("merge", "ours", "theirs"),
    required = TRUE,
    nm = "strategy"
  )
  .assert_flag(commit, required = TRUE, nm = "commit")
  .assert_string(msg, required = FALSE, nm = "msg")

  root <- .path_get()
  .reconcile_check_git(root)
  in_merge <- .reconcile_in_merge(root)

  if (!in_merge) {
    .reconcile_check_clean_tree(root)
    if (!identical(strategy, "merge")) {
      stop(
        "No Git merge is in progress; strategy = '",
        strategy,
        "' requires an active merge.",
        call. = FALSE
      )
    }
    changed <- .reconcile_clean_merge_noop(root)
    .reconcile_report(changed)
    return(invisible(changed))
  }

  unmerged <- .reconcile_git_unmerged(root)
  .reconcile_check_merge_state(root, unmerged)

  if (identical(strategy, "merge")) {
    changed <- .reconcile_strategy_merge(root, unmerged)
  } else {
    changed <- .reconcile_strategy_side(root, strategy, unmerged)
  }

  .reconcile_report(changed)

  if (commit) {
    .reconcile_commit(root, msg)
  }

  invisible(changed)
}

.reconcile_git <- function(root, args, error_on_status = TRUE) {
  res <- processx::run(
    "git",
    args = args,
    wd = root,
    error_on_status = FALSE
  )
  if (error_on_status && !identical(res$status, 0L)) {
    detail <- trimws(paste(res$stderr, res$stdout))
    stop("Git command failed: ", detail, call. = FALSE)
  }
  res
}

.reconcile_git_lines <- function(root, args, error_on_status = TRUE) {
  res <- .reconcile_git(root, args, error_on_status = error_on_status)
  if (!nzchar(res$stdout)) {
    return(character())
  }
  lines <- strsplit(res$stdout, "\r?\n", perl = TRUE)[[1L]]
  lines[nzchar(lines)]
}

.reconcile_git_show_stage <- function(root, stage, path) {
  ref <- paste0(":", stage, ":", path)
  res <- .reconcile_git(root, c("show", ref), error_on_status = FALSE)
  if (!identical(res$status, 0L)) {
    return(NULL)
  }
  res$stdout
}

.reconcile_git_show_ref <- function(root, ref, path) {
  res <- .reconcile_git(
    root,
    c("show", paste0(ref, ":", path)),
    error_on_status = FALSE
  )
  if (!identical(res$status, 0L)) {
    return(NULL)
  }
  res$stdout
}

.reconcile_check_git <- function(root) {
  if (!nzchar(Sys.which("git"))) {
    stop(
      "projr_reconcile() requires command-line git on PATH.",
      call. = FALSE
    )
  }
  res <- .reconcile_git(
    root,
    c("rev-parse", "--is-inside-work-tree"),
    error_on_status = FALSE
  )
  if (!identical(res$status, 0L) || trimws(res$stdout) != "true") {
    stop("Project is not inside a Git repository.", call. = FALSE)
  }
  invisible(TRUE)
}

.reconcile_in_merge <- function(root) {
  res <- .reconcile_git(
    root,
    c("rev-parse", "-q", "--verify", "MERGE_HEAD"),
    error_on_status = FALSE
  )
  identical(res$status, 0L)
}

# Preflight and side selection must recognise exactly the paths we can merge.
.reconcile_build_pattern <- "^\\.projr/builds/v[0-9]+([.-][0-9]+)*\\.json$"
.reconcile_index_pattern <- "^\\.projr/manifests/[^/]+/versions\\.csv$"
.reconcile_files_pattern <- "^\\.projr/manifests/[^/]+/files-[a-f0-9]{64}\\.csv$"

.reconcile_is_bookkeeping <- function(paths) {
  paths %in%
    c(
      "VERSION",
      "DESCRIPTION",
      "CHANGELOG.md",
      ".gitignore",
      ".Rbuildignore",
      ".projr/manifests/FORMAT",
      ".projr/manifests/.gitattributes"
    ) |
    grepl(.reconcile_build_pattern, paths) |
    grepl(.reconcile_index_pattern, paths) |
    grepl(.reconcile_files_pattern, paths)
}

.reconcile_git_unmerged <- function(root) {
  .reconcile_git_lines(root, c("diff", "--name-only", "--diff-filter=U"))
}

.reconcile_check_clean_tree <- function(root) {
  status <- .reconcile_git_lines(root, c("status", "--porcelain"))
  if (length(status)) {
    stop(
      "Working tree is not clean. Commit or stash changes before running projr_reconcile().",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

.reconcile_check_merge_state <- function(root, unmerged) {
  non_projr <- unmerged[!.reconcile_is_bookkeeping(unmerged)]
  if (length(non_projr)) {
    stop(
      "Cannot reconcile while non-projr files have merge conflicts: ",
      paste(non_projr, collapse = ", "),
      call. = FALSE
    )
  }

  # Refuse if there are untracked files or unstaged edits to non-conflicted files.
  untracked <- .reconcile_git_lines(
    root,
    c("ls-files", "--others", "--exclude-standard")
  )
  if (length(untracked)) {
    stop(
      "Working tree has untracked files: ",
      paste(untracked, collapse = ", "),
      ". Clean or stash them before running projr_reconcile().",
      call. = FALSE
    )
  }

  unstaged <- setdiff(
    .reconcile_git_lines(root, c("diff", "--name-only")),
    unmerged
  )
  if (length(unstaged)) {
    stop(
      "Working tree has unstaged modifications outside merge conflicts: ",
      paste(unstaged, collapse = ", "),
      ".",
      call. = FALSE
    )
  }

  if ("DESCRIPTION" %in% unmerged) {
    .reconcile_check_desc_conflict(root)
  }

  for (ignore_file in intersect(c(".gitignore", ".Rbuildignore"), unmerged)) {
    .reconcile_check_ignore_conflict(root, ignore_file)
  }

  invisible(TRUE)
}

.reconcile_strip_projr_ignore_section <- function(text) {
  lines <- strsplit(text, "\r?\n", perl = TRUE)[[1L]]
  start <- grep("^# Start of projr section(:.*)?[[:blank:]]*$", lines)
  end <- grep("^# End of projr section[[:blank:]]*$", lines)
  if (length(start) != 1L || length(end) != 1L || end < start) {
    return(NULL)
  }
  lines[-seq.int(start, end)]
}

.reconcile_check_ignore_conflict <- function(root, path) {
  ours <- .reconcile_git_show_stage(root, 2L, path)
  theirs <- .reconcile_git_show_stage(root, 3L, path)
  if (is.null(ours) || is.null(theirs)) {
    stop(
      path,
      " has a structural conflict (added/deleted on one side); resolve it manually first.",
      call. = FALSE
    )
  }
  ours_outside <- .reconcile_strip_projr_ignore_section(ours)
  theirs_outside <- .reconcile_strip_projr_ignore_section(theirs)
  if (
    is.null(ours_outside) ||
      is.null(theirs_outside) ||
      !identical(ours_outside, theirs_outside)
  ) {
    stop(
      path,
      " has merge conflicts outside its projr-managed section; resolve them manually first.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

.reconcile_strip_desc_version <- function(text) {
  lines <- strsplit(text, "\r?\n", perl = TRUE)[[1L]]
  lines[!grepl("^Version\\s*:", lines)]
}

.reconcile_extract_desc_version <- function(text) {
  lines <- strsplit(text, "\r?\n", perl = TRUE)[[1L]]
  idx <- grep("^Version\\s*:", lines)
  if (!length(idx)) {
    return(NULL)
  }
  trimws(sub("^Version\\s*:", "", lines[idx[1L]]))
}

.reconcile_set_desc_version_text <- function(text, version) {
  lines <- strsplit(text, "\r?\n", perl = TRUE)[[1L]]
  idx <- grep("^Version\\s*:", lines)
  ver_clean <- .version_v_rm(version)
  if (!length(idx)) {
    lines <- c(lines, paste0("Version: ", ver_clean))
  } else {
    lines[idx[1L]] <- paste0("Version: ", ver_clean)
  }
  lines
}

.reconcile_check_desc_conflict <- function(root) {
  ours <- .reconcile_git_show_stage(root, 2L, "DESCRIPTION")
  theirs <- .reconcile_git_show_stage(root, 3L, "DESCRIPTION")
  if (is.null(ours) || is.null(theirs)) {
    stop(
      "DESCRIPTION has a structural conflict (added/deleted on one side); resolve it manually first.",
      call. = FALSE
    )
  }
  if (
    !identical(
      .reconcile_strip_desc_version(ours),
      .reconcile_strip_desc_version(theirs)
    )
  ) {
    stop(
      "DESCRIPTION has merge conflicts outside its Version field; resolve them manually first.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

.reconcile_pick_higher_version <- function(v1, v2) {
  if (is.null(v1) || !nzchar(trimws(v1))) {
    return(trimws(v2))
  }
  if (is.null(v2) || !nzchar(trimws(v2))) {
    return(trimws(v1))
  }
  n1 <- numeric_version(.version_v_rm(trimws(v1)))
  n2 <- numeric_version(.version_v_rm(trimws(v2)))
  if (n2 > n1) trimws(v2) else trimws(v1)
}

.reconcile_read_index_text <- function(text, label_path) {
  if (is.null(text) || !nzchar(trimws(text))) {
    return(.manifest_store_empty_index())
  }
  tmp <- tempfile("reconcile-index-", fileext = ".csv")
  on.exit(unlink(tmp), add = TRUE)
  writeBin(charToRaw(text), tmp)
  .manifest_store_read_csv(tmp, names(.manifest_store_empty_index()))
}

.reconcile_merge_versions_csv_plan <- function(root, path) {
  ours_txt <- .reconcile_git_show_stage(root, 2L, path)
  theirs_txt <- .reconcile_git_show_stage(root, 3L, path)
  ours <- .reconcile_read_index_text(ours_txt, path)
  theirs <- .reconcile_read_index_text(theirs_txt, path)

  shared <- intersect(ours$version, theirs$version)
  if (length(shared)) {
    ours_snap <- ours$snapshot[match(shared, ours$version)]
    theirs_snap <- theirs$snapshot[match(shared, theirs$version)]
    colliding <- shared[ours_snap != theirs_snap]
    if (length(colliding)) {
      stop(
        "Cannot merge ",
        path,
        ": conflicting snapshots for version(s) ",
        paste(colliding, collapse = ", "),
        ". Two different production builds claim the same version. ",
        "Use strategy = 'ours' or 'theirs' to keep one branch's bookkeeping ",
        "and run a fresh build.",
        call. = FALSE
      )
    }
  }

  combined <- rbind(
    ours,
    theirs[!theirs$version %in% ours$version, , drop = FALSE]
  )
  .manifest_store_checked_versions(combined, path)
}

.reconcile_strategy_merge <- function(root, unmerged) {
  # Phase 1: validate every conflict before touching any file.
  build_conflicts <- grep(.reconcile_build_pattern, unmerged, value = TRUE)
  colliding_builds <- character()
  for (path in build_conflicts) {
    ours_txt <- .reconcile_git_show_stage(root, 2L, path)
    theirs_txt <- .reconcile_git_show_stage(root, 3L, path)
    if (!identical(ours_txt, theirs_txt)) {
      colliding_builds <- c(
        colliding_builds,
        sub("[.]json$", "", basename(path))
      )
    }
  }
  if (length(colliding_builds)) {
    stop(
      "Cannot merge colliding build records for version(s): ",
      paste(colliding_builds, collapse = ", "),
      ". Two different production builds claim the same version. ",
      "Use strategy = 'ours' or 'theirs' to keep one branch's bookkeeping ",
      "and run a fresh build.",
      call. = FALSE
    )
  }

  manifest_index_conflicts <- grep(
    .reconcile_index_pattern,
    unmerged,
    value = TRUE
  )
  merged_indexes <- stats::setNames(
    lapply(
      manifest_index_conflicts,
      function(path) .reconcile_merge_versions_csv_plan(root, path)
    ),
    manifest_index_conflicts
  )

  # Check any unmerged content-addressed files-*.csv (must be identical).
  file_list_conflicts <- grep(.reconcile_files_pattern, unmerged, value = TRUE)
  for (path in file_list_conflicts) {
    ours_txt <- .reconcile_git_show_stage(root, 2L, path)
    theirs_txt <- .reconcile_git_show_stage(root, 3L, path)
    if (!identical(ours_txt, theirs_txt)) {
      stop(
        "Conflicting content-addressed manifest file: ",
        path,
        call. = FALSE
      )
    }
  }

  # Plan VERSION / DESCRIPTION resolution.
  version_target <- NULL
  if ("VERSION" %in% unmerged) {
    v_ours <- .reconcile_git_show_stage(root, 2L, "VERSION")
    v_theirs <- .reconcile_git_show_stage(root, 3L, "VERSION")
    version_target <- .reconcile_pick_higher_version(v_ours, v_theirs)
  }
  if ("DESCRIPTION" %in% unmerged) {
    d_ours <- .reconcile_git_show_stage(root, 2L, "DESCRIPTION")
    d_theirs <- .reconcile_git_show_stage(root, 3L, "DESCRIPTION")
    v_desc <- .reconcile_pick_higher_version(
      .reconcile_extract_desc_version(d_ours),
      .reconcile_extract_desc_version(d_theirs)
    )
    version_target <- .reconcile_pick_higher_version(version_target, v_desc)
  }

  # Phase 2: apply all validated resolutions.
  changed <- character()

  if ("VERSION" %in% unmerged) {
    writeLines(
      .version_v_add(version_target),
      file.path(root, "VERSION")
    )
    .reconcile_git(root, c("add", "--", "VERSION"))
    changed <- c(changed, "VERSION")
  }

  if ("DESCRIPTION" %in% unmerged) {
    d_ours <- .reconcile_git_show_stage(root, 2L, "DESCRIPTION")
    lines <- .reconcile_set_desc_version_text(d_ours, version_target)
    writeLines(lines, file.path(root, "DESCRIPTION"))
    .reconcile_git(root, c("add", "--", "DESCRIPTION"))
    changed <- c(changed, "DESCRIPTION")
  }

  for (path in build_conflicts) {
    ours_txt <- .reconcile_git_show_stage(root, 2L, path)
    writeBin(charToRaw(ours_txt), file.path(root, path))
    .reconcile_git(root, c("add", "--", path))
    changed <- c(changed, path)
  }

  for (path in file_list_conflicts) {
    ours_txt <- .reconcile_git_show_stage(root, 2L, path)
    writeBin(charToRaw(ours_txt), file.path(root, path))
    .reconcile_git(root, c("add", "--", path))
    changed <- c(changed, path)
  }

  if (".projr/manifests/FORMAT" %in% unmerged) {
    writeLines("1", file.path(root, ".projr/manifests/FORMAT"))
    .reconcile_git(root, c("add", "--", ".projr/manifests/FORMAT"))
    changed <- c(changed, ".projr/manifests/FORMAT")
  }

  if (".projr/manifests/.gitattributes" %in% unmerged) {
    a_ours <- .reconcile_git_show_stage(
      root,
      2L,
      ".projr/manifests/.gitattributes"
    )
    a_theirs <- .reconcile_git_show_stage(
      root,
      3L,
      ".projr/manifests/.gitattributes"
    )
    lines <- unique(c(
      if (!is.null(a_ours)) strsplit(a_ours, "\r?\n", perl = TRUE)[[1L]],
      if (!is.null(a_theirs)) strsplit(a_theirs, "\r?\n", perl = TRUE)[[1L]],
      "files-*.csv -text",
      "versions.csv -text"
    ))
    lines <- lines[nzchar(lines)]
    writeLines(lines, file.path(root, ".projr/manifests/.gitattributes"))
    .reconcile_git(root, c("add", "--", ".projr/manifests/.gitattributes"))
    changed <- c(changed, ".projr/manifests/.gitattributes")
  }

  for (path in names(merged_indexes)) {
    full_path <- file.path(root, path)
    tmp <- tempfile(".reconcile-versions-", tmpdir = dirname(full_path))
    on.exit(unlink(tmp), add = TRUE)
    .manifest_store_write_csv(merged_indexes[[path]], tmp)
    fs::file_move(tmp, full_path)
    .manifest_store_read_index(full_path)
    .reconcile_git(root, c("add", "--", path))
    changed <- c(changed, path)
  }

  ignore_conflicts <- intersect(c(".gitignore", ".Rbuildignore"), unmerged)
  if (length(ignore_conflicts)) {
    for (path in ignore_conflicts) {
      ours_txt <- .reconcile_git_show_stage(root, 2L, path)
      writeBin(charToRaw(ours_txt), file.path(root, path))
    }
    projr_ignore_auto()
    for (path in ignore_conflicts) {
      .reconcile_git(root, c("add", "--", path))
      changed <- c(changed, path)
    }
  }

  if ("CHANGELOG.md" %in% unmerged || length(.buildlog_versions()) > 0L) {
    before <- if (file.exists(file.path(root, "CHANGELOG.md"))) {
      readLines(file.path(root, "CHANGELOG.md"), warn = FALSE)
    }
    projr_changelog(regenerate = TRUE)
    after <- if (file.exists(file.path(root, "CHANGELOG.md"))) {
      readLines(file.path(root, "CHANGELOG.md"), warn = FALSE)
    }
    if ("CHANGELOG.md" %in% unmerged || !identical(before, after)) {
      .reconcile_git(root, c("add", "--", "CHANGELOG.md"))
      changed <- c(changed, "CHANGELOG.md")
    }
  }

  unique(changed)
}

.reconcile_bookkeeping_in_ref <- function(root, ref) {
  paths <- .reconcile_git_lines(
    root,
    c(
      "ls-tree",
      "-r",
      "--name-only",
      ref,
      "--",
      "VERSION",
      "CHANGELOG.md",
      ".projr/builds",
      ".projr/manifests"
    ),
    error_on_status = FALSE
  )
  paths[.reconcile_is_bookkeeping(paths)]
}

.reconcile_strategy_side <- function(root, strategy, unmerged) {
  keep_ref <- if (identical(strategy, "ours")) "HEAD" else "MERGE_HEAD"
  drop_ref <- if (identical(strategy, "ours")) "MERGE_HEAD" else "HEAD"

  keep_paths <- .reconcile_bookkeeping_in_ref(root, keep_ref)
  drop_paths <- .reconcile_bookkeeping_in_ref(root, drop_ref)
  to_remove <- setdiff(drop_paths, keep_paths)

  scope <- c("VERSION", "CHANGELOG.md", ".projr/builds", ".projr/manifests")
  diff_cached <- .reconcile_git_lines(
    root,
    c("diff", "--cached", "--name-only", keep_ref, "--", scope),
    error_on_status = FALSE
  )
  diff_wt <- .reconcile_git_lines(
    root,
    c("diff", "--name-only", keep_ref, "--", scope),
    error_on_status = FALSE
  )
  needs_restore <- intersect(
    keep_paths,
    unique(c(unmerged, diff_cached, diff_wt))
  )

  changed <- character()

  for (path in needs_restore) {
    .reconcile_git(root, c("checkout", keep_ref, "--", path))
    .reconcile_git(root, c("add", "--", path))
    changed <- c(changed, path)
  }

  for (path in to_remove) {
    full_path <- file.path(root, path)
    if (file.exists(full_path) || path %in% unmerged) {
      .reconcile_git(
        root,
        c("rm", "-f", "--ignore-unmatch", "--", path)
      )
      changed <- c(changed, path)
    }
  }

  # Handle DESCRIPTION: keep only the chosen side's Version field so non-version
  # edits merged from the other branch are preserved.
  keep_desc <- .reconcile_git_show_ref(root, keep_ref, "DESCRIPTION")
  keep_ver <- if (!is.null(keep_desc)) {
    .reconcile_extract_desc_version(keep_desc)
  }
  if ("DESCRIPTION" %in% unmerged) {
    base_desc <- .reconcile_git_show_stage(root, 2L, "DESCRIPTION")
    lines <- .reconcile_set_desc_version_text(base_desc, keep_ver)
    writeLines(lines, file.path(root, "DESCRIPTION"))
    .reconcile_git(root, c("add", "--", "DESCRIPTION"))
    changed <- c(changed, "DESCRIPTION")
  } else if (
    !is.null(keep_ver) && file.exists(file.path(root, "DESCRIPTION"))
  ) {
    cur_txt <- paste(
      readLines(file.path(root, "DESCRIPTION"), warn = FALSE),
      collapse = "\n"
    )
    cur_ver <- .reconcile_extract_desc_version(cur_txt)
    if (!identical(cur_ver, keep_ver)) {
      lines <- .reconcile_set_desc_version_text(cur_txt, keep_ver)
      writeLines(lines, file.path(root, "DESCRIPTION"))
      .reconcile_git(root, c("add", "--", "DESCRIPTION"))
      changed <- c(changed, "DESCRIPTION")
    }
  }

  for (path in intersect(c(".gitignore", ".Rbuildignore"), unmerged)) {
    .reconcile_git(root, c("checkout", keep_ref, "--", path))
    .reconcile_git(root, c("add", "--", path))
    changed <- c(changed, path)
  }

  unique(changed)
}

.reconcile_clean_merge_noop <- function(root) {
  changed <- character()
  if (length(.buildlog_versions()) > 0L) {
    before <- if (file.exists(file.path(root, "CHANGELOG.md"))) {
      readLines(file.path(root, "CHANGELOG.md"), warn = FALSE)
    }
    projr_changelog(regenerate = TRUE)
    after <- if (file.exists(file.path(root, "CHANGELOG.md"))) {
      readLines(file.path(root, "CHANGELOG.md"), warn = FALSE)
    }
    if (!identical(before, after)) {
      changed <- c(changed, "CHANGELOG.md")
    }
  }
  changed
}

.reconcile_report <- function(changed) {
  if (!length(changed)) {
    .cli_info("No projr bookkeeping files needed reconciliation.")
    return(invisible(FALSE))
  }
  n <- length(changed)
  noun <- if (n == 1L) "file" else "files"
  files <- paste(changed, collapse = ", ")
  .cli_success("Reconciled {n} projr bookkeeping {noun}: {files}")
  invisible(TRUE)
}

.reconcile_commit <- function(root, msg) {
  args <- if (is.null(msg)) {
    c("commit", "--no-edit")
  } else {
    c("commit", "-m", msg)
  }
  .reconcile_git(root, args)
  .cli_success("Committed reconciled merge.")
  invisible(TRUE)
}
