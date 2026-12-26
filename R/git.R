.git_init <- function() {
  if (.git_repo_check_exists()) {
    .cli_debug("Git repository already exists, skipping initialization")
    return(invisible(FALSE))
  }
  .cli_debug("Initializing Git repository")
  switch(
    .git_system_get(),
    "git" = .git_init_git(),
    "gert" = .git_init_gert(),
    stop(paste0(.git_system_get(), " not recognised"))
  )

  invisible(TRUE)
}

.git_repo_check_exists <- function() {
  # permit worktrees (files) or genuine Git repos (dirs)
  file.exists(.path_get(".git"))
}

.git_repo_is_worktree <- function() {
  if (!.git_repo_check_exists()) {
    return(invisible(FALSE))
  }
  git_dir_path <- .path_get(".git")
  if (file.info(git_dir_path)[["isdir"]]) {
    return(FALSE)
  }
  invisible(TRUE)
}

.git_directory <- function(root) {
  git_dir <- file.path(root, ".git")
  if (!dir.exists(git_dir)) {
    pointer <- readLines(git_dir, n = 1L, warn = FALSE)
    git_dir <- fs::path_abs(sub("^gitdir: ", "", pointer), start = root)
  }
  git_dir
}

.git_repo_rm <- function() {
  if (.git_repo_check_exists()) {
    unlink(.path_get(".git"), recursive = TRUE)
  }
}

.git_commit_file <- function(file, msg = NULL) {
  if (length(file) == 0L) {
    return(invisible(FALSE))
  }
  msg <- .git_msg_get(msg)
  switch(
    .git_system_get(),
    # suppress warnings from adding deleted files
    "git" = suppressWarnings(.git_commit_file_git(file, msg)),
    "gert" = suppressWarnings(.git_commit_file_gert(file, msg)),
    stop(paste0(.git_system_get(), " not recognised"))
  )
}

# Run git with each argument quoted, so filenames, branch names, URLs and
# messages reach git literally rather than through the shell.
.git_run_write <- function(args, ..., literal_paths = FALSE, stdin = "") {
  command <- c(if (literal_paths) "--literal-pathspecs", args)
  if (isTRUE(.build_user_state$current$executing) && missing(stdin)) {
    stdin <- if (.is_windows()) "NUL" else "/dev/null"
  }
  result <- suppressWarnings(system2(
    "git",
    args = shQuote(command),
    stdin = stdin,
    ...
  ))
  status <- if (is.character(result)) attr(result, "status") %||% 0L else result
  if (status != 0L) {
    detail <- if (is.character(result) && length(result)) {
      # Captured Git diagnostics may include a credentialed remote URL.
      result <- .pub_strip_credentials(result)
      paste0("\n", paste(result, collapse = "\n"))
    }
    stop(
      "git ",
      args[1L],
      " failed with exit status ",
      status,
      ".",
      detail,
      call. = FALSE
    )
  }
  invisible(result)
}

.git_quiet_flag <- function() {
  if (!.cli_should_show("std")) "--quiet"
}

.git_commit_file_git <- function(file, msg, ...) {
  .git_add_file_git(file)
  .git_commit_staged_git(msg, file, ...)
}

.git_commit_staged_git <- function(msg, paths = character(), ...) {
  status <- system2(
    "git",
    shQuote(c(
      "--literal-pathspecs",
      "diff",
      "--cached",
      "--quiet",
      "--",
      paths
    ))
  )
  if (status == 0L) {
    return(invisible(FALSE))
  }
  if (status != 1L) {
    stop("git diff failed with exit status ", status, ".", call. = FALSE)
  }
  .git_run_write(
    c("commit", "--quiet", "-m", .git_msg_get(msg), "--", paths),
    ...,
    literal_paths = TRUE
  )
}

.git_add_file_git <- function(file, ...) {
  .git_run_write(c("add", "--", file), stdout = TRUE, ..., literal_paths = TRUE)
}

.git_index_entries <- function(paths = character()) {
  .git_run_write(
    c("ls-files", "--stage", "--", paths),
    stdout = TRUE,
    literal_paths = TRUE
  )
}

# ls-files --stage cannot distinguish git add -N from an empty staged file.
.git_index_intent <- function() {
  files <- function(flag) {
    .git_run_write(
      c("diff", "--cached", "--name-status", "--no-renames", flag),
      stdout = TRUE
    )
  }
  visible <- files("--ita-visible-in-index")
  invisible <- files("--ita-invisible-in-index")
  # An old tracked path can change from a modification to a deletion.
  changed <- union(setdiff(visible, invisible), setdiff(invisible, visible))
  unique(sub("^[^\t]*\t", "", changed))
}

.git_index_check_intent <- function() {
  pending <- .git_index_intent()
  if (length(pending)) {
    stop(
      "Stage or unstage files marked with intent to add before building: ",
      paste(pending, collapse = ", ")
    )
  }
}

.git_index_read <- function(path) {
  if (is.null(path)) {
    return(.git_index_entries())
  }
  .path_check_no_links(dirname(path), basename(path))
  .path_check_write_type(path)
  if (file.exists(path)) .pub_file_bytes(path)
}

# gert has no per-entry index writer. Without the CLI, replace its index only
# under Git's lock and only if it still contains exactly what we staged.
.git_index_restore_gert <- function(path, before, staged) {
  lock <- paste0(path, ".lock")
  .path_check_no_links(dirname(path), c("index", "index.lock"))
  if (!claim_file_create(lock, "")) {
    stop("Git index is locked: ", lock)
  }
  on.exit(unlink(lock, expand = FALSE))
  current <- .git_index_read(path)
  if (identical(current, before)) {
    return(invisible(NULL))
  }
  if (is.null(staged) || !identical(current, staged)) {
    stop(
      "Cannot confirm the current index belongs to this attempt. Inspect Git staging before committing."
    )
  }
  if (is.null(before)) {
    unlink(path, expand = FALSE)
  } else {
    writeBin(before, lock)
    if (!identical(.pub_file_bytes(lock), before)) {
      stop("Could not write the saved Git index")
    }
    fs::file_move(lock, path)
    on.exit(NULL)
  }
  if (!identical(.git_index_read(path), before)) {
    stop("Git staging differs from the saved index")
  }
}

.git_index_paths <- function(records) sub("^[^\t]*\t", "", records)

.git_index_changes <- function(a, b) {
  unique(.git_index_paths(union(setdiff(a, b), setdiff(b, a))))
}

.git_index_plan <- function(snapshot) {
  before <- snapshot$before
  current <- .git_index_entries()
  staged <- snapshot$staged %||% current
  # Preserve edits made after staging, for example by a rejecting Git hook.
  changed <- intersect(
    .git_index_changes(before, staged),
    .git_index_changes(before, current)
  )
  changed <- setdiff(changed, snapshot$done)
  later <- union(
    .git_index_changes(staged, current),
    c(.git_index_intent(), snapshot$done)
  )
  edited <- intersect(changed, later)
  # update-index silently replaces a staged file with a directory or vice versa.
  # Strip Git's outer quotes for the prefix comparison only.
  unquote <- function(paths) sub('^"(.*)"$', "\\1", paths)
  keep <- unquote(intersect(later, .git_index_paths(current)))
  if (length(keep)) {
    original <- intersect(changed, .git_index_paths(before))
    collision <- vapply(
      unquote(original),
      function(path) {
        any(
          startsWith(keep, paste0(path, "/")) |
            startsWith(path, paste0(keep, "/"))
        )
      },
      logical(1L)
    )
    edited <- union(edited, original[collision])
  }
  list(
    paths = setdiff(changed, edited),
    edited = edited,
    restored = setdiff(.git_index_changes(before, staged), changed),
    current = current
  )
}

.git_index_restore <- function(snapshot) {
  before <- snapshot$before
  if (!is.null(snapshot$path)) {
    return(.git_index_restore_gert(snapshot$path, before, snapshot$staged))
  }
  plan <- .git_index_plan(snapshot)
  current <- plan$current
  paths <- plan$paths
  edited <- plan$edited
  if (length(paths)) {
    hash <- strsplit(c(before, current)[[1L]], " ", fixed = TRUE)[[1L]][[2L]]
    reset <- paste0("0 ", strrep("0", nchar(hash)), "\t", paths)
    restore <- before[.git_index_paths(before) %in% paths]
    input <- tempfile()
    on.exit(unlink(input))
    # --index-info requires LF even on Windows.
    con <- file(input, open = "wb")
    writeLines(c(reset, restore), con, sep = "\n")
    close(con)
    .git_run_write(
      c("update-index", "--index-info"),
      stdin = input,
      stderr = TRUE,
      stdout = TRUE
    )
    expected <- c(current[!.git_index_paths(current) %in% paths], restore)
    edited <- union(edited, .git_index_changes(expected, .git_index_entries()))
  }
  if (length(edited)) {
    stop(
      "Inspect changed staging before committing: ",
      paste(edited, collapse = ", ")
    )
  }
}

.git_add_file_gert <- function(files) {
  patterns <- .git_literal_paths_gert(files)
  if (any(patterns != files)) {
    if (!"pathspec" %in% names(formals(gert::git_status))) {
      stop(
        "Update gert to 1.9.3 or later to stage literal paths, or use the Git CLI.",
        call. = FALSE
      )
    }
    matches <- gert::git_status(staged = FALSE, pathspec = patterns)$file
    if (length(setdiff(matches, files))) {
      stop("Git would stage files outside the selected paths.", call. = FALSE)
    }
  }
  gert::git_add(patterns)
}

.git_literal_paths_gert <- function(files) {
  patterns <- stringi::stri_replace_all_fixed(
    files,
    c("\\", "[", "*", "?"),
    c("\\\\", "[[]", "[*]", "[?]"),
    vectorize_all = FALSE
  )
  # Leading # and ! introduce comments and negated patterns in libgit2.
  special <- startsWith(patterns, "#") | startsWith(patterns, "!")
  patterns[special] <- paste0("\\", patterns[special])
  # libgit2 trims trailing whitespace before matching a pathspec.
  if (any(grepl("[\n\f\v]", patterns))) {
    stop("Use the Git CLI to stage paths with line breaks.", call. = FALSE)
  }
  sub("([ \t\r])\\z", "[\\1]", patterns, perl = TRUE)
}

.git_commit_file_gert <- function(file, msg, ...) {
  # Resolve both sides: on Windows the working directory and gert's repository
  # path can spell the same folder differently (short names, #1199).
  file <- fs::path_abs(file)
  parents <- vapply(
    dirname(file),
    .path_resolve_links,
    character(1L),
    allow_broken = TRUE,
    USE.NAMES = FALSE
  )
  root <- as.character(fs::path_real(gert::git_info()$path))
  selected <- as.character(fs::path_rel(
    file.path(parents, basename(file)),
    root
  ))
  if (length(setdiff(gert::git_status(staged = TRUE)$file, selected))) {
    stop(
      "Unrelated files are staged. Commit or unstage them before committing selected files.",
      call. = FALSE
    )
  }
  .git_add_file_gert(selected)
  gert::git_commit(msg, ...)
}

.git_tracked_paths <- function(paths, cli = .git_system_get() == "git") {
  if (!length(paths)) {
    return(character())
  }
  if (cli) {
    roots <- unique(sub("/manifests/.*", "/manifests", paths))
    result <- processx::run(
      "git",
      c("ls-files", "--", roots),
      wd = .path_get()
    )
    out <- strsplit(result$stdout, "\n", fixed = TRUE)[[1L]]
    out <- sub("\r$", "", out)
    out[nzchar(out)]
  } else {
    gert::git_ls(repo = .path_get())$path
  }
}

.git_write_stdin_lines <- function(lines, path) {
  con <- file(path, open = "wb")
  on.exit(close(con), add = TRUE)
  writeLines(lines, con, sep = "\n")
}

.git_check_ignored <- function(paths, cli = .git_system_get() == "git") {
  empty <- data.frame(
    path = character(),
    rule = character(),
    stringsAsFactors = FALSE
  )
  if (!length(paths)) {
    return(empty)
  }
  if (!cli) {
    if (!"git_ignore_path_is_ignored" %in% getNamespaceExports("gert")) {
      stop("Update gert to 1.9.3 or later, or use the Git CLI.", call. = FALSE)
    }
    ignored <- paths[gert::git_ignore_path_is_ignored(
      paths,
      repo = .path_get()
    )]
    return(data.frame(
      path = ignored,
      rule = rep(NA_character_, length(ignored)),
      stringsAsFactors = FALSE
    ))
  }
  input <- tempfile()
  on.exit(unlink(input), add = TRUE)
  .git_write_stdin_lines(paths, input)
  # Query plain check-ignore first: -v also outputs matching negation (!...) rules.
  check <- processx::run(
    "git",
    c("check-ignore", "--stdin"),
    wd = .path_get(),
    stdin = input,
    error_on_status = FALSE
  )
  if (check$status > 1L) {
    stop(check$stderr, call. = FALSE)
  }
  ignored <- strsplit(check$stdout, "\n", fixed = TRUE)[[1L]]
  ignored <- sub("\r$", "", ignored)
  ignored <- ignored[nzchar(ignored)]
  if (!length(ignored)) {
    return(empty)
  }
  .git_write_stdin_lines(ignored, input)
  verbose <- processx::run(
    "git",
    c("check-ignore", "-v", "--stdin"),
    wd = .path_get(),
    stdin = input,
    error_on_status = FALSE
  )
  rules <- rep(NA_character_, length(ignored))
  if (verbose$status == 0L) {
    lines <- strsplit(verbose$stdout, "\n", fixed = TRUE)[[1L]]
    lines <- sub("\r$", "", lines)
    lines <- lines[nzchar(lines)]
    parts <- strsplit(lines, "\t", fixed = TRUE)
    valid <- lengths(parts) >= 2L
    if (any(valid)) {
      verbose_rules <- vapply(parts[valid], `[[`, character(1L), 1L)
      verbose_paths <- vapply(
        parts[valid],
        function(p) paste(p[-1L], collapse = "\t"),
        character(1L)
      )
      idx <- match(ignored, verbose_paths)
      matched <- !is.na(idx)
      rules[matched] <- verbose_rules[idx[matched]]
    }
  }
  data.frame(path = ignored, rule = rules, stringsAsFactors = FALSE)
}

.git_format_ignored <- function(ignored) {
  entries <- ifelse(
    !is.na(ignored$rule) & nzchar(ignored$rule),
    paste0(ignored$path, " (matched by ", ignored$rule, ")"),
    ignored$path
  )
  paste(entries, collapse = "; ")
}

.build_git_snapshot_placeholder <- paste0("files-", strrep("0", 64L), ".csv")

.build_git_build_record_paths_expected <- function(version) {
  version <- .version_v_add(version)
  store <- ".projr/manifests"
  index <- .manifest_store_index(.path_get(store))
  legacy_labels <- if (
    !.manifest_store_ready(.path_get(store)) &&
      file.exists(.path_get("manifest.csv"))
  ) {
    tryCatch(
      unique(.manifest_read(.path_get("manifest.csv"))$label),
      error = function(e) character()
    )
  }
  labels <- unique(c(
    index$label,
    legacy_labels,
    .build_manifest_pre_get_label(),
    .build_manifest_post_get_label()
  ))
  labels <- labels[nzchar(labels)]
  dirs <- if (length(labels)) {
    file.path(store, vapply(labels, .path_encode_component, character(1L)))
  }
  existing_dirs <- if (nrow(index)) {
    file.path(
      store,
      vapply(index$label, .path_encode_component, character(1L))
    )
  }
  has_desc <- !is.null(.version_read_desc())
  first_json_build <- !length(.buildlog_versions())
  legacy_expected <- c(
    .project_legacy_history[file.exists(.path_get(.project_legacy_history))],
    if (
      first_json_build && any(file.exists(.path_get(.project_old_buildlogs)))
    ) {
      ".projr/legacy/BUILDLOG.md"
    },
    if (first_json_build && file.exists(.path_get("CHANGELOG.md"))) {
      ".projr/legacy/CHANGELOG.md"
    }
  )
  unique(c(
    if (file.exists(.path_get("VERSION")) || !has_desc) "VERSION",
    if (has_desc) "DESCRIPTION",
    as.character(fs::path_rel(.buildlog_record_path(version), .path_get())),
    "CHANGELOG.md",
    .build_user_state$current$python_environment$declaration,
    .build_user_state$current$python_environment$lockfile,
    legacy_expected,
    file.path(store, c("FORMAT", ".gitattributes")),
    if (length(dirs)) file.path(dirs, "versions.csv"),
    if (length(dirs)) file.path(dirs, .build_git_snapshot_placeholder),
    if (length(existing_dirs)) {
      file.path(existing_dirs, paste0("files-", index$snapshot, ".csv"))
    }
  ))
}

.build_git_check_build_record_ignored <- function(output_run, version) {
  if (
    !output_run ||
      !.yml_git_get_commit(NULL) ||
      !.git_repo_check_exists()
  ) {
    return(invisible(FALSE))
  }
  cli <- .git_system_get() == "git"
  required <- .build_git_build_record_paths_expected(version)
  missing <- setdiff(required, .git_tracked_paths(required, cli = cli))
  ignored <- .git_check_ignored(missing, cli = cli)
  if (nrow(ignored)) {
    ignored$path <- sub(
      paste0("/", .build_git_snapshot_placeholder, "$"),
      "/files-<snapshot>.csv",
      ignored$path
    )
    stop(
      "Git ignore rules block required production build record path(s): ",
      .git_format_ignored(ignored),
      ". Update your ignore rules before building.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

# A build commit must carry its own version, record and directory history,
# even when the project keeps unrelated new files out of automatic commits.
.git_stage_build_record <- function(version) {
  version <- .version_v_add(version)
  if (!identical(.version_get_v(required = FALSE), version)) {
    stop(
      "The checkout version must be ",
      version,
      " before its build can be committed.",
      call. = FALSE
    )
  }
  store <- ".projr/manifests"
  index <- .manifest_store_index(store)
  dirs <- file.path(store, vapply(index$label, .path_encode_component, ""))
  required <- unique(c(
    if (file.exists("VERSION")) "VERSION",
    if (!is.null(.version_read_desc())) "DESCRIPTION",
    fs::path_rel(.buildlog_record_path(version), .path_get()),
    "CHANGELOG.md",
    .build_user_state$current$python_environment$declaration,
    .build_user_state$current$python_environment$lockfile,
    .packages_snapshot_success(.packages_results()$snapshot)$lockfile,
    .project_legacy_history[file.exists(.project_legacy_history)],
    file.path(store, c("FORMAT", ".gitattributes")),
    file.path(dirs, "versions.csv"),
    file.path(dirs, paste0("files-", index$snapshot, ".csv"))
  ))
  absent <- required[!file.exists(required)]
  if (length(absent)) {
    stop(
      "Cannot commit a build with missing release metadata: ",
      paste(absent, collapse = ", "),
      call. = FALSE
    )
  }
  # All keys have fixed or encoded ASCII names. Limit the Git pathspec to the
  # managed files missing from the index; the normal commit stages tracked edits.
  cli <- .git_system_get() == "git"
  tracked <- .git_tracked_paths(required, cli = cli)
  missing <- setdiff(required, tracked)
  # The command-line commit stages tracked deletions with git add --update.
  removed <- if (!cli && file.exists(.buildlog_legacy_paths[[1L]])) {
    paths <- intersect(.project_old_buildlogs, tracked)
    paths[!file.exists(paths)]
  }
  if (!length(missing) && !length(removed)) {
    return(invisible(TRUE))
  }
  tryCatch(
    {
      ignored <- .git_check_ignored(missing, cli = cli)
      if (nrow(ignored)) {
        stop("Ignored: ", .git_format_ignored(ignored), call. = FALSE)
      }
      if (cli) {
        for (batch in split(missing, ceiling(seq_along(missing) / 64))) {
          .git_add_file_git(batch, stderr = TRUE)
        }
      } else {
        if (length(missing)) {
          .git_add_file_gert(missing)
        }
        if (length(removed)) {
          gert::git_rm(removed)
        }
      }
    },
    error = function(e) {
      stop(
        "Git could not stage the production build record. Check the listed paths ",
        "and their ignore rules before committing. ",
        conditionMessage(e),
        call. = FALSE
      )
    }
  )
  invisible(TRUE)
}

# Use Git names literally: dirname() expands a leading tilde.
.git_paths_with_parents <- function(paths) {
  paths <- unique(paths)
  parents <- paths
  while (length(parents)) {
    nested <- parents[grepl("/", parents, fixed = TRUE)]
    parents <- unique(sub("/[^/]*$", "", nested))
    paths <- union(paths, parents)
  }
  paths
}

# Gert reports each untracked directory as one name. Check siblings inside
# those directories too, without following links or descending into ignored trees.
.git_new_case_alias_gert <- function(dirs) {
  dirs <- file.path(".", dirs)
  while (length(dirs)) {
    children <- fs::dir_ls(dirs, all = TRUE)
    children <- children[
      !gert::git_ignore_path_is_ignored(sub("^\\./", "", children))
    ]
    if (anyDuplicated(tolower(children))) {
      return(TRUE)
    }
    dirs <- children[fs::is_dir(children, follow = FALSE)]
  }
  FALSE
}

.git_check_deletions_gert <- function(paths, removed) {
  # Gert reports files below inaccessible directories as deleted or typechanged.
  parents <- sub("/[^/]*$", "", paths[grepl("/", paths, fixed = TRUE)])
  parents <- file.path(".", .git_paths_with_parents(parents))
  # Git tracks a replacement link itself, never files below it. Only inspect
  # children of directories already confirmed to be real working-tree folders.
  dirs <- "."
  verified <- character()
  while (length(dirs)) {
    blocked <- dirs[file.access(dirs, if (.is_windows()) 4L else 5L) != 0L]
    if (length(blocked)) {
      stop(
        "Cannot verify Git deletions under inaccessible directory ",
        blocked[[1L]],
        ".",
        call. = FALSE
      )
    }
    verified <- c(verified, dirs)
    children <- parents[sub("/[^/]*$", "", parents) %in% dirs]
    links <- Sys.readlink(children)
    children <- children[is.na(links) | !nzchar(links)]
    dirs <- children[dir.exists(children)]
  }
  removed <- removed[sub("/[^/]*$", "", file.path(".", removed)) %in% verified]

  # An ignored case alias can make gert report an intact path as deleted.
  deleted <- file.path(".", removed)
  links <- Sys.readlink(deleted)
  present <- (file.exists(deleted) & !dir.exists(deleted)) |
    (!is.na(links) & nzchar(links))
  if (any(present)) {
    stop(
      "Git reports a deletion but the path still exists: ",
      removed[present][[1L]],
      ". Use the Git CLI.",
      call. = FALSE
    )
  }

  # Only version 2 rules out extended flags without inspecting the entries.
  index <- file.path(.git_directory(getwd()), "index")
  if (
    identical(
      readBin(index, "raw", 8L),
      c(charToRaw("DIRC"), as.raw(c(0, 0, 0, 2)))
    )
  ) {
    return(invisible(TRUE))
  }
  if (
    !.git_system_check_git() ||
      any(startsWith(.git_run_write(c("ls-files", "-t"), stdout = TRUE), "S "))
  ) {
    stop(
      "Cannot safely stage deletions with gert in an index that may contain skip-worktree entries. Use the Git CLI.",
      call. = FALSE
    )
  }
}

.git_check_paths_gert <- function(changes, removed, patterns, add_untracked) {
  suspect <- changes$file[changes$status %in% c("deleted", "typechange")]
  if (length(suspect)) {
    .git_check_deletions_gert(suspect, removed)
  }
  config <- gert::git_config()
  ignore_case <- any(
    !tolower(config$value[config$name == "core.ignorecase"]) %in%
      c("false", "no", "off", "0")
  )
  if (!ignore_case && !any(patterns != removed)) {
    return(invisible(TRUE))
  }
  other <- setdiff(gert::git_ls()$path, removed)
  if (ignore_case) {
    # Status may omit a deletion entirely when only the case changed.
    missing <- file.path(".", other)
    missing <- missing[!file.exists(missing)]
    links <- Sys.readlink(missing)
    if (any(is.na(links) | !nzchar(links))) {
      stop(
        "A tracked path is missing from Git status. Check filename case or use the Git CLI.",
        call. = FALSE
      )
    }

    # Include new directories and their parents before staging anything.
    paths <- .git_paths_with_parents(c(other, sub("/$", "", changes$file)))
    dirs <- changes$file[changes$status == "new" & endsWith(changes$file, "/")]
    if (
      anyDuplicated(tolower(paths)) ||
        anyDuplicated(tolower(changes$file)) ||
        (add_untracked && .git_new_case_alias_gert(dirs))
    ) {
      stop(
        "Git would stage files outside the selected paths. Check filename case or use the Git CLI.",
        call. = FALSE
      )
    }
  }
  # git_rm also matches literal spellings of escaped patterns.
  if (length(removed)) {
    candidates <- c(removed, patterns)
    if (ignore_case) {
      other <- tolower(other)
      candidates <- tolower(candidates)
    }
    if (any(candidates %in% .git_paths_with_parents(other))) {
      stop(
        "Git would remove files outside the selected paths. Use the Git CLI.",
        call. = FALSE
      )
    }
  }
  invisible(TRUE)
}

.git_commit_all <- function(
  msg = NULL,
  add_untracked = TRUE,
  on_staged = NULL
) {
  if (.git_system_get() == "git") {
    # Let Git stage paths directly, including deletions and filenames with spaces.
    .git_run_write(c("add", if (add_untracked) "--all" else "--update"))
    if (!is.null(on_staged)) {
      on_staged()
    }
    return(.git_commit_staged_git(msg))
  }
  changes <- gert::git_status(staged = FALSE)
  removed <- changes$file[changes$status == "deleted"]
  include <- c("modified", "typechange", if (add_untracked) "new")
  add_vec <- changes$file[changes$status %in% include]
  patterns <- .git_literal_paths_gert(removed)
  .git_check_paths_gert(changes, removed, patterns, add_untracked)
  # Adding a deleted path can stage untracked files in a replacement directory.
  if (length(removed)) {
    gert::git_rm(patterns)
    if (!is.null(on_staged) && length(add_vec)) {
      on_staged()
    }
  }
  if (length(add_vec)) {
    # A directory pathspec containing escaped brackets can miss its children.
    if (add_untracked) gert::git_add(".") else .git_add_file_gert(add_vec)
  }
  if (!is.null(on_staged)) {
    on_staged()
  }
  if (!nrow(gert::git_status(staged = TRUE))) {
    return(invisible(FALSE))
  }
  gert::git_commit(.git_msg_get(msg))
}


# modified files
.git_modified_get <- function() {
  switch(
    .git_system_get(),
    "git" = .git_modified_get_git(),
    "gert" = .git_modified_get_gert(),
    stop(paste0(.git_system_get(), " not recognised"))
  )
}

.git_modified_get_git <- function() {
  git_status_output <- system2(
    "git",
    args = "status --porcelain",
    stdout = TRUE
  )
  match_vec <- grep(
    "^M.|^A.|^D.|^.M|^.A|^.D",
    git_status_output,
    value = TRUE
  )
  if (.is_len_0(match_vec)) {
    return(match_vec)
  }
  substr(
    match_vec,
    start = 4,
    stop = nchar(match_vec)
  )
}

.git_modified_get_gert <- function() {
  git_tbl_status <- gert::git_status()
  git_tbl_status[["file"]][git_tbl_status[["status"]] == "modified"]
}

# new files
.git_new_get <- function() {
  switch(
    .git_system_get(),
    "git" = .git_new_get_git(),
    "gert" = .git_new_get_gert(),
    stop(paste0(.git_system_get(), " not recognised"))
  )
}

.git_new_get_git <- function() {
  git_status_output <- system2(
    "git",
    args = "status --porcelain",
    stdout = TRUE
  )
  sub(
    "^\\?\\? (.*)",
    "\\1",
    grep("^\\?\\?", git_status_output, value = TRUE)
  )
}

.git_new_get_gert <- function() {
  git_tbl_status <- gert::git_status()
  git_tbl_status[["file"]][git_tbl_status[["status"]] == "new"]
}

# message
.git_msg_get <- function(msg) {
  if (!is.null(msg)) {
    return(msg)
  }
  if (isTRUE(.build_user_state$current$executing)) {
    return("Build project")
  }
  cat("Please enter a one-line description of change", "\n")
  msg <- readline(prompt = ">> ")
  msg
}

# just checked
.git_changed_filter <- function(path) {
  # check if specific file(s)
  # are untracked (and not ignore) or modified
  if (!.git_repo_check_exists()) {
    return(character(0L))
  }
  if (.is_len_0(path)) {
    return(character(0L))
  }
  path <- path[file.exists(path)]
  if (.is_len_0(path)) {
    return(character(0L))
  }
  path <- path[fs::path_has_parent(path, .path_get())]
  if (.is_len_0(path)) {
    return(character(0L))
  }
  path <- fs::path_rel(path, .path_get())
  if (!.is_chr(path)) {
    stop("path must be a character vector")
  }
  switch(
    .git_system_get(),
    "git" = .git_changed_filter_git(path),
    "gert" = .git_changed_filter_gert(path),
    stop(paste0(.git_system_get(), " not recognised"))
  )
}

.git_changed_filter_git <- function(path) {
  path[vapply(path, .git_changed_filter_git_ind, logical(1L))]
}
.git_changed_filter_git_ind <- function(path) {
  # Run git status with porcelain output
  status <- system2(
    "git",
    args = shQuote(c("status", "--porcelain", "--", path)),
    stdout = TRUE
  )
  length(status) > 0
}

.git_changed_filter_gert <- function(path) {
  path_known <- path[path %in% gert::git_ls()[["path"]]]
  git_status_tbl <- if ("pathspec" %in% names(formals(gert::git_status))) {
    gert::git_status(pathspec = path_known)
  } else {
    gert::git_status()
  }
  # check if known files have been modified
  changed <- git_status_tbl$file[
    git_status_tbl$status %in% c("modified", "new")
  ]
  path_known_changed <- path_known[path_known %in% changed]
  # unknown files are a changed
  path_unknown <- setdiff(path, path_known)
  c(path_known_changed, path_unknown)
}

# initialisation
.git_init_git <- function() {
  .cli_debug("Running 'git init'")
  .git_run_write(c("init", .git_quiet_flag()), stdout = TRUE)
}

.git_init_gert <- function() {
  .cli_debug("Running 'gert::git_init()'")
  gert::git_init(path = .path_get())
}

# git or gert
.git_system_get <- function() {
  if (.git_system_check_if_git()) "git" else "gert"
}

# checking if git cli is available
.git_system_check_if_git <- function() {
  isFALSE(.git_system_check_env_var()) &&
    .git_system_check_git()
}

.git_system_check_env_var <- function() {
  .is_env_var_true("PROJR_GIT_USE_GERT")
}


.git_system_check_git <- function() {
  nzchar(Sys.which("git"))
}

# set up system
.git_system_setup <- function() {
  # do nothing for git, as it's already set up
  if (.git_system_get() == "git") {
    .cli_debug("Using git CLI for Git operations")
    return(invisible(FALSE))
  }
  .git_system_setup_gert()
}

# install gert if not available
.git_system_setup_gert <- function() {
  .cli_debug("Using gert package for Git operations")
  switch(!.git_system_check_gert(), {
    .cli_debug("Installing gert package for Git operations")
    .dep_install("gert")
  })
  if (!.git_system_check_gert()) {
    .cli_debug("Failed to install gert package")
    stop("Failed to install gert and Git executable not available")
  }
  if (as.package_version(getNamespaceVersion("gert")) < "1.9.3") {
    stop(
      "Update gert to 1.9.3 or later, or use the Git CLI for builds.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

.git_system_check_gert <- function() {
  requireNamespace("gert", quietly = TRUE)
}

# check if there's a remote
.git_remote_check_exists <- function() {
  if (!.git_repo_check_exists()) {
    return(invisible(FALSE))
  }
  switch(
    .git_system_get(),
    "git" = .git_remote_check_exists_git(),
    "gert" = .git_remote_check_exists_gert()
  )
}

.git_remote_check_exists_git <- function() {
  length(system2("git", args = c("remote", "-v"), stdout = TRUE)) > 0L
}
.git_remote_check_exists_gert <- function() {
  !inherits(try(gert::git_remote_ls(), silent = TRUE), "try-error")
}

.git_remote_check_upstream <- function() {
  if (!.git_remote_check_exists()) {
    return(FALSE)
  }
  switch(
    .git_system_get(),
    "git" = {
      if (!.git_remote_check_upstream_git()) {
        warning("No upstream remote detected")
        return(FALSE)
      }
      invisible(TRUE)
    },
    # I think `gert` automatically sets to origin if none found
    "gert" = invisible(TRUE)
  )
}

.git_remote_check_upstream_git <- function(root = ".") {
  system2(
    "git",
    c(
      "-C",
      shQuote(root),
      "rev-parse",
      "--verify",
      "--quiet",
      shQuote("@{upstream}")
    ),
    stdout = FALSE,
    stderr = FALSE
  ) ==
    0L
}

# push
.git_push <- function(...) {
  switch(
    .git_system_get(),
    "git" = .git_push_git(...),
    "gert" = .git_push_gert(...),
    stop(paste0(.git_system_get(), " not recognised"))
  )
  invisible(TRUE)
}

.git_push_git <- function(...) {
  .git_run_write(c("push", .git_quiet_flag()), ...)
  invisible(TRUE)
}

.git_push_gert <- function(
  ...,
  verbose = interactive() && .cli_should_show("std")
) {
  gert::git_push(..., verbose = verbose)
  invisible(TRUE)
}

# author
.git_config_get_name <- function() {
  switch(
    .git_system_get(),
    "git" = .git_config_get_name_git(),
    "gert" = .git_config_get_name_gert(),
    stop(paste0(.git_system_get(), " not recognised"))
  )
}

.git_config_get_name_git <- function() {
  nm <- .git_config_get_name_git_local()
  if (.is_string(nm)) {
    return(nm)
  }
  nm <- .git_config_get_name_git_global()
  if (.is_string(nm)) {
    return(nm)
  }
  .git_config_get_name_git_system()
}

.git_config_get_name_git_local <- function() {
  tryCatch(
    suppressWarnings(
      system2("git", args = "config --local user.name", stdout = TRUE)
    ),
    error = function(e) character()
  )
}
.git_config_get_name_git_global <- function() {
  tryCatch(
    suppressWarnings(
      system2("git", args = "config --global user.name", stdout = TRUE)
    ),
    error = function(e) character()
  )
}
.git_config_get_name_git_system <- function() {
  tryCatch(
    suppressWarnings(
      system2("git", args = "config --system user.name", stdout = TRUE)
    ),
    error = function(e) {
      "anonymous-user"
    }
  )
}

.git_config_get_name_gert <- function() {
  nm <- .git_config_get_name_gert_local()
  if (.is_string(nm)) {
    return(nm)
  }
  nm <- .git_config_get_name_gert_global()
  if (.is_string(nm)) {
    return(nm)
  }
  nm <- .git_config_get_name_gert_system()
  if (.is_string(nm)) {
    return(nm)
  }
  "anonymous-user"
}

.git_config_get_name_gert_local <- function() {
  config_tbl <- gert::git_config()
  local_vec_ind <- config_tbl[["level"]] == "local"
  config_tbl[
    config_tbl[["name"]] == "user.name" & local_vec_ind,
  ][["value"]]
}

.git_config_get_name_gert_global <- function() {
  config_tbl <- gert::git_config()
  global_vec_ind <- config_tbl[["level"]] == "global"
  config_tbl[
    config_tbl[["name"]] == "user.name" & global_vec_ind,
  ][["value"]]
}
.git_config_get_name_gert_system <- function() {
  config_tbl <- gert::git_config()
  system_vec_ind <- config_tbl[["level"]] == "system"
  config_tbl[
    config_tbl[["name"]] == "user.name" & system_vec_ind,
  ][["value"]]
}

# email
.git_config_get_email <- function() {
  switch(
    .git_system_get(),
    "git" = .git_config_get_email_git(),
    "gert" = .git_config_get_email_gert(),
    stop(paste0(.git_system_get(), " not recognised"))
  )
}

.git_config_get_email_git <- function() {
  nm <- .git_config_get_email_git_local()
  if (.is_string(nm)) {
    return(nm)
  }
  nm <- .git_config_get_email_git_global()
  if (.is_string(nm)) {
    return(nm)
  }
  .git_config_get_email_git_system()
}

.git_config_get_email_git_local <- function() {
  tryCatch(
    suppressWarnings(
      system2("git", args = "config --local user.email", stdout = TRUE)
    ),
    error = function(e) character()
  )
}
.git_config_get_email_git_global <- function() {
  tryCatch(
    suppressWarnings(
      system2("git", args = "config --global user.email", stdout = TRUE)
    ),
    error = function(e) character()
  )
}
.git_config_get_email_git_system <- function() {
  tryCatch(
    suppressWarnings(
      system2("git", args = "config --system user.email", stdout = TRUE)
    ),
    error = function(e) {
      "anonymous-user"
    }
  )
}

.git_config_get_email_gert <- function() {
  nm <- .git_config_get_email_gert_local()
  if (.is_string(nm)) {
    return(nm)
  }
  nm <- .git_config_get_email_gert_global()
  if (.is_string(nm)) {
    return(nm)
  }
  nm <- .git_config_get_email_gert_system()
  if (.is_string(nm)) {
    return(nm)
  }
  "anonymous-user"
}

.git_config_get_email_gert_local <- function() {
  config_tbl <- gert::git_config()
  local_vec_ind <- config_tbl[["level"]] == "local"
  config_tbl[
    config_tbl[["name"]] == "user.email" & local_vec_ind,
  ][["value"]]
}

.git_config_get_email_gert_global <- function() {
  config_tbl <- gert::git_config()
  global_vec_ind <- config_tbl[["level"]] == "global"
  config_tbl[
    config_tbl[["name"]] == "user.email" & global_vec_ind,
  ][["value"]]
}
.git_config_get_email_gert_system <- function() {
  config_tbl <- gert::git_config()
  system_vec_ind <- config_tbl[["level"]] == "system"
  config_tbl[
    config_tbl[["name"]] == "user.email" & system_vec_ind,
  ][["value"]]
}

# check if behind remote
.git_check_behind <- function() {
  if (!.git_remote_check_exists()) {
    return(invisible(FALSE))
  }
  switch(
    .git_system_get(),
    "git" = .git_check_behind_git(),
    "gert" = .git_check_behind_gert()
  )
}

.git_check_behind_git <- function() {
  if (!.git_remote_check_upstream_git()) {
    return(FALSE)
  }
  .git_fetch_git()
  count <- suppressWarnings(system2(
    "git",
    c("rev-list", "--count", "HEAD..@{u}"),
    stdout = TRUE,
    stderr = FALSE
  ))
  if (!is.null(attr(count, "status"))) {
    stop("Git could not compare HEAD with its upstream.", call. = FALSE)
  }
  as.numeric(count) > 0
}

.git_check_behind_gert <- function() {
  .git_fetch()
  gert::git_ahead_behind()$behind != 0L
}

.git_fetch <- function() {
  switch(
    .git_system_get(),
    "git" = .git_fetch_git(),
    "gert" = .git_fetch_gert()
  )
}

.git_fetch_git <- function() {
  .git_run_write(c("fetch", .git_quiet_flag()))
}
.git_fetch_gert <- function() {
  gert::git_fetch(verbose = interactive() && .cli_should_show("std"))
}

.git_clone <- function(repo, path = NULL) {
  .assert_string(repo, TRUE)
  .assert_string(path)
  if (!grepl("/", repo)) {
    .auth_check_github("cloning repository")
    user <- tryCatch(
      {
        gh::gh_whoami()$login
      },
      error = function(e) {
        NULL
      }
    )
    if (!.is_string(user)) {
      stop("GitHub user not found for repository cloning")
    }
    repo <- paste0(user, "/", repo)
  }
  if (!is.null(path) && (path == "" || .is_len_0(path))) {
    path <- NULL
  }
  switch(
    .git_system_get(),
    "git" = .git_clone_git(repo, path),
    "gert" = .git_clone_gert(repo, path),
    stop(paste0(.git_system_get(), " not recognised"))
  )
}

.git_clone_git <- function(repo, path = NULL) {
  url <- paste0("https://github.com/", repo, ".git")
  args <- c("clone", "--", url, path)
  suppressWarnings(system2(
    "git",
    args = shQuote(args),
    stdout = TRUE,
    stderr = TRUE
  ))
}

.git_clone_gert <- function(repo, path) {
  .dep_install("gert")
  url <- paste0("https://github.com/", repo, ".git")
  args_list <- list("url" = url, bare = FALSE)
  if (!is.null(path)) {
    args_list[["path"]] <- path
  }
  do.call(gert::git_clone, args_list)
}

# Git information for debug output
# ---------------------------------

#' Get current Git branch name
#'
#' @return Character string with branch name, or NULL if not in a Git repo
#' @keywords internal
.git_branch_get <- function() {
  if (!.git_repo_check_exists()) {
    return(NULL)
  }

  switch(
    .git_system_get(),
    "git" = .git_branch_get_git(),
    "gert" = .git_branch_get_gert(),
    NULL
  )
}

.git_branch_get_git <- function() {
  # A new checkout has a branch name even before its first commit.
  result <- processx::run(
    "git",
    c("symbolic-ref", "--quiet", "--short", "HEAD"),
    error_on_status = FALSE
  )
  if (result$status == 0L) {
    return(trimws(result$stdout))
  }
  if (result$status == 1L) "HEAD"
}

.git_branch_get_gert <- function() {
  tryCatch(
    {
      info <- gert::git_info()
      if (!is.null(info$shorthand)) {
        return(info$shorthand)
      }
      NULL
    },
    error = function(e) NULL
  )
}

#' Get last commit information
#'
#' @return List with sha and message, or NULL if not in a Git repo
#' @keywords internal
.git_last_commit_get <- function() {
  if (!.git_repo_check_exists()) {
    return(NULL)
  }

  switch(
    .git_system_get(),
    "git" = .git_last_commit_get_git(),
    "gert" = .git_last_commit_get_gert(),
    NULL
  )
}

.git_last_commit_get_git <- function() {
  commit <- suppressWarnings(system2(
    "git",
    args = c("log", "-1", "--format=%h%n%s"),
    stdout = TRUE,
    stderr = FALSE
  ))
  if (length(commit) < 2L) {
    return(NULL)
  }
  list(sha = commit[[1L]], message = commit[[2L]])
}

.git_last_commit_get_gert <- function() {
  tryCatch(
    {
      log <- gert::git_log(max = 1)
      if (nrow(log) == 0) {
        return(NULL)
      }
      list(
        sha = substr(log$commit[1], 1, 7),
        message = trimws(log$message[1])
      )
    },
    error = function(e) NULL
  )
}

#' Get untracked files that are not ignored
#'
#' @return Character vector of untracked file paths that are not ignored
#' @keywords internal
.git_untracked_not_ignored_get <- function() {
  if (!.git_repo_check_exists()) {
    return(character(0))
  }

  switch(
    .git_system_get(),
    "git" = .git_untracked_not_ignored_get_git(),
    "gert" = .git_untracked_not_ignored_get_gert(),
    character(0)
  )
}

.git_untracked_not_ignored_get_git <- function() {
  # Get all untracked files (not ignored by default)
  # Using --others --exclude-standard shows untracked files not in .gitignore
  git_output <- suppressWarnings(system2(
    "git",
    args = c("ls-files", "--others", "--exclude-standard"),
    stdout = TRUE,
    stderr = FALSE
  ))

  if (length(git_output) == 0) {
    return(character(0))
  }

  # Filter out empty strings
  git_output[nzchar(git_output)]
}

.git_untracked_not_ignored_get_gert <- function() {
  tryCatch(
    {
      git_tbl_status <- gert::git_status()
      # Get files with status "new" (untracked)
      untracked <- git_tbl_status[["file"]][git_tbl_status[["status"]] == "new"]

      if (length(untracked) == 0) {
        return(character(0))
      }

      untracked
    },
    error = function(e) character(0)
  )
}

# Remotes
# ---------------------------------

# Add a remote, as `git remote add <name> <url>`.
.git_remote_add <- function(name, url) {
  .assert_string(name, TRUE)
  .assert_string(url, TRUE)
  switch(
    .git_system_get(),
    "git" = .git_run_write(c("remote", "add", name, url), stdout = TRUE),
    "gert" = gert::git_remote_add(url = url, name = name, repo = .path_get()),
    stop(paste0(.git_system_get(), " not recognised"))
  )
  invisible(TRUE)
}

# URL of a remote, or NULL if there is no such remote.
.git_remote_url_get <- function(name) {
  if (!.git_repo_check_exists()) {
    return(NULL)
  }
  url <- switch(
    .git_system_get(),
    "git" = .gh_git_exec(c("remote", "get-url", name)),
    "gert" = {
      remotes <- tryCatch(
        gert::git_remote_list(repo = .path_get()),
        error = function(e) NULL
      )
      if (is.null(remotes)) NULL else remotes$url[remotes$name == name]
    }
  )
  if (length(url) == 0L || !nzchar(url[[1]])) NULL else url[[1]]
}

# Push `branch` to `remote` and set it as the upstream branch.
.git_push_set_upstream <- function(remote, branch) {
  .assert_string(remote, TRUE)
  .assert_string(branch, TRUE)
  switch(
    .git_system_get(),
    "git" = .git_run_write(
      c("push", .git_quiet_flag(), "--set-upstream", remote, branch),
      stdout = TRUE,
      stderr = TRUE
    ),
    "gert" = gert::git_push(
      remote = remote,
      refspec = paste0("refs/heads/", branch),
      set_upstream = TRUE,
      verbose = interactive() && .cli_should_show("std"),
      repo = .path_get()
    ),
    stop(paste0(.git_system_get(), " not recognised"))
  )
  invisible(TRUE)
}

# Git consults askpass before GIT_TERMINAL_PROMPT. An empty override
# suppresses the configured helper too. Respect custom SSH transports.
.build_git_unattended <- function() {
  vars <- c(
    GIT_TERMINAL_PROMPT = "0",
    GIT_ASKPASS = "",
    GCM_INTERACTIVE = "never",
    SSH_ASKPASS_REQUIRE = "never"
  )
  if (
    nzchar(Sys.which("git")) &&
      !any(nzchar(Sys.getenv(c(
        "GIT_SSH",
        "GIT_SSH_COMMAND",
        "GIT_SSH_VARIANT"
      ))))
  ) {
    ssh <- processx::run(
      "git",
      c("config", "--get", "core.sshCommand"),
      error_on_status = FALSE
    )
    if (ssh$status == 1L) vars["GIT_SSH_COMMAND"] <- "ssh -o BatchMode=yes"
  }
  .set_envvar(vars)
}


# Git can run a configured filesystem monitor even for an index read.
# Append one override so the caller's other Git options keep their indices.
.git_inspection_env <- function() {
  count <- as.integer(Sys.getenv("GIT_CONFIG_COUNT", "0"))
  settings <- c(
    GIT_OPTIONAL_LOCKS = "0",
    GIT_NO_LAZY_FETCH = "1",
    GIT_CONFIG_COUNT = as.character(count + 1L)
  )
  settings[[paste0("GIT_CONFIG_KEY_", count)]] <- "core.fsmonitor"
  settings[[paste0("GIT_CONFIG_VALUE_", count)]] <- "false"
  .set_envvar(settings)
}
