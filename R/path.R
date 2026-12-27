# ========================
# paths
# ========================

# ------------------
# filter
# ------------------

.path_filter_spec <- function(fn, exc = NULL) {
  # filter based on a character vector of
  # paths to exclude

  # Validate fn input - allow empty vectors
  .assert_chr_min(fn, required = TRUE)

  if (is.null(exc)) {
    return(fn)
  }
  .assert_chr(exc, required = TRUE)

  pattern <- paste0(
    paste0("^", gsub("/+$|^\\^", "", exc), "/", collapse = "|"),
    "|",
    paste0("^", gsub("/+$|^\\^", "", exc), "$", collapse = "|")
  )
  fn[!grepl(pattern, fn)]
}

# -------------------
# transform
# -------------------

# fs::path_rel() rebuilds absolute paths, which fs limits to 259 bytes on
# Windows even when R can open longer files. Keep exact descendants relative.
.path_entry_names <- function(entries, root) {
  if (all(startsWith(entries, paste0(root, "/")))) {
    return(substring(entries, nchar(root) + 2L))
  }
  fs::path_rel(entries, start = root)
}

# relative
.path_force_rel <- function(path, path_dir = NULL) {
  # Validate inputs - allow empty character vectors
  .assert_chr_min(path, required = TRUE)
  .assert_string(path_dir)

  # Handle empty path
  if (length(path) == 0) {
    return(character(0))
  }

  path |>
    fs::path_rel(path_dir %||% .path_get()) |>
    as.character()
}

# absolute
.path_force_abs <- function(fn, path_dir = NULL) {
  .path_force_abs_check(fn = fn, path_dir = path_dir)
  if (all(fs::is_absolute_path(fn))) {
    return(fn)
  }
  if (is.null(path_dir)) {
    path_dir <- .path_get()
  }
  file.path(path_dir, fn) |>
    fs::path_abs() |>
    as.character()
}

.path_force_abs_check <- function(fn, path_dir) {
  .assert_chr(fn, TRUE)
  .assert_string(path_dir)
  if (all(fs::is_absolute_path(fn)) && !is.null(path_dir)) {
    stop(paste0(
      "fn is absolute, but path_dir is not NULL:\n",
      paste0("  - fn ", fn, "\n"),
      paste0("  - path_dir, ", path_dir, "\n")
    ))
  }
}

# full
.path_get_full <- function(path_dir, ...) {
  .assert_string(path_dir, TRUE)
  path_append <- list(...) |> unlist()

  # Validate path_append if not empty
  if (length(path_append) > 0) {
    .assert_chr(path_append, required = TRUE)
  }

  do.call(
    "file.path",
    args = list(path_dir) |> append(path_append)
  ) |>
    as.character()
}

# ==============================
# file
# ==============================

# ---------------------
# filter
# ---------------------

.file_filter_dir <- function(x) {
  # Validate input - allow empty vectors
  .assert_chr_min(x, required = TRUE)
  x[fs::is_dir(x)]
}

.filter_filter_non_na <- function(x) {
  # Validate input - can be any vector type
  if (length(x) == 0) {
    return(x)
  }
  x[!is.na(x)]
}

.file_filter_dir_non <- function(x) {
  # fs::is_dir returns FALSE for
  # files that do not exist, so ensuring that
  # the files exist makes this match file_filter_dir
  # better

  # Validate input - allow empty vectors
  .assert_chr_min(x, required = TRUE)

  x[!fs::is_dir(x) & file.exists(x)]
}

# ---------------------
# list
# ---------------------

.file_ls <- function(
  path_dir,
  recursive = TRUE,
  full.names = FALSE,
  all.files = TRUE
) {
  # list all files, with useful defaults,
  # whilst excluding the project directory
  # and the directory itself
  .assert_string(path_dir, TRUE)
  .assert_dir_exists(path_dir, TRUE)
  .assert_flag(recursive, TRUE)
  .assert_flag(full.names, TRUE)
  .assert_flag(all.files, TRUE)

  path_vec <- list.files(
    path_dir,
    recursive = recursive,
    full.names = full.names,
    all.files = all.files
  )

  if (.is_len_0(path_vec)) {
    return(path_vec)
  }
  path_vec <- path_vec |> .file_ls_rm_dir(path_dir, full.names)

  if (.is_len_0(path_vec)) {
    return(path_vec)
  }

  .dir_filter_removable(path_vec)
}

.file_ls_rm_dir <- function(fn, path_dir, full.names) {
  # Validate inputs - allow empty fn vector
  .assert_chr_min(fn, required = TRUE)
  .assert_string(path_dir, required = TRUE)
  .assert_flag(full.names, required = TRUE)

  if (!full.names) {
    fn_full <- file.path(path_dir, fn)
  } else {
    fn_full <- fn
  }
  fn <- fn[!fs::is_dir(fn_full) & file.exists(fn_full)]
  fn |>
    fs::path_expand() |>
    fs::path_norm() |>
    as.character()
}

# --------------------
# filter
# ---------------------

.file_filter_exists <- function(fn) {
  # Validate input - allow empty vectors
  .assert_chr_min(fn, required = TRUE)
  fn[file.exists(fn)]
}

# moving
# ---------------------

.file_rm <- function(fn) {
  .assert_chr_min(fn, TRUE)
  fn <- fn |> .file_filter_exists()
  if (length(fn) == 0) {
    return(invisible(character()))
  }
  vapply(fn, function(x) do.call(file.remove, list(x)), logical(1))
  invisible(fn)
}

.file_rm_single <- function(fn) {
  .assert_string(fn, TRUE)
  if (!file.exists(fn)) {
    return(invisible(character()))
  }
  invisible(file.remove(fn))
  invisible(fn)
}

# ==============================
# directories
# ==============================

# ---------------------
# list
# ---------------------

# list all paths in a directory
.dir_ls <- function(path_dir, recursive = TRUE, full.names = FALSE) {
  .assert_string(path_dir, TRUE)
  .assert_dir_exists(path_dir, TRUE)
  .assert_flag(recursive, TRUE)
  .assert_flag(full.names, TRUE)

  list.dirs(
    path_dir,
    recursive = recursive,
    full.names = full.names
  ) |>
    fs::path_norm() |>
    as.character() |>
    .dir_filter_removable(path_dir)
}

# list paths to exclude
.dir_ls_unremovable <- function(path_dir = NULL) {
  # Validate path_dir (can be NULL or character)
  if (!is.null(path_dir)) {
    .assert_chr(path_dir, required = TRUE)
  }

  root <- .path_project_root(required = FALSE)
  c(".", "..", root, dirname(root %||% character()), path_dir) |>
    .file_filter_dir() |>
    .file_filter_exists() |>
    fs::path_real() |>
    fs::path_abs() |>
    as.character() |>
    unique()
}

# ---------------------
# get
# ---------------------

.path_project_config_markers <- function() {
  file.path(
    c(".projr/config", "_projr/config"),
    rep(c("_projr.yml", "default.yml"), each = 2L)
  )
}

# A default config inside .projr/config belongs to the surrounding project.
.path_has_project_config <- function(path) {
  is_config_dir <- basename(path) == "config" &&
    basename(dirname(path)) %in% c(".projr", "_projr")
  (!is_config_dir && utils::file_test("-f", file.path(path, "_projr.yml"))) ||
    any(utils::file_test("-f", file.path(path, .path_project_config_markers())))
}

.projr_root_criterion <- rprojroot::root_criterion(
  .path_has_project_config,
  "a projr project configuration"
)

.path_project_root <- function(required = TRUE) {
  # A validated scope and the build root remain fixed within the same call.
  wd <- getwd()
  if (!is.null(wd)) {
    if (identical(.config_state$scoped$root, wd)) {
      return(wd)
    }
    run <- .config_state$run
    if (
      identical(run$root, wd) &&
        identical(run$path, Sys.getenv("PROJR_RUN_CONFIG")) &&
        identical(run$uuid, Sys.getenv("PROJR_BUILD_UUID")) &&
        file.exists(run$path)
    ) {
      return(wd)
    }
  }
  root <- tryCatch(
    rprojroot::find_root(.projr_root_criterion),
    error = function(e) NULL
  )
  if (required && is.null(root)) {
    stop(
      "No projr project found. Expected _projr.yml at the project root or in .projr/config/.",
      call. = FALSE
    )
  }
  root
}

# Find directories identified by paths relative to their roots. The walk does
# not follow links into other trees.
.path_marker_roots <- function(path, markers, fail = TRUE) {
  path <- path[dir.exists(path)]
  if (!length(path)) {
    return(character())
  }
  paths <- withCallingHandlers(
    fs::dir_ls(
      path,
      all = TRUE,
      recurse = TRUE,
      regexp = paste0(
        "/(?:",
        paste(.regex_escape(markers), collapse = "|"),
        ")$"
      ),
      ignore.case = TRUE,
      fail = fail
    ),
    warning = function(warning) {
      if (!fail && inherits(warning, c("EACCES", "EPERM"))) {
        invokeRestart("muffleWarning")
      }
    }
  )
  paths <- as.character(paths)
  folded <- tolower(paths)
  unique(unlist(
    lapply(paste0("/", markers), function(marker) {
      matched <- paths[endsWith(folded, tolower(marker))]
      substr(matched, 1L, nchar(matched) - nchar(marker))
    }),
    use.names = FALSE
  ))
}

.path_get <- function(..., relative = FALSE) {
  .assert_flag(relative, required = TRUE)
  root <- .path_project_root()
  path <- if (...length()) {
    fs::path_abs(fs::path(...), start = root)
  } else {
    fs::path_abs(root)
  }
  if (relative) fs::path_rel(path, root) else path
}

# ---------------------
# create
# ---------------------

# create
.dir_create <- function(path_dir) {
  .assert_chr_min(path_dir, TRUE)
  path_dir <- unique(path_dir)
  if (.is_len_0(path_dir)) {
    return(invisible(character()))
  }
  path_dir <- .dir_filter_exists_non(path_dir)
  for (i in seq_along(path_dir)) {
    .assert_path_not_file(path_dir[[i]])
    fs::dir_create(path_dir[[i]])
  }
  invisible(path_dir)
}

# Reserve a private directory before placing staged payloads or backups in it.
.dir_create_private <- function(prefix, tmpdir) {
  # Short names leave room under Windows' path limit (.path_assert_length()).
  for (i in 1:5) {
    path <- file.path(tmpdir, paste0(prefix, .dir_private_id()))
    if (dir.create(path, mode = "0700", showWarnings = FALSE)) {
      return(path)
    }
  }
  stop("Cannot create private staging directory: ", path, call. = FALSE)
}

.dir_private_id <- function() {
  substr(gsub("-", "", uuid::UUIDgenerate(use.time = FALSE)), 1, 8)
}

# random directory in temp
.dir_create_tmp_random <- function() {
  .dir_create_private("projr-", tempdir())
}

.dir_get_tmp_random_path <- function() {
  file.path(
    tempdir(),
    "randomnia",
    signif(abs(stats::rnorm(1)), 6)
  )
}

# ---------------------
# filter
# ---------------------

.dir_filter_exists <- function(path_dir) {
  # Validate input - allow empty vectors
  .assert_chr_min(path_dir, required = TRUE)
  .file_filter_dir(path_dir)
}

.dir_filter_exists_non <- function(path_dir) {
  # Validate input - allow empty vectors
  .assert_chr_min(path_dir, required = TRUE)
  path_dir[!dir.exists(path_dir)]
}


.dir_filter_exists_single <- function(path_dir) {
  .assert_string(path_dir, TRUE)
  path_dir[dir.exists(path_dir)]
}

.dir_filter_removable <- function(path, path_dir_base = NULL) {
  .assert_chr_min(path, TRUE)
  if (!is.null(path_dir_base)) {
    .assert_string(path_dir_base)
  }

  normalized <- fs::path_abs(path)
  existing <- file.exists(normalized)
  normalized[existing] <- fs::path_real(normalized[existing])
  path[!normalized %in% .dir_ls_unremovable(path_dir_base)]
}

# ---------------------
# removing
# ---------------------

# remove directory itself
.dir_rm <- function(path) {
  .assert_chr_min(path, TRUE)
  stores <- .content_cache_roots()
  for (p in path) {
    .path_check_direct_inputs(p, "clear")
    .content_cache_protect(p, stores = stores)
  }
  for (i in seq_along(path)) {
    .assert_path_not_file(path[[i]])
    if (!dir.exists(path[[i]])) {
      next
    }
    unlink(path[[i]], recursive = TRUE, expand = FALSE)
  }
  invisible(TRUE)
}

.dir_rm_single <- function(path) {
  .assert_string(path, TRUE)
  .dir_rm(path)
}

# ---------------------
# clearing
# ---------------------

.path_find_cas_overlap <- function(path, fail = TRUE) {
  store <- .cas_local_ancestor(path)
  if (length(store)) store else .cas_local_descendant(path, fail = fail)
}

.path_check_cas_write <- function(path, action, fail = TRUE) {
  path <- .path_resolve_links(.path_resolve_root(path), allow_broken = TRUE)
  store <- .path_find_cas_overlap(path, fail = fail)
  if (length(store)) {
    stop(
      "CAS store at ",
      store,
      " overlaps ",
      action,
      " (",
      path,
      "). Configure a separate directory",
      call. = FALSE
    )
  }
  invisible(NULL)
}

.path_check_direct_inputs <- function(path, action) {
  inputs <- .config_direct_inputs()
  if (!length(inputs)) {
    return(invisible(NULL))
  }
  path <- .path_resolve_links(.path_resolve_root(path), allow_broken = TRUE)
  conflicts <- Filter(
    function(input) .path_resolved_overlap(path, input),
    inputs
  )
  if (length(conflicts)) {
    stop(
      "Cannot ",
      action,
      " ",
      path,
      ": overlaps a direct input for ",
      names(conflicts)[[1L]],
      " at ",
      conflicts[[1L]],
      ".",
      call. = FALSE
    )
  }
  invisible(NULL)
}

# remove directory contents
.dir_clear <- function(
  path_dir,
  recursive_file = FALSE,
  recursive_dir = FALSE,
  delete_hidden = TRUE,
  dir_exc = NULL
) {
  .assert_string(path_dir, TRUE)
  .assert_flag(recursive_file, TRUE)
  .assert_flag(recursive_dir, TRUE)
  .assert_flag(delete_hidden, TRUE)

  if (!.dir_clear_check(path_dir)) {
    return(invisible(FALSE))
  }

  .cli_debug("Clearing directory {path_dir}")
  .dir_clear_entries(path_dir, FALSE, recursive_file, delete_hidden, dir_exc)
  .dir_clear_entries(path_dir, TRUE, recursive_dir, TRUE, dir_exc)
  invisible(TRUE)
}

.dir_clear_check <- function(path_dir) {
  # Validate input
  .assert_string(path_dir, required = TRUE)

  if (!dir.exists(path_dir)) {
    return(invisible(FALSE))
  }
  target <- fs::path_real(path_dir)
  .path_check_direct_inputs(target, "clear")
  .content_cache_protect(target)
  root <- fs::path_real(.path_get())
  if (
    .path_can_relativise(root, target) && .path_within_resolved(root, target)
  ) {
    stop(
      "Cannot clear the entire project or a directory containing it: ",
      target,
      call. = FALSE
    )
  }
  if (nzchar(Sys.readlink(path_dir))) {
    stop("Refusing to clear through the link ", path_dir, call. = FALSE)
  }
  # Build folders (`.projr/staging/v<version>/`) may be cleared; project state may not.
  protected <- .path_get(c(
    ".git",
    file.path(
      ".projr",
      c(
        "config",
        "content",
        "manifests",
        "builds",
        "legacy",
        "logs",
        "source",
        "stages",
        "recovery"
      )
    ),
    "_projr",
    "renv"
  ))
  protected <- protected[file.exists(protected)]
  if (
    length(protected) &&
      any(vapply(
        fs::path_real(protected),
        .path_resolved_overlap,
        TRUE,
        other = target
      ))
  ) {
    stop(
      "Cannot clear a directory overlapping project state: ",
      target,
      call. = FALSE
    )
  }
  .path_check_cas_write(target, "the directory selected for clearing")
  invisible(TRUE)
}

# Clear a configured output or docs directory before or after a build. A
# configuration can name any path, so leave unapproved directories outside the
# checkout alone rather than deleting files there.
.dir_clear_build <- function(path_dir) {
  if (!dir.exists(path_dir)) {
    return(invisible(FALSE))
  }
  if (!.path_write_allowed(path_dir, "clear")) {
    warning(
      "Not clearing ",
      path_dir,
      ": it is outside the project and not approved (see projr_path_allow()).",
      call. = FALSE
    )
    return(invisible(FALSE))
  }
  .dir_clear(path_dir)
}

.dir_clear_file <- function(
  path,
  delete_hidden = TRUE,
  recursive = TRUE,
  dir_exc = NULL
) {
  if (!.dir_clear_check(path)) {
    return(invisible(FALSE))
  }
  .dir_clear_entries(path, FALSE, recursive, delete_hidden, dir_exc)
}

.dir_clear_dir <- function(path, recursive = FALSE, dir_exc = NULL) {
  if (!.dir_clear_check(path)) {
    return(invisible(FALSE))
  }
  .dir_clear_entries(path, TRUE, recursive, TRUE, dir_exc)
}

.dir_clear_entries <- function(path, directories, recursive, hidden, dir_exc) {
  .assert_flag(recursive, required = TRUE)
  .assert_flag(hidden, required = TRUE)
  if (!is.null(dir_exc)) {
    .assert_chr(dir_exc, required = TRUE)
  }
  # fs lists directory links without traversing them during a recursive clear.
  entries <- fs::dir_ls(path, all = hidden, recurse = recursive)
  entries <- entries[dir.exists(entries) == directories]
  entries <- .dir_filter_removable(as.character(entries), path)
  relative <- .path_force_rel(entries, path)
  selected <- .path_filter_spec(relative, dir_exc)
  if (!directories) {
    # An exclusion names a directory. A listed file of the same name is removable.
    selected <- union(selected, intersect(relative, dir_exc))
  }
  if (length(selected)) {
    unlink(file.path(path, selected), recursive = directories, expand = FALSE)
  }
  invisible(TRUE)
}

# ---------------------
# moving and copying
# ---------------------

# make second directory exactly like first,
# whilst not removing contents from first
.dir_copy_exact <- function(path_dir_from, path_dir_to, dir_exc = NULL) {
  .dir_copy(path_dir_from, path_dir_to, dir_exc = dir_exc, clear = TRUE)
}

# make second directory exactly like first,
# whilst removing contents from first
.dir_move_exact <- function(
  path_dir_from,
  path_dir_to,
  dir_exc = NULL,
  fn_exc = NULL
) {
  .dir_move(
    path_dir_from = path_dir_from,
    path_dir_to = path_dir_to,
    dir_exc = dir_exc,
    fn_exc = fn_exc,
    clear = TRUE
  )
}

# copy across, retaining relative paths
.dir_copy <- function(
  path_dir_from,
  path_dir_to,
  dir_exc = NULL,
  fn_exc = NULL,
  clear = FALSE
) {
  .assert_string(path_dir_from, TRUE)
  .assert_string(path_dir_to, TRUE)
  .assert_chr(dir_exc)
  .assert_chr(fn_exc)
  .assert_dir_exists(path_dir_from, TRUE)
  .dir_transfer_check(path_dir_from, path_dir_to, character())
  files <- .hash_dir_files(path_dir_from, c(dir_exc, fn_exc)) |>
    .path_filter_spec_add_back_file(path_dir_from, dir_exc)
  .dir_copy_file(files, path_dir_from, path_dir_to, clear = clear)
  invisible(TRUE)
}

.dir_copy_exact_file <- function(fn, path_dir_from, path_dir_to) {
  .dir_copy_file(fn, path_dir_from, path_dir_to, clear = TRUE)
}

# Make every decision about a transfer before clearing a directory or moving
# its first file. fs::file_copy/file_move treat a directory target specially.
.dir_transfer_check <- function(
  from,
  to,
  files,
  dirs = character(),
  clear = FALSE,
  disjoint = TRUE
) {
  # Check lengths first: fs cannot resolve an over-long path on Windows.
  targets <- file.path(to, files)
  .path_assert_length(c(targets, file.path(c(to, file.path(to, dirs)), ".")))
  .path_check_no_links(from)
  source <- .path_allow_resolve(from)
  destination <- .path_allow_resolve(to)
  if (
    disjoint &&
      (.path_within(source, destination) || .path_within(destination, source))
  ) {
    stop("Source and destination directories overlap.", call. = FALSE)
  }
  .path_join_remote(to, c(files, dirs))
  parents <- c(to, file.path(to, dirs), dirname(targets))
  while (length(parents)) {
    if (!clear && any(file.exists(parents) & !dir.exists(parents))) {
      stop("A file blocks a destination directory.", call. = FALSE)
    }
    parents <- setdiff(dirname(parents), c(to, parents))
  }
  if (!clear) {
    info <- fs::file_info(targets, follow = FALSE, fail = FALSE)
    if (any(!is.na(info$type) & info$type != "file")) {
      stop("A destination file is a directory or special file.", call. = FALSE)
    }
    if (any(info$hard_links > 1, na.rm = TRUE)) {
      stop(
        "Refusing to overwrite a hard-linked destination file.",
        call. = FALSE
      )
    }
  }
  targets
}

.dir_copy_file <- function(fn, path_dir_from, path_dir_to, clear = FALSE) {
  .assert_chr_min(fn, required = TRUE)
  .assert_string(path_dir_from, required = TRUE)
  .assert_string(path_dir_to, required = TRUE)
  targets <- .dir_transfer_check(
    path_dir_from,
    path_dir_to,
    fn,
    clear = clear,
    disjoint = clear
  )
  if (!.dir_copy_file_check(fn, path_dir_from)) {
    if (clear && !length(fn)) {
      .dir_clear(path_dir_to)
    }
    return(invisible(FALSE))
  }
  root <- as.character(fs::path_real(path_dir_from))
  sources <- as.character(fs::path_real(file.path(path_dir_from, fn)))
  if (
    any(!.path_within(sources, root)) ||
      !all(fs::is_file(sources, follow = FALSE))
  ) {
    stop(
      "Copy source must be a regular file inside its directory.",
      call. = FALSE
    )
  }
  occupied <- targets[file.exists(targets)]
  if (any(sources %in% as.character(fs::path_real(occupied)))) {
    stop("Copy destination overlaps a selected source file.", call. = FALSE)
  }
  if (clear) {
    .dir_clear(path_dir_to)
  }
  fs::dir_create(unique(dirname(targets)))
  fs::file_copy(sources, targets, overwrite = TRUE)
  .cli_debug(
    "Copied files from {path_dir_from} to {path_dir_to} ({length(fn)} total)"
  )
  invisible(TRUE)
}

.dir_copy_file_check <- function(fn, path_dir_from) {
  # Validate inputs - allow empty fn vector
  .assert_chr_min(fn, required = TRUE)
  .assert_string(path_dir_from, required = TRUE)

  if (.is_len_0(fn)) {
    return(invisible(FALSE))
  }
  # The transfer already validated relative names. A leading ~ is literal.
  any(file.exists(file.path(path_dir_from, fn)))
}

.dir_copy_file_tree <- function(fn, path_dir_to) {
  # copy the required directory tree across

  # Validate inputs - allow empty fn vector
  .assert_chr_min(fn, required = TRUE)
  .assert_string(path_dir_to, required = TRUE)

  .path_join_remote(path_dir_to, fn)
  dirname(fn) |>
    setdiff(c(".", "..")) |>
    unique() |>
    vapply(
      function(x) file.path(path_dir_to, x),
      character(1)
    ) |>
    stats::setNames(NULL) |>
    .dir_filter_removable(path_dir_to) |>
    .dir_create()
  invisible(TRUE)
}

.dir_copy_tree <- function(path_dir_from, path_dir_to) {
  dirs <- .dir_move_entries(path_dir_from)$dirs
  .dir_transfer_check(path_dir_from, path_dir_to, character(), dirs)
  fs::dir_create(file.path(path_dir_to, dirs))
  invisible(TRUE)
}

# fs lists links as entries, without walking linked directories.
.dir_move_entries <- function(from, dir_exc = NULL, fn_exc = NULL) {
  .path_check_no_links(from)
  entries <- fs::dir_info(from, recurse = TRUE, all = TRUE, follow = FALSE)
  names <- as.character(fs::path_rel(entries$path, from))
  dirs <- names[entries$type == "directory"] |> .path_filter_spec(dir_exc)
  files <- names[entries$type != "directory"] |>
    .path_filter_spec(dir_exc) |>
    .path_filter_spec(fn_exc) |>
    .path_filter_spec_add_back_file(from, dir_exc)
  if (!all(files %in% names[entries$type == "file"])) {
    stop("Refusing to move a link or special file.", call. = FALSE)
  }
  list(files = files, dirs = dirs)
}

.dir_move <- function(
  path_dir_from,
  path_dir_to,
  dir_exc = NULL,
  fn_exc = NULL,
  clear = FALSE
) {
  entries <- .dir_move_entries(path_dir_from, dir_exc, fn_exc)
  targets <- .dir_transfer_check(
    path_dir_from,
    path_dir_to,
    entries$files,
    entries$dirs,
    clear
  )
  if (clear) {
    .dir_clear(path_dir_to)
  }
  .dir_create(path_dir_to)
  if (
    is.null(dir_exc) &&
      is.null(fn_exc) &&
      .dir_move_no_exc(path_dir_from, path_dir_to)
  ) {
    return(invisible(TRUE))
  }
  .dir_move_selected(entries, targets, path_dir_from, path_dir_to)
}

.dir_move_selected <- function(entries, targets, path_dir_from, path_dir_to) {
  fs::dir_create(file.path(path_dir_to, entries$dirs))
  if (length(targets)) {
    fs::file_move(file.path(path_dir_from, entries$files), targets)
  }
  # Retain any excluded files and their parents. Remove only emptied folders,
  # children first, treating each path literally.
  for (dir in rev(sort(entries$dirs, method = "radix"))) {
    original <- file.path(path_dir_from, dir)
    if (!length(list.files(original, all.files = TRUE, no.. = TRUE))) {
      unlink(original, recursive = TRUE, expand = FALSE)
    }
  }
  invisible(TRUE)
}

.dir_move_no_exc <- function(path_dir_from, path_dir_to) {
  # Ensure destination parent exists for the rename attempt
  if (.is_same_filesystem(path_dir_from, path_dir_to)) {
    dir_already_exists <- dir.exists(path_dir_to)
    dir_non_empty <- dir_already_exists &&
      length(list.files(path_dir_to, all.files = TRUE, no.. = TRUE)) > 0L
    if (dir_non_empty) {
      .cli_debug(
        "Moving entries individually because {path_dir_to} already contains files"
      )
      return(invisible(FALSE))
    } else if (dir_already_exists) {
      unlink(path_dir_to, recursive = TRUE, expand = FALSE)
    }
    .dir_create(dirname(path_dir_to))
    res <- tryCatch(
      {
        # file.rename will actually move just contents across,
        # whereas fs::file_move will copy the base name
        # of the directory as well, e.g.
        # fs::file_move("A", "B") results in B/A/*
        # whereas file.rename("A", "B") results in B/*
        res_inner <- file.rename(path_dir_from, path_dir_to)
        .dir_create(path_dir_from)
        invisible(res_inner)
      },
      error = function(e) {
        .cli_debug(
          "Could not rename {path_dir_from} to {path_dir_to}: {conditionMessage(e)}"
        )
        invisible(FALSE)
      }
    )
    if (isTRUE(res)) {
      .cli_debug("Moved directory {path_dir_from} to {path_dir_to}")
      return(invisible(TRUE))
    }
    .cli_debug("Moving entries individually after the directory rename failed")
  } else {
    .cli_debug(
      "Moving entries individually because {path_dir_from} and {path_dir_to}",
      "do not share a known filesystem"
    )
  }
  invisible(FALSE)
}

.dir_move_file <- function(
  fn = NULL,
  path_dir_from,
  path_dir_to,
  dir_exc = NULL,
  fn_exc = NULL
) {
  .assert_string(path_dir_from, TRUE)
  if (is.null(fn)) {
    fn <- .dir_move_entries(path_dir_from, dir_exc, fn_exc)$files
  } else {
    .path_join_remote(path_dir_from, fn)
    fn <- fn[fs::is_file(file.path(path_dir_from, fn), follow = FALSE)] |>
      .path_filter_spec(dir_exc) |>
      .path_filter_spec(fn_exc)
  }
  if (!length(fn)) {
    return(invisible(FALSE))
  }
  targets <- .dir_transfer_check(path_dir_from, path_dir_to, fn)
  fs::dir_create(unique(dirname(targets)))
  fs::file_move(file.path(path_dir_from, fn), targets)
  .cli_debug(
    "Moved files from {path_dir_from} to {path_dir_to} ({length(fn)} total)"
  )
  invisible(TRUE)
}

.path_filter_spec_add_back_file <- function(fn, path_dir, path_exc) {
  # Validate inputs - allow empty fn vector
  .assert_chr_min(fn, required = TRUE)
  .assert_string(path_dir, required = TRUE)

  if (is.null(path_exc)) {
    return(fn)
  }

  .assert_chr(path_exc, required = TRUE)

  # A directory exclusion whose literal name is a file keeps that file.
  existing <- file.path(path_dir, path_exc)
  union(fn, path_exc[file.exists(existing) & !dir.exists(existing)])
}

.dir_move_dir <- function(
  path_dir = NULL,
  path_dir_from,
  path_dir_to,
  dir_exc
) {
  .assert_string(path_dir_from, TRUE)
  entries <- .dir_move_entries(path_dir_from, dir_exc)
  if (!is.null(path_dir)) {
    .path_join_remote(path_dir_from, path_dir)
    selected <- rep(FALSE, length(entries$dirs))
    for (dir in path_dir) {
      selected <- selected |
        entries$dirs == dir |
        startsWith(entries$dirs, paste0(dir, "/"))
    }
    entries$dirs <- entries$dirs[selected]
  }
  if (!length(entries$dirs)) {
    return(invisible(FALSE))
  }
  entries$files <- entries$files[dirname(entries$files) %in% entries$dirs]
  targets <- .dir_transfer_check(
    path_dir_from,
    path_dir_to,
    entries$files,
    entries$dirs
  )
  .dir_move_selected(entries, targets, path_dir_from, path_dir_to)
}

.is_same_filesystem <- function(path1, path2, follow_symlinks = TRUE) {
  stopifnot(requireNamespace("fs", quietly = TRUE))

  # Prefer "follow = TRUE" if you care
  # about the target rather than the symlink itself
  i1 <- fs::file_info(path1, follow = follow_symlinks, fail = TRUE)
  i2 <- fs::file_info(path2, follow = follow_symlinks, fail = TRUE)

  # Same filesystem ⇔ same device id
  isTRUE(i1$device_id == i2$device_id)
}

.path_resolve_root <- function(path) {
  # Gracefully handle NULLs often returned by YAML getters
  if (is.null(path)) {
    return(NULL)
  }

  # If it's already absolute, leave it alone
  if (all(fs::is_absolute_path(path))) {
    return(path)
  }

  # Otherwise, anchor it firmly to the project root
  .path_get(path)
}

# Resolve existing ancestors even when the final directory does not exist yet.
.path_resolve_links <- function(
  path,
  allow_broken = FALSE,
  follow_missing = FALSE,
  seen = character()
) {
  if (file.exists(path)) {
    # Windows can report a dangling directory link as existing.
    real <- tryCatch(fs::path_real(path), ENOENT = function(e) {
      if (!allow_broken || !fs::link_exists(path)) {
        stop(e)
      }
      NULL
    })
    if (!is.null(real)) return(as.character(real))
  }
  parent <- dirname(path)
  if (parent == path) {
    return(as.character(path))
  }
  # A read-only conflict check can ask where a currently dangling input
  # would point if the proposed file or directory were created.
  if ((!allow_broken || follow_missing) && fs::link_exists(path)) {
    if (!allow_broken) {
      stop("Broken link: ", path, call. = FALSE)
    }
    if (path %in% seen || length(seen) >= 40L) {
      stop("Too many symbolic links: ", path, call. = FALSE)
    }
    target <- as.character(fs::link_path(path))
    if (!fs::is_absolute_path(target) || startsWith(target, "~")) {
      target <- file.path(parent, target)
    }
    return(.path_resolve_links(target, TRUE, TRUE, c(seen, path)))
  }
  base <- .path_resolve_links(parent, allow_broken, follow_missing, seen)
  resolved <- file.path(base, basename(path))
  if (follow_missing) as.character(fs::path_norm(resolved)) else resolved
}

.path_can_relativise <- function(path, root = .path_get()) {
  # Compare the filesystem roots, including the share name for UNC paths.
  roots <- lapply(fs::path_split(fs::path_abs(c(path, root))), function(parts) {
    if (startsWith(parts[1L], "//")) parts[1:2] else parts[1L]
  })
  identical(tolower(roots[[1L]]), tolower(roots[[2L]]))
}

# Whether each relative path, as a remote or manifest supplied it, stays inside
# the directory it is joined to: no absolute or drive paths, backslashes, `.`
# or `..` segments or empty segments.
.path_rel_is_safe <- function(paths, windows = .Platform$OS.type == "windows") {
  safe <- !is.na(paths) &
    nzchar(paths) &
    !grepl(
      "^/|^[A-Za-z]:|\\\\|(^|/)\\.{1,2}(/|$)|//|/$",
      paths
    )
  if (windows) {
    safe <- safe &
      !grepl('[:*?"<>|[:cntrl:]]|[. ](/|$)', paths) &
      !.path_windows_device(paths)
  }
  safe
}

.path_windows_device <- function(paths) {
  grepl(
    "(?i)(^|/)(CON|PRN|AUX|NUL|CONIN\\$|CONOUT\\$|CLOCK\\$|(COM|LPT)[1-9\u00b9\u00b2\u00b3]) *(\\.|/|$)",
    paths,
    perl = TRUE
  )
}

# Join remote-supplied relative paths to a local directory, refusing any that
# would escape it.
.path_join_remote <- function(path_dir, paths, class = NULL) {
  paths <- as.character(paths)
  unsafe <- !.path_rel_is_safe(paths)
  if (any(unsafe)) {
    stop(
      "Unsafe path from a remote: '",
      paths[unsafe][[1L]],
      "'",
      call. = FALSE,
      class = class
    )
  }
  .path_check_no_links(path_dir, paths, class = class)
  file.path(path_dir, paths)
}

# Refuse to change files through a link: the directory itself and every
# directory and file below it used by the operation must not be a symbolic link.
.path_check_no_links <- function(path_dir, paths = character(), class = NULL) {
  dirs <- c(path_dir, file.path(path_dir, paths))
  parents <- setdiff(dirname(paths), ".")
  while (length(parents)) {
    dirs <- c(dirs, file.path(path_dir, parents))
    parents <- setdiff(dirname(parents), c(".", parents))
  }
  linked <- dirs[fs::link_exists(dirs)]
  if (length(linked)) {
    stop(
      "Refusing to change files through the link ",
      linked[[1L]],
      call. = FALSE,
      class = class
    )
  }
  invisible(TRUE)
}
