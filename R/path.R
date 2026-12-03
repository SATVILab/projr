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

# A default config inside .projr/config belongs to the surrounding project.
.projr_root_criterion <- rprojroot::root_criterion(
  function(path) {
    is_config_dir <- basename(path) == "config" &&
      basename(dirname(path)) %in% c(".projr", "_projr")
    (!is_config_dir && utils::file_test("-f", file.path(path, "_projr.yml"))) ||
      any(utils::file_test(
        "-f",
        file.path(
          path,
          c(".projr/config", "_projr/config"),
          rep(c("_projr.yml", "default.yml"), each = 2L)
        )
      ))
  },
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

# random directory in temp
.dir_create_tmp_random <- function() {
  path_dir <- .dir_get_tmp_random_path()
  while (dir.exists(path_dir)) {
    path_dir <- .dir_get_tmp_random_path()
  }
  .dir_create(path_dir)
  path_dir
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
  for (i in seq_along(path)) {
    .assert_path_not_file(path[[i]])
    if (!dir.exists(path[[i]])) {
      next
    }
    unlink(path[[i]], recursive = TRUE)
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
  root <- fs::path_real(.path_get())
  if (.path_can_relativise(root, target) && fs::path_has_parent(root, target)) {
    stop(
      "Cannot clear the entire project or a directory containing it: ",
      target,
      call. = FALSE
    )
  }
  if (nzchar(Sys.readlink(path_dir))) {
    stop("Refusing to clear through the link ", path_dir, call. = FALSE)
  }
  # Build folders (`.projr/v<version>/`) may be cleared; project state may not.
  protected <- .path_get(c(
    ".git",
    file.path(".projr", c("config", "manifests", "logs", "source", "stages")),
    file.path(".projr", "recovery"),
    "_projr",
    "renv"
  ))
  protected <- protected[file.exists(protected)]
  if (
    length(protected) &&
      any(
        fs::path_has_parent(fs::path_real(protected), target) |
          fs::path_has_parent(target, fs::path_real(protected))
      )
  ) {
    stop(
      "Cannot clear a directory overlapping project state: ",
      target,
      call. = FALSE
    )
  }
  invisible(TRUE)
}

# Clear a configured output or docs directory before or after a build. A
# configuration can name any path, so leave directories outside the checkout
# alone rather than deleting files there.
.dir_clear_build <- function(path_dir) {
  if (!dir.exists(path_dir)) {
    return(invisible(FALSE))
  }
  target <- fs::path_real(path_dir)
  root <- fs::path_real(.path_get())
  if (
    !.path_can_relativise(root, target) || !fs::path_has_parent(target, root)
  ) {
    cli::cli_warn(
      "Not clearing {.path {path_dir}}: it is outside the project. Clear it yourself if needed."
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
  .dir_clear(path_dir_to)
  .dir_copy(path_dir_from, path_dir_to, dir_exc = dir_exc)
}

# make second directory exactly like first,
# whilst removing contents from first
.dir_move_exact <- function(
  path_dir_from,
  path_dir_to,
  dir_exc = NULL,
  fn_exc = NULL
) {
  # Clear destination directory first
  .dir_clear(path_dir_to)

  # Moving files and directories
  .dir_move(
    path_dir_from = path_dir_from,
    path_dir_to = path_dir_to,
    dir_exc = dir_exc,
    fn_exc = fn_exc
  )
}

# copy across, retaining relative paths
.dir_copy <- function(
  path_dir_from,
  path_dir_to,
  dir_exc = NULL,
  fn_exc = NULL
) {
  .assert_string(path_dir_from, TRUE)
  .assert_string(path_dir_to, TRUE)
  .assert_chr(dir_exc)
  .assert_chr(fn_exc)
  .file_ls(path_dir_from) |>
    .path_filter_spec(dir_exc) |>
    .path_filter_spec(fn_exc) |>
    .path_filter_spec_add_back_file(path_dir_from, dir_exc) |>
    .dir_copy_file(path_dir_from, path_dir_to)
  # .dir_copy_tree(
  #   path_dir_from = path_dir_from, path_dir_to = path_dir_to
  # )
  invisible(TRUE)
}

.dir_copy_exact_file <- function(fn, path_dir_from, path_dir_to) {
  # mimick files while preserving their
  # relative paths within a particular directory
  .dir_clear(path_dir_to)
  .dir_copy_file(fn, path_dir_from, path_dir_to)
}

.dir_copy_file <- function(fn, path_dir_from, path_dir_to) {
  # relative paths within a particular directory

  # Validate inputs - allow empty fn vector
  .assert_chr_min(fn, required = TRUE)
  .assert_string(path_dir_from, required = TRUE)
  .assert_string(path_dir_to, required = TRUE)

  if (!.dir_copy_file_check(fn, path_dir_from)) {
    return(invisible(FALSE))
  }
  .dir_create(path_dir_to)
  # ensure relevant directories are available
  .dir_copy_file_tree(fn, path_dir_to)
  fs::file_copy(
    file.path(path_dir_from, fn) |> .path_force_abs(),
    file.path(path_dir_to, fn) |> .path_force_abs(),
    overwrite = TRUE
  )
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
  .path_force_abs(fn, path_dir_from) |>
    .file_filter_exists() |>
    .is_len_pos()
}

.dir_copy_file_tree <- function(fn, path_dir_to) {
  # copy the required directory tree across

  # Validate inputs - allow empty fn vector
  .assert_chr_min(fn, required = TRUE)
  .assert_string(path_dir_to, required = TRUE)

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
  path_dir_from_vec_tree <- list.dirs(
    path_dir_from,
    recursive = TRUE,
    full.names = FALSE
  ) |>
    setdiff("")
  path_dir_to_vec_tree <- file.path(path_dir_to, path_dir_from_vec_tree)
  .dir_create(path_dir_to_vec_tree)
  for (i in seq_along(path_dir_to_vec_tree)) {
    .dir_create(path_dir_to_vec_tree[[i]])
  }
  invisible(TRUE)
}

.dir_move <- function(
  path_dir_from,
  path_dir_to,
  dir_exc = NULL,
  fn_exc = NULL
) {
  .dir_create(path_dir_to)
  if (is.null(dir_exc) && is.null(fn_exc)) {
    res <- .dir_move_no_exc(
      path_dir_from = path_dir_from,
      path_dir_to = path_dir_to
    )
    if (isTRUE(res)) {
      return(invisible(TRUE))
    }
  }

  .dir_move_file(
    path_dir_from = path_dir_from,
    path_dir_to = path_dir_to,
    dir_exc = dir_exc,
    fn_exc = fn_exc
  )
  .dir_move_dir(
    path_dir_from = path_dir_from,
    path_dir_to = path_dir_to,
    dir_exc = dir_exc
  )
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
  .assert_string(path_dir_from)

  if (is.null(fn)) {
    fn <- .file_ls(path_dir_from) |>
      .path_filter_spec(dir_exc) |>
      .path_filter_spec(fn_exc) |>
      .path_filter_spec_add_back_file(path_dir_from, dir_exc)
  } else {
    .assert_chr_min(fn)
    fn <- file.path(path_dir_from, fn) |>
      .file_filter_exists() |>
      .file_filter_dir_non() |>
      .path_force_rel(path_dir_from) |>
      .path_filter_spec(dir_exc) |>
      .path_filter_spec(fn_exc) |>
      .path_filter_spec_add_back_file(path_dir_from, dir_exc)
  }

  if (.is_len_0(fn)) {
    return(invisible(FALSE))
  }

  .assert_string(path_dir_to, TRUE)
  .dir_copy_file_tree(fn, path_dir_to)
  .assert_string(path_dir_to)
  fs::file_move(
    fn |> .path_force_abs(path_dir_from),
    fn |> .path_force_abs(path_dir_to)
  ) |>
    invisible()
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

  # Check if the excluded path exists as a non-directory file
  exc_path <- file.path(path_dir, path_exc)
  if (length(.file_filter_dir_non(exc_path)) > 0) {
    # Return relative path, not absolute
    fn <- c(fn, path_exc)
  }
  fn
}

.dir_move_dir <- function(
  path_dir = NULL,
  path_dir_from,
  path_dir_to,
  dir_exc
) {
  .assert_string(path_dir_from)

  if (is.null(path_dir)) {
    path_dir <- .dir_ls(path_dir_from) |>
      .path_filter_spec(dir_exc) |>
      .path_filter_spec_add_back_file(path_dir_from, dir_exc)
  } else {
    .assert_chr_min(path_dir)
    path_dir <- file.path(path_dir_from, path_dir) |>
      .file_filter_exists() |>
      .file_filter_dir() |>
      .path_force_rel(path_dir_from) |>
      .path_filter_spec(dir_exc) |>
      .path_filter_spec_add_back_file(path_dir_from, dir_exc)
  }

  if (.is_len_0(path_dir)) {
    return(invisible(FALSE))
  }

  path_vec_to <- path_dir |> .path_force_abs(path_dir_to)
  path_vec_to_exists_non_ind <- !dir.exists(path_vec_to)

  if (any(path_vec_to_exists_non_ind)) {
    .dir_create(path_vec_to[path_vec_to_exists_non_ind])
  }

  unlink(
    file.path(path_dir_from, path_dir),
    recursive = TRUE
  ) |>
    invisible()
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
.path_resolve_links <- function(path, allow_broken = FALSE) {
  if (file.exists(path)) {
    return(as.character(fs::path_real(path)))
  }
  if (!allow_broken && fs::link_exists(path)) {
    stop("Broken link: ", path, call. = FALSE)
  }
  parent <- dirname(path)
  if (parent == path) {
    return(as.character(path))
  }
  file.path(.path_resolve_links(parent, allow_broken), basename(path))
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
.path_rel_is_safe <- function(paths) {
  !is.na(paths) &
    nzchar(paths) &
    !grepl(
      "^/|^[A-Za-z]:|\\\\|(^|/)\\.{1,2}(/|$)|//|/$",
      paths
    )
}

# Join remote-supplied relative paths to a local directory, refusing any that
# would escape it.
.path_join_remote <- function(path_dir, paths) {
  paths <- as.character(paths)
  unsafe <- !.path_rel_is_safe(paths)
  if (any(unsafe)) {
    stop(
      "Unsafe path from a remote: '",
      paths[unsafe][[1L]],
      "'",
      call. = FALSE
    )
  }
  file.path(path_dir, paths)
}

# Refuse to change files through a link: the directory itself and every
# directory between it and the files must not be a symbolic link.
.path_check_no_links <- function(path_dir, paths = character()) {
  dirs <- path_dir
  for (path in unique(dirname(paths[dirname(paths) != "."]))) {
    parts <- strsplit(path, "/", fixed = TRUE)[[1L]]
    for (i in seq_along(parts)) {
      dirs <- c(
        dirs,
        file.path(path_dir, paste(parts[seq_len(i)], collapse = "/"))
      )
    }
  }
  dirs <- unique(dirs)
  linked <- dirs[nzchar(Sys.readlink(dirs))]
  if (length(linked)) {
    stop(
      "Refusing to change files through the link ",
      linked[[1L]],
      call. = FALSE
    )
  }
  invisible(TRUE)
}
