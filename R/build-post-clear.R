.build_clear_post_final <- function(output_run, clear_output) {
  .dir_check_overlaps()
  .files_check()
  # clear final directories, in preparation
  # for the next build
  if (!output_run || !.build_clear_post_final_check(clear_output)) {
    return(invisible(FALSE))
  }

  key <- .build_clear_post_key()
  label_vec <- .yml_dir_get_label_clear(NULL)

  for (x in label_vec) {
    path_to_clear <- projr_path_get_dir(x, staged = FALSE, create = FALSE)
    .cli_debug("Clearing {path_to_clear}")
    .build_clear_post_dir(x, path_to_clear)
    .build_clear_post_state[[key]][[x]] <- NULL
  }
  before <- .build_clear_post_state[[key]][["files-output-stamps"]]
  now <- .build_files_stamps(names(before) %||% character())
  .build_files_clear(
    names(now)[which(now == before[names(now)])] %||% character()
  )
  .build_clear_post_forget(key)

  invisible(TRUE)
}

# Files in the final output directories before the scripts ran, per build.
.build_clear_post_state <- new.env(parent = emptyenv())

.build_clear_post_key <- function() {
  paste0("run-", Sys.getenv("PROJR_BUILD_UUID"))
}

.build_clear_post_forget <- function(key) {
  if (exists(key, envir = .build_clear_post_state, inherits = FALSE)) {
    rm(list = key, envir = .build_clear_post_state)
  }
}

# Use metadata to select candidates and compare links by their targets.
.build_clear_post_files <- function(path_dir) {
  if (!dir.exists(path_dir)) {
    return(character())
  }
  files <- fs::dir_ls(
    path_dir,
    all = TRUE,
    recurse = TRUE,
    type = c("file", "symlink")
  )
  if (!length(files)) {
    return(character())
  }
  info <- file.info(files, extra_cols = FALSE)
  links <- fs::is_link(files)
  # Millisecond precision: full-precision doubles of the same timestamp can
  # differ between calls (x87 registers on 32-bit Windows).
  metadata <- paste(info$size, sprintf("%.3f", as.numeric(info$mtime)))
  stamp <- paste("file", metadata)
  if (any(links)) {
    stamp[links] <- paste("link", metadata[links], fs::link_path(files[links]))
  }
  # Key by the path inside the directory: on Windows the same folder can be
  # spelled with a short (8.3) or long name before and after the build.
  stats::setNames(stamp, as.character(fs::path_rel(files, path_dir)))
}

.build_clear_post_hashes <- function(path_dir, files) {
  regular <- names(files)[startsWith(files, "file ")]
  paths <- stats::setNames(.hash_path_join(path_dir, regular), regular)
  # Keep files whose contents we cannot read.
  .hash_file(paths[file.access(paths, 4L) == 0L])
}

.build_clear_post_record <- function(label) {
  key <- .build_clear_post_key()
  path_dir <- projr_path_get_dir(label, staged = FALSE, create = FALSE)
  .dir_clear_check(path_dir)
  .build_check_clear_raw_overlap(path_dir, paste("output directory", label))
  state <- .build_clear_post_state[[key]] %||% list()
  files <- .build_clear_post_files(path_dir)
  state[[label]] <- list(
    files = files,
    hashes = .build_clear_post_hashes(path_dir, files)
  )
  .build_clear_post_state[[key]] <- state
  invisible(TRUE)
}

# Remove the files that were in the final directory before the build and are
# unchanged. Files the build wrote or rewrote there stay. Without a record,
# clear everything.
.build_clear_post_dir <- function(label, path_dir) {
  before <- .build_clear_post_state[[.build_clear_post_key()]][[label]]
  if (!dir.exists(path_dir) || (!is.null(before) && !length(before$files))) {
    return(invisible(FALSE))
  }
  .build_check_clear_raw_overlap(path_dir, paste("output directory", label))
  if (is.null(before)) {
    return(.dir_clear_build(path_dir))
  }
  if (!.path_write_allowed(path_dir, "clear")) {
    cli::cli_warn(
      "Not clearing {.path {path_dir}}: it is outside the project and not approved (see {.fn projr_path_allow})."
    )
    return(invisible(FALSE))
  }
  .dir_clear_check(path_dir)
  now <- .build_clear_post_files(path_dir)
  common <- intersect(names(now), names(before$files))
  candidates <- now[common][now[common] == before$files[common]]
  hashes <- .build_clear_post_hashes(path_dir, candidates)
  stale <- c(
    names(candidates)[startsWith(candidates, "link ")],
    names(hashes)[which(hashes == before$hashes[names(hashes)])]
  )
  if (!length(stale)) {
    return(invisible(FALSE))
  }
  stale <- .hash_path_join(path_dir, stale)
  unlink(stale, force = TRUE, expand = FALSE)
  # Remove folders the stale files leave empty, deepest first.
  dirs <- unique(dirname(stale))
  dirs <- dirs[dirs != path_dir & fs::path_has_parent(dirs, path_dir)]
  for (dir in dirs[order(nchar(dirs), decreasing = TRUE)]) {
    while (
      dir != path_dir &&
        dir.exists(dir) &&
        !length(list.files(dir, all.files = TRUE, no.. = TRUE))
    ) {
      unlink(dir, recursive = TRUE, expand = FALSE)
      dir <- dirname(dir)
    }
  }
  invisible(TRUE)
}

.build_clear_post_final_check <- function(clear_output) {
  # only clear final directories if
  # we are clearing after build (i.e. we
  # cleared "conservatively") in an output_run (i.e. if we
  # are going to copy across )
  clear_output == "post"
}

# clear old temporary output directories
# ---------------------------------------
.build_clear_old <- function(output_run, clear_old_builds) {
  if (!.build_clear_old_check(clear_old_builds)) {
    return(invisible(FALSE))
  }
  switch(
    as.character(output_run),
    "FALSE" = .build_clear_old_dev(),
    "TRUE" = .build_clear_old_output()
  )
}

.build_clear_old_check <- function(clear_old_builds) {
  invisible(clear_old_builds)
}

.build_clear_old_unprotected <- function(paths) {
  .staging_check_caches()
  protected <- vapply(
    paths,
    function(path) {
      if (fs::link_exists(path)) {
        return(TRUE)
      }
      resolved <- .path_resolve_links(.path_resolve_root(path))
      raw <- .build_clear_raw_conflict(resolved)
      if (length(raw)) {
        .cli_info(
          "Keeping {path} because it overlaps raw input {names(raw)} at {raw}."
        )
        return(TRUE)
      }
      store <- tryCatch(
        .path_find_cas_overlap(resolved),
        EACCES = function(e) NA_character_,
        EPERM = function(e) NA_character_
      )
      if (anyNA(store)) {
        .cli_info(
          "Keeping {path} because it could not be checked for a CAS store."
        )
        return(TRUE)
      }
      if (!length(store)) {
        return(FALSE)
      }
      .cli_info(
        "Keeping {path} because it overlaps the CAS store at {store}.",
        "Move the store to a separate directory to clear this build folder."
      )
      TRUE
    },
    logical(1L)
  )
  paths[!protected]
}

.build_clear_old_dev <- function() {
  current <- .path_resolve_root(.dir_get_staging(profile = NULL))
  path_dir <- dirname(current)
  if (!dir.exists(path_dir) || !nzchar(path_dir)) {
    return(invisible(FALSE))
  }
  .path_write_require(path_dir, "clear build folders in")
  path_dir_vec <- path_dir |>
    .dir_ls(recursive = FALSE) |>
    .dir_build_version_dirs() |>
    setdiff(basename(current))
  if (.is_len_0(path_dir_vec)) {
    return(invisible(FALSE))
  }
  # Convert relative paths to full paths
  path_dir_vec_full <- .build_clear_old_unprotected(file.path(
    path_dir,
    path_dir_vec
  ))
  if (!length(path_dir_vec_full)) {
    return(invisible(TRUE))
  }
  .cli_debug(
    "Removing {length(path_dir_vec_full)} previous development build directories"
  )
  .dir_rm(path_dir_vec_full)
  invisible(TRUE)
}

.build_clear_old_output <- function() {
  path_dir <- .dir_get_staging(profile = NULL) |>
    .path_resolve_root() |>
    dirname()
  if (!dir.exists(path_dir) || !nzchar(path_dir)) {
    return(invisible(FALSE))
  }
  .path_write_require(path_dir, "clear build folders in")
  dir_vec <- path_dir |>
    .dir_ls(recursive = FALSE) |>
    .dir_build_version_dirs()
  dirs <- .build_clear_old_unprotected(file.path(path_dir, dir_vec))
  if (!length(dirs)) {
    return(invisible(TRUE))
  }
  .cli_debug("Removing {length(dirs)} staging directories")
  unlink(
    dirs,
    recursive = TRUE,
    force = TRUE,
    expand = FALSE
  )
  invisible(TRUE)
}
