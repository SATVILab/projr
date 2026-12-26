# clear
# -----------------

.build_check_writable_paths <- function(clear_output) {
  .analysis_library_check(.analysis_library())
  stage <- .dir_get_staging(profile = NULL)
  .build_check_clear_raw_overlap(stage, "build staging directory")
  .path_check_cas_write(
    stage,
    "the build staging directory"
  )
  for (label in .yml_dir_get_label_clear(NULL)) {
    path <- projr_path_get_dir(label, staged = FALSE, create = FALSE)
    if (clear_output != "never") {
      .build_check_clear_raw_overlap(path, paste("output directory", label))
      if (.dir_clear_check(path)) {
        next
      }
    }
    .path_check_cas_write(
      path,
      paste("output directory", label),
      fail = clear_output != "never"
    )
  }
  invisible(NULL)
}

.build_clear_raw_conflict <- function(
  path,
  reserved = character(),
  files = .yml_files_get(),
  follow_missing = FALSE
) {
  for (label in .yml_dir_get_label_raw(NULL)) {
    input <- .path_resolve_links(
      .path_resolve_root(.dir_get(label, staged = FALSE)),
      allow_broken = TRUE,
      follow_missing = follow_missing
    )
    if (length(reserved) && any(.path_within(input, reserved))) {
      next
    }
    if (.path_resolved_overlap(input, path)) {
      return(stats::setNames(input, label))
    }
  }
  for (label in names(files)[.files_class(names(files)) == "raw"]) {
    inputs <- file.path(.path_get(), unname(files[[label]]$paths))
    hits <- inputs[.path_within(tolower(inputs), tolower(path))]
    for (keep in reserved) {
      hits <- hits[!.path_within(hits, keep)]
    }
    if (length(hits)) return(stats::setNames(hits[[1L]], label))
  }
  character()
}

.build_check_clear_raw_overlap <- function(path, description) {
  path <- .path_resolve_links(.path_resolve_root(path), allow_broken = TRUE)
  raw <- .build_clear_raw_conflict(path)
  if (length(raw)) {
    stop(
      "Cannot clear ",
      description,
      " (",
      path,
      "): it overlaps raw input ",
      names(raw),
      " (",
      raw,
      "). Configure a separate directory.",
      call. = FALSE
    )
  }
  .path_check_direct_inputs(path, "clear")
  invisible(NULL)
}

.build_pre_clear_approval <- function(output_run, clear_output) {
  stage <- .path_resolve_root(.dir_get_staging(profile = NULL))
  if (output_run || .yml_dev_get_clear_old_builds(NULL)) {
    .path_write_require(dirname(stage), "clear build folders in")
  } else if (dir.exists(stage)) {
    .path_write_require(stage, "clear build folders in")
  }
  if (output_run && clear_output != "never") {
    for (label in .yml_dir_get_label_clear(NULL)) {
      path <- projr_path_get_dir(label, staged = FALSE, create = FALSE)
      # Declining leaves an external directory uncleared, as before.
      if (dir.exists(path)) .path_write_allowed(path, "clear")
    }
  }
  invisible(NULL)
}

.build_clear_pre <- function(output_run, clear_output, clear_staging = TRUE) {
  .dir_check_overlaps()
  .files_check()
  # Hooks may have redirected the staging folder.
  .analysis_library_check(.build_user_state$current$r$library)
  stage <- .dir_get_staging(profile = NULL)
  .build_check_clear_raw_overlap(stage, "build staging directory")
  # output directories
  if (output_run) {
    .build_clear_pre_output(clear_output)
    if (clear_output == "pre") {
      .build_files_clear(.build_files_outputs())
    }
    if (clear_output == "post") {
      state <- .build_clear_post_state[[.build_clear_post_key()]] %||% list()
      state[[
        "files-output-stamps"
      ]] <- .build_files_stamps(.build_files_outputs())
      .build_clear_post_state[[.build_clear_post_key()]] <- state
    }
  }
  # Production staging keeps the existing cleanup policy; only development
  # builds can retain staging directories between invocations.
  .dir_clear_pre_staging(if (output_run) TRUE else clear_staging)
  invisible(TRUE)
}

.dir_clear_pre_staging <- function(clear_staging = TRUE) {
  dir <- .path_resolve_root(.dir_get_staging(profile = NULL))
  if (dir.exists(dir)) {
    .path_write_require(dir, "clear build folders in")
  }
  if (isTRUE(clear_staging)) {
    return(.dir_clear_dir(dir, dir_exc = "old"))
  }
  # Hooks may have moved or redirected the build directory. Recheck all
  # protections even when retaining it for scripts to write to.
  if (!.dir_clear_check(dir)) {
    return(invisible(FALSE))
  }
  if (isFALSE(clear_staging) || !length(clear_staging)) {
    return(invisible(FALSE))
  }
  .staging_clear_selected(dir, clear_staging)
}

.build_clear_pre_output <- function(clear_output) {
  # clear all the output directories
  # to which the user may be saving.
  # if clearing beforehand, then this is
  # the temporary and final output directories.
  # if clearing afterwards, then this is just
  # the final output directories (as
  # we assume the user knows the final output
  # directories will be cleared before
  # copying stuff across).
  if (clear_output == "never") {
    return(invisible(FALSE))
  }
  # Package data can also contain source datasets maintained by hand.
  label_vec <- .yml_dir_get_label_clear(NULL)
  for (i in seq_along(label_vec)) {
    .build_clear_pre_output_label(label_vec[[i]], clear_output)
  }
  invisible(TRUE)
}

.build_clear_pre_output_label <- function(label, clear_output) {
  projr_path_get_dir(label, staged = TRUE, create = FALSE) |>
    .dir_clear_build()
  if (clear_output == "post") {
    # Remember what the final directory holds now, so clearing after the
    # build keeps what scripts write there directly.
    .build_clear_post_record(label)
  }
  if (clear_output == "pre") {
    # clear final directories, as if we are clearing
    # beforehand we are allowing user to save there
    # directly.
    # but we also clear the staged directories
    # because the user might be using them
    path <- projr_path_get_dir(label, staged = FALSE, create = FALSE)
    .build_check_clear_raw_overlap(path, paste("output directory", label))
    .dir_clear_build(path)
  }
  invisible(TRUE)
}
