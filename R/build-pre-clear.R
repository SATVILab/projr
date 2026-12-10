# clear
# -----------------

.build_check_writable_paths <- function(clear_output) {
  stage <- .dir_get_cache_auto_version(profile = NULL)
  .path_check_direct_inputs(stage, "write build files in")
  .path_check_cas_write(
    stage,
    "the build staging directory"
  )
  for (label in .yml_dir_get_label_output(NULL)) {
    path <- projr_path_get_dir(label, safe = FALSE, create = FALSE)
    if (clear_output != "never") {
      .build_check_clear_raw_overlap(label, path)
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

.build_check_clear_raw_overlap <- function(label, path) {
  raw <- .yml_dir_get_label_raw(NULL)
  if (!length(raw)) {
    return(invisible(NULL))
  }
  resolve <- function(path) {
    .path_resolve_links(.path_resolve_root(path), allow_broken = TRUE)
  }
  output <- resolve(path)
  for (input in raw) {
    input_path <- resolve(.dir_get(input, safe = FALSE))
    if (.path_resolved_overlap(input_path, output)) {
      stop(
        "Cannot clear output directory ",
        label,
        " (",
        output,
        "): it overlaps raw input ",
        input,
        " (",
        input_path,
        ").",
        call. = FALSE
      )
    }
  }
  .path_check_direct_inputs(output, "clear")
  invisible(NULL)
}

.build_clear_pre <- function(output_run, clear_output) {
  # output directories
  .build_clear_pre_output(clear_output)
  # never need to clear `docs` directories,
  # as we control where they're saved to.
  # entire projrect cache, except for `old` directory
  # which is what the above are saving to if they're
  # caching
  .dir_clear_pre_cache_version()
  invisible(TRUE)
}

.dir_clear_pre_cache_version <- function() {
  dir <- .dir_get_cache_auto_version(profile = NULL)
  if (dir.exists(dir)) {
    .path_write_require(dir, "clear build folders in")
  }
  .dir_clear_dir(dir, dir_exc = c("old", "docs"))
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
  label_vec <- .yml_dir_get_label_output(NULL)
  for (i in seq_along(label_vec)) {
    .build_clear_pre_output_label(label_vec[[i]], clear_output)
  }
  invisible(TRUE)
}

.build_clear_pre_output_label <- function(label, clear_output) {
  projr_path_get_dir(label, safe = TRUE, create = FALSE) |>
    .dir_clear_build()
  if (clear_output == "post") {
    # Remember what the final directory holds now, so clearing after the
    # build keeps what scripts write there directly.
    .build_clear_post_record(label)
  }
  if (clear_output == "pre") {
    # clear unsafe directories, as if we are clearing
    # beforehand we are allowing user to save there
    # directly.
    # but we also clear the safe directories
    # because the user might be using them
    path <- projr_path_get_dir(label, safe = FALSE, create = FALSE)
    .build_check_clear_raw_overlap(label, path)
    .dir_clear_build(path)
  }
  invisible(TRUE)
}

.build_clear_pre_docs <- function(clear_output) {
  if (clear_output %in% "never") {
    return(invisible(FALSE))
  }
  # clear docs folder
  if (!.build_clear_pre_docs_check(clear_output)) {
    return(invisible(FALSE))
  }
  switch(
    clear_output,
    # if we are clearing before building,
    # then we always save docs directly to
    # the final docs folder
    "pre" = .build_clear_pre_docs_unsafe(),
    # if we are clearing after building,
    # then we initially save to a temporary
    # location, and then copy
    # to the final location
    "post" = .build_clear_pre_docs_safe()
  )
  invisible(TRUE)
}

.build_clear_pre_docs_check <- function(clear_output) {
  # use the temporary directory if clearing afterwards,
  # and the final directory if clearing before
  path_docs <- projr_path_get_dir("docs", safe = clear_output == "post") |>
    normalizePath(winslash = "/")
  path_proj_root <- .path_get() |> normalizePath(winslash = "/")
  identical(path_docs, path_proj_root)
}

.build_clear_pre_docs_safe <- function() {
  projr_path_get_dir("docs", safe = TRUE, create = FALSE) |> .dir_clear()
}

.build_clear_pre_docs_unsafe <- function() {
  projr_path_get_dir("docs", safe = FALSE, create = FALSE) |> .dir_clear()
}
