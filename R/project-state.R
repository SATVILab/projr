# Both the parent (for atomic replacement) and the file (for in-place writes)
# must stay in the checkout, including when a component is a symbolic link.
.project_write_path <- function(path, root = .path_get()) {
  root <- as.character(fs::path_real(root))
  absolute <- as.character(path)
  relative <- !fs::is_absolute_path(absolute)
  absolute[relative] <- file.path(root, absolute[relative])
  resolved <- vapply(
    c(dirname(absolute), absolute),
    .path_resolve_links,
    character(1L)
  )
  if (
    any(
      !.path_within(resolved, root) |
        .path_within(resolved, file.path(root, ".git"))
    )
  ) {
    stop(
      "Refusing to write outside the project or into Git state: ",
      path,
      call. = FALSE
    )
  }
  .path_check_write_type(absolute)
  path
}

# In-place writes to a hard link would change every name for the same inode.
.path_check_write_type <- function(paths) {
  info <- fs::file_info(paths, follow = TRUE, fail = FALSE)
  unsafe <- !is.na(info$type) &
    (!info$type %in% c("file", "directory") |
      (info$type == "file" & info$hard_links > 1))
  if (any(unsafe, na.rm = TRUE)) {
    stop(
      "Refusing to write a hard-linked or special file: ",
      paths[which(unsafe)[1L]],
      call. = FALSE
    )
  }
}

# Older checkouts can be inspected without moving their tracked history.
.manifest_project_dir <- function() {
  workspace <- .pub_state$frozen %||% .pub_state$generated
  if (!is.null(workspace)) {
    return(file.path(workspace, "manifests"))
  }
  root <- .path_get()
  current <- file.path(root, ".projr", "manifests")
  old <- file.path(root, "_projr", "manifests")
  if (!dir.exists(current) && file.exists(file.path(old, "FORMAT"))) {
    old
  } else {
    current
  }
}

# A build or restore can adopt files owned by previous versions of projr.
.project_state_upgrade <- function(root) {
  .path_check_no_links(file.path(root, ".projr"))
  old <- file.path(root, "_projr")
  old_log <- file.path(root, "BUILDLOG.md")
  has_log <- utils::file_test("-f", old_log) || fs::link_exists(old_log)
  if (!dir.exists(old) && !has_log) {
    return(invisible(FALSE))
  }

  configs <- list.files(
    file.path(old, "config"),
    pattern = "^_projr(-[[:alnum:]_-]+)?\\.yml$"
  )
  configs <- configs[utils::file_test("-f", file.path(old, "config", configs))]
  paths <- if (length(configs)) file.path("config", configs)
  if (file.exists(file.path(old, "manifests", "FORMAT"))) {
    paths <- c(paths, "manifests")
  }
  sources <- file.path(old, paths)
  old_dirs <- if (length(paths)) c(file.path(old, "config"), old)
  if (has_log) {
    sources <- c(sources, old_log)
    paths <- c(paths, "BUILDLOG.md")
  }
  if (!length(paths)) {
    return(invisible(FALSE))
  }
  targets <- file.path(root, ".projr", paths)
  links <- c(
    if (length(old_dirs)) old,
    file.path(root, ".projr"),
    dirname(sources),
    dirname(targets),
    sources,
    targets
  )
  if (any(fs::link_exists(links))) {
    stop(
      "Project bookkeeping includes a symbolic link. Move the linked state to .projr/ explicitly.",
      call. = FALSE
    )
  }
  conflict <- which(file.exists(sources) & file.exists(targets))
  if (length(conflict)) {
    i <- conflict[1L]
    stop(
      "Both ",
      sources[i],
      " and ",
      targets[i],
      " exist. Reconcile them before building or restoring.",
      call. = FALSE
    )
  }
  fs::dir_create(unique(dirname(targets)))
  for (i in seq_along(paths)) {
    if (
      !file.rename(sources[i], targets[i]) &&
        (file.exists(sources[i]) || !file.exists(targets[i]))
    ) {
      stop(
        "Could not move ",
        sources[i],
        " to ",
        targets[i],
        ".",
        call. = FALSE
      )
    }
  }
  for (directory in old_dirs) {
    if (
      dir.exists(directory) &&
        !fs::path_has_parent(getwd(), directory) &&
        !length(list.files(directory, all.files = TRUE, no.. = TRUE))
    ) {
      suppressWarnings(file.remove(directory))
    }
  }
  invisible(TRUE)
}
