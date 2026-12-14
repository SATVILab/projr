.git_get_tracked <- function(path) {
  if (.git_system_get() == "git") {
    return(suppressWarnings(system2(
      "git",
      args = shQuote(c("ls-files", "--", path)),
      stdout = TRUE,
      stderr = FALSE
    )))
  }

  tracked <- gert::git_ls(repo = .path_get())$path
  if ("." %in% path) {
    return(tracked)
  }
  paths <- fs::path_rel(fs::path_abs(path, start = .path_get()), .path_get())
  prefixes <- paste0(paths, "/")
  tracked[vapply(
    tracked,
    function(file) {
      any(file == paths | startsWith(file, prefixes))
    },
    logical(1L)
  )]
}

.ignore_diryml_git <- function(create = FALSE, generated = character()) {
  path <- .path_get(".gitignore")
  if (!create && !file.exists(path) && !.git_repo_check_exists()) {
    return(invisible(FALSE))
  }
  .ignore_path_write(.ignore_path_read(path), path, generated = generated)
  invisible(TRUE)
}

.ignore_diryml_rbuild <- function(generated = character()) {
  path <- .path_get(".Rbuildignore")
  if (!.ignore_rbuild_should_write(path)) {
    return(invisible(FALSE))
  }
  .ignore_path_write(.ignore_path_read(path), path, generated = generated)
  invisible(TRUE)
}

.ignore_get_setting <- function(
  label,
  type,
  directory = .yml_dir_get_label(label, NULL)
) {
  key <- paste0("ignore-", type)
  flag <- function(value) {
    if (is.character(value)) {
      .assert_in(value, c("ignore", "no-ignore", "manual"))
      return(identical(value, "ignore"))
    }
    .assert_flag(value, TRUE)
    value
  }
  general <- directory[["ignore"]]
  specific <- directory[[key]]
  if (
    !is.null(general) && !is.null(specific) && flag(general) != flag(specific)
  ) {
    stop(
      "Inconsistent ignore settings for label '",
      label,
      "': ",
      key,
      " = ",
      specific,
      ", ignore = ",
      general,
      call. = FALSE
    )
  }
  default <- if (identical(label, "data")) {
    FALSE
  } else if (.yml_dir_label_class_detect_scripts(label)) {
    identical(type, "rbuild")
  } else {
    TRUE
  }
  flag(specific %||% general %||% default)
}

.ignore_diryml_path_get <- function(
  label,
  directory = .yml_dir_get_label(label, NULL),
  root = .path_get()
) {
  path <- if (identical(label, "data")) {
    "data"
  } else {
    directory[["path"]]
  }
  .ignore_project_relative(path, root)
}

.ignore_project_relative <- function(path, root) {
  if (is.null(path)) {
    return(character())
  }

  path <- fs::path_abs(path, start = root)
  if (!fs::path_has_parent(path, root)) {
    if (!.path_can_relativise(path, root)) {
      return(character())
    }

    # The checkout's ancestors may use a symlink or a Windows short name.
    # Check possible checkout roots only, without opening the configured directory.
    parts <- fs::path_split(path)[[1L]]
    matches <- which(tolower(parts) == tolower(basename(root)))
    candidates <- vapply(
      matches,
      function(i) as.character(fs::path_join(parts[seq_len(i)])),
      character(1)
    )
    candidates <- candidates[dir.exists(candidates)]
    aliases <- candidates[normalizePath(candidates, winslash = "/") == root]
    if (!length(aliases)) {
      return(character())
    }
    root <- aliases[[1L]]
  }
  if (path == root) {
    return(character())
  }
  as.character(fs::path_rel(path, start = root))
}

.ignore_diryml_paths <- function(type, across_profiles, ignored = TRUE) {
  root <- .path_get()
  profiles <- if (across_profiles) .yml_dir_get_profiles() else list()
  active_profiles <- projr_profile_get()
  # Multiple active profiles can supply different fields of the same directory.
  directories <- c(profiles, list(.yml_dir_get(NULL)))
  active <- c(names(profiles) %in% active_profiles, TRUE)

  paths <- character()
  for (i in seq_along(directories)) {
    labels <- names(directories[[i]])
    for (label in labels) {
      directory <- directories[[i]][[label]]
      path <- .ignore_diryml_path_get(label, directory, root)
      if (!length(path)) {
        next
      }
      if (ignored && isTRUE(directory[["projr"]])) {
        paths <- c(paths, file.path(path, .staging_subtree))
      }
      keep <- directory[["ignore-even-if-inactive"]] %||% TRUE
      .assert_flag(keep, TRUE)
      if (
        (!active[i] && !keep) ||
          !identical(.ignore_get_setting(label, type, directory), ignored)
      ) {
        next
      }
      paths <- c(paths, path)
    }
  }
  unique(paths)
}

.ignore_diryml_rules <- function(type) {
  across_profiles <- type == "git" ||
    file.exists(file.path(.path_get(), "DESCRIPTION"))
  paths <- .ignore_diryml_paths(type, across_profiles, ignored = TRUE)
  rules <- vapply(
    paths,
    .ignore_directory_pattern,
    character(1L),
    type = type,
    USE.NAMES = FALSE
  )
  sort(unique(c(rules, .ignore_files_rules(type, across_profiles))))
}

.ignore_directory_pattern <- function(path, type) {
  if (grepl("[\r\n]", path)) {
    stop("Invalid newline in directory path.")
  }
  # Escape literal text separately from placeholders so directory names match
  # exactly while one rule covers all builds using the same YAML.
  if (type == "git") {
    escape <- function(x) gsub("([][?*\\\\ ])", "\\\\\\1", x)
    pattern <- .template_substitute(
      path,
      function(token) {
        hex <- "[0-9a-f]"
        switch(
          token,
          "@branch" = "[a-z0-9_-]*",
          "@version" = "v[0-9]*",
          "@git-tag" = "*",
          "@uuid" = paste(
            strrep(hex, 8),
            strrep(hex, 4),
            paste0("4", strrep(hex, 3)),
            paste0("[89ab]", strrep(hex, 3)),
            strrep(hex, 12),
            sep = "-"
          )
        )
      },
      literal = escape
    )
    return(paste0("/", pattern, "/**"))
  }
  escape <- function(x) gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", x)
  pattern <- .template_substitute(
    path,
    function(token) {
      switch(
        token,
        "@branch" = "[a-z0-9_-]+",
        "@version" = "v[0-9]+([.-][0-9]+)*",
        "@git-tag" = "[^/]+",
        "@uuid" = "[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}"
      )
    },
    literal = escape
  )
  paste0("^", pattern, "(/|$)")
}

.ignore_diryml_update <- function(file_vec, path, generated) {
  type <- if (basename(path) == ".gitignore") "git" else "rbuild"
  rules <- .ignore_diryml_rules(type)
  indices <- .ignore_path_get_ind(file_vec, path)
  outer <- .ignore_path_get_startend(
    indices[["top"]],
    indices[["bot"]],
    file_vec
  )
  if (!is.null(generated)) {
    return(c(outer$start, rules, "", unique(generated), outer$end))
  }
  content <- .ignore_path_get_content(
    indices[["top"]],
    indices[["bot"]],
    file_vec
  )

  # The first group comes from YAML. Keep render and archive rules in the
  # second group when a manual edit refreshes the configured directories.
  boundary <- match("# End of configured directory rules", content)
  if (is.na(boundary)) {
    boundary <- match("", content)
  }
  if (is.na(boundary) && length(content) > 0L) {
    # Older releases mixed directory and other rules. Regenerate the block
    # once and keep the caller's manual edits from either side of it.
    projr_ignore_auto()
    return(c(outer$start, .ignore_path_get_list(path)$content, outer$end))
  }
  if (!is.na(boundary)) {
    content <- utils::tail(content, length(content) - boundary)
  }
  c(outer$start, rules, "", content, outer$end)
}
