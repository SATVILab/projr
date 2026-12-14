# Match the same project-relative names in a checkout and a mapped manifest.
.files_expand <- function(group, candidates) {
  paths <- group$paths
  wildcard <- grepl("[*?]", paths)
  if (!any(wildcard)) {
    return(group)
  }
  matches <- lapply(seq_along(paths), function(i) {
    if (!wildcard[i]) {
      return(paths[[i]])
    }
    hits <- grepl(.source_glob_regex(paths[[i]]), candidates, perl = TRUE)
    sort(candidates[hits], method = "radix")
  })
  result <- unique(as.character(unlist(matches, use.names = FALSE)))
  if (!is.null(names(paths))) {
    aliases <- rep("", length(result))
    named <- nzchar(names(paths))
    aliases[match(paths[named], result)] <- names(paths)[named]
    names(result) <- aliases
  }
  group$matches <- stats::setNames(matches[wildcard], unname(paths[wildcard]))
  group$paths <- result
  group
}

# Descend only through directories that can lead to a match. Never follow links.
.files_list <- function(patterns, protected) {
  root <- .path_get()
  recursive <- patterns[grepl("**", patterns, fixed = TRUE)]
  parents <- sub("[*][*].*$", "**", recursive)
  dirs <- setdiff(dirname(patterns), ".")
  while (length(dirs)) {
    parents <- union(parents, dirs)
    dirs <- setdiff(dirname(dirs), ".")
  }
  regex <- function(paths) {
    paste(vapply(paths, .source_glob_regex, ""), collapse = "|")
  }
  folders <- regex(parents)
  files <- regex(patterns)
  walk <- function(dir) {
    entries <- as.character(fs::dir_ls(dir))
    paths <- .path_force_rel(entries, root)
    paths <- paths[!.files_excluded(paths, protected)]
    if (!length(paths)) {
      return(character())
    }
    children <- file.path(root, paths)
    type <- fs::file_info(children, follow = FALSE)$type
    descend <- length(parents) > 0L & grepl(folders, paths, perl = TRUE)
    selected <- type != "directory" & grepl(files, paths, perl = TRUE)
    if (any(type == "symlink" & (selected | descend))) {
      .path_check_no_links(root, paths[selected | descend])
    }
    if (any(selected & type != "file")) {
      stop("Expected a regular file in ", dir, ".", call. = FALSE)
    }
    nested <- lapply(children[descend & type == "directory"], walk)
    c(paths[selected], unlist(nested, use.names = FALSE))
  }
  walk(root)
}

.files_excluded <- function(paths, protected) {
  lower <- tolower(paths)
  excluded <- .files_reserved(paths) |
    grepl(
      paste0(
        "(^|/)([.]|readme[.](rmd|md)$|_environment([.-]|$)|",
        "_(projr|quarto|bookdown|output|metadata)([-_].*)?[.]ya?ml$|",
        "pyproject[.]toml$|requirements[.]txt$|__pycache__(/|$))",
        "|[.](rproj|r|py|qmd|rmd|ipynb|typ)$",
        "|(^|/)readme(_cache|_files|[.](knit|utf8)[.]md)(/|$)"
      ),
      lower
    )
  while (length(protected) && any(!excluded)) {
    excluded <- excluded | lower %in% protected
    parent <- dirname(lower)
    if (identical(lower, parent)) {
      break
    }
    lower <- parent
  }
  excluded
}

.files_protected <- function(profile) {
  root <- .path_get()
  yml <- .yml_get(profile)
  dirs <- names(yml$directories)
  labels <- dirs[
    .yml_dir_label_class_detect_docs(dirs) |
      .yml_dir_label_class_detect_cache(dirs)
  ]
  protected <- vapply(labels, .dir_resolve_check_path, "", profile = profile)
  archives <- vapply(
    yml$remotes$local,
    function(remote) {
      path <- remote$path %||% "_archive"
      tryCatch(.template_expand(path), error = function(e) path)
    },
    ""
  )
  renderer <- c(
    if (file.exists(.path_get("_bookdown.yml"))) {
      .yml_bd_get_output_dir() %||% "_book"
    },
    if (file.exists(.path_get("_quarto.yml"))) {
      c(
        .yml_quarto_get_output_dir() %||% c("_site", "_book"),
        "_freeze",
        "_extensions"
      )
    }
  )
  scripts <- unique(as.character(fs::path_abs(
    c(
      .files_configured_scripts(profile),
      .scripts_get_inc_all_qmd(),
      .scripts_get_inc_all_rmd(),
      .scripts_get_inc_all_notebooks()
    ),
    start = root
  )))
  docs <- scripts[
    tolower(tools::file_ext(scripts)) %in%
      names(.document_engines) &
      !tolower(basename(scripts)) %in% c("readme.md", "readme.rmd") &
      file.exists(scripts) &
      !dir.exists(scripts) &
      !fs::link_exists(scripts)
  ]
  outputs <- unlist(
    lapply(docs, function(script) {
      engine <- .document_engines[[tolower(tools::file_ext(script))]]
      .build_files_document_paths(script, engine, NULL)
    }),
    use.names = FALSE
  )
  paths <- fs::path_abs(
    c(
      protected,
      archives,
      renderer,
      scripts,
      outputs,
      .config_current()$files_excluded
    ),
    start = root
  )
  tolower(.path_force_rel(
    paths[paths != root & fs::path_has_parent(paths, root)],
    root
  ))
}
