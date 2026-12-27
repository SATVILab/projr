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

.files_parent_patterns <- function(patterns) {
  recursive <- patterns[grepl("**", patterns, fixed = TRUE)]
  parents <- sub("[*][*].*$", "**", recursive)
  dirs <- setdiff(dirname(patterns), ".")
  while (length(dirs)) {
    parents <- union(parents, dirs)
    dirs <- setdiff(dirname(dirs), ".")
  }
  parents
}

# Descend only through directories that can lead to a match. Never follow links.
.files_list <- function(patterns, protected, excluded = FALSE) {
  root <- .path_get()
  parents <- .files_parent_patterns(patterns)
  regex <- function(paths) {
    paste(vapply(paths, .source_glob_regex, ""), collapse = "|")
  }
  folders <- regex(parents)
  files <- regex(patterns)
  walk <- function(dir) {
    entries <- as.character(fs::dir_ls(dir))
    paths <- .path_force_rel(entries, root)
    type <- fs::file_info(entries, follow = FALSE)$type
    keep <- !.files_excluded(paths, protected, type == "directory")
    skipped <- if (excluded) {
      paths[!keep & type == "file" & grepl(files, paths, perl = TRUE)]
    }
    paths <- paths[keep]
    if (!length(paths)) {
      return(c(character(), skipped))
    }
    children <- entries[keep]
    type <- type[keep]
    descend <- length(parents) > 0L & grepl(folders, paths, perl = TRUE)
    selected <- type != "directory" & grepl(files, paths, perl = TRUE)
    if (any(type == "symlink" & (selected | descend))) {
      .path_check_no_links(root, paths[selected | descend])
    }
    if (any(selected & type != "file")) {
      stop("Expected a regular file in ", dir, ".", call. = FALSE)
    }
    nested <- lapply(children[descend & type == "directory"], walk)
    c(
      if (excluded) skipped else paths[selected],
      unlist(nested, use.names = FALSE)
    )
  }
  walk(root)
}

.files_excluded <- function(paths, protected = NULL, directory = FALSE) {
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
  if (length(protected$templates)) {
    # A template such as @branch can match an ordinary file name.
    dirs <- dirname(lower)
    dirs[directory] <- lower[directory]
    for (template in protected$templates) {
      excluded <- excluded |
        (dirs != "." & grepl(template, dirs, ignore.case = TRUE))
    }
  }
  while (length(protected$paths) && any(!excluded)) {
    excluded <- excluded | lower %in% protected$paths
    parent <- dirname(lower)
    if (identical(lower, parent)) {
      break
    }
    lower <- parent
  }
  excluded
}

.files_protected <- function(profile, missing = NULL) {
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
    function(remote) remote$path %||% "_archive",
    ""
  )
  # A later build must not collect or clear earlier archives, docs or caches.
  templates <- c(
    archives,
    vapply(labels, .yml_dir_get_path_raw, "", profile = profile)
  )
  templates <- templates[grepl(.template_token_pattern, templates, perl = TRUE)]
  # A tag such as paper/@version spans more than one directory component.
  if (any(grepl("@git-tag", templates, fixed = TRUE))) {
    tag <- .git_tag_template(.yml_git_get_tag_spec(profile))
    templates <- union(
      templates,
      .template_substitute(templates, function(token) {
        if (token == "@git-tag") tag else token
      })
    )
  }
  templates <- unlist(
    lapply(templates, .ignore_project_relative, root),
    use.names = FALSE
  )
  archives <- vapply(
    archives,
    function(path) {
      tryCatch(.template_expand(path), error = function(e) path)
    },
    ""
  )
  configured <- .files_configured_scripts(profile)
  renderer <- c(
    if (file.exists(.path_get("_bookdown.yml"))) {
      .yml_bd_get_output_dir() %||% "_book"
    },
    if (.quarto_project_present(configured)) {
      c(
        .build_quarto_project_config()$project[["output-dir"]] %||%
          c("_site", "_book"),
        "_freeze",
        "_extensions"
      )
    }
  )
  scripts <- unique(as.character(fs::path_abs(
    c(
      configured,
      .scripts_expand_patterns(
        .ignore_auto_configured_scripts(),
        select = TRUE,
        missing = missing
      ),
      .ignore_auto_scripts_documents(git_only = FALSE),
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
      options <- if (engine == "rmd") list(output_format = "all")
      .build_files_document_paths(script, engine, options)
    }),
    use.names = FALSE
  )
  paths <- fs::path_abs(
    c(
      protected,
      .analysis_library(validate = FALSE, follow_missing = !is.null(missing)),
      archives,
      renderer,
      scripts,
      outputs,
      if (length(docs)) paste0(tools::file_path_sans_ext(docs), "_files"),
      .config_current()$files_excluded
    ),
    start = root
  )
  list(
    paths = tolower(.path_force_rel(
      paths[paths != root & fs::path_has_parent(paths, root)],
      root
    )),
    templates = vapply(
      templates,
      .ignore_directory_pattern,
      "",
      type = "rbuild"
    )
  )
}
