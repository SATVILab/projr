.quarto_project_present <- function() {
  file.exists(.path_get("_quarto.yml")) ||
    !is.null(.config_current(required = FALSE)$merged[["quarto-project"]])
}

.quarto_read <- function(path) {
  yaml::read_yaml(
    path,
    eval.expr = FALSE,
    readLines.warn = FALSE,
    handlers = list(seq = identity)
  )
}

# Resolve project settings without running Quarto or creating its cache.
.quarto_layers <- function(profile) {
  main <- .path_get("_quarto.yml")
  base <- if (file.exists(main)) .quarto_read(main)
  local <- .path_get(c("_quarto.yml.local", "_quarto.yaml.local"))
  local <- utils::head(local[file.exists(local)], 1L)
  settings <- .yml_get(NULL)[["quarto-project"]]
  # Quarto reads root metadata before choosing profiles. Profile files
  # themselves do not supply further project metadata includes.
  root <- .quarto_merge(base, settings)
  includes <- c(
    root[["metadata-file"]],
    unlist(root[["metadata-files"]], use.names = FALSE)
  )
  layers <- list()
  if (length(includes)) {
    files <- .path_resolve_root(includes)
    files <- unique(files[file.exists(files)])
    layers <- stats::setNames(lapply(files, .quarto_read), files)
  }
  native <- .quarto_native(list(base = base, layers = layers))
  selection <- .quarto_merge(native, settings)$profile
  if (!length(profile)) {
    profile <- .env_profile_get_quarto()
  }
  if (!length(profile) && length(local)) {
    profile <- .quarto_read(local)$profile$default
  }
  if (!length(profile)) {
    profile <- selection$default
  }
  profiles <- unique(unlist(strsplit(
    unlist(profile, use.names = FALSE) %||% character(),
    "[ ,]+"
  )))
  groups <- selection$group
  if (length(groups) && is.character(groups[[1L]])) {
    groups <- list(groups)
  }
  for (group in groups) {
    if (!any(profiles %in% unlist(group))) profiles <- c(profiles, group[[1L]])
  }
  paths <- character()
  for (name in rev(profiles[nzchar(profiles)])) {
    if (grepl("[/\\\\]|[[:cntrl:]]", name)) {
      stop(
        "Quarto profile names must be single filename components.",
        call. = FALSE
      )
    }
    files <- .path_get(paste0("_quarto-", name, c(".yml", ".yaml")))
    paths <- c(paths, utils::head(files[file.exists(files)], 1L))
  }
  paths <- unique(c(paths, local))
  layers <- c(layers, stats::setNames(lapply(paths, .quarto_read), paths))
  list(base = base, layers = layers, settings = settings, local = local)
}

.quarto_merge <- function(base, settings) {
  .yml_merge(base, settings, NULL, parents = "quarto-project")
}

# Profile selections and project input lists need Quarto's additive merge for read-only planning.
.quarto_native <- function(layers) {
  config <- layers$base
  for (layer in layers$layers) {
    merged <- .quarto_merge(config, layer)
    for (key in c("default", "group")) {
      previous <- config$profile[[key]]
      current <- layer$profile[[key]]
      if (is.list(previous) || is.list(current)) {
        merged$profile[[key]] <- unique(c(as.list(previous), as.list(current)))
      }
    }
    merged$project$render <- c(config$project$render, layer$project$render)
    merged$book$chapters <- c(config$book$chapters, layer$book$chapters)
    merged$book$appendices <- c(config$book$appendices, layer$book$appendices)
    merged$manuscript$notebooks <- c(
      config$manuscript$notebooks,
      layer$manuscript$notebooks
    )
    config <- merged
  }
  config
}

# Keep parts around adjacent selections without moving a chapter back to its
# old position. A file-backed part needs its introduction selected first.
.quarto_chapters <- function(chapters, scripts) {
  selected <- as.list(scripts)
  for (entry in Filter(is.list, chapters)) {
    if (!is.null(entry$href)) {
      at <- which(.build_path_excluded(scripts, entry$href))
      if (length(at)) selected[[at]] <- entry
    }
    if (!length(entry$chapters)) {
      next
    }
    members <- unlist(entry$chapters, use.names = FALSE)
    introduction <- entry$part
    if (length(introduction) && file.exists(.path_resolve_root(introduction))) {
      members <- c(introduction, members)
    } else {
      introduction <- NULL
    }
    positions <- which(.build_path_excluded(scripts, members))
    if (!length(positions)) {
      next
    }
    for (run in split(positions, cumsum(c(TRUE, diff(positions) != 1L)))) {
      files <- scripts[run]
      if (length(introduction)) {
        if (
          !.build_path_excluded(files[[1L]], introduction) ||
            length(files) == 1L
        ) {
          next
        }
        files <- files[-1L]
      }
      part <- entry
      part$chapters <- .quarto_chapters(entry$chapters, files)
      selected[run] <- list(NULL)
      selected[[run[[1L]]]] <- part
    }
  }
  Filter(Negate(is.null), selected)
}

.quarto_selection <- function(config, scripts) {
  if (!length(scripts)) {
    return(NULL)
  }
  switch(
    config$project$type %||% "default",
    book = {
      retained <- unlist(
        config$book[c("appendices", "references")],
        use.names = FALSE
      )
      chapters <- scripts[!.build_path_excluded(scripts, retained)]
      list(
        book = list(chapters = .quarto_chapters(config$book$chapters, chapters))
      )
    },
    manuscript = {
      article <- config$manuscript$article
      if (!length(article) || !article %in% scripts) {
        article <- scripts[[1L]]
      }
      notebooks <- lapply(setdiff(scripts, article), function(file) {
        for (entry in config$manuscript$notebooks) {
          if (is.list(entry) && identical(entry$notebook, file)) return(entry)
        }
        file
      })
      list(manuscript = list(article = article, notebooks = notebooks))
    },
    list(project = list(render = as.list(scripts)))
  )
}

.build_quarto_project_config <- function(profile = NULL, scripts = NULL) {
  layers <- .quarto_layers(profile)
  config <- .quarto_merge(.quarto_native(layers), layers$settings)
  .quarto_merge(config, .quarto_selection(config, scripts))
}

# Quarto appends profile lists after reading the root. Remove just the
# overridden leaves so the active native files still supply all other values.
.quarto_without <- function(layer, settings) {
  for (key in intersect(names(layer), names(settings))) {
    if (!is.null(names(layer[[key]])) && !is.null(names(settings[[key]]))) {
      layer[[key]] <- .quarto_without(layer[[key]], settings[[key]])
    } else {
      layer[[key]] <- NULL
    }
  }
  layer
}

.quarto_override <- function(scripts, restore, profile) {
  if (!length(scripts) && is.null(.yml_get(NULL)[["quarto-project"]])) {
    return()
  }
  layers <- .quarto_layers(profile)
  config <- .quarto_merge(.quarto_native(layers), layers$settings)
  settings <- .quarto_merge(layers$settings, .quarto_selection(config, scripts))
  for (path in names(layers$layers)) {
    layer <- layers$layers[[path]]
    # The local default selected the active profiles before this overlay.
    # Removing it here could make Quarto render a different profile.
    overrides <- settings
    if (path %in% layers$local) {
      overrides$profile <- NULL
    }
    remaining <- .quarto_without(layer, overrides)
    if (!identical(layer, remaining)) {
      restore(save = as.character(fs::path_real(path)))
      .quarto_write(remaining, path)
    }
  }
  path <- .path_get("_quarto.yml")
  # A pre-build hook may have created the file since the initial backup.
  if (file.exists(path) || fs::is_link(path)) {
    path <- fs::path_real(path)
  }
  restore(save = as.character(path))
  .quarto_write(.quarto_merge(layers$base, settings), path)
}

.quarto_write <- function(config, path) {
  yaml::write_yaml(
    config,
    .project_write_path(path),
    handlers = list(
      logical = function(x) {
        structure(tolower(as.character(x)), class = "verbatim")
      }
    )
  )
}

# Inspection sees the authored output directory until the build stages it.
.quarto_inspect_matches_build <- function(profile) {
  is.null(.yml_get(NULL)[["quarto-project"]]) &&
    (!.build_docs_collect() ||
      is.null(.build_quarto_project_config(profile)$project[["output-dir"]]))
}

# Quarto subtracts excluded entries before walking any selected directories.
.quarto_render_files <- function(render, candidates) {
  root <- .path_get()
  if (any(grepl("[?*+@!][(]", render))) {
    stop(
      "Cannot check extended Quarto render patterns. Use explicit paths or simple globs.",
      call. = FALSE
    )
  }
  if (!any(grepl("[*?{[]|^!", render))) {
    paths <- .path_resolve_root(sub("^/", "", render))
    if (!any(dir.exists(paths))) {
      return(unique(as.character(paths[file.exists(paths)])))
    }
  }
  files <- as.character(fs::path_rel(candidates, start = root))
  dirs <- unique(dirname(files))
  while (length(setdiff(dirname(dirs), dirs))) {
    dirs <- union(dirs, dirname(dirs))
  }
  entries <- c(files, setdiff(dirs, "."))
  match_pattern <- function(pattern) {
    negative <- startsWith(pattern, "!")
    pattern <- sub("^!", "", pattern)
    anchored <- grepl("^([.]/|/)", pattern)
    pattern <- sub("^([.]/|/)", "", pattern)
    glob <- grepl("[*?{[]", pattern)
    if (!negative && !glob) {
      literal <- .path_resolve_root(pattern)
      if (!file.exists(literal)) {
        return(character())
      }
      return(as.character(fs::path_rel(literal, start = root)))
    }
    if (endsWith(pattern, "/") || dir.exists(.path_resolve_root(pattern))) {
      pattern <- paste0(sub("/$", "", pattern), "/**/*")
    }
    if (!anchored && !startsWith(pattern, "**/")) {
      pattern <- paste0("**/", pattern)
    }
    entries[grepl(.source_glob_regex(pattern, extended = TRUE), entries)]
  }
  matches <- lapply(render, match_pattern)
  negative <- startsWith(render, "!")
  selected <- setdiff(unlist(matches[!negative]), unlist(matches[negative]))
  paths <- unlist(
    lapply(selected, function(entry) {
      if (entry == ".") {
        return(files)
      }
      if (entry %in% dirs) {
        return(files[startsWith(files, paste0(entry, "/"))])
      }
      entry
    }),
    use.names = FALSE
  )
  if (!length(paths)) {
    return(character())
  }
  as.character(.path_resolve_root(unique(paths)))
}
