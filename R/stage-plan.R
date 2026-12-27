# Plain pipelines and inline steps keep their position between named stages.
.stage_barrier <- function(id, scripts) {
  list(id = id, barrier = TRUE, scripts = scripts %||% character())
}

.pipeline_nodes <- function(name, pipeline) {
  key <- paste0("pipelines.", name)
  if (!"stages" %in% names(pipeline)) {
    scripts <- .yml_scripts_normalize(
      pipeline[["steps"]],
      paste0(key, ".steps")
    )
    return(list(.stage_barrier(name, scripts)))
  }
  if ("steps" %in% names(pipeline)) {
    stop(key, " must choose either steps or stages.", call. = FALSE)
  }
  stages <- pipeline[["stages"]]
  key <- paste0(key, ".stages")
  .yml_check_remote_mapping(stages, key)
  if (!length(stages) || any(grepl("[:,]", names(stages)))) {
    stop(key, " requires stage names without ':' or ','.", call. = FALSE)
  }
  lapply(names(stages), function(nm) {
    stage <- stages[[nm]]
    field <- paste(key, nm, sep = ".")
    .yml_check_remote_mapping(
      stage,
      field,
      c("steps", "hooks", "raw", "output", "reuse")
    )
    if (is.null(stage[["steps"]])) {
      stop(field, ".steps must declare the stage's scripts.", call. = FALSE)
    }
    hooks <- stage[["hooks"]]
    .hooks_check_phases(
      hooks,
      paste0(field, ".hooks"),
      c("pre", "post", "both")
    )
    reuse <- stage[["reuse"]] %||% FALSE
    .assert_flag(reuse, nm = paste0(field, ".reuse"))
    raw <- .stage_selection(stage[["raw"]], paste0(field, ".raw"))
    output <- .stage_selection(stage[["output"]], paste0(field, ".output"))
    if (reuse && !length(c(output$directories, output$files))) {
      stop(field, " requires declared output with reuse: true.", call. = FALSE)
    }
    list(
      id = paste(name, nm, sep = ":"),
      barrier = FALSE,
      scripts = .yml_scripts_normalize(
        stage[["steps"]],
        paste0(field, ".steps"),
        stage_outputs = output$directories
      ),
      inputs = raw$directories,
      outputs = output$directories,
      files = raw$files,
      output_files = output$files,
      pre = unique(.hook_phase_hooks(hooks, "pre")),
      post = unique(.hook_phase_hooks(hooks, "post")),
      reuse = reuse
    )
  })
}

.stage_selection <- function(value, key) {
  if (is.null(names(value))) {
    value <- list(directories = value)
  }
  .yml_check_remote_mapping(value, key, c("directories", "files"))
  list(
    directories = .stage_strings(
      value[["directories"]],
      paste0(key, ".directories")
    ),
    files = .stage_strings(value[["files"]], paste0(key, ".files"))
  )
}

.stage_strings <- function(entries, key) {
  if (!length(entries)) {
    return(character())
  }
  if (
    !is.character(entries) ||
      !is.null(names(entries)) ||
      anyNA(entries) ||
      any(!nzchar(trimws(entries)))
  ) {
    stop(key, " must list non-empty strings.", call. = FALSE)
  }
  unique(entries)
}

# Bind only selected nodes to this checkout. Existing paths are read here;
# stage inputs may arrive from build.source, hooks or a producer later.
.stage_plan <- function(
  plan,
  quarto_profile = NULL,
  sources = .yml_build_source_get()
) {
  nodes <- plan[["stages"]]
  if (!length(nodes)) {
    return(NULL)
  }
  outputs <- unlist(lapply(nodes, `[[`, "outputs"), use.names = FALSE)
  inputs <- unlist(lapply(nodes, `[[`, "inputs"), use.names = FALSE)
  raw <- .yml_dir_get_label_raw(NULL)
  labels <- unique(c(outputs, inputs, raw))
  unknown <- setdiff(labels, c("data", names(.yml_dir_get(NULL))))
  if (length(unknown)) {
    stop(
      "Unknown stage directory labels: ",
      paste(unknown, collapse = ", "),
      call. = FALSE
    )
  }
  scripts_labels <- .yml_dir_get_label_scripts(NULL)
  bad_stage <- intersect(c(inputs, outputs), scripts_labels)
  if (length(bad_stage)) {
    stop(
      "Scripts directories cannot be stage inputs or outputs (use 'raw.files' instead): ",
      paste(bad_stage, collapse = ", "),
      call. = FALSE
    )
  }
  if (length(intersect(outputs, raw))) {
    stop(
      "Raw inputs cannot be stage outputs: ",
      paste(intersect(outputs, raw), collapse = ", "),
      call. = FALSE
    )
  }
  # Validate configured publication directories and the build's staged paths.
  paths <- .stage_directory_paths(labels)
  for (i in which(names(paths) %in% outputs)) {
    label <- names(paths)[[i]]
    others <- paths[names(paths) != label]
    overlap <- fs::path_has_parent(others, paths[[i]]) |
      fs::path_has_parent(paths[[i]], others)
    if (any(overlap)) {
      stop(
        "Overlapping stage directory paths: ",
        label,
        " and ",
        names(others)[which(overlap)[[1L]]],
        ".",
        call. = FALSE
      )
    }
  }

  # Pipeline references split the outer list without resetting its glob matches.
  inline <- new.env(parent = emptyenv())
  nodes <- .stage_order(nodes, paths)
  groups <- .pipeline_groups(nodes)
  # A marker in one pipeline owns Quarto documents across the whole selection.
  quarto_project <- .quarto_project_present(trimws(plan$scripts))
  prior <- length(plan$pre) > 0L
  generated <- character()
  for (i in seq_along(nodes)) {
    node <- nodes[[i]]
    if (nzchar(groups[[i]]) && (i == 1L || groups[[i]] != groups[[i - 1L]])) {
      before_group <- prior
    }
    if (
      nzchar(groups[[i]]) &&
        (i == 1L ||
          !identical(node$parallel_branch, nodes[[i - 1L]]$parallel_branch))
    ) {
      branch_prior <- before_group
    }
    scripts <- .scripts_get_final(
      node$scripts,
      seen = if (startsWith(node$id, ":inline")) inline
    )
    engines <- .engines_get(
      scripts,
      quarto_profile,
      quarto_project = quarto_project
    )
    node$engines <- engines
    node$selection <- scripts
    if (!node$barrier) {
      for (phase in c("pre", "post")) {
        hooks <- .stage_files(node[[phase]], node$id, glob = FALSE)
        if (any(!tolower(tools::file_ext(hooks)) %in% c("r", "py"))) {
          stop(node$id, " hooks must be R or Python scripts.", call. = FALSE)
        }
        node[[phase]] <- hooks
      }
      node$file_patterns <- setdiff(node$files, node$input_files)
      node$files <- .stage_dependencies(
        node,
        if (nzchar(groups[[i]])) branch_prior else prior,
        sources,
        generated
      )
      generated <- c(
        generated,
        paths[
          names(paths) %in%
            intersect(node$outputs, .yml_dir_get_label_cache(NULL))
        ]
      )
    }
    executable <- length(engines) || length(node$pre) || length(node$post)
    prior <- prior || executable
    if (nzchar(groups[[i]])) {
      branch_prior <- branch_prior || executable
    }
    node$scripts <- as.character(.path_get(as.character(unlist(
      engines,
      use.names = FALSE
    ))))
    nodes[[i]] <- node
  }
  for (group in unique(groups[nzchar(groups)])) {
    .parallel_pipeline_validate(group, nodes[groups == group])
  }
  projects <- vapply(
    nodes,
    function(node) {
      any(names(node$engines) %in% c("quarto_project", "bookdown"))
    },
    logical(1)
  )
  if (sum(projects) > 1L) {
    span <- seq.int(min(which(projects)), max(which(projects)))
    # Plain pipelines introduce no stage boundary. Plan an explicit project
    # selection as one render at the last chapter, just as for a flat list.
    if (
      all(vapply(
        nodes[span],
        function(node) {
          node$barrier &&
            is.null(node$parallel_group) &&
            !any(startsWith(node$selection, "!"))
        },
        logical(1)
      ))
    ) {
      selections <- lapply(nodes[span], `[[`, "selection")
      selection <- unlist(selections)
      attr(selection, "excluded_documents") <- .stage_excluded_documents(
        selections
      )
      last <- max(span)
      nodes[[last]]$engines <- .engines_get(
        selection,
        quarto_profile,
        quarto_project = quarto_project
      )
      nodes[[last]]$scripts <- as.character(selection)
      nodes <- nodes[-setdiff(span, last)]
    } else {
      ids <- vapply(nodes[projects], `[[`, character(1), "id")
      stop(
        "A project render cannot be split across stages: ",
        paste(ids, collapse = ", "),
        ".",
        call. = FALSE
      )
    }
  }
  # Renderers write these labels even if their stages do not declare them.
  # Collection and its cleanup happen after every stage has finished.
  nodes <- lapply(nodes, function(node) {
    node$selection <- NULL
    node$docs <- unique(unlist(
      .build_docs_labels(node$engines),
      use.names = FALSE
    ))
    node
  })
  for (label in unique(unlist(lapply(nodes, `[[`, "docs")))) {
    renderers <- which(vapply(
      nodes,
      function(node) label %in% node$docs,
      logical(1)
    ))
    if (label %in% inputs) {
      stop(
        nodes[[renderers[[1L]]]]$id,
        " produces rendered ",
        label,
        ", which are collected after all stages. A stage cannot consume those docs.",
        call. = FALSE
      )
    }
    owner <- which(vapply(
      nodes,
      function(node) label %in% node$outputs,
      logical(1)
    ))
    if (length(owner) && any(renderers != owner)) {
      stop(
        "Rendered documents and stage ",
        nodes[[owner]]$id,
        " would both write ",
        label,
        ". Put them in one stage.",
        call. = FALSE
      )
    }
  }
  nodes
}

.parallel_pipeline_validate <- function(group, nodes) {
  branches <- vapply(nodes, `[[`, character(1), "parallel_branch")
  engines <- lapply(nodes, `[[`, "engines")
  flat <- do.call(c, engines)
  if (length(flat)) {
    .parallel_validate(
      group,
      unlist(flat, use.names = FALSE),
      names(flat),
      rep(branches, lengths(engines))
    )
  }
  .parallel_pipeline_writes(nodes, branches)
}

.parallel_pipeline_writes <- function(
  nodes,
  branches = vapply(nodes, `[[`, character(1), "parallel_branch")
) {
  groups <- .yml_files_get()
  for (node in nodes) {
    directories <- c(
      .parallel_write_paths(node$writes, node$id),
      .stage_directory_paths(node$outputs)
    )
    # Existing stage members are checked by .stage_check_owners(). A literal
    # can also create the first match for a sibling's wildcard.
    files <- if (length(node$output_files)) {
      outputs <- groups[paste0("files-", node$output_files)]
      targets <- .files_targets(.files_paths(outputs))
      targets[!file.exists(targets)]
    }
    writes <- c(directories, files)
    if (!length(writes)) {
      next
    }
    for (peer in nodes[branches != node$parallel_branch]) {
      paths <- .stage_directory_paths(c(peer$inputs, peer$outputs, peer$writes))
      labels <- c(peer$input_files, peer$output_files)
      members <- if (length(labels)) {
        selected <- groups[paste0("files-", labels)]
        patterns <- unlist(
          lapply(selected, function(x) names(x$matches)),
          use.names = FALSE
        )
        c(
          .files_targets(.files_paths(selected)),
          .pipeline_write_matches(directories, patterns),
          .pipeline_write_matches(files, patterns, directory = FALSE)
        )
      }
      for (path in c(
        paths,
        members,
        peer$files,
        if (length(peer$file_patterns)) {
          .path_get(.scripts_expand_dir_ref(peer$file_patterns))
        }
      )) {
        path <- .path_resolve_links(path, allow_broken = TRUE)
        if (
          any(vapply(writes, .path_resolved_overlap, logical(1), other = path))
        ) {
          stop(
            "Exclusive writes in parallel pipeline ",
            node$id,
            " overlap ",
            peer$id,
            " at ",
            path,
            ".",
            call. = FALSE
          )
        }
      }
    }
  }
}

# A writer can create the first match. Check directory components, so
# res*/*.csv can reach results/ but *.csv alone cannot.
.pipeline_write_matches <- function(writes, patterns, directory = TRUE) {
  if (!length(writes) || !length(patterns)) {
    return(character())
  }
  relative <- .path_force_rel(writes, .path_get())
  eligible <- !.files_excluded(
    relative,
    .files_protected(NULL),
    directory = directory
  )
  if (directory) {
    patterns <- .files_parent_patterns(patterns)
  }
  for (pattern in patterns) {
    hit <- eligible &
      grepl(.source_glob_regex(pattern), relative, perl = TRUE)
    if (any(hit)) return(writes[hit])
  }
  character()
}

.stage_files <- function(
  entries,
  id,
  glob,
  required = TRUE,
  include_links = FALSE
) {
  expanded <- .scripts_expand_dir_ref(entries)
  matches <- lapply(seq_along(entries), function(i) {
    path <- as.character(.path_get(path.expand(expanded[[i]])))
    files <- if (glob && !file.exists(path)) Sys.glob(path) else path
    # Windows can report dangling links as present. Recovery needs the link
    # itself, even when its target is missing or circular.
    keep <- if (include_links) {
      fs::link_exists(files)
    } else {
      rep(FALSE, length(files))
    }
    present <- !keep & file.exists(files)
    keep[present] <- fs::is_file(files[present])
    files <- files[keep]
    if (required && !length(files)) {
      stop(id, ": missing declared file '", entries[[i]], "'.", call. = FALSE)
    }
    sort(files, method = "radix")
  })
  unique(as.character(unlist(matches, use.names = FALSE)))
}

.stage_directory_paths <- function(labels) {
  unlist(lapply(c(FALSE, TRUE), function(staged) {
    vapply(
      labels,
      function(label) {
        path <- projr_path_get_dir(
          label,
          staged = staged,
          format = "absolute",
          create = FALSE
        )
        .path_resolve_links(path)
      },
      character(1)
    )
  }))
}

.stage_check_owners <- function(files, groups, produced = character()) {
  owned <- character()
  for (key in files) {
    members <- .files_targets(unname(groups[[key]]$paths))
    # Equal patterns conflict even before the first matching file exists.
    patterns <- names(groups[[key]]$matches)
    members <- c(members, patterns)
    for (path in members) {
      owner <- c(
        owned[path == names(owned)],
        if (length(produced) && !path %in% patterns) {
          names(produced)[.path_within(path, produced)]
        }
      )
      if (length(owner)) {
        stop(
          "Overlapping stage output ",
          path,
          " in ",
          owner[[1L]],
          " and ",
          key,
          ".",
          call. = FALSE
        )
      }
    }
    owned <- c(owned, stats::setNames(rep(key, length(members)), members))
  }
  invisible(NULL)
}

# Dependencies validate the researcher's order. They never rearrange it.
.stage_order <- function(nodes, paths, groups = .yml_files_get()) {
  keys <- substring(names(groups) %||% character(), 7L)
  outputs <- lapply(nodes, function(node) {
    bad <- setdiff(node$output_files, keys[.files_class(keys) == "output"])
    if (length(bad)) {
      stop(
        node$id,
        ": unknown output file group ",
        bad[[1L]],
        ".",
        call. = FALSE
      )
    }
    c(
      node$outputs,
      if (length(node$output_files)) paste0("files-", node$output_files)
    )
  })
  labels <- unlist(outputs, use.names = FALSE)
  if (anyDuplicated(labels)) {
    stop(
      "Multiple stages produce ",
      labels[[anyDuplicated(labels)]],
      ".",
      call. = FALSE
    )
  }
  producer <- stats::setNames(rep(seq_along(nodes), lengths(outputs)), labels)
  produced <- paths[names(paths) %in% labels]
  files <- intersect(labels, names(groups))
  .stage_check_owners(files, groups, produced)
  cache <- produced[names(produced) %in% .yml_dir_get_label_cache(NULL)]
  for (i in seq_along(nodes)) {
    node <- nodes[[i]]
    dependencies <- intersect(as.character(node$files), keys)
    nodes[[i]]$input_files <- dependencies
    dependencies <- if (length(dependencies)) paste0("files-", dependencies)
    missing <- setdiff(
      dependencies[.files_class(dependencies) == "output"],
      labels
    )
    if (length(missing)) {
      stop(
        node$id,
        ": output file group ",
        missing[[1L]],
        " needs an earlier producer.",
        call. = FALSE
      )
    }
    # A parameter under a produced cache is a generated dependency, even
    # when a stale file is already in the checkout.
    if (length(cache)) {
      for (entry in setdiff(node$files, nodes[[i]]$input_files)) {
        matches <- .stage_files(entry, node$id, glob = TRUE, required = FALSE)
        if (!length(matches)) {
          matches <- .path_get(.scripts_expand_dir_ref(entry))
        }
        for (file in matches) {
          resolved <- .path_resolve_links(file, allow_broken = TRUE)
          dependencies <- c(
            dependencies,
            names(cache)[.path_within(resolved, cache)]
          )
        }
      }
    }
    for (label in intersect(c(node$inputs, dependencies), labels)) {
      j <- producer[[label]]
      if (
        !is.null(node$parallel_group) &&
          identical(node$parallel_group, nodes[[j]]$parallel_group) &&
          !identical(node$parallel_branch, nodes[[j]]$parallel_branch)
      ) {
        stop(
          "Stage ",
          node$id,
          " needs ",
          label,
          " from ",
          nodes[[j]]$id,
          " in a sibling parallel pipeline. Declare the producer before the group.",
          call. = FALSE
        )
      }
      if (j >= i) {
        stop(
          "Stage ",
          node$id,
          " needs ",
          label,
          " from ",
          nodes[[j]]$id,
          ". Declare the producer before the consumer. Check for a dependency cycle.",
          call. = FALSE
        )
      }
    }
  }
  nodes
}

# A missing parameter can wait only if the selected work can supply it.
.stage_can_fetch <- function(path, sources) {
  for (source in sources) {
    if (source$cue == "never" || .source_is_direct(source)) {
      next
    }
    for (label in source$content) {
      if (startsWith(label, "files-")) {
        # Include the requested relative path as a possible incoming member
        # even when a file wildcard has no matches in a new checkout.
        relative <- as.character(fs::path_rel(path, .path_get()))
        group <- .yml_files_get(candidates = relative)[[label]]
        possible <- .source_scope(source, label, group$paths)
        if (any(grepl(utils::glob2rx(path), .path_get(unname(possible))))) {
          return(TRUE)
        }
      } else {
        root <- projr_path_get_dir(
          label,
          staged = FALSE,
          format = "absolute",
          create = FALSE
        )
        if (.path_within(path, root)) {
          relative <- as.character(fs::path_rel(path, root))
          if (length(.source_scope(source, label, relative))) {
            return(TRUE)
          }
          if (grepl("[*?[]", relative)) {
            patterns <- .source_select_for(source, label)$files
            includes <- patterns[!startsWith(patterns, "!")]
            # An exact remote selection can satisfy a broader stage glob.
            # Two globs cannot always be resolved until the download.
            if (
              any(grepl("[*?[]", includes)) ||
                any(grepl(
                  utils::glob2rx(relative),
                  .source_scope(source, label, includes)
                ))
            ) {
              return(TRUE)
            }
          }
        }
      }
    }
  }
  FALSE
}

.stage_dependencies <- function(node, prior, sources, generated) {
  entries <- node$file_patterns
  if (!length(entries)) {
    return(character())
  }
  paths <- unlist(
    lapply(entries, function(entry) {
      path <- .scripts_expand_dir_ref(entry)
      if (
        fs::is_absolute_path(path) || any(fs::path_split(path)[[1L]] == "..")
      ) {
        stop(
          node$id,
          ": expected a project-relative file, got ",
          entry,
          ".",
          call. = FALSE
        )
      }
      path <- as.character(fs::path_abs(path, start = .path_get()))
      matches <- .stage_files(entry, node$id, glob = TRUE, required = FALSE)
      if (!length(matches)) {
        .files_check_stage_outputs(path)
        if (!prior && !.stage_can_fetch(path, sources)) {
          stop(node$id, ": missing declared file '", entry, "'.", call. = FALSE)
        }
        return(character())
      }
      .files_check_stage_outputs(matches)
      # A cache file created by an earlier producer will be recreated on replay.
      # Independent parameters stay protected during checkout preparation.
      if (length(generated)) {
        matches <- matches[
          !vapply(
            matches,
            function(file) {
              any(.path_within(.path_resolve_links(file), generated))
            },
            logical(1)
          )
        ]
      }
      matches
    }),
    use.names = FALSE
  )
  unique(as.character(paths))
}
