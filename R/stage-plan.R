# Plain pipelines and inline scripts retain their place between dependency graphs.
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
      c("steps", "hooks", "inputs", "outputs", "files", "always-run")
    )
    if (is.null(stage[["steps"]])) {
      stop(field, ".steps must declare the stage's scripts.", call. = FALSE)
    }
    hooks <- stage[["hooks"]]
    .yml_check_remote_mapping(
      hooks,
      paste0(field, ".hooks"),
      c("pre", "post", "both")
    )
    for (phase in names(hooks)) {
      .stage_strings(hooks[[phase]], paste(field, "hooks", phase, sep = "."))
    }
    always_run <- stage[["always-run"]] %||% FALSE
    .assert_flag(always_run, nm = paste0(field, ".always-run"))
    outputs <- .stage_strings(stage[["outputs"]], paste0(field, ".outputs"))
    if (!length(outputs) && !always_run) {
      stop(field, " requires output labels or always-run: true.", call. = FALSE)
    }
    list(
      id = paste(name, nm, sep = ":"),
      barrier = FALSE,
      scripts = .yml_scripts_normalize(
        stage[["steps"]],
        paste0(field, ".steps"),
        stage_outputs = outputs
      ),
      inputs = .stage_strings(stage[["inputs"]], paste0(field, ".inputs")),
      outputs = outputs,
      files = .stage_strings(stage[["files"]], paste0(field, ".files")),
      pre = unique(.hook_phase_hooks(hooks, "pre")),
      post = unique(.hook_phase_hooks(hooks, "post")),
      always_run = always_run
    )
  })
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
.stage_plan <- function(plan, quarto_profile = NULL, inspect_quarto = TRUE) {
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
      "Scripts directories cannot be stage inputs or outputs (use 'files' instead): ",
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
  if (anyDuplicated(outputs)) {
    stop(
      "Multiple stages produce ",
      outputs[[anyDuplicated(outputs)]],
      ".",
      call. = FALSE
    )
  }
  # Validate configured publication directories and the build's staged paths.
  paths <- unlist(lapply(c(FALSE, TRUE), function(staged) {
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
  nodes <- lapply(.stage_order(nodes), function(node) {
    scripts <- .scripts_get_final(
      node$scripts,
      seen = if (startsWith(node$id, ":inline")) inline
    )
    engines <- .engines_get(scripts, quarto_profile, inspect_quarto)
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
      node$file_patterns <- node$files
      node$files <- .stage_files(node$files, node$id, glob = TRUE)
    }
    node$scripts <- as.character(.path_get(as.character(unlist(
      engines,
      use.names = FALSE
    ))))
    node
  })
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
          node$barrier && !any(startsWith(node$selection, "!"))
        },
        logical(1)
      ))
    ) {
      selection <- unlist(lapply(nodes[span], `[[`, "selection"))
      last <- max(span)
      nodes[[last]]$engines <- .engines_get(
        selection,
        quarto_profile,
        inspect_quarto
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

.stage_files <- function(entries, id, glob, required = TRUE) {
  expanded <- .scripts_expand_dir_ref(entries)
  matches <- lapply(seq_along(entries), function(i) {
    path <- as.character(.path_get(path.expand(expanded[[i]])))
    files <- if (glob && !file.exists(path)) Sys.glob(path) else path
    files <- files[file.exists(files) & fs::is_file(files)]
    if (required && !length(files)) {
      stop(id, ": missing declared file '", entries[[i]], "'.", call. = FALSE)
    }
    sort(files, method = "radix")
  })
  unique(as.character(unlist(matches, use.names = FALSE)))
}

# Take the earliest currently ready node, including newly ready predecessors
# of later declarations. Barriers depend on earlier nodes and block later ones.
.stage_order <- function(nodes) {
  producer <- rep(seq_along(nodes), lengths(lapply(nodes, `[[`, "outputs")))
  names(producer) <- unlist(lapply(nodes, `[[`, "outputs"), use.names = FALSE)
  barriers <- which(vapply(nodes, `[[`, logical(1), "barrier"))
  dependencies <- lapply(seq_along(nodes), function(i) {
    before <- if (i %in% barriers) seq_len(i - 1L) else barriers[barriers < i]
    upstream <- producer[intersect(nodes[[i]]$inputs, names(producer))]
    c(before, upstream)
  })
  order <- integer()
  remaining <- seq_along(nodes)
  while (length(remaining)) {
    ready <- vapply(
      dependencies[remaining],
      function(deps) all(deps %in% order),
      logical(1)
    )
    if (!any(ready)) {
      ids <- vapply(nodes[remaining], `[[`, character(1), "id")
      stop(
        "Stage dependency cycle or conflicting ordered barrier involving ",
        paste(ids, collapse = ", "),
        ".",
        call. = FALSE
      )
    }
    next_node <- remaining[which(ready)[[1L]]]
    order <- c(order, next_node)
    remaining <- remaining[remaining != next_node]
  }
  nodes[order]
}
