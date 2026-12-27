.scripts_get <- function(scripts, bump_component, profile) {
  scripts_vec_specified <- .scripts_get_specified(
    scripts,
    bump_component,
    profile
  )
  .scripts_get_final(scripts_vec_specified)
}

.scripts_get_specified <- function(scripts, bump_component, profile) {
  plan <- .pipeline_plan(.pipeline_mode(bump_component), scripts)
  if (!is.null(plan)) {
    return(plan[["scripts"]])
  }
  selection <- .steps_selection(
    .pipeline_mode(bump_component),
    scripts,
    .yml_get(profile)
  )
  .yml_scripts_normalize(selection, "steps")
}

.scripts_get_final <- function(scripts, required = TRUE, seen = NULL) {
  if (is.null(scripts)) {
    return(NULL)
  }
  scripts <- trimws(scripts)
  scripts <- scripts[nzchar(scripts)]
  if (length(scripts) == 0L) {
    return(character(0))
  }

  if (all(startsWith(scripts, "!"))) {
    # Only the engine planner knows which project owns the automatic selection.
    return(scripts)
  }
  scripts_vec_inc <- .scripts_get_inc_specified(
    scripts,
    required = required,
    seen = seen
  )
  scripts_vec_exc <- .scripts_get_exc(scripts)

  selected <- .scripts_drop(scripts_vec_inc, scripts_vec_exc)
  # Quarto can add documents (for example, appendices) after step selection.
  if (any(startsWith(scripts, "!")) && .quarto_project_present(selected)) {
    attr(selected, "excluded_documents") <- scripts[startsWith(scripts, "!")]
  }
  selected
}

# Compare resolved paths, so an exclusion written through a symlinked or
# short-name directory (macOS /var, Windows RUNNER~1) still matches.
.scripts_drop <- function(scripts, excluded, missing = NULL) {
  canonical <- function(x) normalizePath(x, winslash = "/", mustWork = FALSE)
  if (!is.null(missing) && length(excluded)) {
    canonical <- function(x) {
      vapply(
        x,
        .path_resolve_links,
        "",
        allow_broken = TRUE,
        follow_missing = TRUE
      )
    }
  }
  scripts[!canonical(scripts) %in% canonical(excluded)]
}

# Resolve exclusions again at render time, after earlier scripts create files.
.project_excluded_documents <- function(engines) {
  excluded <- attr(engines, "excluded_documents", exact = TRUE)
  if (length(excluded) && "quarto_project" %in% names(engines)) {
    # Plain pipelines apply exclusions independently before combining their
    # selections. A surviving explicit chapter takes priority here.
    files <- .scripts_get_exc(excluded)
    return(files[!.build_path_excluded(files, engines[["quarto_project"]])])
  }
  excluded
}

.scripts_get_exc <- function(scripts) {
  patterns <- substring(scripts[startsWith(scripts, "!")], 2L)
  .scripts_expand_patterns(patterns)
}

.scripts_get_inc_all <- function(missing = NULL) {
  c(
    .scripts_get_inc_all_qmd(missing),
    .scripts_get_inc_all_rmd(missing),
    .scripts_get_inc_all_notebooks(missing),
    .scripts_get_inc_all_code(missing)
  ) |>
    # Byte order, so every locale runs scripts in the same order.
    sort(method = "radix")
}

.scripts_get_inc_all_notebooks <- function(missing = NULL) {
  .scripts_list_top("[.]ipynb$", missing)
}

.scripts_get_inc_all_qmd <- function(missing = NULL) {
  .scripts_list_top("[.]qmd$", missing)
}

.scripts_get_inc_all_rmd <- function(missing = NULL) {
  .scripts_list_top("[.]rmd$", missing)
}

.scripts_list_top <- function(pattern, missing) {
  root <- .path_get()
  scripts <- list.files(
    root,
    pattern = pattern,
    ignore.case = TRUE,
    full.names = TRUE
  )
  if (
    !is.null(missing) &&
      dirname(missing) == root &&
      !startsWith(basename(missing), ".") &&
      grepl(pattern, missing, ignore.case = TRUE)
  ) {
    scripts <- c(scripts, missing)
  }
  scripts
}

# Top-level R and Python scripts, in byte order.
.scripts_get_inc_all_code <- function(missing = NULL) {
  root <- .path_get()
  scripts <- .scripts_list_top("[.](r|py)$", missing)
  scripts <- scripts[
    !startsWith(basename(scripts), "_") & basename(scripts) != "renv_repos.R"
  ]
  hooks <- c(
    unlist(.yml_hooks_get(NULL), use.names = FALSE),
    unlist(.yml_dev_get_hooks(NULL), use.names = FALSE),
    unlist(
      lapply(.yml_get(NULL)[["pipelines"]], function(pipeline) {
        c(pipeline[["hooks"]], lapply(pipeline[["stages"]], `[[`, "hooks"))
      }),
      use.names = FALSE
    )
  )
  hooks <- .scripts_expand_dir_ref(as.character(hooks))
  setdiff(
    scripts,
    as.character(fs::path_abs(hooks, start = root))
  ) |>
    sort(method = "radix")
}

.scripts_get_inc_specified <- function(scripts, required = TRUE, seen = NULL) {
  .scripts_expand_patterns(
    scripts[!startsWith(scripts, "!")],
    required = required,
    select = TRUE,
    seen = seen
  )
}

.scripts_expand_dir_ref <- function(paths, profile = NULL) {
  if (!length(paths)) {
    return(paths)
  }
  nms <- names(paths)
  paths <- as.character(paths)
  if (!any(startsWith(paths, "@"))) {
    names(paths) <- nms
    return(paths)
  }
  template_tokens <- c("version", "branch", "uuid", "git-tag")
  directories <- .yml_dir_get(profile)
  declared <- names(directories)
  scripts_labels <- declared[.yml_dir_label_class_detect_scripts(declared)]

  out <- vapply(
    paths,
    function(entry) {
      if (!startsWith(entry, "@")) {
        return(entry)
      }
      body <- substring(entry, 2L)
      slash <- regexpr("[/\\\\]", body)
      if (slash > 0L) {
        label <- substring(body, 1L, slash - 1L)
        rest <- substring(body, slash + 1L)
      } else {
        label <- body
        rest <- ""
      }
      if (!nzchar(label) || label %in% template_tokens) {
        return(entry)
      }
      if (label %in% scripts_labels) {
        dir_path <- sub("[/\\\\]+$", "", .yml_dir_get_path(label, profile))
        if (!nzchar(rest)) {
          return(dir_path)
        }
        return(file.path(dir_path, rest))
      }
      if (.yml_dir_label_class_detect_scripts(label)) {
        stop(
          "Script directory label '",
          label,
          "' referenced in '",
          entry,
          "' is not declared under directories.",
          call. = FALSE
        )
      }
      entry
    },
    character(1L),
    USE.NAMES = FALSE
  )
  names(out) <- nms
  out
}

.scripts_expand_patterns <- function(
  patterns,
  required = FALSE,
  select = required,
  seen = NULL,
  missing = NULL
) {
  root <- .path_get()
  patterns <- .scripts_expand_dir_ref(patterns)
  paths <- as.character(fs::path_abs(path.expand(patterns), start = root))
  marker <- select & patterns == "@quarto-project"
  literal <- file.exists(paths) | marker
  if (!is.null(missing)) {
    literal[!literal] <- vapply(
      paths[!literal],
      .recovery_literal_match,
      logical(1),
      path = missing
    )
  }
  matches <- lapply(seq_along(paths), function(i) {
    if (marker[i]) {
      return("@quarto-project")
    }
    matched <- if (literal[i]) paths[i] else Sys.glob(paths[i])
    matched <- matched[!dir.exists(matched)]
    if (!is.null(missing) && !literal[i]) {
      matched <- union(matched, .recovery_glob_paths(paths[i], missing))
    }
    if (select) {
      extensions <- tolower(tools::file_ext(matched))
      supported <- extensions %in% c(names(.document_engines), "r", "py")
      # A broad script glob must not schedule generated Markdown or TeX.
      explicit <- !extensions %in% c("md", "tex", "typ") |
        literal[i] |
        extensions == tolower(tools::file_ext(patterns[i]))
      matched <- matched[supported & explicit]
      if (required && !length(matched)) {
        stop(
          "Script '",
          patterns[i],
          "' does not exist or match any supported files.",
          call. = FALSE
        )
      }
    }
    sort(matched, method = "radix")
  })
  files <- as.character(unlist(matches, use.names = FALSE))
  branches <- names(patterns)
  keep <- !duplicated(files) & !files %in% seen$files
  if (!is.null(branches)) {
    names(files) <- rep(branches, lengths(matches))
    grouped <- nzchar(names(files))
    # Retain matches from different branches for conflict checking after
    # exclusions. Within each branch an overlapping glob still runs once.
    keep[grouped] <- !duplicated(data.frame(
      file = files[grouped],
      branch = names(files)[grouped]
    ))
  }
  explicit <- rep(literal, lengths(matches))
  keep[explicit] <- keep[explicit] |
    duplicated(files[explicit]) |
    files[explicit] %in% seen$literals
  if (!is.null(seen)) {
    seen$files <- union(seen$files, files)
    seen$literals <- union(seen$literals, files[explicit])
  }
  files[keep]
}
