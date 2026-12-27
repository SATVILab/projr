#' Look up the paths declared for a file group
#'
#' A group such as `files.raw` is looked up as `"files-raw"`. The vector
#' retains literal paths and their optional names, even if the files do not
#' exist yet. Unnamed wildcards expand in place to current matches in byte
#' order, once per path. Use `*.csv` for root files and `data/**/*.csv` for
#' files in `data/` and its subdirectories. See `vignette("config-reference")`
#' for exclusions and missing-file policies.
#'
#' @param label File group label, including the `files-` prefix.
#' @param format Use `"absolute"` for full paths. Both `"relative"` and
#'   `"auto"` return paths relative to the current working directory.
#' @return A character vector of file paths.
#' @seealso [projr_path_get_dir()]
#' @export
#' @examples
#' dir <- tempfile()
#' dir.create(dir)
#' old_wd <- setwd(dir)
#' writeLines("files: {raw: ['*.csv', {notes: notes.txt}]}", "_projr.yml")
#' writeLines("value", "survey.csv")
#' projr_path_get_files("files-raw")
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_path_get_files <- function(
  label,
  format = c("auto", "relative", "absolute")
) {
  format <- match.arg(format)
  .assert_string(label, TRUE)
  groups <- .yml_files_get()
  if (!label %in% names(groups)) {
    stop("Unknown file group: ", label, call. = FALSE)
  }
  paths <- groups[[label]]$paths
  absolute <- .files_targets(unname(paths))
  result <- if (format == "absolute") {
    absolute
  } else {
    .path_force_rel(absolute, normalizePath(".", winslash = "/"))
  }
  names(result) <- names(paths)
  result
}

.yml_files_normalize <- function(groups) {
  .yml_check_remote_mapping(groups, "files")
  for (key in names(groups)) {
    label <- paste0("files-", key)
    .assert_directory_labels(label)
    if (
      !grepl("^(raw|output)", .dir_label_strip(key)) ||
        grepl("-empty$", label, ignore.case = TRUE)
    ) {
      stop("Invalid file group: files.", key, call. = FALSE)
    }
    group <- groups[[key]]
    if (!is.list(group) || is.null(names(group))) {
      group <- list(paths = group)
    }
    unknown <- setdiff(
      names(group),
      c(
        "paths",
        "missing",
        "ignore",
        "ignore-git",
        "ignore-rbuild",
        "ignore-even-if-inactive"
      )
    )
    if (length(unknown)) {
      stop(
        "Unknown key in files.",
        key,
        ": ",
        paste(unknown, collapse = ", "),
        ". Put named file paths under paths:.",
        call. = FALSE
      )
    }
    if ("paths" %in% names(group)) {
      .yml_files_paths(group$paths, key)
    }
    .assert_in_single(
      group$missing,
      c("error", "warn", "ignore"),
      nm = paste0("files.", key, ".missing")
    )
    .yml_dir_check_label_ignore(group)
    groups[[key]] <- group
  }
  if (anyDuplicated(.dir_label_strip(names(groups)))) {
    stop("File group names must resolve to distinct labels.", call. = FALSE)
  }
  groups
}

.yml_files_paths <- function(value, key) {
  entries <- as.list(value)
  paths <- character(length(entries))
  aliases <- names(entries) %||% rep("", length(entries))
  for (i in seq_along(entries)) {
    entry <- entries[[i]]
    if (
      is.list(entry) &&
        length(entry) == 1L &&
        !is.null(names(entry)) &&
        !nzchar(aliases[[i]])
    ) {
      aliases[[i]] <- names(entry)[[1L]]
      entry <- entry[[1L]]
    }
    .assert_string(entry, TRUE, nm = paste0("files.", key, ".paths"))
    paths[[i]] <- entry
  }
  if (anyDuplicated(aliases[nzchar(aliases)])) {
    stop("Duplicate file name in files.", key, call. = FALSE)
  }
  patterns <- grepl("[*?]", paths)
  if (any(patterns & nzchar(aliases))) {
    stop("Wildcards must be unnamed in files.", key, call. = FALSE)
  }
  .files_check_relative(paths, patterns = patterns)
  if (anyDuplicated(tolower(paths[!patterns]))) {
    stop("Duplicate file path in files.", key, call. = FALSE)
  }
  if (any(nzchar(aliases))) {
    names(paths) <- aliases
  }
  paths
}

.files_reserved <- function(paths) {
  grepl(
    paste0(
      "(^|/)([.]git|[.]projr|[.]projr-source-[^/]+|[.]projr-get-[^/]+)(/|$)",
      "|^(_projr|renv|[.]venv|man)(/|$)",
      "|^(_projr([-_].*)?[.]ya?ml|_quarto([-_].*)?[.]ya?ml|_bookdown[.]ya?ml",
      "|[.]gitignore|[.]rbuildignore|version|description|namespace|changelog[.]md",
      "|buildlog[.]md|manifest[.]csv|citation[.]cff|codemeta[.]json",
      "|inst/citation|r/sysdata[.]rda|readme[.](rmd|md)|readme_files|renv[.]lock",
      "|uv[.]lock|requirements[.]lock|[.]rprofile|[.]renviron|_environment([.]local)?)(/|$)"
    ),
    tolower(paths)
  )
}

.files_check_relative <- function(paths, patterns = FALSE) {
  checked <- paths
  if (any(patterns)) {
    checked[patterns] <- gsub("[*?]", "x", paths[patterns])
  }
  bad <- paths[
    !.path_rel_is_safe(checked, windows = TRUE) |
      (!patterns & .files_reserved(paths))
  ]
  if (length(bad)) {
    stop("Unsafe or reserved file path: ", bad[[1L]], call. = FALSE)
  }
  invisible(paths)
}

.files_targets <- function(paths, root = .path_get()) {
  if (!length(paths)) {
    return(character())
  }
  .files_check_relative(paths)
  .path_check_no_links(root, paths)
  targets <- file.path(root, paths)
  .project_write_path(targets, root)
  bad <- targets[dir.exists(targets)]
  if (length(bad)) {
    stop("Expected a file, found a directory: ", bad[[1L]], call. = FALSE)
  }
  invisible(targets)
}

# Looking up labels must not walk the checkout or change historical scope.
.files_labels <- function(profile = NULL) {
  paste0("files-", names(.yml_get(profile)[["files"]]), recycle0 = TRUE)
}

.yml_files_get <- function(
  profile = NULL,
  groups = .yml_get(profile)[["files"]],
  candidates = NULL,
  expand = TRUE,
  missing = NULL
) {
  if (!length(groups)) {
    return(list())
  }
  for (key in names(groups)) {
    if ("paths" %in% names(groups[[key]])) {
      groups[[key]]$paths <- .yml_files_paths(groups[[key]]$paths, key)
    }
  }
  if (expand) {
    paths <- .files_paths(groups)
    patterns <- paths[grepl("[*?]", paths)]
    if (length(patterns)) {
      protected <- .files_protected(
        profile,
        missing = if (!is.null(missing)) .path_get(missing)
      )
      if (is.null(candidates)) {
        candidates <- .files_list(patterns, protected)
        # A cleared output must pass the same exclusions as a live tree walk.
        if (!is.null(missing)) {
          parts <- c(missing, .files_parent_patterns(missing))
          if (
            !any(.files_excluded(
              parts,
              protected,
              directory = parts != missing
            ))
          ) {
            candidates <- union(candidates, missing)
          }
        }
      } else {
        candidates <- candidates[!.files_excluded(candidates, protected)]
      }
      groups <- lapply(groups, .files_expand, candidates = candidates)
    }
  }
  stats::setNames(groups, paste0("files-", names(groups)))
}

.files_class <- function(labels) {
  ifelse(
    startsWith(.dir_label_strip(sub("^files-", "", labels)), "raw"),
    "raw",
    "output"
  )
}

.files_paths <- function(groups) {
  as.character(unlist(lapply(groups, `[[`, "paths"), use.names = FALSE))
}

.files_configured_scripts <- function(profile = NULL, missing = NULL) {
  root <- .path_get()
  hooks <- unlist(
    lapply(.hook_phases, function(phase) {
      c(.build_hooks_paths(phase), .build_hooks_paths(phase, TRUE))
    }),
    use.names = FALSE
  )
  expand <- function(selection, seen = NULL) {
    if (!is.null(selection)) {
      selection <- trimws(selection)
      selection <- selection[nzchar(selection)]
    }
    automatic <- is.null(selection)
    selection <- selection %||% character()
    excludes <- substring(selection[startsWith(selection, "!")], 2L)
    exc <- .scripts_expand_patterns(excludes, missing = missing)
    automatic <- automatic ||
      (length(selection) && all(startsWith(selection, "!")))
    # A project can read a restored output through a link with another extension.
    inputs <- character()
    if (
      !is.null(missing) &&
        (automatic || "@quarto-project" %in% selection) &&
        .quarto_project_present(selection)
    ) {
      inputs <- .build_quarto_project_files(
        .build_quarto_project_config(),
        missing
      )
    }
    if (automatic) {
      scripts <- union(.scripts_get_inc_all(missing), inputs)
      if (
        !is.null(missing) &&
          file.exists(.path_get("_bookdown.yml"))
      ) {
        chapters <- unlist(
          .build_bookdown_sources(missing = missing),
          use.names = FALSE
        )
        scripts <- union(
          scripts,
          as.character(fs::path_abs(chapters, start = root))
        )
      }
      return(.scripts_drop(scripts, exc, missing))
    }
    includes <- selection[!startsWith(selection, "!")]
    resolved <- .scripts_expand_patterns(
      includes,
      select = TRUE,
      seen = seen,
      missing = missing
    )
    literals <- .scripts_expand_dir_ref(includes, profile)
    literals <- as.character(fs::path_abs(
      literals[!grepl("[*?\\[]", literals)],
      start = root
    ))
    exc_literals <- .scripts_expand_dir_ref(excludes, profile)
    exc_literals <- as.character(fs::path_abs(
      exc_literals[!grepl("[*?\\[]", exc_literals)],
      start = root
    ))
    excluded <- c(exc, exc_literals)
    scripts <- unique(.scripts_drop(c(resolved, literals), excluded, missing))
    if (length(inputs)) {
      return(union(scripts, .scripts_drop(inputs, excluded, missing)))
    }
    if (!is.null(missing)) {
      attr(scripts, "excluded_documents") <- excluded
      # Literal fallbacks protect paths but do not add chapters to the render.
      ext <- tolower(tools::file_ext(intersect(scripts, resolved)))
      attr(scripts, "quarto_chapters") <- any(ext %in% c("qmd", "ipynb"))
    }
    scripts
  }
  selected <- lapply(c("patch", "dev"), function(mode) {
    plan <- .pipeline_plan(.pipeline_mode(mode))
    nodes <- plan$stages
    selections <- if (is.null(plan)) {
      list(expand(.scripts_get_specified(NULL, mode, profile)))
    } else {
      inline <- new.env(parent = emptyenv())
      lapply(nodes, function(node) {
        expand(node$scripts, seen = if (startsWith(node$id, ":inline")) inline)
      })
    }
    stage_hooks <- lapply(nodes, function(node) {
      .scripts_expand_dir_ref(c(node$pre, node$post), profile)
    })
    paths <- c(selections, stage_hooks)
    # Only retained documents share the combined book's exclusions. Explicit
    # scripts have already been filtered independently in their own lists.
    has_chapters <- function(x) isTRUE(attr(x, "quarto_chapters"))
    chapters <- which(vapply(selections, has_chapters, logical(1)))
    if (!length(chapters) || !.quarto_project_present()) {
      return(paths)
    }
    config <- .build_quarto_project_config()
    if (!identical(config$project$type, "book")) {
      return(paths)
    }
    files <- .path_resolve_root(.quarto_retained_book_files(config$book))
    if (!length(files)) {
      return(paths)
    }
    span <- seq.int(min(chapters), max(chapters))
    plain <- function(node) node$barrier && is.null(node$parallel_group)
    if (length(span) > 1L && !all(vapply(nodes[span], plain, logical(1)))) {
      return(c(paths, files))
    }
    excluded <- .stage_excluded_documents(selections[span])
    c(paths, .scripts_drop(files, excluded, missing))
  })
  unique(c(unlist(selected, use.names = FALSE), hooks))
}

.files_check_stage_outputs <- function(
  stage_files,
  output = .build_files_outputs(),
  root = fs::path_real(.path_get()),
  follow_missing = FALSE
) {
  if (length(stage_files) && length(output)) {
    inputs <- vapply(
      stage_files,
      .path_resolve_links,
      "",
      allow_broken = TRUE,
      follow_missing = follow_missing
    )
    conflict <- tolower(file.path(root, output)) %in% tolower(inputs)
    if (any(conflict)) {
      stop(
        "Stage input ",
        output[conflict][[1L]],
        " is also a declared output file.",
        call. = FALSE
      )
    }
  }
  invisible(NULL)
}

.files_check <- function(
  profile = NULL,
  scripts = NULL,
  stage_files = NULL,
  candidates = NULL,
  groups = .yml_files_get(profile, candidates = candidates),
  missing = NULL
) {
  follow_missing <- !is.null(missing)
  if (!length(groups)) {
    return(invisible(NULL))
  }

  labels <- names(groups)
  dirs <- .yml_dir_get(profile)
  if (
    anyDuplicated(.dir_label_strip(labels)) ||
      any(.dir_label_strip(labels) %in% .dir_label_strip(names(dirs)))
  ) {
    stop(
      "File and directory labels must resolve to distinct names.",
      call. = FALSE
    )
  }
  for (label in labels) {
    if (is.null(groups[[label]]$paths)) {
      stop("Declare paths for file group ", label, ".", call. = FALSE)
    }
    for (type in c("git", "rbuild")) {
      .ignore_get_setting(label, type, groups[[label]])
    }
  }
  root <- as.character(fs::path_real(.path_get()))
  paths <- .files_paths(groups)
  if (!length(paths)) {
    return(invisible(groups))
  }
  targets <- .files_targets(paths, root)
  study <- .analysis_library(validate = FALSE, follow_missing = follow_missing)
  if (!is.null(study) && any(.path_within(tolower(targets), tolower(study)))) {
    stop("Declared file overlaps settings.r.library.", call. = FALSE)
  }
  lower <- tolower(paths)
  if (anyDuplicated(lower[!duplicated(paths)])) {
    stop("Declared file paths differ only in case.", call. = FALSE)
  }
  parents <- unique(dirname(lower))
  while (length(parents <- setdiff(parents, "."))) {
    if (any(parents %in% lower)) {
      stop(
        "A declared file is the parent of another declared file.",
        call. = FALSE
      )
    }
    parents <- unique(dirname(parents))
  }

  raw <- .files_paths(groups[.files_class(labels) == "raw"])
  output <- .files_paths(groups[.files_class(labels) == "output"])
  if (any(raw %in% output)) {
    stop("A file is declared as both raw and output.", call. = FALSE)
  }
  .files_check_stage_outputs(stage_files, output, root, follow_missing)
  if (is.null(scripts)) {
    scripts <- .files_configured_scripts(profile, missing)
  }
  code <- as.character(fs::path_abs(scripts, start = root))
  code <- vapply(
    code,
    .path_resolve_links,
    "",
    allow_broken = TRUE,
    follow_missing = follow_missing
  )
  if (any(tolower(file.path(root, paths)) %in% tolower(code))) {
    stop("A declared file is also a build script or hook.", call. = FALSE)
  }
  for (label in names(dirs)) {
    is_raw <- .yml_dir_label_class_detect_raw(label)
    is_output <- .yml_dir_label_class_detect_output(label)
    is_docs <- .yml_dir_label_class_detect_docs(label)
    is_cache <- .yml_dir_label_class_detect_cache(label)
    directory <- .dir_resolve_check_path(
      label,
      profile,
      follow_missing = follow_missing
    )
    # Even inactive stages must keep their inputs outside managed outputs.
    if (
      follow_missing &&
        (is_output || is_docs) &&
        .path_within_resolved(missing, directory)
    ) {
      .files_check_stage_outputs(
        .dir_configured_stage_files(profile, missing),
        .path_force_rel(missing, root),
        root,
        follow_missing = TRUE
      )
    }
    included <- .path_within(tolower(targets), tolower(directory))
    # A declared file cannot occupy the directory or any of its parents.
    conflict <- .path_within(tolower(directory), tolower(targets))
    if (any(included)) {
      inside <- paths[included]
      case_mismatch <- directory != root &
        !startsWith(targets[included], paste0(directory, "/"))
      conflict[included] <- conflict[included] |
        case_mismatch |
        (inside %in% raw & (is_output || is_cache || is_docs)) |
        (inside %in% output & (is_raw || is_cache || is_docs))
    }
    if (any(conflict)) {
      stop(
        "Declared file conflicts with directory ",
        label,
        " (",
        directory,
        "): ",
        paths[conflict][[1L]],
        ". Move the file or configure a separate directory.",
        call. = FALSE
      )
    }
  }
  invisible(groups)
}

.ignore_files_paths <- function(type, across_profiles, ignored = TRUE) {
  active <- .yml_files_get()
  profiles <- if (across_profiles) {
    files <- .yml_config_file_profile(.yml_config_files())
    setdiff(c("default", files), "local")
  }
  profiles <- unique(profiles)
  selected <- c(TRUE, profiles %in% projr_profile_get())
  groups <- list(active)
  if (length(profiles)) {
    base <- .yml_get_default()[["files"]]
    local <- Filter(
      function(group) is.null(group$paths),
      .yml_get_local()[["files"]]
    )
    groups <- c(
      groups,
      lapply(profiles, function(profile) {
        profile_files <- if (profile != "default") {
          .yml_get_profile_ind(profile)[["files"]]
        }
        .yml_files_get(
          groups = .yml_merge(base, profile_files, local, parents = "files")
        )
      })
    )
  }
  paths <- character()
  for (i in seq_along(groups)) {
    for (label in names(groups[[i]])) {
      group <- groups[[i]][[label]]
      keep <- group[["ignore-even-if-inactive"]] %||% TRUE
      .assert_flag(keep, TRUE)
      if (
        (selected[[i]] || keep) &&
          identical(.ignore_get_setting(label, type, group), ignored)
      ) {
        paths <- c(paths, unname(group$paths))
      }
    }
  }
  unique(paths)
}

.ignore_files_rules <- function(type, across_profiles) {
  paths <- .ignore_files_paths(type, across_profiles, ignored = TRUE)
  if (!length(paths)) {
    return(character())
  }
  if (type == "git") {
    .ignore_git_file_rules(paths)
  } else {
    paste0("^", .regex_escape(paths), "$")
  }
}

.files_raw_labels <- function(profile = NULL) {
  virtual <- .files_labels(profile)
  c(.yml_dir_get_label_raw(profile), virtual[.files_class(virtual) == "raw"])
}
