#' @title Check active `projr` settings.
#'
#' @description
#' Checks correctness of active `projr` settings.

#' @param profile character().
#' Profile to validate with its inherited and local settings.
#' If not supplied, then the merged profile is used.
#' Default is NULL.
#'
#' @return
#' Returns `TRUE` if all checks pass.
#' Otherwise throws an error.
#'
#' @export
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-check")
#' dir.create(dir)
#' old_wd <- setwd(dir)
#' writeLines(
#'   c(
#'     "directories:",
#'     "  output:",
#'     "    path: _output"
#'   ),
#'   "_projr.yml"
#' )
#'
#' projr_yml_check()
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_yml_check <- function(profile = NULL) {
  explicit <- !is.null(profile)
  if (explicit) {
    .assert_string(profile)
    old_profile <- Sys.getenv("PROJR_PROFILE", unset = NA_character_)
    Sys.setenv(PROJR_PROFILE = profile)
    on.exit(
      if (is.na(old_profile)) {
        Sys.unsetenv("PROJR_PROFILE")
      } else {
        Sys.setenv(PROJR_PROFILE = old_profile)
      }
    )
    profile <- NULL
  }
  .with_error_class(
    {
      value <- if (explicit) .config_live() else .config_current()
      restore_config <- .config_scope(value)
      on.exit(restore_config(), add = TRUE)
      .yml_check_top_level(value)
      .yml_settings_hashing(profile)
      .yml_settings_git(profile)
      .content_cache_default(profile)
      .interpreter_settings("r")
      .interpreter_settings("python")
      .interpreter_warn_shared_paths(value)
      .parallel_settings(profile)
      .yml_dir_check(profile)
      .yml_build_check(profile)
      .yml_dev_check(profile)
      .comp_check(.yml_get(profile)[["comp"]])
      .yml_metadata_check(profile)
      .yml_scripts_check(profile)
      .yml_hooks_check_config(profile)
      .yml_cite_check_config(profile)
      .yml_restrictions_check_config(profile)
      .dir_check_overlaps(profile)
      .files_check(profile)
    },
    "projr_config_error"
  )
  invisible(TRUE)
}

.yml_settings_hashing <- function(profile = NULL) {
  settings <- .yml_get(profile)[["settings"]] %||% list()
  if (!is.list(settings) || (length(settings) && is.null(names(settings)))) {
    stop("settings must be a YAML mapping.", call. = FALSE)
  }
  if (length(settings)) {
    .assert_in(
      names(settings),
      c(
        "hashing",
        "parallel",
        "version-format",
        "self-contained-html",
        "cache-content",
        "git",
        "r",
        "python"
      ),
      nm = "settings"
    )
  }
  if ("self-contained-html" %in% names(settings)) {
    .assert_flag(
      settings[["self-contained-html"]],
      nm = "settings.self-contained-html"
    )
  }
  hashing <- settings[["hashing"]] %||% list()
  if (!is.list(hashing) || (length(hashing) && is.null(names(hashing)))) {
    stop("settings.hashing must be a YAML mapping.", call. = FALSE)
  }
  if (length(hashing)) {
    .assert_in(
      names(hashing),
      c("approach", "cores", "algorithm"),
      nm = "settings.hashing"
    )
  }

  approach <- hashing[["approach"]] %||% "cpp"
  .assert_string(approach, TRUE, nm = "settings.hashing.approach")
  .assert_in(approach, c("cpp", "legacy"), nm = "settings.hashing.approach")

  cores <- hashing[["cores"]] %||% 1L
  .assert_count(
    cores,
    minimum = 1L,
    required = TRUE,
    nm = "settings.hashing.cores"
  )

  algorithm <- hashing[["algorithm"]] %||% "blake3"
  .assert_string(algorithm, TRUE, nm = "settings.hashing.algorithm")
  .assert_in(
    algorithm,
    c("blake3", "sha256"),
    nm = "settings.hashing.algorithm"
  )

  list(approach = approach, cores = as.integer(cores), algorithm = algorithm)
}

.yml_settings_hash_engine <- function(profile = NULL) {
  .yml_settings_hashing(profile)$approach
}

.yml_settings_hash_cores <- function(profile = NULL) {
  .yml_settings_hashing(profile)$cores
}

.yml_settings_hash_algorithm <- function(profile = NULL) {
  .yml_settings_hashing(profile)$algorithm
}

.yml_settings_git <- function(profile = NULL) {
  settings <- .yml_get(profile)[["settings"]] %||% list()
  git <- settings[["git"]] %||% list()
  if (!is.list(git) || (length(git) && is.null(names(git)))) {
    stop("settings.git must be a YAML mapping.", call. = FALSE)
  }
  if (length(git)) {
    .assert_in(names(git), "ignore-undeclared", nm = "settings.git")
  }
  ignore_undeclared <- git[["ignore-undeclared"]] %||% TRUE
  .assert_flag(ignore_undeclared, TRUE, nm = "settings.git.ignore-undeclared")
  list(ignore_undeclared = ignore_undeclared)
}

.yml_settings_git_ignore_undeclared <- function(profile = NULL) {
  .yml_settings_git(profile)$ignore_undeclared
}

# directory
# ----------------------
.yml_dir_check <- function(profile) {
  yml_dir <- .yml_dir_get(profile)
  nm_vec <- names(yml_dir)
  .assert_len(nm_vec, unique(nm_vec) |> length())
  .assert_len(nm_vec, nm_vec[nzchar(nm_vec)] |> length())
  .assert_directory_labels(nm_vec)
  .yml_dir_check_not_project(nm_vec)

  # Check that no directory label ends in "-empty"
  labels_ending_empty <- nm_vec[grepl("-empty$", nm_vec)]
  if (length(labels_ending_empty) > 0) {
    stop(
      "Directory labels must not end in '-empty'. ",
      "Invalid label(s): ",
      paste0(labels_ending_empty, collapse = ", "),
      call. = FALSE
    )
  }

  if (!length(nm_vec)) {
    return(invisible(TRUE))
  }
  for (x in nm_vec) {
    .yml_dir_check_label(x, profile)
  }
  .yml_dir_check_cache_single(yml_dir, "projr")
  .content_cache_check_dirs(profile, yml_dir)
  .yml_dir_include_plan(.yml_get(profile)[["directories"]], profile)
  invisible(TRUE)
}

# directory labels
# ----------------------

.yml_dir_check_cache_flag <- function(yml_label, label, flag) {
  if (!flag %in% names(yml_label)) {
    return(invisible(TRUE))
  }
  .assert_flag(
    yml_label[[flag]],
    TRUE,
    nm = paste0("directories.", label, ".", flag)
  )
  if (!.yml_dir_label_class_detect_cache(label)) {
    stop(
      "directories.",
      label,
      ".",
      flag,
      " is only allowed on cache directories.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

.yml_dir_check_cache_single <- function(directories, flag) {
  selected <- names(Filter(
    function(x) is.list(x) && isTRUE(x[[flag]]),
    directories
  ))
  if (length(selected) > 1L) {
    stop(
      "Only one cache directory can set ",
      flag,
      ": true. Found ",
      paste(selected, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  selected
}

# `project` always means the project root, so it is never declared.
.yml_dir_check_not_project <- function(label) {
  if ("project" %in% label) {
    stop(
      "directories.project is not allowed: the project label always ",
      "refers to the project root. Remove it from directories.",
      call. = FALSE
    )
  }
  # A GitHub release keeps projr's metadata in `projr.zip`.
  if ("projr" %in% label) {
    stop(
      "directories.projr is not allowed: projr is reserved for archive ",
      "metadata. Rename the directory label.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

.yml_dir_check_label <- function(label, profile) {
  yml_label <- .yml_dir_get_label(label, profile)
  if ("source" %in% names(yml_label)) {
    stop(
      "directories.",
      label,
      ".source is no longer supported. Register the remote under remotes ",
      "and select it with build.source.",
      call. = FALSE
    )
  }
  .assert_in(
    names(yml_label),
    c(
      "path",
      "ignore-git",
      "ignore-rbuild",
      "ignore",
      "ignore-even-if-inactive",
      "output",
      "include",
      "documents",
      "license",
      "hash",
      "package",
      "projr",
      "cache",
      "cache-store"
    )
  )
  .yml_dir_check_cache_flag(yml_label, label, "projr")
  .yml_dir_check_cache_flag(yml_label, label, "cache-store")
  if ("cache" %in% names(yml_label)) {
    .assert_flag(
      yml_label[["cache"]],
      TRUE,
      nm = paste0("directories.", label, ".cache")
    )
  }
  if (.yml_dir_label_class_detect_scripts(label)) {
    bad <- intersect(
      names(yml_label),
      c("output", "include", "license", "hash", "package")
    )
    if (length(bad)) {
      stop(
        "directories.",
        label,
        " is a scripts directory and cannot set ",
        paste(bad, collapse = ", "),
        ".",
        call. = FALSE
      )
    }
  }
  if ("documents" %in% names(yml_label)) {
    if (!.yml_dir_label_class_detect_docs(label)) {
      stop(
        "directories.",
        label,
        ".documents requires a docs label.",
        call. = FALSE
      )
    }
    .assert_chr(
      unlist(yml_label[["documents"]], use.names = FALSE),
      nm = paste0("directories.", label, ".documents")
    )
  }
  yml_label |>
    .yml_dir_check_label_path(label, profile) |>
    .yml_dir_check_label_ignore() |>
    .yml_dir_check_label_git_track_adjust() |>
    .yml_dir_check_label_output(label, profile)
}

.yml_dir_check_label_path <- function(yml_label, label, profile) {
  .assert_string(
    yml_label[["path"]],
    required = label != "data",
    nm = paste0("directories.", label, ".path")
  )
  .yml_dir_check_label_path_restricted(yml_label, label, profile)

  yml_label
}

.yml_dir_check_label_path_restricted <- function(yml_label, label, profile) {
  restricted <- c("man", "R", "tests")
  if (
    label %in%
      c(
        .yml_dir_get_label_in(profile),
        .yml_dir_get_label_output(profile),
        .yml_dir_get_label_scripts(profile)
      )
  ) {
    path <- .path_resolve_root(yml_label[["path"]])
    reserved <- .path_get(restricted)
    .assert_path_not_sub(path, reserved)
    if (.yml_dir_label_class_detect_raw(label)) {
      # An unversioned dev build still has a run context.
      if (
        nzchar(.template_run_value("PROJR_BUILD_UUID")) ||
          nzchar(.template_run_value("PROJR_BUILD_VERSION"))
      ) {
        path <- .path_resolve_root(.template_expand(yml_label[["path"]]))
      }
      resolved <- .path_resolve_links(path, allow_broken = TRUE)
      .dir_get_label_check_not_root(resolved, label)
      inside <- vapply(
        reserved,
        function(dir) {
          .path_within_resolved(
            resolved,
            .path_resolve_links(dir, allow_broken = TRUE)
          )
        },
        logical(1L)
      )
      if (any(inside)) {
        stop(
          "directories.",
          label,
          ".path resolves to ",
          resolved,
          " inside the reserved project directory ",
          reserved[inside][[1L]],
          call. = FALSE,
          class = "projr_invalid_input"
        )
      }
    }
  }
  invisible(TRUE)
}

.dir_resolve_check_path <- function(label, profile = NULL) {
  raw_path <- if (identical(label, "data")) {
    "data"
  } else {
    .yml_dir_get_path_raw(label, profile)
  }
  path <- tryCatch(.template_expand(raw_path), error = function(e) raw_path)
  .path_resolve_links(.path_resolve_root(path), allow_broken = TRUE)
}

.dir_configured_stage_files <- function(profile = NULL) {
  pipelines <- .yml_get(profile)[["pipelines"]]
  if (!is.list(pipelines) || !length(pipelines)) {
    return(character())
  }
  entries <- unlist(
    lapply(pipelines, function(pipeline) {
      stages <- pipeline[["stages"]]
      if (!is.list(stages) || !length(stages)) {
        return(character())
      }
      unlist(
        lapply(stages, function(stage) {
          c(
            as.character(unlist(stage[["files"]], use.names = FALSE)),
            as.character(unlist(stage[["hooks"]], use.names = FALSE))
          )
        }),
        use.names = FALSE
      )
    }),
    use.names = FALSE
  )
  entries <- unique(entries[!is.na(entries) & nzchar(entries)])
  if (!length(entries)) {
    return(character())
  }
  expanded <- .scripts_expand_dir_ref(entries)
  unique(unlist(
    lapply(expanded, function(entry) {
      path <- as.character(.path_get(path.expand(entry)))
      matches <- if (!file.exists(path)) Sys.glob(path) else path
      if (length(matches)) matches else path
    }),
    use.names = FALSE
  ))
}

# An ordinary cache can contain staging only as its managed direct subtree.
# Other layouts could publish another checkout's files or clear user data.
.staging_check_caches <- function(profile = NULL) {
  labels <- .yml_dir_get_label_cache(profile)
  if (!length(labels)) {
    return(invisible(NULL))
  }
  staging <- .path_resolve_links(
    .path_resolve_root(.dir_get_build_root(profile)),
    allow_broken = TRUE
  )
  for (label in labels) {
    path <- .dir_resolve_check_path(label, profile)
    if (
      .path_resolved_overlap(path, staging) &&
        !identical(
          as.character(file.path(path, .staging_subtree)),
          as.character(staging)
        )
    ) {
      stop(
        "Directory ",
        label,
        " (",
        path,
        ") overlaps build staging at ",
        staging,
        ". Choose a separate cache directory.",
        call. = FALSE
      )
    }
  }
  invisible(NULL)
}

.dir_check_overlaps <- function(profile = NULL, scripts = NULL) {
  .staging_check_caches(profile)
  targets <- .yml_dir_get_label_clear(profile)
  if (!length(targets)) {
    return(invisible(TRUE))
  }
  root <- .path_resolve_links(.path_get(), allow_broken = TRUE)
  raw_cache <- c(
    .yml_dir_get_label_raw(profile),
    .yml_dir_get_label_cache(profile)
  )
  scripts_dirs <- .yml_dir_get_label_scripts(profile)
  all_labels <- unique(c(targets, raw_cache, scripts_dirs))
  paths <- stats::setNames(
    vapply(
      all_labels,
      .dir_resolve_check_path,
      character(1L),
      profile = profile
    ),
    all_labels
  )
  staging <- .path_resolve_links(
    .path_resolve_root(.dir_get_build_root(profile)),
    allow_broken = TRUE
  )
  for (label in targets) {
    path <- paths[[label]]
    if (.path_within_resolved(root, path)) {
      if (.path_within_resolved(path, root)) {
        stop(
          "The path for label ",
          label,
          " is the root directory of the project (",
          path,
          "). Move ",
          label,
          " to its own directory.",
          call. = FALSE
        )
      }
      stop(
        "Directory ",
        label,
        " (",
        path,
        ") contains the project root (",
        root,
        "). Configure a separate directory.",
        call. = FALSE
      )
    }
    if (.path_resolved_overlap(path, staging)) {
      stop(
        "Directory ",
        label,
        " overlaps the build staging directory: ",
        staging,
        call. = FALSE
      )
    }
    for (other in setdiff(c(targets, raw_cache), label)) {
      other_path <- paths[[other]]
      if (.path_resolved_overlap(path, other_path)) {
        stop(
          "Directory ",
          label,
          " (",
          path,
          ") overlaps directory ",
          other,
          " (",
          other_path,
          "). Configure a separate directory.",
          call. = FALSE
        )
      }
    }
    for (other in scripts_dirs) {
      other_path <- paths[[other]]
      if (.path_within_resolved(other_path, path)) {
        stop(
          "Directory ",
          label,
          " (",
          path,
          ") equals or contains scripts directory ",
          other,
          " (",
          other_path,
          "). Configure a separate directory.",
          call. = FALSE
        )
      }
    }
  }
  if (is.null(scripts)) {
    scripts <- c(
      .files_configured_scripts(profile),
      .dir_configured_stage_files(profile)
    )
  }
  scripts <- unique(scripts[!is.na(scripts) & nzchar(scripts)])
  if (length(scripts)) {
    code <- vapply(
      as.character(fs::path_abs(scripts, start = root)),
      .path_resolve_links,
      character(1L),
      allow_broken = TRUE
    )
    for (label in targets) {
      path <- paths[[label]]
      hit <- vapply(code, .path_within_resolved, logical(1L), dir = path)
      if (any(hit)) {
        stop(
          "Directory ",
          label,
          " (",
          path,
          ") contains script, document, or hook ",
          code[hit][[1L]],
          ". Move ",
          label,
          " to its own directory.",
          call. = FALSE
        )
      }
    }
  }
  invisible(TRUE)
}

.yml_dir_check_label_ignore <- function(yml_label) {
  .assert_flag(
    yml_label[["ignore-even-if-inactive"]],
    nm = "ignore-even-if-inactive"
  )
  for (x in c("ignore", "ignore-git", "ignore-rbuild")) {
    .yml_dir_check_label_ignore_ind(yml_label, x)
  }
  yml_label
}

.yml_dir_check_label_ignore_ind <- function(yml_label, nm) {
  if (nm %in% names(yml_label)) {
    val <- yml_label[[nm]]
    .assert_class_any(val, c("logical", "character"), TRUE)
    .assert_len_1(val, TRUE)
    if (is.logical(val)) {
      .assert_flag(val)
    }
    if (is.character(val)) .assert_in(val, c("manual", "ignore", "no-ignore"))
  }
  invisible(TRUE)
}

.yml_dir_check_label_git_track_adjust <- function(yml_label) {
  if (!"git-track-adjust" %in% names(yml_label)) {
    return(yml_label)
  }
  .assert_flag(yml_label[["git-track-adjust"]], TRUE)
  yml_label
}

.yml_dir_check_label_output <- function(yml_label, label, profile) {
  # Allow output key on any directory label
  if (!"output" %in% names(yml_label)) {
    return(yml_label)
  }

  .assert_class_any(yml_label[["output"]], c("logical", "character"), TRUE)
  if (is.logical(yml_label[["output"]])) {
    .assert_len_1(yml_label[["output"]], TRUE)
    .assert_flag(yml_label[["output"]])
  } else if (is.character(yml_label[["output"]])) {
    # Character can be a vector of output labels
    .assert_chr(yml_label[["output"]], TRUE)

    # Get available output labels - these are the labels that start with "output"
    available_output_labels <- .yml_dir_get_label_output(profile)

    # Validate that specified output labels exist
    .assert_in(
      yml_label[["output"]],
      available_output_labels
    )
  }

  yml_label
}

# build
# ----------------------

.yml_build_check <- function(profile) {
  .yml_build_check_label(profile)
  .yml_build_check_git(profile)
  .yml_build_check_renv(profile)
  .python_environment_settings(profile)
  .yml_build_check_dest(profile)
  .yml_build_check_source(profile)
  .yml_pipelines_check(profile)
}

# build: label
# ----------------------

.yml_build_check_label <- function(profile) {
  yml_build <- .yml_build_get(profile)
  nm_vec <- names(yml_build)
  if (is.null(nm_vec) || .is_len_0(nm_vec)) {
    return(invisible(FALSE))
  }
  .assert_in(
    nm_vec,
    c(
      "hooks",
      "scripts",
      "git",
      "github",
      "local",
      "s3",
      "hf",
      "cite",
      "restrictions",
      "renv",
      "python",
      "dest",
      "source",
      "pipeline",
      "clear-output",
      "readme",
      "execute-notebooks"
    )
  )
  .assert_in_single(
    yml_build[["clear-output"]],
    c("pre", "post", "never"),
    nm = "build.clear-output"
  )
  if ("readme" %in% nm_vec) {
    .assert_flag(yml_build[["readme"]], nm = "build.readme")
  }
  .assert_flag(yml_build[["execute-notebooks"]], nm = "build.execute-notebooks")
  .assert_flag(.yml_build_get_dev_output(profile))
}

# build: git
# ----------------------

.yml_build_check_git <- function(profile) {
  yml_git <- .yml_git_get(profile)
  if (is.null(yml_git)) {
    return(invisible(TRUE))
  }
  .assert_in(names(yml_git), c("commit", "add-untracked", "push", "tag"))
  if ("commit" %in% names(yml_git)) {
    .assert_flag(yml_git[["commit"]])
  }
  if ("add-untracked" %in% names(yml_git)) {
    .assert_flag(yml_git[["add-untracked"]])
  }
  if ("push" %in% names(yml_git)) {
    .assert_flag(yml_git[["push"]])
  }
  if ("tag" %in% names(yml_git)) {
    .yml_git_check_tag(yml_git[["tag"]])
  }
  invisible(TRUE)
}

# build: renv
# ----------------------

.yml_build_check_renv <- function(profile) {
  .yml_renv_get(profile)
  invisible(TRUE)
}

# build: local
# ----------------------

.yml_build_check_dest <- function(profile) {
  yml <- .yml_get(profile)
  labels <- c(names(yml[["directories"]]), names(.yml_files_get(profile)))
  if (!is.null(profile)) {
    # A single profile's file is read unresolved.
    .yml_build_legacy_stop(yml[["build"]])
  }
  registry <- yml[["remotes"]]
  .yml_check_remote_mapping(
    registry,
    "remotes",
    c(.opt_remote_get_type(), .opt_remote_source_type(), "content")
  )
  if (length(registry[["content"]])) {
    .assert_chr(registry[["content"]], nm = "remotes.content")
  }
  .yml_check_remote_project(registry[["project"]])
  .yml_check_remote_download("url", registry[["url"]])
  .yml_check_remote_download("zenodo", registry[["zenodo"]])
  for (type in .opt_remote_get_type()) {
    definitions <- registry[[type]]
    selectors <- yml[["build"]][[type]]
    .yml_check_remote_mapping(definitions, paste0("remotes.", type))
    .yml_check_remote_mapping(selectors, paste0("build.", type))
    for (title in names(definitions)) {
      key <- paste("remotes", type, title, sep = ".")
      if (title %in% .opt_remote_reserved_titles()) {
        stop(
          key,
          ": ",
          title,
          " is a reserved option name. Rename the remote.",
          call. = FALSE
        )
      }
      settings <- definitions[[title]]
      if ("source" %in% names(settings)) {
        stop(
          key,
          ".source is no longer supported. Select sources with build.source.",
          call. = FALSE
        )
      }
      fields <- c(
        "structure",
        "send",
        "get",
        "path-append-label",
        "content",
        switch(
          type,
          "local" = c("path", "ignore"),
          "github" = c("repo", "tag", "branch", "token", "prefix", "transport"),
          "s3" = c(
            "bucket",
            "prefix",
            "endpoint",
            "region",
            "aws-profile",
            "path-style"
          ),
          "hf" = c("repo", "repo-type", "revision", "prefix", "token")
        )
      )
      if (identical(settings[["structure"]], "cas")) {
        fields <- c(fields, "manifest", "manifest-style")
        placements <- c(
          "auto",
          "remote",
          if (type == "local") c("project", "both")
        )
        .assert_in_single(
          settings[["manifest"]],
          placements,
          nm = paste0(key, ".manifest")
        )
        .assert_in_single(
          settings[["manifest-style"]],
          "tree",
          nm = paste0(key, ".manifest-style")
        )
      }
      .yml_check_remote_mapping(settings, key, fields)
      if (type == "s3") {
        .yml_check_remote_s3(settings, key)
      }
      if (type == "hf") {
        .yml_check_remote_hf(settings, key)
      }
      if (type == "github") {
        .yml_check_remote_token_name(
          settings[["token"]],
          key,
          "^(gh[pousr]_|github_pat_)"
        )
        .yml_check_github_prefix(settings, key)
      }
      if ("content" %in% names(settings)) {
        .yml_dest_content(
          settings[["content"]],
          labels,
          paste0(key, ".content")
        )
      }
      if (!is.null(settings[["repo"]])) {
        repo <- settings[["repo"]]
        .assert_string(repo, TRUE, nm = paste0(key, ".repo"))
        if (
          !grepl("^[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+$", repo) ||
            any(strsplit(repo, "/", fixed = TRUE)[[1L]] %in% c(".", ".."))
        ) {
          stop(
            key,
            ".repo must be a GitHub owner/repository name.",
            call. = FALSE
          )
        }
      }
      .yml_check_remote_mapping(
        settings[["send"]],
        paste0(key, ".send"),
        c("cue", "inspect", "strategy", "split")
      )
      .gh_split_check(
        settings[["send"]][["split"]],
        paste0(key, ".send.split"),
        labels
      )
      .yml_check_remote_mapping(
        settings[["get"]],
        paste0(key, ".get"),
        c("content", names(.opt_remote_fetch_get()))
      )
      .yml_check_remote_fetch(settings[["get"]], paste0(key, ".get"))
      .yml_build_check_dest_title(settings, title, type, registered = TRUE)
    }
    # build.dest has been expanded into registered selections here.
    for (title in names(selectors)) {
      selection <- selectors[[title]]
      key <- paste0("build.dest.", title)
      .yml_check_remote_mapping(
        selection,
        paste0(
          key,
          " (put remote settings under remotes.",
          type,
          ".",
          title,
          ")"
        ),
        c("content", .opt_build_send_names())
      )
      .assert_in_single(
        selection[["cue"]],
        .opt_cue_get(),
        nm = paste0(key, ".cue")
      )
      .assert_in_single(
        selection[["inspect"]],
        .opt_remote_inspect_get(),
        nm = paste0(key, ".inspect")
      )
      .assert_in_single(
        selection[["strategy"]],
        .opt_remote_strategy_get(),
        nm = paste0(key, ".strategy")
      )
      .gh_split_check(selection[["split"]], paste0(key, ".split"), labels)
      if ("content" %in% names(selection)) {
        content <- selection[["content"]]
        if (is.null(content)) {
          stop(key, ".content must list the labels to publish.", call. = FALSE)
        }
        .yml_dest_content(content, labels, paste0(key, ".content"))
      }
    }
  }
}

# remotes.project.<title>: another projr project, read-only.
.yml_check_remote_project <- function(definitions) {
  .yml_check_remote_mapping(definitions, "remotes.project")
  for (title in names(definitions)) {
    key <- paste0("remotes.project.", title)
    settings <- definitions[[title]]
    if (title %in% .opt_remote_reserved_titles()) {
      stop(
        key,
        ": ",
        title,
        " is a reserved option name. Rename the remote.",
        call. = FALSE
      )
    }
    .yml_check_remote_mapping(
      settings,
      key,
      c("path", "repo", "profile", "stage", "get")
    )
    if (is.null(settings[["path"]]) == is.null(settings[["repo"]])) {
      stop(key, " needs exactly one of path and repo.", call. = FALSE)
    }
    .assert_string(settings[["path"]], nm = paste0(key, ".path"))
    .assert_string(settings[["repo"]], nm = paste0(key, ".repo"))
    if (
      !is.null(settings[["repo"]]) &&
        !grepl(
          "^[A-Za-z0-9][A-Za-z0-9-]*/[A-Za-z0-9_.-]+(@[^[:space:]]+)?$",
          settings[["repo"]]
        )
    ) {
      stop(key, ".repo must be owner/repo or owner/repo@branch.", call. = FALSE)
    }
    .assert_chr(unlist(settings[["profile"]]), nm = paste0(key, ".profile"))
    .assert_in_single(
      settings[["stage"]],
      c("output", "dev"),
      nm = paste0(key, ".stage")
    )
    # ponytail: GitHub producers are read with the configuration recorded for
    # the build, so profile is local-only. Read profile files from the repo if
    # that falls short.
    if (!is.null(settings[["repo"]]) && !is.null(settings[["profile"]])) {
      stop(key, ".profile requires path.", call. = FALSE)
    }
    if (!is.null(settings[["repo"]]) && identical(settings[["stage"]], "dev")) {
      stop(key, ": stage dev requires path.", call. = FALSE)
    }
    .yml_check_remote_mapping(
      settings[["get"]],
      paste0(key, ".get"),
      c("content", names(.opt_remote_fetch_get()))
    )
    .yml_check_remote_fetch(
      settings[["get"]],
      paste0(key, ".get"),
      latest_only = identical(settings$stage, "dev")
    )
  }
}

# remotes.url.<title> and remotes.zenodo.<title>: read-only downloads.
.yml_check_remote_download <- function(type, definitions) {
  .yml_check_remote_mapping(definitions, paste0("remotes.", type))
  for (title in names(definitions)) {
    key <- paste0("remotes.", type, ".", title)
    settings <- definitions[[title]]
    if (title %in% .opt_remote_reserved_titles()) {
      stop(
        key,
        ": ",
        title,
        " is a reserved option name. Rename the remote.",
        call. = FALSE
      )
    }
    fields <- if (type == "url") {
      c("url", "path", "sha256")
    } else {
      # prefix, send, content and structure apply when it receives builds.
      c(
        "record",
        "concept",
        "draft",
        "files",
        "token",
        "prefix",
        "send",
        "content",
        "structure"
      )
    }
    .yml_check_remote_mapping(settings, key, c(fields, "extract", "get"))
    .assert_flag(settings[["extract"]], nm = paste0(key, ".extract"))
    if (type == "url") {
      # Plain http lets anyone on the network replace the download.
      .assert_detect_single(
        settings[["url"]],
        "^https://",
        TRUE,
        nm = paste0(key, ".url")
      )
      .assert_string(settings[["path"]], nm = paste0(key, ".path"))
      .assert_detect_single(
        settings[["sha256"]],
        "^[0-9a-fA-F]{64}$",
        nm = paste0(key, ".sha256")
      )
    } else {
      selectors <- Filter(
        Negate(is.null),
        settings[c("record", "concept", "draft")]
      )
      if (length(selectors) != 1L) {
        stop(
          key,
          " needs exactly one of record, concept or draft.",
          call. = FALSE
        )
      }
      for (field in names(selectors)) {
        value <- settings[[field]]
        if (
          length(value) != 1L ||
            is.list(value) ||
            is.na(value) ||
            !grepl("^[0-9]+$", as.character(value))
        ) {
          stop(
            key,
            ".",
            field,
            " must be a Zenodo identifier consisting of digits.",
            call. = FALSE
          )
        }
      }
      .assert_chr(unlist(settings[["files"]]), nm = paste0(key, ".files"))
      .yml_check_remote_token_name(settings[["token"]], key)
    }
    .yml_check_remote_mapping(
      settings[["get"]],
      paste0(key, ".get"),
      c("content", names(.opt_remote_fetch_get()))
    )
    .yml_check_remote_fetch(
      settings[["get"]],
      paste0(key, ".get"),
      latest_only = TRUE
    )
  }
}

.yml_build_check_source <- function(profile) {
  sources <- .yml_build_source_get(profile)
  labels <- .files_raw_labels(profile)
  for (ref in names(sources)) {
    remote <- sources[[ref]]
    key <- paste0("build.source.", ref)
    .yml_check_remote_fetch(remote, key, profile = profile)
    if (length(remote[["content"]])) {
      .assert_in(
        remote[["content"]],
        labels,
        nm = paste0(key, ".content")
      )
    }
  }
  invisible(TRUE)
}

.yml_check_remote_fetch <- function(
  settings,
  key,
  latest_only = FALSE,
  profile = NULL
) {
  fetch <- .opt_remote_fetch_get()
  version <- settings[["version"]]
  .assert_string(version, nm = paste0(key, ".version"))
  if (
    !is.null(version) &&
      !version %in% fetch[["version"]] &&
      !grepl("^[0-9]+(\\.[0-9]+){0,2}$", version)
  ) {
    stop(
      key,
      ".version must be latest or an x, x.y or x.y.z version.",
      call. = FALSE
    )
  }
  if (
    !is.null(version) &&
      version != "latest" &&
      (latest_only ||
        identical(.source_project_def(settings, profile)[["stage"]], "dev") ||
        (settings[["type"]] %||% "") %in% c("url", "zenodo"))
  ) {
    stop(
      key,
      ": this remote has no build versions, so version must be latest. ",
      "Pin a url with sha256 or a Zenodo record with record.",
      call. = FALSE
    )
  }
  for (nm in setdiff(names(fetch), "version")) {
    .assert_in_single(settings[[nm]], fetch[[nm]], nm = paste0(key, ".", nm))
  }
}

.yml_check_remote_mapping <- function(value, key, fields = NULL) {
  if (
    !is.null(value) &&
      (!is.list(value) ||
        (length(value) &&
          (is.null(names(value)) || any(!nzchar(names(value))))))
  ) {
    stop(key, " must be a YAML mapping.", call. = FALSE)
  }
  if (length(value) && !is.null(fields)) {
    .assert_in(names(value), fields, nm = key)
  }
}

.yml_build_check_dest_title <- function(
  yml_title,
  title,
  type,
  registered = FALSE
) {
  .assert_string(title, TRUE)
  .assert_string(yml_title[["title"]])
  if (type == "github") {
    .assert_string(yml_title[["tag"]])
    .assert_string(yml_title[["branch"]])
  }
  if (!registered) {
    .assert_in(
      yml_title[["content"]],
      .opt_dir_get_label_send(NULL, type),
      TRUE
    )
  }
  .assert_in_single(yml_title[["structure"]], .opt_remote_get_structure())
  .assert_string(yml_title[["path"]], type == "local")
  .assert_flag(yml_title[["path-append-label"]])
  .assert_nchar(yml_title[["id"]], 5L)
  # Inline destinations keep their historical, unused `get` settings readable.
  if (!registered && "get" %in% names(yml_title)) {
    get_list <- yml_title[["get"]]
    .assert_in(names(get_list), c("strategy", "conflict"))
    .assert_in(
      get_list[["strategy"]],
      .opt_remote_strategy_get()
    )
    .assert_in(
      get_list[["conflict"]],
      .opt_remote_conflict_get()
    )
  }
  if ("send" %in% names(yml_title)) {
    send_list <- yml_title[["send"]]
    if (length(send_list)) {
      .assert_in(names(send_list), .opt_remote_transfer_names_get())
    }
    .assert_in_single(send_list[["cue"]], .opt_cue_get())
    .assert_in_single(
      send_list[["strategy"]],
      .opt_remote_strategy_get()
    )
    .assert_in(send_list[["conflict"]], .opt_remote_conflict_get())
    .assert_in_single(
      send_list[["inspect"]],
      .opt_remote_inspect_get()
    )
  }
  invisible(TRUE)
}

# dev
# ----------------------

.yml_dev_check <- function(profile) {
  yml_dev <- .yml_dev_get(profile)
  if (is.null(yml_dev)) {
    return(invisible(TRUE))
  }

  nm_vec <- names(yml_dev)
  if (!is.null(nm_vec) && length(nm_vec) > 0) {
    .assert_in(
      nm_vec,
      c("scripts", "hooks", "pipeline", "clear-old-builds", "clear-staging")
    )
  }
  .assert_flag(yml_dev[["clear-old-builds"]], nm = "dev.clear-old-builds")
  .staging_clear_value(yml_dev[["clear-staging"]], "dev.clear-staging")

  invisible(TRUE)
}

# metadata
# ----------------------

.yml_metadata_check <- function(profile) {
  version_format <- .yml_get(profile)[["settings"]][["version-format"]]
  if (!is.null(version_format)) {
    .yml_version_format_set_check(version_format)
  }
  yml_metadata <- .yml_metadata_get(profile)
  if (is.null(yml_metadata) || length(yml_metadata) == 0) {
    return(invisible(TRUE))
  }

  .yml_metadata_fields_check(yml_metadata)

  # Check version-format if present (older location; see settings)
  if ("version-format" %in% names(yml_metadata)) {
    .yml_version_format_set_check(yml_metadata[["version-format"]])
    current <- .yml_get(profile)[["settings"]][["version-format"]]
    if (
      !is.null(current) && !identical(current, yml_metadata[["version-format"]])
    ) {
      stop(
        "settings.version-format and metadata.version-format disagree. ",
        "Keep only settings.version-format.",
        call. = FALSE
      )
    }
  }

  invisible(TRUE)
}

# scripts
# ----------------------

.yml_scripts_check <- function(profile) {
  .yml_scripts_get(profile)
  .yml_dev_get_scripts(profile)
  invisible(TRUE)
}

# hooks config
# ----------------------

.yml_hooks_check_config <- function(profile) {
  # Check build.hooks structure
  yml_hooks <- .yml_hooks_get(profile)
  if (!is.null(yml_hooks)) {
    # Validate that only valid stage keys exist
    valid_stages <- .hook_keys
    .assert_in(names(yml_hooks), valid_stages)

    # Validate that each stage contains character vectors
    for (stage in names(yml_hooks)) {
      stage_hooks <- yml_hooks[[stage]]
      if (!is.null(stage_hooks)) {
        if (!is.character(stage_hooks)) {
          stop(paste0("build.hooks.", stage, " must be a character vector"))
        }
      }
    }
  }

  # Check dev.hooks structure
  yml_dev_hooks <- .yml_dev_get_hooks(profile)
  if (!is.null(yml_dev_hooks)) {
    # Validate that only valid stage keys exist
    valid_stages <- .hook_keys
    .assert_in(names(yml_dev_hooks), valid_stages)

    # Validate that each stage contains character vectors
    for (stage in names(yml_dev_hooks)) {
      stage_hooks <- yml_dev_hooks[[stage]]
      if (!is.null(stage_hooks)) {
        if (!is.character(stage_hooks)) {
          stop(paste0("dev.hooks.", stage, " must be a character vector"))
        }
      }
    }
  }

  invisible(TRUE)
}

# cite config
# ----------------------

.yml_cite_check_config <- function(profile) {
  yml_cite <- .yml_cite_get(profile)
  if (is.null(yml_cite)) {
    return(invisible(TRUE))
  }

  # If it's a logical, that's valid (TRUE or FALSE)
  if (is.logical(yml_cite)) {
    .assert_flag(yml_cite)
    return(invisible(TRUE))
  }

  # If it's a list, check the structure
  if (is.list(yml_cite)) {
    valid_keys <- c("codemeta", "cff", "inst-citation")
    .assert_in(names(yml_cite), valid_keys)

    # Check each value is logical
    for (key in names(yml_cite)) {
      .assert_flag(yml_cite[[key]])
    }

    return(invisible(TRUE))
  }

  # If it's neither logical nor list, it's invalid
  stop(
    "build.cite must be either a logical value or a list with keys: codemeta, cff, inst-citation"
  )
}

# hooks existence check
# ----------------------

.yml_hooks_check_exist <- function(profile = NULL) {
  # Check hooks (from build.hooks)
  for (stage in .hook_phases) {
    hooks <- .yml_hooks_get_stage(stage, profile)
    if (!is.null(hooks)) {
      resolved <- .scripts_expand_dir_ref(hooks, profile)
      for (i in seq_along(hooks)) {
        if (!file.exists(resolved[[i]])) {
          stop(paste0(
            "Hook '",
            hooks[[i]],
            "' (stage: ",
            stage,
            ") does not exist."
          ))
        }
      }
    }
  }

  # Check dev hooks (from dev.hooks)
  dev_hooks_yml <- .yml_dev_get_hooks(profile)
  if (!is.null(dev_hooks_yml)) {
    for (stage in .hook_keys) {
      if (stage %in% names(dev_hooks_yml)) {
        dev_hooks <- dev_hooks_yml[[stage]]
        if (!is.null(dev_hooks)) {
          resolved <- .scripts_expand_dir_ref(dev_hooks, profile)
          for (i in seq_along(dev_hooks)) {
            if (!file.exists(resolved[[i]])) {
              stop(paste0(
                "Dev hook '",
                dev_hooks[[i]],
                "' (stage: ",
                stage,
                ") does not exist."
              ))
            }
          }
        }
      }
    }
  }

  invisible(TRUE)
}

# restrictions config
# ----------------------

.yml_restrictions_check_config <- function(profile) {
  yml_restrictions <- .yml_restrictions_get(profile)
  if (is.null(yml_restrictions)) {
    return(invisible(TRUE))
  }

  # Check that only valid keys exist
  if (
    !is.list(yml_restrictions) ||
      (length(yml_restrictions) && is.null(names(yml_restrictions)))
  ) {
    stop("build.restrictions must be a named list.", call. = FALSE)
  }
  valid_keys <- c("branch", "not_behind_git", "not_behind_remote", "rule")
  .assert_in(names(yml_restrictions), valid_keys)
  .yml_restrictions_check_branch(yml_restrictions[["branch"]])
  .assert_flag(
    yml_restrictions[["not_behind_git"]],
    nm = "build.restrictions.not_behind_git"
  )
  if (!is.null(yml_restrictions[["not_behind_remote"]])) {
    .yml_restrictions_remote_value(yml_restrictions[["not_behind_remote"]])
  }
  if (!is.null(yml_restrictions[["rule"]])) {
    .yml_restrictions_rule_value(yml_restrictions[["rule"]])
  }

  invisible(TRUE)
}

# A typo such as `buid:` would otherwise be dropped silently when reading.
.yml_check_top_level <- function(value = .config_current()) {
  allowed <- unlist(.yml_top_level_names())
  for (file in names(value$layers)) {
    unknown <- setdiff(names(value$layers[[file]]), allowed)
    if (length(unknown)) {
      stop(
        "Unknown top-level key",
        if (length(unknown) > 1L) "s",
        " in ",
        basename(.yml_get_path(file)),
        ": ",
        paste(unknown, collapse = ", "),
        ". Allowed keys are ",
        paste(setdiff(allowed, par_nm_vec[-1L]), collapse = ", "),
        ".",
        call. = FALSE
      )
    }
  }
  invisible(TRUE)
}

# An S3 remote needs a bucket; the other fields are strings, except
# `path-style`. Credentials never belong in the configuration.
.yml_check_remote_s3 <- function(settings, key) {
  .assert_string(settings[["bucket"]], TRUE, nm = paste0(key, ".bucket"))
  for (field in c("prefix", "endpoint", "region", "aws-profile")) {
    .assert_string(settings[[field]], nm = paste0(key, ".", field))
  }
  .assert_flag(settings[["path-style"]], nm = paste0(key, ".path-style"))
  endpoint <- settings[["endpoint"]]
  if (!is.null(endpoint) && grepl("[?#]", endpoint)) {
    stop(key, ".endpoint must omit queries and fragments.", call. = FALSE)
  }
  if (!is.null(endpoint) && startsWith(endpoint, "https://")) {
    .https_origin(endpoint, "S3")
  }
  # Plain http is only for a local test server such as MinIO.
  local <- "^http://(localhost|127\\.0\\.0\\.1|\\[::1\\])(:[0-9]+)?(/|$)"
  if (
    !is.null(endpoint) &&
      !grepl("^https://", endpoint) &&
      !grepl(local, endpoint)
  ) {
    stop(
      key,
      ".endpoint must be an https URL (http only for localhost).",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

# A Hugging Face remote needs a `namespace/name` repository; the other fields
# are strings. Tokens never belong in the configuration: `token` names one,
# and the token itself lives in the environment or huggingface_hub's store.
.yml_check_remote_hf <- function(settings, key) {
  .assert_string(settings[["repo"]], TRUE, nm = paste0(key, ".repo"))
  pattern <- "^[A-Za-z0-9][A-Za-z0-9_.-]*/[A-Za-z0-9][A-Za-z0-9_.-]*$"
  if (!grepl(pattern, settings[["repo"]])) {
    stop(
      key,
      ".repo must be a Hugging Face repository or bucket, namespace/name.",
      call. = FALSE
    )
  }
  for (field in c("repo-type", "revision", "prefix", "token")) {
    .assert_string(settings[[field]], nm = paste0(key, ".", field))
  }
  .assert_in_single(
    settings[["repo-type"]],
    c("dataset", "model", "bucket"),
    nm = paste0(key, ".repo-type")
  )
  if (identical(settings[["repo-type"]], "bucket")) {
    if (!is.null(settings[["revision"]])) {
      stop(
        key,
        ".revision is unavailable for Hugging Face buckets.",
        call. = FALSE
      )
    }
    if (identical(settings[["structure"]], "cas")) {
      stop(
        key,
        ".structure: cas is unavailable for Hugging Face buckets.",
        call. = FALSE
      )
    }
  }
  .yml_check_remote_token_name(settings[["token"]], key, "^hf_")
  invisible(TRUE)
}

# A remote's `token` names a token; the token itself never goes in the
# configuration.
.yml_check_remote_token_name <- function(token, key, secret_pattern = NULL) {
  .assert_string(token, nm = paste0(key, ".token"))
  if (
    is.character(token) &&
      !is.null(secret_pattern) &&
      grepl(secret_pattern, token)
  ) {
    stop(
      key,
      ".token looks like a token itself. Give the token a name instead ",
      "and store the token under that name (projr_init_hf() or ",
      "projr_init_github()); never put tokens in _projr.yml.",
      call. = FALSE
    )
  }
  # The name selects an environment variable or a stored credential: keep it
  # to a plain identifier so it cannot reach another host's credential.
  if (is.character(token) && !.auth_token_name_valid(token)) {
    stop(
      key,
      ".token must be a plain name: letters, digits, '.', '_' or '-'.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

.yml_metadata_fields_check <- function(metadata) {
  .yml_check_remote_mapping(metadata, "metadata")
  for (field in c("title", "description", "license", "url")) {
    if (!is.null(metadata[[field]])) {
      .assert_string(
        metadata[[field]],
        required = TRUE,
        nm = paste0("metadata.", field)
      )
    }
  }
  authors <- metadata[["authors"]]
  if (is.null(authors) || !length(authors)) {
    return(invisible(TRUE))
  }
  if (!is.list(authors) || !is.null(names(authors))) {
    stop(
      "metadata.authors must be a sequence of author mappings.",
      call. = FALSE
    )
  }
  for (author in authors) {
    .yml_check_remote_mapping(
      author,
      "metadata.authors",
      c(
        "given-name",
        "family-name",
        "email",
        "role",
        "affiliation",
        "orcid"
      )
    )
    for (field in setdiff(names(author), "role")) {
      .assert_string(
        author[[field]],
        required = TRUE,
        nm = paste0("metadata.authors.", field)
      )
    }
    if (!is.null(author[["role"]])) {
      .assert_chr(
        unlist(author[["role"]]),
        required = TRUE,
        nm = "metadata.authors.role"
      )
    }
  }
  invisible(TRUE)
}

# A GitHub `prefix` starts every asset name, so it must be one portable file
# name component. CAS stores use their own fixed asset names.
.yml_check_github_prefix <- function(yml_title, key) {
  prefix <- yml_title[["prefix"]]
  if (is.null(prefix)) {
    return(invisible(TRUE))
  }
  if (
    !.is_string(prefix) ||
      !grepl("^[A-Za-z0-9]([A-Za-z0-9._-]*[A-Za-z0-9])?$", prefix)
  ) {
    stop(
      key,
      ".prefix must use letters, digits, '.', '_' or '-', ",
      "and start and end with a letter or digit.",
      call. = FALSE
    )
  }
  if (identical(yml_title[["structure"]], "cas")) {
    stop(key, ": a GitHub CAS remote cannot use a prefix.", call. = FALSE)
  }
  invisible(TRUE)
}
