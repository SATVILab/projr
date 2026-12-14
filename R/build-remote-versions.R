.build_version_targets <- function(
  bump_component,
  archive_github,
  archive_local,
  always_archive
) {
  selection <- .yml_restrictions_get_not_behind_remote(NULL)
  types <- .dest_send_get_type_opt()
  archives <- stats::setNames(
    lapply(types, .dest_send_get_archive_type, archive_github, archive_local),
    types
  )
  if (isFALSE(selection)) {
    selected <- list()
  } else if (isTRUE(selection)) {
    selected <- lapply(types, function(type) {
      .dest_send_publish_titles(
        type,
        bump_component,
        archives[[type]],
        .dest_send_get_always_archive(type, always_archive)
      )
    })
    names(selected) <- types
  } else {
    selected <- .build_restriction_titles(selection, archives)
  }
  list(archives = archives, selected = selected)
}

.build_preflight_destinations <- function(
  proposed,
  bump_component,
  archive_github,
  archive_local,
  always_archive
) {
  targets <- .build_version_targets(
    bump_component,
    archive_github,
    archive_local,
    always_archive
  )
  archives <- targets$archives
  selected <- targets$selected
  # Capture the publication baseline before checking versions. A writer that
  # finishes between the two reads is detected here or under the publish claim.
  .pub_check_destinations(
    bump_component,
    archive_github,
    archive_local,
    always_archive,
    proposed
  )
  if (!sum(lengths(selected))) {
    return(invisible(FALSE))
  }

  base <- .buildlog_last_version() %||% .version_completed_file()
  proposed <- .version_v_add(proposed)
  rule <- .yml_restrictions_get_rule(NULL)
  heading <- paste0(
    "Local base: ",
    base %||% "none",
    ", proposed: ",
    proposed,
    " (",
    rule,
    ")."
  )
  workspace <- .dir_create_tmp_random()
  on.exit(unlink(workspace, recursive = TRUE), add = TRUE)
  report <- character()
  failed <- FALSE
  for (type in names(selected)) {
    for (title in unique(selected[[type]])) {
      version <- tryCatch(
        {
          target <- .yml_dest_get_title_complete(
            title,
            type,
            NULL,
            archives[[type]],
            .dest_send_get_always_archive(type, always_archive)
          )
          target$config_title <- title
          .build_remote_version(type, target, workspace)
        },
        error = identity
      )
      if (inherits(version, "error")) {
        outcome <- paste("could not verify:", conditionMessage(version))
        failed <- TRUE
      } else if (is.null(version)) {
        outcome <- "empty, check passed"
      } else {
        remote_number <- numeric_version(.version_v_rm(version))
        reason <- if (
          numeric_version(.version_v_rm(proposed)) <= remote_number
        ) {
          "proposed version must be newer"
        } else if (
          rule == "base_version_not_behind" &&
            (is.null(base) ||
              numeric_version(.version_v_rm(base)) < remote_number)
        ) {
          "local base is behind"
        }
        failed <- failed || !is.null(reason)
        outcome <- paste0(version, ", ", reason %||% "check passed")
        if (!is.null(reason)) {
          history <- .pub_state$prepared[[paste0(
            type,
            ":",
            title
          )]]$history$builds
          winner <- utils::tail(
            history[
              history$build_version %in% c(version, .version_v_rm(version)),
              ,
              drop = FALSE
            ],
            1L
          )
          if (.is_string(winner$source_branch)) {
            outcome <- paste0(
              outcome,
              " (published from ",
              winner$source_branch,
              ")"
            )
          }
          if (.is_string(winner$source_commit)) {
            outcome <- paste0(outcome, " at commit ", winner$source_commit)
          }
          outcome <- paste0(
            outcome,
            ". Integrate build ",
            version,
            " before rebuilding for this archive."
          )
        }
      }
      report <- c(
        report,
        paste0(.remote_type_shown(type, title), ".", title, ": ", outcome)
      )
    }
  }
  if (failed) {
    stop(paste(c(heading, report), collapse = "\n"), call. = FALSE)
  }
  .cli_info("{heading}")
  for (line in report) {
    .cli_info("{line}")
  }
  invisible(TRUE)
}

.build_restriction_titles <- function(selection, archives) {
  yml <- .yml_get(NULL)
  available <- lapply(names(archives), function(type) {
    unique(c(
      names(yml$remotes[[type]]),
      names(yml$build[[type]]),
      .dest_send_type_get_title_param(archives[[type]])
    ))
  })
  names(available) <- names(archives)
  result <- list()
  for (ref in unique(selection)) {
    parts <- regmatches(ref, regexec("^(local|github|s3|hf):(.+)$", ref))[[1L]]
    title <- if (length(parts)) parts[[3L]] else ref
    types <- names(Filter(function(titles) title %in% titles, available))
    if (length(parts)) {
      types <- intersect(types, parts[[2L]])
    }
    if (!length(types)) {
      stop("Unknown remote title: ", ref, call. = FALSE)
    }
    if (length(types) > 1L) {
      stop(
        "Ambiguous remote title: ",
        ref,
        ". Use ",
        paste0(types, ":", title, collapse = " or "),
        ".",
        call. = FALSE
      )
    }
    result[[types]] <- c(result[[types]], title)
  }
  result
}

.build_remote_version <- function(type, target, workspace) {
  if (identical(target$transport, "zenodo")) {
    return(.zen_remote_version(target, workspace))
  }
  if (identical(target$structure, "cas")) {
    if (type == "local") {
      .cas_store_preflight(target$id, character(), .path_get())
    }
    opened <- .cas_open(
      type,
      target,
      target$config_title,
      workspace,
      .path_get()
    )
    snapshots <- .cas_store_list(opened$store)
    id <- .cas_store_select(opened$store, snapshots = snapshots)
    return(if (!is.null(id)) .version_v_add(snapshots[[id]]$version))
  }
  source <- list(type = type)
  if (type == "github") {
    source$repo <- target$repo %||% .gh_repo_get()
    source$tag <- target$id
    source$token <- target$token
    source$credential <- .with_remote_target(
      type,
      target,
      .auth_get_github_pat_find()
    )
    source$release <- .with_gh_prefix(
      target$prefix,
      .gh_read_release(source$repo, source$tag, source$credential)
    )
    if (
      is.null(source$release) &&
        !.gh_repo_check_exists_httr(
          dirname(source$repo),
          basename(source$repo),
          token = source$credential
        )
    ) {
      stop(
        "Cannot read GitHub repository '",
        source$repo,
        "'. Check its name and access.",
        call. = FALSE
      )
    }
    source$assets <- names(source$release$assets)
    if (!length(source$assets)) return(NULL)
  } else if (type == "s3") {
    source$root <- target$id
    source$target <- target
    empty <- .with_s3_target(target, {
      !.s3_exists(.s3_key(source$root, "VERSION")) &&
        !length(setdiff(
          .s3_list_rel(source$root),
          ".projr/publication-generation"
        ))
    })
    if (empty) {
      return(NULL)
    }
  } else if (type == "hf") {
    source$root <- target$id
    source$target <- target
    empty <- .with_hf_target(target, {
      # A repository in mid-publication has no reliable version yet.
      .hf_check_not_publishing(source$root)
      !.hf_exists(.hf_key(source$root, "VERSION")) &&
        !length(.hf_list(source$root))
    })
    if (empty) {
      return(NULL)
    }
  } else {
    source$root <- target$id
    if (!file.exists(file.path(source$root, "VERSION"))) {
      entries <- tryCatch(
        fs::dir_ls(source$root, all = TRUE),
        ENOENT = function(e) {
          if (fs::link_exists(source$root)) {
            stop(e)
          }
          character()
        }
      )
      if (
        !length(setdiff(
          as.character(fs::path_rel(entries, source$root)),
          ".projr"
        ))
      ) {
        return(NULL)
      }
    }
  }
  version <- .get_archive_version(source, workspace)
  if (is.null(version)) {
    stop(
      "The destination contains files but has no valid project VERSION. Inspect its contents for an incomplete upload before retrying.",
      call. = FALSE
    )
  }
  version
}
