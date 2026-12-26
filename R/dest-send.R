# ====================================================
# Send to all request remotes
# ====================================================

#' @title Send build outputs to configured destinations
#' @description Top-level dispatcher that evaluates `_projr.yml` destinations and
#'   optional function parameters to decide which remotes should receive updated
#'   content.
#' @param bump_component Character describing the version bump trigger (passed
#'   to `.build_get_output_run()`).
#' @param archive_github Logical or character. When `TRUE`, archive all GitHub
#'   content; when character vector, archive specific labels. `FALSE`/`NULL`
#'   leaves behavior to `_projr.yml`.
#' @param archive_local Logical/character equivalent for local destinations.
#' @param always_archive Logical flag forcing archive behavior even when YAML is
#'   silent; `NULL` defers to YAML definitions.
#' @return Invisibly returns `FALSE` when no destinations are processed or `TRUE`
#'   when at least one send action occurs.
#' @keywords internal
#' @noRd
.dest_send <- function(
  bump_component,
  archive_github,
  archive_local,
  always_archive,
  plan = NULL
) {
  if (!.dest_send_check(bump_component)) {
    return(invisible(FALSE))
  }
  plan <- plan %||%
    .dest_send_plan(
      bump_component,
      archive_github,
      archive_local,
      always_archive
    )
  artifacts <- .dest_generated_items(plan)
  if (length(artifacts)) {
    workspace <- .dir_create_tmp_random()
    on.exit(unlink(workspace, recursive = TRUE), add = TRUE)
    fs::dir_copy(.manifest_project_dir(), file.path(workspace, "manifests"))
    commit <- if (.yml_git_get_commit(NULL) && .git_system_check_git()) {
      .pub_git_context()$commit
    }
    .build_publication_artifacts(workspace, artifacts, commit)
    previous <- .pub_state$generated
    .pub_state$generated <- workspace
    on.exit(.pub_state$generated <- previous, add = TRUE)
    for (label in .dest_manifest_labels(plan, generated = TRUE)) {
      path <- .pub_payload_dir(label, staged = FALSE, create = FALSE)
      .pub_check_transfer(path, label, .pub_manifest_files(path, label), plan)
    }
  }
  completed <- character()
  for (group in .dest_send_groups(plan)) {
    key <- paste(names(group), collapse = ", ")
    tryCatch(
      .dest_send_group(group, bump_component),
      error = function(e) {
        e$message <- paste0(
          conditionMessage(e),
          "\nPublication stopped at ",
          key,
          ". Completed destinations: ",
          if (length(completed)) paste(completed, collapse = ", ") else "none",
          "."
        )
        stop(e)
      }
    )
    completed <- c(completed, names(group))
  }
  invisible(length(plan) > 0L)
}

# A group shares one metadata namespace. Prefixed projects sharing a GitHub
# release retain independent bundles, and CAS destinations are already disjoint.
.dest_send_groups <- function(plan) {
  places <- vapply(
    seq_along(plan),
    function(i) {
      entry <- plan[[i]]
      key <- names(plan)[[i]]
      if (identical(entry$target$structure, "cas")) {
        return(key)
      }
      prepared <- .pub_state$prepared[[key]]
      place <- prepared$place %||%
        .with_remote_target(
          entry$type,
          entry$target,
          .pub_place(
            entry$type,
            .pub_remote_pre(
              entry$type,
              entry$target,
              c(entry$labels, entry$release_items)[[1L]]
            )
          )
        )
      paste(entry$type, place, sep = "\r")
    },
    ""
  )
  lapply(unique(places), function(place) plan[places == place])
}

.dest_send_plan <- function(
  bump_component,
  archive_github,
  archive_local,
  always_archive
) {
  result <- list()
  for (type in .dest_send_get_type(archive_github, archive_local)) {
    archive <- .dest_send_get_archive_type(type, archive_github, archive_local)
    always <- .dest_send_get_always_archive(type, always_archive)
    for (title in .dest_send_publish_titles(
      type,
      bump_component,
      archive,
      always
    )) {
      target <- .yml_dest_get_title_complete(title, type, NULL, archive, always)
      content <- .dest_send_title_get_content(title, type, archive)
      release_items <- .dest_github_release_items(
        type,
        content,
        target$structure,
        target$transport
      )
      key <- paste(type, title, sep = ":")
      result[[key]] <- list(
        type = type,
        title = title,
        archive = archive,
        always = always,
        target = target,
        labels = content[!content %in% release_items]
      )
      if (length(release_items)) {
        result[[key]]$release_items <- release_items
      }
    }
  }
  .dest_check_local_layout(result)
  labels <- .dest_manifest_labels(result)
  if (length(labels)) {
    hashed <- c(
      .build_manifest_pre_get_label(),
      .build_manifest_post_get_label()
    )
    missing <- setdiff(labels, hashed)
    if (length(missing)) {
      label <- missing[[1L]]
      stop(
        "Cannot publish ",
        label,
        " without a manifest. Set directories.",
        label,
        ".hash to true or remove the label from the destination.",
        call. = FALSE,
        class = "projr_config_error"
      )
    }
  }
  result
}

# CAS records its own tree. Generated archives get a manifest after the commit.
.dest_manifest_labels <- function(plan, generated = FALSE) {
  ordinary <- Filter(function(x) !identical(x$target$structure, "cas"), plan)
  labels <- unlist(lapply(ordinary, `[[`, "labels"), use.names = FALSE)
  artifacts <- .dest_generated_items(ordinary)
  if (generated) intersect(labels, artifacts) else setdiff(labels, artifacts)
}

#' @title Determine whether send operations should run
#' @description Wrapper around `.build_get_output_run()` to allow early exit when
#'   no build outputs are available for sending.
#' @inheritParams .dest_send
#' @return Logical flag from `.build_get_output_run()`.
#' @keywords internal
#' @noRd
.dest_send_check <- function(bump_component) {
  .build_get_output_run(bump_component) # nolint
}

#' @title Determine which remote types should be processed
#' @description Combines `_projr.yml` definitions with function parameters to
#'   produce the list of remote types that require sends.
#' @inheritParams .dest_send
#' @return Character vector of remote types.
#' @keywords internal
#' @noRd
.dest_send_get_type <- function(archive_github, archive_local) {
  type_vec_yml <- .dest_send_get_type_yml()
  type_vec_param <- .dest_send_get_type_param(archive_github, archive_local)
  unique(c(type_vec_yml, type_vec_param))
}

#' @title Extract remote types from YAML configuration
#' @description Reads `_projr.yml` build destinations and returns available
#'   remote type names.
#' @return Character vector of remote types configured in YAML.
#' @keywords internal
#' @noRd
.dest_send_get_type_yml <- function() {
  build <- .yml_build_get(NULL)
  types <- intersect(.dest_send_get_type_opt(), names(build))
  types[lengths(lapply(build[types], .dest_send_selected_titles)) > 0L]
}

#' @title Derive remote types from function parameters
#' @description Determines whether the `archive_github` or `archive_local`
#'   parameters explicitly request processing for their respective remote types.
#' @inheritParams .dest_send
#' @return Character vector containing "github" and/or "local" when requested.
#' @keywords internal
#' @noRd
.dest_send_get_type_param <- function(archive_github, archive_local) {
  out_vec <- character(0L)
  archive_github_lgl <- isTRUE(archive_github) ||
    (is.character(archive_github) && length(archive_github) > 0L)
  archive_local_lgl <- isTRUE(archive_local) ||
    (is.character(archive_local) && length(archive_local) > 0L)
  if (archive_github_lgl) {
    out_vec <- c(out_vec, "github")
  }
  if (archive_local_lgl) {
    out_vec <- c(out_vec, "local")
  }
  if (.is_len_0(out_vec)) {
    return(character(0L))
  }
  out_vec
}

#' @title List all supported destination remote types
#' @description Returns the canonical remote types understood by the destination
#'   system.
#' @return Character vector of supported remote types.
#' @keywords internal
#' @noRd
.dest_send_get_type_opt <- function() {
  .opt_remote_get_type()
}

#' @title Resolve archive behavior for a remote type
#' @description Determines whether archive uploads should occur for a specific
#'   remote type based on parameters and `_projr.yml` configuration.
#' @param type Remote type being processed (from `.dest_send_get_type()`).
#' @inheritParams .dest_send
#' @return `FALSE` when archives are controlled by YAML or not requested;
#'   otherwise returns `TRUE` or a character vector of labels specifying archive
#'   behavior.
#' @keywords internal
#' @noRd
.dest_send_get_archive_type <- function(type, archive_github, archive_local) {
  # Essentially, here we check whether we are
  # archiving based on a parameter call,
  # and if we are, we return either TRUE (meaning
  # archive all content) or a character (archive
  # only specified contents).
  # FALSE means we are not archiving based on a parameter call,
  # which means either the user did not ask for it
  # or the _projr.yml file already specifies the archive
  # with the title "archive" for the type.
  # Will activate for either only if the
  # current type corresponds (e.g. type is "github"
  # for archive_github) and
  # if the parameter (archive_github/archive_local) is:
  # - not FALSE (means we didn't ask for uploads based on the parameter)
  #   - it could be TRUE (all content) or character
  # - not NULL (same as above)
  # - and if the type is not already specified in the _projr.yml
  #  - _projr.yml takes precedence over the parameters.
  switch(
    type,
    "github" = .dest_send_check_is_archive_param_github(archive_github),
    "local" = .dest_send_check_is_archive_param_local(archive_local),
    FALSE
  )
}

#' @title Check if GitHub archive behavior is parameter-driven
#' @description Returns the GitHub archive parameter when it should override
#'   YAML settings; otherwise returns `FALSE`.
#' @inheritParams .dest_send
#' @return `FALSE`, `TRUE`, or a character vector depending on the parameter.
#' @keywords internal
#' @noRd
.dest_send_check_is_archive_param_github <- function(archive_github) {
  is_param <- !isFALSE(archive_github) &&
    !is.null(archive_github) &&
    !"archive" %in% names(.yml_dest_get_type("github", NULL))
  if (is_param) archive_github else FALSE
}

#' @title Check if local archive behavior is parameter-driven
#' @description Equivalent to `.dest_send_check_is_archive_param_github()` but
#'   for local destinations.
#' @inheritParams .dest_send
#' @return `FALSE`, `TRUE`, or a character vector depending on the parameter.
#' @keywords internal
#' @noRd
.dest_send_check_is_archive_param_local <- function(archive_local) {
  is_param <- !isFALSE(archive_local) &&
    !is.null(archive_local) &&
    !"archive" %in% names(.yml_dest_get_type("local", NULL))
  if (is_param) archive_local else FALSE
}

#' @title Resolve always-archive override for a remote type
#' @description Prevents function parameters from overriding explicit YAML
#'   archive definitions while still allowing global "always archive" behavior
#'   when YAML is silent.
#' @param type Remote type identifier.
#' @param always_archive Logical flag passed to `.dest_send()`.
#' @return `NULL` when YAML controls behavior; otherwise the `always_archive`
#'   flag.
#' @keywords internal
#' @noRd
.dest_send_get_always_archive <- function(type, always_archive) {
  if ("archive" %in% names(.yml_dest_get_type(type, NULL))) {
    # if it was specified, then we don't want to
    # override it with the parameter
    NULL
  } else {
    # specified based on a parameter
    always_archive
  }
}

# ====================================================
# Send to a single request remotes
# ====================================================

#' @title Determine titles to process for a remote type
#' @description Merges YAML-defined titles with parameter-driven titles (such as
#'   archive requests) and returns the unique set.
#' @param type Remote type identifier.
#' @param archive_type Archive override information returned by
#'   `.dest_send_get_archive_type()`.
#' @return Character vector of titles to process.
#' @keywords internal
#' @noRd
.dest_send_type_get_title <- function(type, archive_type, profile = NULL) {
  selections <- .yml_dest_get_type(type, profile)
  one_off <- if (!"archive" %in% names(selections)) {
    .dest_send_type_get_title_param(archive_type)
  }
  unique(c(.dest_send_selected_titles(selections), one_off))
}

.dest_send_selected_titles <- function(selections) {
  empty <- vapply(
    selections,
    function(entry) {
      "content" %in% names(entry) && !length(entry[["content"]])
    },
    logical(1)
  )
  names(selections)[!empty]
}
#' @title Titles from YAML configuration for a remote type
#' @description Helper that simply returns the names under the remote type entry
#'   in `_projr.yml`.
#' @param type Remote type identifier.
#' @return Character vector of titles from YAML.
#' @keywords internal
#' @noRd
.dest_send_type_get_title_yml <- function(type) {
  .yml_dest_get_type(type, NULL) |>
    names()
}
#' @title Titles implied by function parameters
#' @description When archive behavior is requested directly through function
#'   parameters, this helper signals that an "archive" title should be
#'   processed even if YAML does not list it.
#' @param archive_type Archive override information.
#' @return Character vector containing "archive" or empty vector.
#' @keywords internal
#' @noRd
.dest_send_type_get_title_param <- function(archive_type) {
  is_archive_lgl <- isTRUE(archive_type) ||
    (is.character(archive_type) && length(archive_type) > 0L)
  if (is_archive_lgl) "archive" else character(0L)
}

# ====================================================
# Send to a single final remote
# ====================================================

#' @title Send content for a single destination title
#' @description Applies cue logic to decide whether a destination title should
#'   run, determines which content labels to send, and iterates over
#'   `.dest_send_label()`.
#' @param title Destination title (i.e., label) under the remote type.
#' @inheritParams .dest_send_type
#' @inheritParams .dest_send
#' @return Invisibly returns `FALSE` when skipped or `TRUE` when processed.
#' @keywords internal
#' @noRd
.dest_send_title <- function(
  title,
  type,
  bump_component,
  archive_type,
  always_archive
) {
  force(title)

  may_send <- .dest_send_title_check(
    title,
    type,
    bump_component,
    archive_type,
    always_archive
  )

  if (!may_send) {
    .cli_debug(
      "Destination '{title}': Send SKIPPED (cue condition not met)"
    )
    return(invisible(FALSE))
  }

  content_vec <- .dest_send_title_get_content(
    title,
    type,
    archive_type
  )

  if (!length(content_vec)) {
    return(invisible(TRUE))
  }
  target <- .yml_dest_get_title_complete(
    title,
    type,
    NULL,
    archive_type,
    always_archive
  )
  release_items <- .dest_github_release_items(
    type,
    content_vec,
    target$structure,
    target$transport
  )
  .dest_send_group(
    list(list(
      title = title,
      type = type,
      target = target,
      archive = archive_type,
      always = always_archive,
      labels = setdiff(content_vec, release_items),
      release_items = release_items
    )),
    bump_component
  )
}

.dest_send_group <- function(entries, bump_component) {
  first <- entries[[1L]]
  type <- first$type
  target <- first$target
  title <- first$title
  content_vec <- unlist(lapply(entries, `[[`, "labels"), use.names = FALSE)
  release_items <- unlist(
    lapply(entries, `[[`, "release_items"),
    use.names = FALSE
  )
  if (!length(content_vec) && !"package" %in% release_items) {
    return(invisible(TRUE))
  }
  for (entry in entries) {
    shown <- .remote_shown(type, entry$title, entry$target)
    .cli_info("Updating {shown}")
  }
  if (identical(target$structure, "cas")) {
    return(.with_remote_target(
      type,
      target,
      .cas_send_title(
        type,
        title,
        target,
        content_vec,
        .build_get_output_run(bump_component)
      )
    ))
  }
  .with_remote_target(type, target, {
    # The destination root that every label's records share.
    remote_pre <- .pub_remote_pre(
      type,
      target,
      c(content_vec, release_items)[[1L]]
    )
    if (identical(target$transport, "zenodo")) {
      .zen_quota_check(entries, .build_get_output_run(bump_component))
    }
    # Hold one claim for the whole publication, and check the history before
    # anything is sent.
    recovered <- .pub_recover(type, remote_pre)
    local_state <- type == "local" &&
      dir.exists(file.path(remote_pre, ".projr"))
    release <- .pub_claim(type, remote_pre, shared = TRUE, labels = content_vec)
    github <- type == "github" && !is.null(.pub_state$github)
    previous_transfer <- .pub_state$transfer
    transfer <- new.env(parent = emptyenv())
    transfer$type <- type
    .pub_state$transfer <- transfer
    on.exit(.pub_state$transfer <- previous_transfer, add = TRUE)
    prepared <- NULL
    checked <- FALSE
    sent <- character()
    local_backup <- journal <- NULL
    started <- FALSE
    completed <- FALSE
    recovery_failed <- FALSE
    tryCatch(
      {
        # Normally read and checked before the build (`.pub_check_destinations()`).
        prepared <- .pub_take_prepared(type, title) %||%
          .pub_prepare(type, remote_pre)
        observed <- .pub_check_observation(type, prepared)
        if (github) {
          .gh_split_check_archives(
            entries,
            prepared$history$dirs$asset,
            .pub_state$github$release$assets,
            projr_version_get()
          )
        }
        if (type == "local") {
          .prune_check_pending(remote_pre)
          .prune_assert_active(
            projr_version_get(),
            .prune_retired(remote_pre, prepared$history$builds),
            remote_pre
          )
          for (entry in entries) {
            .dest_local_protect_archive_version(
              entry,
              remote_pre,
              projr_version_get()
            )
          }
        }
        transfer$recovered <- recovered || isTRUE(prepared$recovered)
        for (entry in entries[-1L]) {
          alias <- .pub_state$prepared[[paste(type, entry$title, sep = ":")]]
          .pub_check_observation(type, alias)
        }
        checked <- TRUE
        if (type %in% c("local", "s3") || github) {
          journal <- .pub_journal_start(
            type,
            remote_pre,
            prepared,
            local_state,
            attr(release, "claim")
          )
        }
        .pub_advance_generation(type, remote_pre)
        if (type == "s3") {
          .pub_state$s3_journal <- .pub_s3_journal(journal, remote_pre)
        }
        if (github) {
          .pub_github_stage(remote_pre, prepared, observed)
          .pub_state$github$backups <- list()
          .pub_state$github$structure <- target$structure
        }
        if (type == "local") {
          local_backup <- .pub_local_backup(remote_pre, target, content_vec)
          .pub_journal_update(journal, list(local = local_backup$state))
        }
        started <- TRUE
        if ("package" %in% release_items) {
          .build_release_package_send()
          sent <- "package"
        }
        records <- list()
        for (entry in entries) {
          if (type == "github") {
            options(projr.github.split = entry$target$send$split)
          }
          for (label in entry$labels) {
            records[[length(records) + 1L]] <- .dest_send_label(
              label,
              entry$title,
              type,
              .build_get_output_run(bump_component),
              entry$archive,
              entry$always,
              length(records) + 1L == length(content_vec)
            )
            sent <- c(sent, label)
          }
        }
        # Finalize the shared destination only after every title has sent.
        .pub_write(type, target, records, prepared)
        .pub_finish(type, remote_pre)
        completed <- TRUE
      },
      error = function(e) {
        if (inherits(e, "projr_publication_history") || !length(sent)) {
          stop(e)
        }
        stop(errorCondition(
          paste0(
            "Publishing to ",
            .remote_shown(type, title, target),
            " failed after sending ",
            paste(sent, collapse = ", "),
            ". ",
            conditionMessage(e)
          ),
          class = c("projr_publication_failed", "projr_error"),
          parent = e,
          call = NULL
        ))
      },
      finally = {
        if (type == "s3") {
          .pub_state$s3_journal <- NULL
        }
        if (!completed && started && !is.null(journal)) {
          suspendInterrupts(tryCatch(
            {
              if (github) {
                .pub_github_rollback()
              }
              if (!is.null(local_backup)) {
                local_backup$restore()
              }
              if (type == "s3") {
                .pub_s3_restore(journal, remote_pre)
              }
              .pub_journal_update(journal, list(rolled_back = TRUE))
              recovery <- readRDS(.path_join_remote(journal, "state.rds"))
              .pub_recover_receipt(type, remote_pre, recovery)
            },
            error = function(rollback) {
              recovery_failed <<- TRUE
              message(
                "Could not restore the previous publication. ",
                conditionMessage(rollback)
              )
            }
          ))
        }
        if (checked && !completed && is.null(journal)) {
          try(.pub_pending_observe(type, prepared), silent = TRUE)
        }
        if (!is.null(prepared)) {
          unlink(prepared$workspace, recursive = TRUE, expand = FALSE)
        }
        if (!is.null(journal) && !recovery_failed) {
          .pub_journal_update(journal, list(finished = TRUE))
        }
        if (recovery_failed) {
          .pub_journal_update(journal, list(quiescent = TRUE))
          release(keep = TRUE)
        } else {
          release()
          if (!is.null(local_backup)) {
            unlink(local_backup$path, recursive = TRUE, expand = FALSE)
            .build_lock_remove_empty_dir(
              file.path(remote_pre, ".projr"),
              !local_state
            )
          }
          if (!is.null(journal)) {
            unlink(journal, recursive = TRUE, expand = FALSE)
          }
        }
      }
    )
  })

  invisible(TRUE)
}
#' @title Evaluate cue logic for a destination title
#' @description Uses `_projr.yml` metadata to determine if the destination title
#'   should run for the current build.
#' @inheritParams .dest_send_title
#' @return Logical indicating whether content should be sent.
#' @keywords internal
#' @noRd
.dest_send_title_check <- function(
  title,
  type,
  bump_component,
  archive_type,
  always_archive
) {
  force(title)
  .yml_dest_get_title_complete(
    title,
    type,
    NULL,
    archive_type,
    always_archive
  )[["cue"]] |>
    .is_cue(bump_component)
}
#' @title Determine content labels for a destination title
#' @description Chooses whether to rely on YAML content definitions or parameter
#'   overrides (e.g., archive requests) for the supplied title.
#' @inheritParams .dest_send_title
#' @return Character vector of content labels to send.
#' @keywords internal
#' @noRd
.dest_send_title_get_content <- function(title, type, archive_type) {
  force(title)
  is_param_content <- .dest_send_title_get_content_check_yml(
    title,
    archive_type
  )
  content <- if (is_param_content) {
    .dest_send_title_get_content_param(archive_type)
  } else {
    .dest_send_title_get_content_yml(title, type)
  }
  .build_active_labels(content)
}

# GitHub serves the build's source from its tag and attaches the package to
# the release. A Zenodo deposition has neither, so it receives `code` and
# `package` as ordinary labels, as local, S3 and Hugging Face destinations do.
.dest_github_release_items <- function(
  type,
  content,
  structure,
  transport = NULL
) {
  if (
    type != "github" ||
      identical(structure, "cas") ||
      identical(transport, "zenodo")
  ) {
    return(character())
  }
  setdiff(intersect(content, c("code", "package")), .opt_dir_get_label(NULL))
}

.dest_generated_items <- function(plan) {
  labels <- unlist(
    lapply(plan, function(entry) {
      c(entry$labels, intersect(entry$release_items, "package"))
    }),
    use.names = FALSE
  )
  setdiff(intersect(labels, c("code", "package")), .opt_dir_get_label(NULL))
}

.dest_send_publish_titles <- function(
  type,
  bump_component,
  archive_type,
  always_archive
) {
  titles <- .dest_send_type_get_title(type, archive_type)
  Filter(
    function(title) {
      .dest_send_title_check(
        title,
        type,
        bump_component,
        archive_type,
        always_archive
      ) &&
        length(.dest_send_title_get_content(title, type, archive_type)) > 0L
    },
    titles
  )
}
#' @title Check if content should come from parameters
#' @description Detects whether the `archive_type` parameter should define the
#'   content labels for the supplied title (only when the title is "archive").
#' @inheritParams .dest_send_title
#' @return Logical flag: `TRUE` means parameters drive content, `FALSE` means
#'   YAML definitions apply.
#' @keywords internal
#' @noRd
.dest_send_title_get_content_check_yml <- function(title, archive_type) {
  # we are not using yml if the title is "archive"
  # and archive_type is not FALSE (i.e. it has been specified
  # to request something and we've already confirmed
  # before that there is not corresponding type with title "archive").
  # Returns `TRUE` if we are using the parameter
  # to get the content, and `FALSE` if we are using the
  # yml file.
  title == "archive" && !isFALSE(archive_type)
}
#' @title Content labels from YAML for a destination title
#' @description Reads the `content` node under the specified title and normalises
#'   it to a character vector.
#' @inheritParams .dest_send_title
#' @return Character vector of content labels.
#' @keywords internal
#' @noRd
.dest_send_title_get_content_yml <- function(title, type) {
  force(title)
  yml <- .yml_get(NULL)
  selection <- yml[["build"]][[type]][[title]]
  content <- selection[["content"]]
  # A registered remote selected without content sends all eligible labels.
  if (
    (!length(selection) && title %in% names(yml[["build"]][[type]])) ||
      (is.null(content) && title %in% names(yml[["remotes"]][[type]]))
  ) {
    return(.dest_send_title_get_content_auto())
  }
  if (is.null(content) || isFALSE(content)) {
    return(character(0L))
  } else if (isTRUE(content)) {
    .dest_send_title_get_content_auto()
  } else {
    .yml_dest_content(
      content,
      c(names(yml[["directories"]]), .files_labels()),
      paste0("build.dest.", title, ".content")
    )
  }
}
#' @title Content labels derived from archive parameters
#' @description When archive behavior is driven by function parameters, this
#'   helper returns the requested content labels or resolves to automatic
#'   detection when `TRUE`.
#' @param archive_type Archive override information (logical or character).
#' @return Character vector of content labels.
#' @keywords internal
#' @noRd
.dest_send_title_get_content_param <- function(archive_type) {
  if (.is_chr(archive_type)) {
    archive_type
  } else {
    .dest_send_title_get_content_auto()
  }
}
#' @title Auto-detect content labels for archive operations
#' @description Builds the list of content labels that qualify for archive sends
#'   by inspecting directory classes.
#' @return Character vector of detected content labels.
#' @keywords internal
#' @noRd
.dest_send_title_get_content_auto <- function() {
  yml_dir <- .yml_dir_get(NULL)
  nm_vec <- names(yml_dir)
  nm_vec_output <- nm_vec[.yml_dir_label_class_detect_output(nm_vec)]
  nm_vec_raw <- nm_vec[.yml_dir_label_class_detect_raw(nm_vec)]
  nm_vec_docs <- nm_vec[.yml_dir_label_class_detect_docs(nm_vec)]
  c(nm_vec_output, nm_vec_raw, nm_vec_docs, .files_labels())
}
