# Build Change Summary
# =====================
#
# This module provides functionality to summarize changes between builds
# by comparing manifest hashes from the previous and current versions.

#' Get change summary for build
#'
#' @description
#' Compares the current build's manifest with the previous version's manifest
#' to identify what files have changed in input and output directories.
#'
#' @param output_run Logical. Whether this is an output build.
#'
#' @return Character vector of formatted change summary lines, or NULL if no previous version.
#' @keywords internal
.build_change_summary_get <- function(output_run) {
  .build_change_summary_render(.build_change_summary_data(output_run))
}

.build_change_summary_data <- function(output_run) {
  if (!output_run) {
    # Dev builds don't track changes in the same way
    return(NULL)
  }

  # Safely get current version - return NULL if not available
  version_current <- tryCatch(
    projr_version_get(),
    error = function(e) NULL
  )

  if (is.null(version_current)) {
    return(NULL)
  }

  version_previous <- .build_change_summary_get_previous_version(
    version_current
  )

  if (is.null(version_previous)) {
    return(NULL)
  }

  # Get manifest for both versions
  manifest_all <- tryCatch(
    .manifest_read_project(
      version = paste0("v", c(version_previous, version_current))
    ),
    error = function(e) NULL
  )

  if (is.null(manifest_all) || nrow(manifest_all) == 0) {
    return(NULL)
  }

  sections <- Filter(
    length,
    list(
      Inputs = .build_manifest_pre_get_label(),
      Outputs = .build_manifest_post_get_label()
    )
  )
  if (!length(sections)) {
    return(NULL)
  }
  changes <- lapply(sections, function(labels) {
    stats::setNames(
      lapply(labels, function(label) {
        manifest <- .manifest_filter_label(manifest_all, label)
        files <- .change_get_hash(
          .manifest_filter_version(manifest, version_previous),
          .manifest_filter_version(manifest, version_current)
        )
        counts <- lengths(files)
        list(
          added = counts[["fn_source_extra"]],
          removed = counts[["fn_dest_extra"]],
          modified = counts[["fn_diff"]],
          unchanged = counts[["fn_same"]],
          files = if (sum(counts) - counts[["fn_same"]] < 10L) {
            files[names(files) != "fn_same"]
          }
        )
      }),
      labels
    )
  })
  list(
    previous = paste0("v", version_previous),
    current = paste0("v", version_current),
    changes = changes
  )
}

.build_change_summary_render <- function(summary) {
  unlist(lapply(names(summary$changes), function(section) {
    changes <- summary$changes[[section]]
    lines <- lapply(names(changes), function(label) {
      entry <- changes[[label]]
      if (entry$added + entry$removed + entry$modified == 0L) {
        if (entry$unchanged > 0L) {
          return(paste0(
            "- `",
            label,
            "`: No changes (",
            entry$unchanged,
            " file(s) unchanged)"
          ))
        }
        return(character())
      }
      .build_change_summary_format_label(
        label,
        entry$files,
        entry$added,
        entry$removed,
        entry$modified,
        entry$unchanged
      )
    })
    changed <- any(vapply(
      changes,
      function(entry) {
        entry$added + entry$removed + entry$modified > 0L
      },
      logical(1)
    ))
    c(
      paste0(
        "**",
        section,
        " Changes (",
        summary$previous,
        " -> ",
        summary$current,
        ")**"
      ),
      "",
      unlist(lines),
      if (!changed) paste0("- No changes detected in ", tolower(section)),
      ""
    )
  }))
}

#' Get the previous version from manifest
#'
#' @param version_current Project version to compare.
#' @return Character version string (without 'v' prefix), or NULL if no previous version.
#' @keywords internal
.build_change_summary_get_previous_version <- function(
  version_current = projr_version_get()
) {
  directory <- .manifest_project_dir()
  history <- if (.manifest_store_ready(directory)) {
    .manifest_store_index(directory)
  } else {
    .manifest_read_project()
  }
  versions <- sub("^v", "", unique(history$version))
  previous <- versions[
    numeric_version(versions) < numeric_version(version_current)
  ]
  if (!length(previous)) {
    return(NULL)
  }
  previous[order(numeric_version(previous), decreasing = TRUE)[1L]]
}

#' Format change summary for a single label
#'
#' @param label Character. Directory label.
#' @param change_list List. Output from .change_get_hash().
#' @param n_added Integer. Number of added files.
#' @param n_removed Integer. Number of removed files.
#' @param n_modified Integer. Number of modified files.
#' @param n_unchanged Integer. Number of unchanged files.
#'
#' @return Character vector of formatted lines.
#' @keywords internal
.build_change_summary_format_label <- function(
  label,
  change_list,
  n_added,
  n_removed,
  n_modified,
  n_unchanged
) {
  lines <- c(paste0("- `", label, "`:"))

  # Summary counts
  summary_parts <- c()
  if (n_added > 0) {
    summary_parts <- c(summary_parts, paste0(n_added, " added"))
  }
  if (n_removed > 0) {
    summary_parts <- c(summary_parts, paste0(n_removed, " removed"))
  }
  if (n_modified > 0) {
    summary_parts <- c(summary_parts, paste0(n_modified, " modified"))
  }
  if (n_unchanged > 0) {
    summary_parts <- c(summary_parts, paste0(n_unchanged, " unchanged"))
  }

  lines <- c(lines, paste0("  - ", paste(summary_parts, collapse = ", ")))

  # Show file details if total changes < 10
  total_changes <- n_added + n_removed + n_modified
  if (total_changes < 10) {
    if (n_added > 0) {
      lines <- c(
        lines,
        paste0(
          "  - Added: ",
          paste(change_list[["fn_source_extra"]], collapse = ", ")
        )
      )
    }
    if (n_removed > 0) {
      lines <- c(
        lines,
        paste0(
          "  - Removed: ",
          paste(change_list[["fn_dest_extra"]], collapse = ", ")
        )
      )
    }
    if (n_modified > 0) {
      lines <- c(
        lines,
        paste0(
          "  - Modified: ",
          paste(change_list[["fn_diff"]], collapse = ", ")
        )
      )
    }
  }

  lines
}

#' Get change summary for debug output
#'
#' @description
#' Similar to .build_change_summary_get() but formatted for console output.
#'
#' @param output_run Logical. Whether this is an output build.
#'
#' @param summary Change summary lines for this build.
#' @return List with 'has_changes' (logical) and 'message' (character vector).
#' @keywords internal
.build_change_summary_get_debug <- function(
  output_run,
  summary = .build_change_summary_get(output_run)
) {
  if (is.null(summary)) {
    return(list(has_changes = FALSE, message = NULL))
  }

  # Extract key info for console output
  # Look for counts in the summary
  has_changes <- any(grepl("added|removed|modified", summary))

  list(
    has_changes = has_changes,
    message = summary
  )
}

#' Display change summary during build
#'
#' @description
#' Shows change summary at debug output level during the build process.
#'
#' @param bump_component Character. Version bump component.
#'
#' @keywords internal
.build_change_summary_display <- function(
  bump_component,
  summary = .build_change_summary_get(output_run)
) {
  output_run <- .build_get_output_run(bump_component)

  # Only display for output builds
  if (!output_run) {
    return(invisible(NULL))
  }

  summary_info <- .build_change_summary_get_debug(output_run, summary)

  if (!summary_info$has_changes || is.null(summary_info$message)) {
    .cli_debug("No changes detected since previous build")
    return(invisible(NULL))
  }

  # Display each line of the summary
  for (line in summary_info$message) {
    # Skip empty lines in console output but keep in log
    if (nzchar(line)) {
      # Lines hold file names, so pass them as data, never as a template.
      .cli_debug("{line}")
    }
  }

  invisible(NULL)
}
