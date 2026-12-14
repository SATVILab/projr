# Apply the one-run cue before checking for conflicts with direct inputs.
.build_sources <- function(fetch = TRUE) {
  sources <- .yml_build_source_get()
  if (isTRUE(fetch)) {
    return(sources)
  }
  if (isFALSE(fetch)) {
    # Prefer the configured active source when checking retained files.
    disabled <- vapply(sources, function(x) x$cue == "never", logical(1L))
    sources <- sources[order(disabled)]
    fetch <- "never"
  }
  for (ref in names(sources)) {
    if (!.source_is_direct(sources[[ref]])) {
      sources[[ref]]$cue <- fetch
    }
  }
  sources
}

# A source name can point to a different producer after a profile switch.
# Keep addresses (including signed download URLs) out of the fetch history.
.source_origin_key <- function(source, label) {
  identity <- tryCatch(.source_identity(source), error = function(e) NULL)
  if (!is.null(identity)) {
    .stage_digest(list(
      identity,
      .source_from(source, label),
      .source_select_for(source, label)$root
    ))
  }
}

.source_location <- function(path) {
  resolved <- .path_resolve_links(as.character(fs::path_abs(path)))
  root <- .path_get()
  if (.path_within(resolved, root)) {
    resolved <- as.character(fs::path_rel(resolved, root))
  }
  .stage_digest(resolved)
}

# The remote manifest describes the request. Kept files still belong to their
# last fetch and must retain that fetch's hash for conflict detection.
.source_file_origin <- function(record, file) {
  prior <- record$history[[file]]
  if (!is.null(prior)) {
    return(prior)
  }
  if (!file %in% names(record$files) || file %in% record$kept) {
    return(list(unknown = TRUE))
  }
  list(
    remote = record$remote,
    version = record$version,
    identity = record$identity,
    hash = record$files[[file]]
  )
}

.source_baseline <- function(record) {
  if (!length(record$history)) {
    return(record$files)
  }
  # Restore the previous hash only for files with a known earlier fetch.
  previous <- unlist(lapply(record$history, `[[`, "hash"))
  c(record$files[setdiff(names(record$files), names(record$history))], previous)
}

.source_retained_history <- function(plan) {
  old <- plan$previous_record
  retained <- setdiff(
    union(c(names(old$files), names(old$history)), names(plan$files)),
    c(plan$write, plan$delete)
  )
  # Avoid duplicating a large unchanged directory's entire hash list.
  if (
    identical(old$remote, plan$remote) &&
      identical(old$identity, plan$identity) &&
      identical(old$version, plan$version)
  ) {
    same <- intersect(names(old$files), names(plan$files))
    same <- same[old$files[same] == plan$files[same]]
    retained <- setdiff(retained, setdiff(same, names(old$history)))
  }
  lapply(stats::setNames(retained, retained), function(file) {
    .source_file_origin(old, file)
  })
}

# An active source takes precedence over a disabled alternative. Use the same
# selection for fetch history, file checks, hashing and publication.
.source_by_label <- function(sources) {
  selected <- character()
  for (ref in names(sources)) {
    source <- sources[[ref]]
    if (.source_is_direct(source)) {
      next
    }
    labels <- source$content
    if (source$cue == "never") {
      labels <- setdiff(labels, names(selected))
    }
    selected[labels] <- ref
  }
  selected
}

# Read-only decision shared by the build and its offline preview. The absence
# of a record, or a local edit, says nothing about a change of source.
.source_reuse <- function(sources) {
  result <- list()
  selected <- .source_by_label(sources)
  for (label in names(selected)) {
    ref <- selected[[label]]
    source <- sources[[ref]]
    decision <- list(
      configured_remote = ref,
      requested_version = source$version,
      cue = source$cue
    )
    if (source$cue %in% c("never", "if-empty")) {
      local <- .source_local_files(label)
      group <- .source_receiver(source, label)
      if (!is.null(group)) {
        local <- intersect(local, group)
      }
      decision$present <- local
      decision$missing <- if (!is.null(group)) setdiff(group, local)
      record <- .source_reuse_record(label)
      if (length(local) && !is.null(record)) {
        identity <- .source_origin_key(source, label)
        if (is.null(group)) {
          # One representative is enough for the shared directory origin.
          prior <- intersect(local, names(record$history))
          current <- setdiff(
            intersect(local, names(record$files)),
            c(prior, record$kept)
          )
          local <- c(prior, utils::head(current, 1L))
        }
        origins <- .source_origins(record, local)
        decision$last_fetch <- origins
        for (file in names(origins)) {
          origin <- origins[[file]]
          changed <- !is.null(identity) &&
            !is.null(origin$identity) &&
            !identical(identity, origin$identity)
          pinned <- source$version != "latest" &&
            !is.null(origin$version) &&
            !startsWith(
              paste0(sub("^v", "", origin$version), "."),
              paste0(source$version, ".")
            )
          if (origin$remote != ref || changed || pinned) {
            what <- if (is.null(group)) {
              label
            } else {
              paste0(label, " (", file, ")")
            }
            message <- paste0(
              what,
              " was last fetched from ",
              origin$remote,
              " at ",
              origin$version,
              ". The configured source is now ",
              ref,
              if (changed && origin$remote == ref) " at a different location",
              " (",
              source$version,
              "). Using existing files because cue is ",
              source$cue,
              "."
            )
            decision$mismatch <- unique(c(decision$mismatch, message))
          }
        }
      }
    }
    result[[label]] <- decision
  }
  result
}

.source_origins <- function(record, files) {
  origins <- lapply(stats::setNames(files, files), function(file) {
    origin <- .source_file_origin(record, file)
    if (!is.null(origin$remote)) origin[c("remote", "version", "identity")]
  })
  Filter(Negate(is.null), origins)
}

# An unreadable fetch record cannot establish provenance. Actual transfers
# still require the ordinary record reader for conflict protection.
.source_reuse_record <- function(label) {
  tryCatch(
    .source_record_read(label, check_legacy = FALSE),
    error = function(e) NULL
  )
}
