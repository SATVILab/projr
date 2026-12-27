.recovery_report <- function(x) {
  line <- function(label, paths) {
    if (length(paths)) {
      paste0(label, ": ", paste(encodeString(paths), collapse = ", "))
    }
  }
  paste(
    c(
      paste("Attempt", x$attempt, "for version", x$version, "-", x$phase),
      paste("Backup:", x$dir),
      switch(
        x$outcome,
        locked = "Checkout locked. Wait for the writer or check the owner with projr_build_unlock().",
        complete = if (isTRUE(x$commit)) {
          "Final Git commit completed."
        } else {
          "Completed with Git commits disabled."
        },
        committed = "HEAD contains the staged build record. Keep this completed build.",
        interrupted = paste(
          "Stopped before completion.",
          if (isTRUE(x$commit)) {
            "Git HEAD matches the checkpoint."
          } else {
            "Git commits disabled."
          }
        ),
        `incomplete snapshot` = "Snapshot interrupted before it was ready. No automatic restore.",
        "Completion unknown. Check Git history, build records and outputs before manual resolution."
      ),
      x$reason,
      line("Recorded HEAD", x$previous_head),
      line("Current HEAD", x$head),
      line(if (x$outcome == "interrupted") "Restore" else "Inspect", x$restore),
      line("Already restored", x$restored),
      line("Keep later edits to restored paths", x$kept),
      if (length(x$blocked)) {
        paste0(
          "Blocked ",
          encodeString(names(x$blocked)),
          ": ",
          unlist(x$blocked)
        )
      },
      line(
        if (x$outcome == "interrupted") {
          "Restore Git staging"
        } else {
          "Inspect Git staging"
        },
        x$index$paths
      ),
      line("Already restored in Git", x$index$restored),
      line("Review later staging edits", x$index$edited),
      if (x$outcome %in% c("complete", "committed")) {
        "Use projr_publish_retry() if publication is pending."
      }
    ),
    collapse = "\n"
  )
}

.build_recovery_tokens <- function(
  root,
  attempts = .build_recovery_inspect(root)
) {
  vapply(attempts, `[[`, character(1L), "confirm")
}

.build_recovery_guard <- function(root, production) {
  attempts <- .build_recovery_inspect(root)
  pending <- .build_unresolved(attempts)
  if (length(pending)) {
    text <- paste(
      paste("Unresolved build recovery in", root),
      paste(vapply(pending, .recovery_report, character(1L)), collapse = "\n"),
      "Run projr_build_recover() to inspect and retry or acknowledge manual resolution.",
      if (production) {
        "Continuing can overwrite affected files and publish incomplete results. Backups and unresolved status will remain."
      } else {
        "Development will continue. Check the affected files first."
      },
      sep = "\n"
    )
    if (!production) {
      warning(text, call. = FALSE)
    } else if (!.build_is_interactive() || .is_env_var_true("CI")) {
      stop(text, call. = FALSE)
    } else if (
      !isTRUE(utils::askYesNo(
        paste0(text, "\nContinue this build once?"),
        default = FALSE
      ))
    ) {
      stop(
        "Build cancelled. Inspect with projr_build_recover().",
        call. = FALSE
      )
    }
  }
  .build_recovery_tokens(root, attempts)
}

.recovery_apply_path <- function(progress, name, expected) {
  entry <- progress$paths[[name]]
  path <- .path_join_remote(progress$root, name)
  if (entry$kind == "parent") {
    if (dir.exists(path) && !length(fs::dir_ls(path, all = TRUE))) {
      .build_recovery_remove_file(path)
    }
    return(invisible(NULL))
  }
  current <- .recovery_stamp(progress$root, name, entry)
  # A containing output directory may already have restored this file.
  if (identical(current, entry$before)) {
    return(invisible(NULL))
  }
  if (!identical(current, expected)) {
    stop("changed since preview")
  }
  state <- list(root = progress$root, dir = progress$dir)
  if (entry$kind == "directory") {
    .build_recovery_restore_dir(
      state,
      list(
        path = path,
        copy = .path_join_remote(progress$dir, entry$copy),
        existed = entry$before != "absent",
        signature = entry$before,
        reserved = unlist(entry$reserved, use.names = FALSE)
      )
    )
  } else {
    if (!is.null(entry$mode)) {
      state$modes[[path]] <- entry$mode
    }
    if (entry$kind == "output" && entry$before != "absent") {
      state$output_hashes[[path]] <- sub("^[^ ]* ", "", entry$before)
      .build_recovery_restore_file(
        state,
        path,
        copy = .path_join_remote(progress$dir, entry$copy)
      )
    } else {
      bytes <- if (entry$before != "absent") jsonlite::base64_dec(entry$bytes)
      .build_recovery_restore_file(state, path, bytes)
    }
  }
  if (!identical(.recovery_stamp(progress$root, name, entry), entry$before)) {
    stop("restore could not be verified")
  }
}

.recovery_retry <- function(result) {
  progress <- .recovery_read(result$root, result$dir)
  if (!identical(.stage_digest(progress), result$journal)) {
    stop("Recovery changed since preview.")
  }
  failed <- result$blocked
  if (!is.null(result$index)) {
    tryCatch(
      {
        index <- .recovery_index(progress)
        if (!identical(.stage_digest(index$current), result$index_hash)) {
          stop("changed since preview")
        }
        .git_index_restore(index$snapshot)
        progress$index <- NULL
      },
      error = function(e) {
        failed[["Git staging"]] <<- conditionMessage(e)
      }
    )
  }
  for (name in c(result$restored, result$restore)) {
    tryCatch(
      {
        if (!.build_lock_is_own(.build_lock_path(result$root))) {
          stop("checkout lock changed")
        }
        if (name %in% result$restore) {
          .recovery_apply_path(progress, name, result$current[[name]])
        }
        progress$paths[[name]]$done <- TRUE
      },
      error = function(e) {
        failed[[name]] <<- conditionMessage(e)
      }
    )
  }
  if (length(failed)) {
    if (!is.null(progress$index) && !isTRUE(progress$index$raw)) {
      done <- tryCatch(.recovery_index(progress)$restored, error = function(e) {
        NULL
      })
      progress$index$done <- as.list(union(unlist(progress$index$done), done))
    }
    progress$history <- .recovery_history(result$root, progress$version)
    progress$phase <- "incomplete rollback"
    .recovery_write(progress)
    message(
      "Recovery incomplete. Inspect and retry with projr_build_recover(). Backup kept at ",
      result$dir,
      "\n",
      paste0(names(failed), ": ", unlist(failed), collapse = "\n")
    )
    return(FALSE)
  }
  TRUE
}

#' Inspect or recover an interrupted production build
#'
#' @description Preview the saved build attempt and the files and Git staging
#'   that can be restored. Inspection does not change the checkout. A retry
#'   requires a fresh preview and the exact checkout root.
#' @param project Character. Checkout root. Omit to inspect the current project.
#' @param attempt Character. Attempt shown by the preview. Select one when
#'   several attempts remain.
#' @param confirm Character. The token returned by the preview, after checking
#'   that the writer and its children have stopped.
#' @param action Character. With confirmation, `"restore"` retries outstanding
#'   changes. Use `"resolve"` after manual resolution to clear the warning
#'   without changing managed files or Git staging. Both keep the backup.
#' @details If a lock remains, first inspect it with [projr_build_unlock()].
#'   Keep later edits and inspect unverified paths manually. Each managed
#'   directory is checked as a unit. Arbitrary script changes and external
#'   effects cannot be reversed. A completed build must be preserved. Use
#'   [projr_publish_retry()] for pending publication.
#'
#'   If `files.output` selects `stats-*.csv` and a build clears `stats-model.csv`,
#'   recovery checks the missing name against current declarations and
#'   exclusions. A new input conflict invalidates the old confirmation.
#'   Resolve the conflict, preview again and use the new token.
#'
#'   Checking bracket patterns in stage inputs requires a writable R
#'   temporary directory outside the checkout.
#' @return Invisibly, a preview with a `confirm` token, a list of previews
#'   for multiple attempts, or `NULL` for none. Confirmation returns `TRUE`
#'   after resolution or `FALSE` if work remains.
#' @export
#' @examples
#' \dontrun{
#' # Needs a recovery snapshot from an interrupted build
#' preview <- projr_build_recover()
#' projr_build_recover(project = ".", confirm = preview$confirm)
#' }
projr_build_recover <- function(
  project = NULL,
  attempt = NULL,
  confirm = NULL,
  action = "restore"
) {
  .assert_string(project, required = !is.null(confirm))
  .assert_string(attempt)
  .assert_string(confirm)
  .assert_in_single(action, c("restore", "resolve"), required = TRUE)
  root <- .build_lock_root(project)
  old <- setwd(root)
  on.exit(setwd(old))
  if (!is.null(confirm)) {
    release <- .build_lock_acquire(root, reuse = FALSE)
    on.exit(release(), add = TRUE)
  }
  locked <- is.null(confirm) && file.exists(.build_lock_path(root))
  if (is.null(confirm)) {
    pending <- .path_join_remote(root, ".projr/pending-publications")
    receipts <- list.files(
      pending,
      pattern = "^[a-fA-F0-9-]{36}$",
      full.names = TRUE
    )
    if (
      any(
        fs::is_file(file.path(receipts, "publication.json"), follow = FALSE),
        na.rm = TRUE
      )
    ) {
      message(
        "Check pending publications separately with projr_publish_retry()."
      )
    }
  }
  attempts <- .build_recovery_inspect(root)
  if (!is.null(attempt)) {
    attempts <- Filter(function(x) identical(x$attempt, attempt), attempts)
  }
  if (!length(attempts)) {
    if (!is.null(attempt) || !is.null(confirm)) {
      stop("No matching recovery attempt. Preview again.", call. = FALSE)
    }
    if (locked) {
      message("Checkout locked. Check the owner with projr_build_unlock().")
    }
    message("No unresolved build recovery in ", root, ".")
    return(invisible(NULL))
  }
  if (is.null(confirm)) {
    if (locked) {
      attempts <- lapply(attempts, function(x) {
        x$confirm <- NULL
        x$outcome <- "locked"
        x
      })
    }
    message(
      "Checkout: ",
      root,
      "\n",
      paste(vapply(attempts, .recovery_report, character(1L)), collapse = "\n")
    )
    message(
      "Arbitrary script writes and external effects cannot be undone. Backups are retained after recovery."
    )
    if (length(attempts) > 1L) {
      message('Select one with projr_build_recover(attempt = "attempt-id").')
    } else if (is.null(attempts[[1L]]$proof)) {
      message("Restore read access to the backup and preview again.")
    } else if (!locked) {
      preview <- attempts[[1L]]
      call <- paste0(
        "projr_build_recover(project = ",
        encodeString(root, quote = '"'),
        ", attempt = ",
        encodeString(preview$attempt, quote = '"'),
        ', confirm = "',
        preview$confirm,
        '"'
      )
      if (preview$outcome == "interrupted") {
        message(
          "To retry the verified changes, run ",
          call,
          "). Preview again after fixing blockers."
        )
      }
      message('After resolving manually, run ', call, ', action = "resolve").')
    }
    return(invisible(if (length(attempts) == 1L) attempts[[1L]] else attempts))
  }
  if (length(attempts) != 1L || !identical(attempts[[1L]]$confirm, confirm)) {
    stop(
      "Recovery changed since preview. Inspect one attempt again.",
      call. = FALSE
    )
  }
  result <- attempts[[1L]]
  if (is.null(result$proof)) {
    stop("Restore read access to the backup and preview again.", call. = FALSE)
  }
  if (action == "restore") {
    if (result$outcome != "interrupted") {
      stop(
        "Cannot confirm pre-completion state. Review manually.",
        call. = FALSE
      )
    }
    if (!.recovery_retry(result)) return(invisible(FALSE))
  }
  marker <- .path_join_remote(result$dir, "resolved")
  if (
    !.build_lock_is_own(.build_lock_path(root)) ||
      !identical(.recovery_resolution(root, result$dir), result$proof) ||
      !claim_file_create(marker, result$proof)
  ) {
    stop("Could not record resolution. Inspect the attempt again.")
  }
  message("Recovery resolved. Backup retained at ", result$dir, ".")
  invisible(TRUE)
}

.build_unresolved <- function(attempts) {
  Filter(function(x) !x$outcome %in% c("complete", "committed"), attempts)
}
