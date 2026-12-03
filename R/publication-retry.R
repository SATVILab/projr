# A checkout-local receipt survives an interrupted push or publication. Only
# data goes into its JSON. Credentials are resolved again for each send.
.pub_pending_root <- function() {
  root <- .path_get(".projr", "pending-publications")
  if (
    !identical(
      as.character(.path_resolve_links(root)),
      as.character(fs::path_abs(root))
    )
  ) {
    stop("The pending publication directory contains a link.", call. = FALSE)
  }
  root
}

.pub_pending_save <- function(path, receipt) {
  tmp <- tempfile(tmpdir = path)
  on.exit(unlink(tmp))
  jsonlite::write_json(receipt, tmp, auto_unbox = TRUE, null = "null")
  fs::file_move(tmp, file.path(path, "publication.json"))
}

.pub_pending_remove <- function(path) {
  if (!is.null(path)) {
    unlink(path, recursive = TRUE)
  }
  invisible(NULL)
}

.pub_payload_dir <- function(label, safe, create = TRUE) {
  if (!is.null(.pub_state$frozen)) {
    return(file.path(.pub_state$frozen, .stage_digest(label)))
  }
  projr_path_get_dir(label, safe = safe, create = create)
}

.pub_pending_token <- function(prepared) {
  seen <- prepared$history$seen
  .stage_digest(list(
    seen = as.list(seen[sort(names(seen) %||% character(), method = "radix")]),
    cas = sort(prepared$cas_keys %||% character(), method = "radix")
  ))
}

.pub_pending_start <- function(
  bump_component,
  archive_github,
  archive_local,
  always_archive,
  target = .git_publication_target()
) {
  args <- list(
    bump_component = bump_component,
    archive_github = archive_github,
    archive_local = archive_local,
    always_archive = always_archive
  )
  plan <- do.call(.dest_send_plan, args)
  if (!length(plan)) {
    return(NULL)
  }
  root <- .pub_pending_root()
  fs::dir_create(root, mode = "0700")
  id <- Sys.getenv("PROJR_BUILD_UUID")
  path <- file.path(root, id)
  if (!grepl("^[a-fA-F0-9-]{36}$", id) || file.exists(path)) {
    stop("Invalid or duplicate publication run ID.", call. = FALSE)
  }
  # Only complete receipts become visible to the retry command.
  stage <- tempfile(".preparing-", tmpdir = root)
  fs::dir_create(stage, mode = "0700")
  on.exit(unlink(stage, recursive = TRUE))
  payload <- file.path(stage, "files")
  fs::dir_create(payload)
  cas_labels <- unique(unlist(
    lapply(plan, function(x) {
      if (identical(x$target$structure, "cas")) x$labels
    }),
    use.names = FALSE
  ))
  labels <- unique(unlist(lapply(plan, `[[`, "labels"), use.names = FALSE))
  for (label in labels) {
    source <- projr_path_get_dir(
      label,
      safe = FALSE,
      create = FALSE,
      format = "absolute"
    )
    dest <- file.path(payload, .stage_digest(label))
    fs::dir_create(dest)
    rows <- .dsl_get_manifest_source(label)
    rows <- rows[!is.na(rows$fn) & nzchar(rows$fn), , drop = FALSE]
    if (label %in% cas_labels && dir.exists(source)) {
      if (
        fs::path_has_parent(stage, source) || fs::path_has_parent(source, root)
      ) {
        stop(
          "The CAS publication source overlaps the pending publication: ",
          source,
          call. = FALSE
        )
      }
      original <- .stage_directory(source)
      if (is.na(original)) {
        stop("Cannot freeze a linked or special CAS entry in ", source)
      }
      fs::dir_copy(source, dest, overwrite = TRUE)
      if (!identical(original, .stage_directory(dest))) {
        stop("The CAS source changed while freezing ", label, call. = FALSE)
      }
    } else {
      files <- if (nrow(rows) || !dir.exists(source)) {
        rows$fn
      } else {
        .hash_dir_files(source, .build_label_get_dir_exc(label))
      }
      # Copy precisely the names admitted to the build manifest, following file
      # links into private regular files so later source edits cannot leak in.
      if (
        any(fs::is_absolute_path(files)) ||
          any(grepl("(^|[/\\\\])[.][.]([/\\\\]|$)", files))
      ) {
        stop("Invalid filename in the publication manifest.", call. = FALSE)
      }
      if (length(files)) {
        fs::dir_create(file.path(dest, unique(dirname(files))))
      }
      if (
        length(files) &&
          !all(file.copy(file.path(source, files), file.path(dest, files)))
      ) {
        stop("Could not freeze the files for ", label, call. = FALSE)
      }
    }
    if (
      nrow(rows) &&
        !identical(unname(.hash_file(file.path(dest, rows$fn))), rows$hash)
    ) {
      stop(
        "Files changed after the build recorded the manifest for ",
        label,
        ".",
        call. = FALSE
      )
    }
  }
  fs::dir_copy(.manifest_project_dir(), file.path(payload, "manifests"))
  if (file.exists(.path_get("CHANGELOG.md"))) {
    fs::file_copy(.path_get("CHANGELOG.md"), payload)
  }
  destinations <- lapply(names(plan), function(key) {
    prepared <- .pub_state$prepared[[key]]
    if (is.null(prepared)) {
      stop("Missing preflight for ", key, call. = FALSE)
    }
    list(
      key = key,
      expected = .pub_pending_token(prepared),
      builds = .stage_digest(prepared$history$builds$run_id),
      cas = .stage_digest(sort(
        prepared$cas_keys %||% character(),
        method = "radix"
      )),
      place = .stage_digest(prepared$place),
      done = FALSE
    )
  })
  receipt <- list(
    format = 1L,
    id = id,
    target = target,
    remote_id = .stage_digest(.pub_strip_credentials(.git_remote_url_get(
      target$remote
    ))),
    version = .version_get(),
    profile = .profile_get(),
    head = .template_head(),
    started = Sys.getenv("PROJR_BUILD_STARTED"),
    finished = Sys.getenv("PROJR_BUILD_FINISHED"),
    args = args,
    plan = .stage_digest(plan),
    destinations = destinations,
    files = .stage_directory(payload)
  )
  if (is.na(receipt$files)) {
    stop("Invalid file in the pending publication.", call. = FALSE)
  }
  .pub_pending_save(stage, receipt)
  fs::file_move(stage, path)
  path
}

# Updated under the destination claim, after this attempt has passed its
# preflight comparison. A partial transfer may have written VERSION already.
.pub_pending_observe <- function(type, prepared) {
  state <- .pub_state$pending
  if (is.null(state) || is.null(prepared) || type == "hf") {
    return(invisible(NULL))
  }
  prepared$history$seen <- .pub_seen(type, prepared$remote_pre)
  state$receipt$destinations[[state$i]]$expected <- .pub_pending_token(prepared)
  .pub_pending_save(state$path, state$receipt)
  invisible(NULL)
}

# The server may have written the build row before the client could save its
# receipt. Only that same, still-latest run can complete its interrupted send.
.pub_pending_own_result <- function(observed, dest, receipt, entry) {
  builds <- observed$history$builds
  own <- which(builds$run_id == receipt$id)
  if (
    length(own) != 1L ||
      own != nrow(builds) ||
      !identical(builds$source_commit[[own]], receipt$target$commit) ||
      !identical(builds$build_version[[own]], receipt$version) ||
      !identical(.stage_digest(builds$run_id[-own]), dest$builds)
  ) {
    return("conflict")
  }
  dirs <- observed$history$dirs
  labels <- dirs$directory[
    dirs$run_id == receipt$id &
      dirs$availability %in% c("available", "empty")
  ]
  if (!all(entry$labels %in% labels)) {
    return("conflict")
  }
  result <- .with_remote_target(entry$type, entry$target, {
    lines <- .remote_get_version_file(entry$type, observed$remote_pre)
    if (
      !identical(.pub_version_line(lines, "Project")$version, receipt$version)
    ) {
      "conflict"
    } else {
      final <- .pub_render(
        dirs,
        builds,
        .pub_links(entry$type, observed$remote_pre),
        .pub_legacy_lines(lines)
      )
      if (identical(lines[!startsWith(lines, "# GitHub asset ")], final)) {
        "completed"
      } else {
        "partial"
      }
    }
  })
  keys <- observed$cas_keys %||% character()
  own_keys <- dirs$asset[dirs$run_id == receipt$id]
  valid <- identical(.stage_digest(sort(keys, method = "radix")), dest$cas) ||
    identical(
      .stage_digest(sort(setdiff(keys, own_keys), method = "radix")),
      dest$cas
    )
  if (valid) result else "conflict"
}

.pub_pending_locator <- function(target, tip, version) {
  if (
    !is.character(tip) ||
      length(tip) != 1L ||
      !grepl("^([a-f0-9]{40}|[a-f0-9]{64})$", tip)
  ) {
    stop("Invalid CAS locator commit.", call. = FALSE)
  }
  if (!nzchar(Sys.which("git"))) {
    sha <- tip
    repeat {
      if (identical(sha, target$commit)) {
        return(tip)
      }
      info <- gert::git_commit_info(sha)
      subject <- strsplit(info$message, "\n")[[1]][1]
      id <- sub("^Record CAS snapshot ([a-f0-9]{64}) for .*$", "\\1", subject)
      if (
        length(info$parents) != 1L ||
          !identical(
            subject,
            paste("Record CAS snapshot", id, "for", .version_v_add(version))
          )
      ) {
        break
      }
      files <- union(
        gert::git_ls(ref = sha)$path,
        gert::git_ls(ref = info$parents)$path
      )
      changed <- gert::git_stat_files(files, ref = sha, max = 1L)
      paths <- changed$file[changed$head %in% sha]
      if (
        !identical(length(paths), gert::git_commit_stats(sha)$files) ||
          !.cas_locator_changes(paths, id)
      ) {
        break
      }
      sha <- info$parents[[1]]
    }
    return(target$commit)
  }
  run <- function(...) {
    output <- processx::run("git", c(...))$stdout
    strsplit(trimws(output), "\n", fixed = TRUE)[[1]]
  }
  .reproduce_cas_commit(run, target$commit, tip, .version_v_add(version))
}

# Report the last durable acknowledgment even if Git, configuration resolution
# or verification itself failed before entering the provider's send routine.
.pub_pending_send <- function(path, retry = FALSE) {
  tryCatch(.pub_pending_transfer(path, retry), error = function(e) {
    saved <- jsonlite::read_json(file.path(path, "publication.json"))
    done <- vapply(saved$destinations, function(dest) isTRUE(dest$done), TRUE)
    keys <- vapply(saved$destinations, `[[`, "", "key")
    show <- function(keys) {
      if (length(keys)) paste(keys, collapse = ", ") else "none"
    }
    stop(errorCondition(
      paste0(
        "Publication of ",
        .version_v_add(saved$version),
        " on ",
        saved$target$branch,
        " is pending. Completed destinations: ",
        show(keys[done]),
        ". Still pending: ",
        show(keys[!done]),
        ". ",
        "Retry with projr_publish_retry(project = \".\", version = \"",
        saved$version,
        "\"). ",
        conditionMessage(e)
      ),
      class = c("projr_publication_pending", "projr_error"),
      parent = e
    ))
  })
}

.pub_pending_transfer <- function(path, retry = FALSE) {
  receipt <- jsonlite::read_json(file.path(path, "publication.json"))
  current <- .git_publication_target()
  target <- receipt$target
  fields <- c("branch", "remote", "ref", "tracking")
  git <- .pub_git_context()
  if (
    !identical(current[fields], target[fields]) ||
      !identical(
        .stage_digest(.pub_strip_credentials(.git_remote_url_get(
          target$remote
        ))),
        receipt$remote_id
      ) ||
      !grepl("^([a-f0-9]{40}|[a-f0-9]{64})$", target$commit) ||
      (retry && !.git_publication_accepted(target))
  ) {
    stop(
      "The original upstream branch must contain build commit ",
      target$commit,
      " before publication.",
      call. = FALSE
    )
  }
  if (
    !identical(basename(path), receipt$id) || !identical(receipt$format, 1L)
  ) {
    stop("Invalid pending publication receipt.", call. = FALSE)
  }
  if (retry) {
    previous <- .set_envvar(c(
      PROJR_RUN_CONFIG = "",
      PROJR_PROFILE = receipt$profile,
      PROJR_BUILD_HEAD = receipt$head,
      PROJR_BUILD_UUID = receipt$id,
      PROJR_BUILD_VERSION = .version_v_add(receipt$version),
      PROJR_BUILD_STARTED = receipt$started,
      PROJR_BUILD_FINISHED = receipt$finished
    ))
    on.exit(.set_envvar(previous), add = TRUE)
    .env_set(unset = TRUE)
    on.exit(.env_unset(), add = TRUE)
  }
  .version_check(receipt$version)
  args <- lapply(receipt$args, unlist, use.names = FALSE)
  plan <- do.call(.dest_send_plan, args)
  if (!identical(.stage_digest(plan), receipt$plan)) {
    stop(
      "Restore the original destination settings for this build before retrying publication.",
      call. = FALSE
    )
  }
  payload <- file.path(path, "files")
  if (
    !dir.exists(payload) ||
      !.is_string(receipt$files) ||
      !identical(.stage_directory(payload), receipt$files)
  ) {
    stop(
      "The saved publication files have changed. Nothing was sent.",
      call. = FALSE
    )
  }
  git$commit <- target$commit
  git$branch <- target$branch
  .pub_state$git_context <- git
  .pub_state$frozen <- payload
  .pub_state$version <- receipt$version
  state <- new.env(parent = emptyenv())
  state$path <- path
  state$retry <- retry
  state$receipt <- receipt
  .pub_state$pending <- state
  on.exit(
    {
      .pub_state$git_context <- NULL
      .pub_state$frozen <- NULL
      .pub_state$version <- NULL
      .pub_state$pending <- NULL
      .pub_clear_prepared()
    },
    add = TRUE
  )
  if (retry) {
    for (dest in state$receipt$destinations) {
      if (isTRUE(dest$done)) {
        next
      }
      entry <- plan[[dest$key]]
      .pub_prepare_target(entry$type, entry$title, entry$target, entry$labels)
    }
  }
  for (i in seq_along(receipt$destinations)) {
    state$i <- i
    dest <- state$receipt$destinations[[i]]
    if (isTRUE(dest$done)) {
      next
    }
    key <- dest$key
    entry <- plan[[key]]
    if (entry$type == "github") {
      do.call(
        .dest_prepare_github_releases,
        c(args, list(strict = FALSE, only = entry$title))
      )
    }
    observed <- .pub_state$prepared[[key]]
    if (!identical(.stage_digest(observed$place), dest$place)) {
      stop("The physical destination changed.", call. = FALSE)
    }
    same <- identical(.pub_pending_token(observed), dest$expected)
    own <- if (!same && retry) {
      .pub_pending_own_result(observed, dest, receipt, entry)
    }
    runs <- observed$history$builds$run_id
    if (
      (retry &&
        !identical(.stage_digest(runs[runs != receipt$id]), dest$builds)) ||
        (!same && !(own %||% "conflict") %in% c("partial", "completed"))
    ) {
      builds <- observed$history$builds
      winner <- if (nrow(builds)) utils::tail(builds, 1L)
      lines <- tryCatch(
        .with_remote_target(
          entry$type,
          entry$target,
          .remote_get_version_file(entry$type, observed$remote_pre)
        ),
        error = function(e) character()
      )
      version <- .pub_version_line(lines, "Project")$version %||%
        winner$build_version
      stop(
        "The archive changed at ",
        key,
        " since this build last held its claim.",
        if (.is_string(version)) {
          paste0(" Current archive version: ", .version_v_add(version), ".")
        },
        if (.is_string(winner$source_commit)) {
          paste0(" Last published commit: ", winner$source_commit, ".")
        },
        " Keep your source edits and integrate the winning build.",
        call. = FALSE
      )
    }
    if (identical(entry$target$structure, "cas")) {
      tip <- .git_publication_target()$commit
      if (!identical(tip, .pub_pending_locator(target, tip, receipt$version))) {
        stop(
          "Complete this CAS publication on the original build commit or its locator successor.",
          call. = FALSE
        )
      }
    }
    # A CAS close also installs its verified checkout locator. Repeat it after
    # an unacknowledged close so the locator can be committed and pushed.
    if (
      !identical(own, "completed") || identical(entry$target$structure, "cas")
    ) {
      .dest_send_title(
        entry$title,
        entry$type,
        args$bump_component,
        entry$archive,
        entry$always
      )
    }
    if (identical(entry$target$structure, "cas")) {
      state$receipt$locator <- .git_publication_target()$commit
    }
    state$receipt$destinations[[i]]$done <- TRUE
    # The same physical destination can have several configured titles.
    # A successful send advances the other titles' original preflight.
    for (j in seq_along(state$receipt$destinations)) {
      next_key <- state$receipt$destinations[[j]]$key
      next_read <- .pub_state$prepared[[next_key]]
      if (
        !is.null(next_read) &&
          identical(next_read$place, observed$place) &&
          identical(next_read$type, observed$type)
      ) {
        state$receipt$destinations[[j]]$expected <- .pub_pending_token(
          next_read
        )
      }
    }
    .pub_pending_save(path, state$receipt)
  }
  if (!is.null(state$receipt$locator)) {
    locator <- .pub_pending_locator(
      target,
      state$receipt$locator,
      receipt$version
    )
    if (!identical(locator, state$receipt$locator)) {
      stop(
        "The saved commit is outside this build's CAS locator history.",
        call. = FALSE
      )
    }
    .git_publication_push_locators(target, locator)
  }
  .pub_pending_remove(path)
  invisible(TRUE)
}

#' @title Retry publication of a pushed build
#' @description Send the remaining archives for a build accepted by Git.
#' Uses the original build version, run ID and verified local copies of its
#' files. A retry runs no scripts or hooks and preserves the checkout version.
#' @param project Character. Root of the original publishing checkout. Pass
#' the root explicitly in an unattended session.
#' @param version Character. Build version, with or without a leading v.
#' Supply it when this branch has multiple pending publications.
#' @return Invisibly returns TRUE after all destinations have been published.
#' @export
#' @examples
#' \dontrun{
#' projr_publish_retry(project = ".", version = "1.2.3")
#' }
projr_publish_retry <- function(project = NULL, version = NULL) {
  .assert_string(version)
  old <- setwd(.build_prepare_project(project, initialize = FALSE))
  on.exit(setwd(old), add = TRUE)
  release <- .build_lock_acquire()
  on.exit(release(), add = TRUE)
  restore_prepared <- .pub_prepared_scope()
  on.exit(restore_prepared(), add = TRUE)
  root <- .pub_pending_root()
  dirs <- list.files(root, pattern = "^[0-9a-fA-F-]{36}$", full.names = TRUE)
  dirs <- Filter(
    function(dir) {
      file <- file.path(dir, "publication.json")
      if (fs::link_exists(dir) || fs::link_exists(file) || !file.exists(file)) {
        return(FALSE)
      }
      record <- jsonlite::read_json(file)
      identical(record$target$branch, .git_branch_get()) &&
        (is.null(version) || identical(.version_v_rm(version), record$version))
    },
    dirs
  )
  if (!length(dirs)) {
    stop("No pending publication for this branch and version.", call. = FALSE)
  }
  if (length(dirs) > 1L) {
    stop(
      "Multiple pending publications. Supply the build version.",
      call. = FALSE
    )
  }
  .pub_pending_send(dirs[[1L]], retry = TRUE)
}
