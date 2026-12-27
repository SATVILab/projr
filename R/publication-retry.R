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

.pub_pending_read <- function(path) {
  file <- .path_join_remote(path, "publication.json")
  if (!fs::is_file(file, follow = FALSE)) {
    stop("Invalid pending publication receipt file.", call. = FALSE)
  }
  record <- jsonlite::read_json(file)
  if (
    !is.list(record) ||
      !is.list(record$target) ||
      !identical(record$format, 1L) ||
      !identical(record$id, basename(path)) ||
      !.is_string(record$version) ||
      (!is.null(record$target$version_tag) &&
        !.git_tag_is_valid(record$target$version_tag, check_git = FALSE)) ||
      !.is_string(record$target$commit) ||
      !grepl("^([a-f0-9]{40}|[a-f0-9]{64})$", record$target$commit) ||
      !length(record$destinations) ||
      !all(vapply(
        record$destinations,
        function(dest) {
          is.list(dest) &&
            .is_string(dest$key) &&
            .is_flag(dest$done) &&
            all(vapply(
              dest[c("expected", "builds", "cas", "place")],
              function(x) {
                .is_string(x) && grepl("^[a-f0-9]{64}$", x)
              },
              logical(1)
            ))
        },
        logical(1)
      ))
  ) {
    stop("Invalid pending publication receipt.", call. = FALSE)
  }
  record
}

.pub_pending_save <- function(path, receipt) {
  file <- .path_join_remote(path, "publication.json")
  if (file.exists(file) && !fs::is_file(file, follow = FALSE)) {
    stop("Invalid pending publication receipt file.", call. = FALSE)
  }
  tmp <- tempfile(tmpdir = path)
  on.exit(unlink(tmp, expand = FALSE))
  jsonlite::write_json(receipt, tmp, auto_unbox = TRUE, null = "null")
  if (!file.rename(tmp, file)) {
    stop("Could not save pending publication receipt.", call. = FALSE)
  }
}

.pub_pending_remove <- function(path) {
  if (!is.null(path)) {
    unlink(path, recursive = TRUE, expand = FALSE)
  }
  invisible(NULL)
}

.pub_payload_dir <- function(label, staged, create = TRUE) {
  if (label %in% c("code", "package") && !label %in% .opt_dir_get_label(NULL)) {
    workspace <- .pub_state$frozen %||% .pub_state$generated
    return(file.path(workspace, label))
  }
  if (!is.null(.pub_state$frozen)) {
    return(file.path(.pub_state$frozen, .stage_digest(label)))
  }
  if (label %in% .files_labels()) {
    return(.build_files_payload(label))
  }
  projr_path_get_dir(label, staged = staged, create = create)
}

.pub_pending_token <- function(prepared) {
  seen <- prepared$history$seen
  .stage_digest(list(
    seen = as.list(seen[sort(names(seen) %||% character(), method = "radix")]),
    cas = sort(prepared$cas_keys %||% character(), method = "radix")
  ))
}

.pub_pending_copy_cas <- function(source, dest, label) {
  .path_check_no_links(source)
  # A cache label excludes projr's own build folders from its manifest.
  # Leave that subtree out of the frozen CAS tree, including its directories.
  from <- source
  to <- dest
  if (.yml_dir_label_class_detect_cache(label)) {
    reserved <- .content_cache_protect(source, allow_parent = TRUE)
    entries <- .path_filter_spec(
      .content_cache_entries(source, reserved),
      "projr"
    )
    from <- file.path(source, entries)
    to <- file.path(dest, entries)
    fs::dir_create(unique(dirname(to)))
  } else if (.yml_dir_label_class_detect_raw(label)) {
    entries <- .dir_move_entries(source, .source_stage_exclude)
    fs::dir_create(file.path(dest, entries$dirs))
    from <- file.path(source, entries$files)
    to <- file.path(dest, entries$files)
  }
  directories <- fs::is_dir(from, follow = FALSE)
  files <- fs::is_file(from, follow = FALSE)
  if (!all(files | directories)) {
    stop("Cannot freeze a linked or special CAS entry in ", source)
  }
  if (any(files)) {
    fs::file_copy(from[files], to[files])
    if (
      !identical(unname(.hash_file(from[files])), unname(.hash_file(to[files])))
    ) {
      stop("The CAS source changed while freezing ", label, call. = FALSE)
    }
  }
  for (i in which(directories)) {
    original <- .stage_directory(from[i])
    if (is.na(original)) {
      stop("Cannot freeze a linked or special CAS entry in ", from[i])
    }
    fs::dir_copy(from[i], to[i], overwrite = TRUE)
    if (!identical(original, .stage_directory(to[i]))) {
      stop("The CAS source changed while freezing ", label, call. = FALSE)
    }
  }
}

# Include newly created paths, even when the original directory was empty.
.pub_manifest_files <- function(path, label) {
  # Apply the same source-root restriction as .dir_copy_file() before claiming.
  .path_check_no_links(path)
  .assert_dir_exists(path, TRUE, nm = label)
  rows <- .dsl_get_manifest_source(label)
  files <- .hash_dir_files(path, .build_label_get_dir_exc(label, path))
  if (!setequal(files, rows$fn[nzchar(rows$fn)])) {
    stop(
      "File list changed after recording the manifest for ",
      label,
      ".",
      call. = FALSE
    )
  }
  rows
}

.pub_transfer_stage <- function() {
  root <- .path_resolve_root(.dir_get_staging(create = TRUE, profile = NULL))
  .dir_create_private("p-", root)
}

.pub_split_transfer <- function(
  type,
  label,
  split = getOption("projr.github.split")
) {
  type == "github" && !is.null(.gh_split_for(split = split, label = label))
}

.pub_check_transfer <- function(path, label, rows, plan) {
  files <- rows$fn[nzchar(rows$fn)]
  destinations <- Filter(
    function(entry) {
      label %in% entry$labels && !identical(entry$target$structure, "cas")
    },
    plan
  )
  split <- vapply(
    destinations,
    function(entry) {
      .pub_split_transfer(entry$type, label, entry$target$send$split)
    },
    logical(1)
  )
  if (length(files) && any(split)) {
    .gh_split_source(path, files)
  }
  if (length(files) && any(!split)) {
    # The destination comparison can select any subset of these files.
    stage <- .pub_transfer_stage()
    on.exit(unlink(stage, recursive = TRUE, expand = FALSE))
    .dir_transfer_check(path, stage, files, disjoint = FALSE)
  }
  .pub_verify_files(path, label, rows)
}

.pub_verify_files <- function(path, label, rows) {
  if (!nrow(rows)) {
    return(invisible(NULL))
  }
  expected <- .restore_build_files(rows)
  if (!length(expected)) {
    return(invisible(NULL))
  }
  actual <- .restore_build_hashes(
    path,
    expected = expected,
    only = names(expected)
  )
  if (!identical(actual, expected)) {
    stop(
      "Files changed after the build recorded the manifest for ",
      label,
      ".",
      call. = FALSE
    )
  }
}

.pub_pending_start <- function(
  bump_component,
  archive_github,
  archive_local,
  always_archive,
  target,
  plan
) {
  args <- list(
    bump_component = bump_component,
    archive_github = archive_github,
    archive_local = archive_local,
    always_archive = always_archive
  )
  if (!length(plan)) {
    return(NULL)
  }
  root <- .pub_pending_root()
  fs::dir_create(root, mode = "0700")
  id <- Sys.getenv("PROJR_BUILD_UUID")
  path <- .path_join_remote(root, id)
  if (!grepl("^[a-fA-F0-9-]{36}$", id) || file.exists(path)) {
    stop("Invalid or duplicate publication run ID.", call. = FALSE)
  }
  # Only complete receipts become visible to the retry command.
  stage <- .dir_create_private(".preparing-", root)
  on.exit(unlink(stage, recursive = TRUE, expand = FALSE))
  payload <- file.path(stage, "files")
  fs::dir_create(payload)
  cas_labels <- unique(unlist(
    lapply(plan, function(x) {
      if (identical(x$target$structure, "cas")) x$labels
    }),
    use.names = FALSE
  ))
  labels <- unique(unlist(lapply(plan, `[[`, "labels"), use.names = FALSE))
  artifacts <- .dest_generated_items(plan)
  labels <- setdiff(labels, artifacts)
  ordinary <- .dest_manifest_labels(plan)
  for (label in labels) {
    source <- .path_resolve_root(.pub_payload_dir(
      label,
      staged = FALSE,
      create = FALSE
    ))
    dest <- file.path(payload, .stage_digest(label))
    fs::dir_create(dest)
    rows <- if (label %in% ordinary) {
      .pub_manifest_files(source, label)
    } else {
      .manifest_read_project(label, .version_get_v())
    }
    recorded <- nrow(rows) > 0L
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
      .pub_pending_copy_cas(source, dest, label)
      if (recorded && !setequal(.hash_dir_files(dest), rows$fn)) {
        stop("The CAS source changed while freezing ", label, call. = FALSE)
      }
    } else {
      files <- if (recorded || !dir.exists(source)) {
        rows$fn
      } else {
        .hash_dir_files(source, .build_label_get_dir_exc(label, source))
      }
      if (length(files) && !.dir_copy_file(files, source, dest)) {
        stop("Could not freeze the files for ", label, call. = FALSE)
      }
    }
    .pub_verify_files(dest, label, rows)
  }
  manifests <- .manifest_project_dir()
  .hash_dir_files(manifests, allow_links = FALSE)
  # Keep checksum filenames relative when fs constructs the copy targets.
  with_dir(payload, fs::dir_copy(manifests, "manifests"))
  .build_publication_artifacts(payload, artifacts, target$commit)
  if (file.exists(.path_join_remote(.path_get(), "CHANGELOG.md"))) {
    .dir_copy_file("CHANGELOG.md", .path_get(), payload)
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
  if (!file.rename(stage, path)) {
    stop("Could not install pending publication receipt.", call. = FALSE)
  }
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
  for (i in state$indices) {
    state$receipt$destinations[[i]]$expected <- .pub_pending_token(prepared)
  }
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
      if (entry$type == "local") {
        final <- .prune_history(final, observed$retired)
      }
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
    .pub_retry_check_gert()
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

# The receipt and its cache live together. Check the original Git build and
# its immutable manifest snapshots independently before using them on retry.
# Describe the first line where the build's and the saved text differ.
.pub_lines_diff <- function(built, saved) {
  n <- max(length(built), length(saved))
  line <- which(vapply(
    seq_len(n),
    function(i) !identical(built[i], saved[i]),
    logical(1L)
  ))[1L]
  show <- function(x) {
    if (is.na(x)) "<missing>" else encodeString(substr(x, 1L, 80L), quote = '"')
  }
  paste0(
    " First difference at line ",
    line,
    ": build ",
    show(built[line]),
    ", saved ",
    show(saved[line]),
    "."
  )
}

.pub_pending_verify_build <- function(receipt, payload, plan) {
  commit <- receipt$target$commit
  version <- .version_v_add(receipt$version)
  store <- file.path(payload, "manifests")
  if (nzchar(Sys.which("git"))) {
    git <- function(...) processx::run("git", c(...))$stdout
    lines <- function(x) strsplit(x, "\n", fixed = TRUE)[[1L]]
    subject <- git("show", "-s", "--format=%s", commit)
    tracked <- lines(git(
      "ls-tree",
      "-r",
      "--name-only",
      commit,
      "--",
      ".projr/manifests",
      "CHANGELOG.md"
    ))
    # A blob committed without CRLF conversion keeps its carriage returns,
    # which readLines() drops from the saved copy (#1199).
    read_build <- function(path) {
      sub("\r$", "", lines(git("show", paste0(commit, ":./", path))))
    }
  } else {
    .pub_retry_check_gert()
    # gert has no blob reader. Clone locally without a checkout, load the
    # build's index, and restore only the requested metadata in private.
    repo <- gert::git_info()$path
    base <- as.character(fs::path_rel(.path_get(), repo))
    tmp <- .dir_create_tmp_random()
    on.exit(unlink(tmp, recursive = TRUE, expand = FALSE))
    gitdir <- file.path(tmp, ".git")
    gert::git_clone(repo, path = gitdir, bare = TRUE, verbose = FALSE)
    gert::git_config_set("core.bare", "false", repo = gitdir)
    has_restore <- exists(
      "git_restore",
      envir = asNamespace("gert"),
      inherits = FALSE
    )
    if (has_restore) {
      gert::git_reset_mixed(commit, repo = tmp)
    } else {
      gert::git_reset_hard(commit, repo = tmp)
    }
    subject <- gert::git_commit_info(commit, repo = tmp)$message
    tracked <- gert::git_ls(repo = tmp)$path
    if (base != ".") {
      tracked <- substring(
        tracked[startsWith(tracked, paste0(base, "/"))],
        nchar(base) + 2L
      )
    }
    read_build <- function(path) {
      rel <- if (base == ".") path else file.path(base, path)
      if (has_restore) {
        getExportedValue("gert", "git_restore")(rel, ref = commit, repo = tmp)
      }
      readLines(.path_join_remote(tmp, rel), warn = FALSE)
    }
  }
  if (!startsWith(subject, paste0("Build ", version, ":"))) {
    stop(
      "The saved version differs from the original Git build.",
      call. = FALSE
    )
  }
  changelog <- file.path(payload, "CHANGELOG.md")
  if (!("CHANGELOG.md" %in% tracked) || !file.exists(changelog)) {
    stop("The saved changelog differs from the Git build.", call. = FALSE)
  }
  built <- read_build("CHANGELOG.md")
  saved <- readLines(changelog, warn = FALSE)
  if (!identical(built, saved)) {
    stop(
      "The saved changelog differs from the Git build.",
      .pub_lines_diff(built, saved),
      call. = FALSE
    )
  }
  labels <- unique(unlist(lapply(plan, `[[`, "labels"), use.names = FALSE))
  artifacts <- .dest_generated_items(plan)
  for (label in labels) {
    if (label %in% artifacts) {
      # These files were generated after the Git build commit and were frozen
      # with the rest of the receipt. Verify their staged file lists and hashes.
      expected <- .restore_build_files(.manifest_store_read(
        store,
        label,
        version
      ))
      if (
        !length(expected) ||
          !identical(
            .restore_build_hashes(
              file.path(payload, label),
              expected = expected
            ),
            expected
          )
      ) {
        stop(
          "The saved ",
          label,
          " archive differs from its manifest.",
          call. = FALSE
        )
      }
      next
    }
    dir <- .path_encode_component(label)
    index <- file.path(".projr/manifests", dir, "versions.csv")
    path <- file.path(store, dir, "versions.csv")
    if (!(index %in% tracked) && !file.exists(path)) {
      next
    }
    if (
      !(index %in% tracked) ||
        !file.exists(path) ||
        !identical(read_build(index), readLines(path, warn = FALSE))
    ) {
      stop(
        "The saved manifest index differs from the Git build.",
        call. = FALSE
      )
    }
    rows <- .manifest_store_read_index(path)
    snapshot <- rows$snapshot[rows$version == version]
    if (!length(snapshot)) {
      next
    }
    list_file <- file.path(dirname(index), paste0("files-", snapshot, ".csv"))
    expected <- .restore_build_files(.manifest_store_read(
      store,
      label,
      version
    ))
    if (
      !(list_file %in% tracked) ||
        !identical(
          .restore_build_hashes(
            file.path(payload, .stage_digest(label)),
            expected = expected
          ),
          expected
        )
    ) {
      stop(
        "Saved publication files differ from the original Git build.",
        call. = FALSE
      )
    }
  }
}

.pub_retry_check_gert <- function() {
  if (
    !requireNamespace("gert", quietly = TRUE) ||
      as.package_version(getNamespaceVersion("gert")) < "2.4.0"
  ) {
    stop(
      "Publication retry requires the Git CLI or gert 2.4.0 or later.",
      call. = FALSE
    )
  }
}

# Report the last durable acknowledgment even if Git, configuration resolution
# or verification itself failed before entering the provider's send routine.
.pub_pending_send <- function(path, retry = FALSE) {
  tryCatch(.pub_pending_transfer(path, retry), error = function(e) {
    saved <- tryCatch(.pub_pending_read(path), error = function(err) NULL)
    if (is.null(saved)) {
      stop(e)
    }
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
  receipt <- .pub_pending_read(path)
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
      )
  ) {
    stop(
      "The original upstream branch must contain build commit ",
      target$commit,
      " before publication.",
      call. = FALSE
    )
  }
  if (retry) {
    previous <- .set_envvar(c(
      PROJR_RUN_CONFIG = "",
      PROJR_PROFILE = receipt$profile,
      PROJR_BUILD_HEAD = receipt$head,
      PROJR_BUILD_UUID = receipt$id,
      PROJR_BUILD_VERSION = .version_v_add(receipt$version),
      PROJR_BUILD_GIT_TAG = target$version_tag %||% "",
      PROJR_BUILD_STARTED = receipt$started,
      PROJR_BUILD_FINISHED = receipt$finished
    ))
    on.exit(.set_envvar(previous), add = TRUE)
    restore_environment <- .build_env_start()
    on.exit(restore_environment(), add = TRUE, after = FALSE)
  }
  .version_check(receipt$version)
  args <- lapply(receipt$args, unlist, use.names = FALSE)
  plan <- do.call(.dest_send_plan, args)
  keys <- vapply(receipt$destinations, `[[`, "", "key")
  if (
    !identical(keys, names(plan)) ||
      !identical(.stage_digest(plan), receipt$plan)
  ) {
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
  if (retry) {
    .pub_pending_verify_build(receipt, payload, plan)
  }
  if (retry && !.git_publication_accepted(target, tag = target$version_tag)) {
    stop(
      "The original upstream branch must contain build commit ",
      target$commit,
      " before publication.",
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
  pending <- !vapply(
    state$receipt$destinations,
    function(dest) {
      isTRUE(dest$done)
    },
    TRUE
  )
  for (group in .dest_send_groups(plan[pending])) {
    group_keys <- names(group)
    state$indices <- match(group_keys, keys)
    if (retry) {
      for (alias in group) {
        .pub_prepare_target(
          alias$type,
          alias$title,
          alias$target,
          c(alias$labels, alias$release_items),
          receipt$version
        )
      }
    }
    entry <- group[[1L]]
    if (entry$type == "github") {
      do.call(
        .dest_prepare_github_releases,
        c(args, list(strict = FALSE, only = entry$title))
      )
    }
    results <- lapply(state$indices, function(i) {
      dest <- state$receipt$destinations[[i]]
      key <- dest$key
      .pub_pending_check_destination(plan[[key]], dest, state$receipt, retry)
    })
    cas <- identical(entry$target$structure, "cas")
    if (cas) {
      tip <- .git_publication_target()$commit
      if (!identical(tip, .pub_pending_locator(target, tip, receipt$version))) {
        stop(
          "Complete this CAS publication on the original build commit or its locator successor.",
          call. = FALSE
        )
      }
    }
    # Repeat an unacknowledged CAS close to install its verified locator.
    if (cas || !all(vapply(results, identical, TRUE, "completed"))) {
      .dest_send_group(group, args$bump_component)
    }
    if (cas) {
      state$receipt$locator <- .git_publication_target()$commit
    }
    for (i in state$indices) {
      state$receipt$destinations[[i]]$done <- TRUE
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

.pub_pending_check_destination <- function(entry, dest, receipt, retry) {
  key <- dest$key
  observed <- .pub_state$prepared[[key]]
  if (!identical(.stage_digest(observed$place), dest$place)) {
    stop("The physical destination changed.", call. = FALSE)
  }
  if (entry$type == "local") {
    .prune_assert_active(receipt$version, observed$retired, observed$remote_pre)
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
  own
}

#' @title Retry publication of a pushed build
#' @description Send the remaining archives for a build accepted by Git.
#' Uses the original build version, run ID and verified local copies of its
#' files. Keep the original checkout and its `.projr/pending-publications/`
#' directory. Retry on the publishing branch with its original upstream and
#' destination settings. projr checks the cached files against the accepted
#' Git build and skips destinations already marked complete. If a local,
#' GitHub or S3 publisher was killed on this machine, leave the archive claim and
#' recovery files in place so the retry can restore the previous publication
#' before sending the saved build.
#' A retry runs no scripts or hooks and preserves the checkout version.
#' @param project Character. Root of the original publishing checkout. Pass
#' the root explicitly in an unattended session.
#' @param version Character. Build version, with or without a leading v.
#' Supply it when this branch has multiple pending publications.
#' @return Invisibly returns TRUE after all destinations have been published.
#' @export
#' @examples
#' \dontrun{
#' # Needs a production build whose publication was interrupted
#' projr_publish_retry(project = ".", version = "1.2.3")
#' }
projr_publish_retry <- function(project = NULL, version = NULL) {
  restore_clients <- .s3_client_scope()
  on.exit(restore_clients(), add = TRUE)
  .assert_string(version)
  old <- setwd(.build_prepare_project(project, initialize = FALSE))
  on.exit(setwd(old), add = TRUE)
  release <- .build_lock_acquire()
  on.exit(release(), add = TRUE)
  restore_prepared <- .pub_prepared_scope()
  on.exit(restore_prepared(), add = TRUE)
  root <- .pub_pending_root()
  dirs <- list.files(root, pattern = "^[0-9a-fA-F-]{36}$", full.names = TRUE)
  if (length(dirs)) {
    # Receipts belong to the checkout that built them. A clone must never
    # accept state that arrived with tracked project files.
    prefix <- as.character(fs::path_rel(root, .path_get()))
    tracked <- if (.git_system_get() == "git") {
      nzchar(processx::run("git", c("ls-files", "--", prefix))$stdout)
    } else {
      index <- gert::git_ls()$path
      prefix <- as.character(fs::path_rel(root, gert::git_info()$path))
      any(startsWith(index, paste0(prefix, "/")) | index == prefix)
    }
    if (tracked) {
      stop("Pending publication state must be untracked.", call. = FALSE)
    }
  }
  dirs <- Filter(
    function(dir) {
      if (!fs::is_dir(dir, follow = FALSE)) {
        return(FALSE)
      }
      record <- .pub_pending_read(dir)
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
