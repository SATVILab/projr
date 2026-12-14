#' @title Preview or apply retention for a local archive
#' @description Plan which completed publications to retain and which
#'   manifest-owned payloads could be removed from a registered local archive.
#'   The preview verifies files and leaves the archive and checkout unchanged.
#' @param remote character. Registered archive title, optionally prefixed with
#'   `local:`.
#' @param keep_last integer. Number of newest completed builds to keep.
#' @param keep character. Exact versions to keep, with an optional `v` prefix.
#' @param profile character. projr profile(s) used to resolve the archive.
#' @param confirm character. Token from a preview for the same archive and
#'   selection. A matching token authorizes retiring the builds and deleting
#'   the listed payloads.
#' @param resume logical. Finish an interrupted, previously confirmed operation
#'   on this archive. Omit `keep_last`, `keep` and `confirm` when resuming.
#' @details Supply exactly one of `keep_last` and `keep`. Always keep the
#'   archive's current build. This preview requires an ordinary, label-prefixed
#'   local archive with modern publication history and a fixed path. It
#'   conservatively protects all recorded payloads matching retained snapshots,
#'   including inherited labels, and reports unowned or unverified paths.
#'   Versions must have exactly three numeric components.
#'   Keep the preview token and pass it back with the same selection to apply.
#'   An interrupted prune keeps its archive claim. Resume from the same host
#'   after the original process exits, or after a reported error. A process
#'   killed before it creates the journal may leave a claim for manual recovery.
#'   Keep the archive claim and journal together during recovery.
#'
#'   Use a projr version supporting retirement for online reads and all writes
#'   to a pruned archive. Older clients can see historical entries and may fail
#'   to retrieve files, or read shared bytes for a retired build. Verified
#'   offline files and independent archives retain their own availability.
#'   Each preview can reclaim a previously protected payload once no retained
#'   build needs it. Any unverified path stays in place until a later preview
#'   can verify it. Coordinate any external changes when no projr writer is
#'   active. Logical bytes are the size of the listed files before deletion.
#' @return A list with the archive path, retained and retiring publication rows,
#'   protected payloads and reasons, relative removal paths and logical bytes,
#'   skipped paths and reasons, and the preview token.
#' @export
#' @examples
#' \dontrun{
#' # Needs a registered archive and deletes files after confirmation
#' plan <- projr_remote_prune("local:archive", keep_last = 3L)
#' projr_remote_prune("local:archive", keep_last = 3L, confirm = plan$token)
#' # If the confirmed operation was interrupted
#' projr_remote_prune("local:archive", resume = TRUE)
#' }
projr_remote_prune <- function(
  remote,
  keep_last = NULL,
  keep = NULL,
  profile = NULL,
  confirm = NULL,
  resume = FALSE
) {
  .assert_string(remote, TRUE)
  .assert_flag(resume, TRUE)
  .assert_string(confirm)
  if (resume) {
    if (!is.null(keep_last) || !is.null(keep) || !is.null(confirm)) {
      stop(
        "Resume uses the saved plan. Omit keep_last, keep and confirm.",
        call. = FALSE
      )
    }
  } else {
    .assert_count(keep_last, minimum = 1L)
    if (is.null(keep_last) == is.null(keep)) {
      stop("Supply exactly one of keep_last and keep.", call. = FALSE)
    }
    if (!is.null(keep)) {
      keep <- .prune_versions(keep)
      if (!length(keep) || anyDuplicated(keep)) {
        stop("keep must name distinct completed versions.", call. = FALSE)
      }
    }
    .assert_detect_single(confirm, "^[a-f0-9]{64}$")
  }

  yml <- .yml_get(profile)
  ref <- .yml_remote_ref_resolve(remote, yml$remotes, "remote")
  def <- .yml_remote_definition(ref$type, ref$title, yml)
  backend <- paste(ref$type, def$structure %||% "archive", sep = ":")
  switch(
    backend,
    "local:archive" = .prune_local(
      def,
      yml,
      keep_last,
      keep,
      profile,
      confirm,
      resume
    ),
    stop(
      "Retention supports ordinary label-prefixed local archives. Unsupported remote type and structure: ",
      backend,
      ".",
      call. = FALSE
    )
  )
}

.prune_local <- function(def, yml, keep_last, keep, profile, confirm, resume) {
  root <- .prune_root(def, yml, profile)
  if (resume) {
    return(.prune_resume(root, profile))
  }
  if (is.null(confirm)) {
    return(.prune_plan(root, keep_last, keep, profile)$plan)
  }
  .prune_apply(root, keep_last, keep, profile, confirm)
}

.prune_plan <- function(root, keep_last, keep, profile, claim = NULL) {
  store <- file.path(root, "manifests")
  metadata <- c(
    "VERSION",
    .pub_files(),
    "manifests/FORMAT",
    ".projr",
    ".projr/build.lock",
    .pub_generation_key,
    .prune_ledger_key,
    .prune_journal_key
  )
  .path_check_no_links(root, metadata)
  generation <- .prune_observe(root, claim)
  .prune_check_pending(root)

  workspace <- tempfile("projr-prune-")
  dir.create(workspace)
  on.exit(unlink(workspace, recursive = TRUE, expand = FALSE))
  history <- .pub_read("local", root, workspace)
  builds <- history$builds
  dirs <- history$dirs
  if (!nrow(builds) || !.manifest_store_ready(store)) {
    stop(
      "Retention preview requires modern publication history and manifests.",
      call. = FALSE
    )
  }
  builds$build_version <- .prune_versions(builds$build_version)
  dirs$build_version <- .prune_versions(dirs$build_version)
  current <- grep("^Project: ", generation$version, value = TRUE)
  current <- .prune_versions(sub("^Project: ", "", current))
  if (
    any(!nzchar(builds$run_id)) ||
      anyDuplicated(builds$run_id) ||
      anyDuplicated(builds$build_version) ||
      length(current) != 1L ||
      anyNA(match(dirs$run_id, builds$run_id)) ||
      any(
        dirs$build_version !=
          builds$build_version[match(
            dirs$run_id,
            builds$run_id
          )]
      ) ||
      anyDuplicated(dirs[c("run_id", "directory")])
  ) {
    stop("Incomplete or ambiguous archive publication history.", call. = FALSE)
  }

  retired <- .prune_retired(root, builds)
  active <- builds[!builds$run_id %in% retired$run_id, , drop = FALSE]
  versions <- numeric_version(active$build_version)
  active <- active[order(versions, decreasing = TRUE), , drop = FALSE]
  if (
    !current %in% active$build_version ||
      current != active$build_version[[1L]]
  ) {
    stop(
      "Archive VERSION does not name its latest completed build.",
      call. = FALSE
    )
  }
  keep <- keep %||% utils::head(active$build_version, keep_last)
  if (any(!keep %in% active$build_version)) {
    stop("keep names unknown or already retired builds.", call. = FALSE)
  }
  if (!current %in% keep) {
    stop(
      "keep must include the archive's current build ",
      current,
      ".",
      call. = FALSE
    )
  }
  retained <- active[active$build_version %in% keep, , drop = FALSE]
  retiring <- active[!active$build_version %in% keep, , drop = FALSE]

  dirs <- .prune_inventory(root, store, dirs)
  protection <- .prune_protected(
    dirs,
    retained,
    retired,
    generation$version,
    root
  )
  protected <- protection$paths
  old_assets <- unique(dirs$asset[
    dirs$run_id %in% retired$run_id & nzchar(dirs$asset)
  ])
  old_assets <- old_assets[.prune_exists(file.path(root, old_assets))]
  candidates <- setdiff(
    union(dirs$asset[dirs$run_id %in% retiring$run_id], old_assets),
    c("", protected$path)
  )
  paths <- union(protected$path, candidates)
  units <- dirs[match(paths, dirs$asset), , drop = FALSE]
  hashing <- .yml_settings_hashing(profile)
  files <- stats::setNames(
    lapply(seq_len(nrow(units)), function(i) {
      .prune_manifest(store, units[i, ])
    }),
    paths
  )
  bytes <- stats::setNames(
    vapply(
      paths,
      function(path) {
        .prune_verify(root, path, files[[path]], hashing)
      },
      numeric(1L)
    ),
    paths
  )
  if (anyNA(bytes[protected$path])) {
    stop(
      "A retained snapshot has missing or unverified payloads.",
      call. = FALSE
    )
  }
  .prune_check_empty(root, protection$empty, protected$path, hashing)
  manifest <- .prune_manifest_observation(store, dirs)
  known <- unique(dirs$asset[nzchar(dirs$asset)])
  labels <- unique(dirs$directory)
  unknown <- setdiff(
    c(
      list.files(root, all.files = TRUE, no.. = TRUE),
      unlist(
        lapply(labels, function(label) {
          entries <- list.files(
            file.path(root, label),
            all.files = TRUE,
            no.. = TRUE
          )
          if (length(entries)) file.path(label, entries)
        }),
        use.names = FALSE
      )
    ),
    c(
      labels,
      known,
      ".projr",
      "manifests",
      "manifest.csv",
      "CHANGELOG.md",
      "VERSION",
      .pub_files()
    )
  )
  unverified <- candidates[is.na(bytes[candidates])]
  removals <- sort(setdiff(candidates, unverified), method = "radix")
  identities <- lapply(file.path(root, removals), .prune_identity)
  names(identities) <- removals
  root_identity <- .prune_identity(root)
  plan <- list(
    archive = root,
    retained = retained[c("build_version", "run_id")],
    retiring = retiring[c("build_version", "run_id")],
    protected = protected,
    removals = data.frame(path = removals, bytes = unname(bytes[removals])),
    skipped = data.frame(
      path = c(unknown, unverified),
      reason = rep(
        c("Unowned entry", "Missing or unverified payload"),
        c(length(unknown), length(unverified))
      )
    ),
    bytes = sum(bytes[removals])
  )
  if (
    !identical(generation, .prune_observe(root, claim)) ||
      !identical(history$seen, .pub_seen("local", root)) ||
      !identical(retired, .prune_retired(root, builds))
  ) {
    stop("The archive changed during preview. Preview it again.", call. = FALSE)
  }
  plan$token <- digest::digest(
    list(
      schema = 1L,
      plan,
      generation,
      history$seen,
      retired,
      dirs,
      manifest,
      root_identity,
      identities
    ),
    algo = "sha256"
  )
  list(
    plan = plan,
    baseline = history$seen,
    manifest = manifest,
    observation = generation,
    retired = retired,
    remove = files[removals],
    protect = files[protected$path],
    empty = protection$empty,
    root_identity = root_identity,
    identities = identities
  )
}

.prune_observe <- function(root, claim) {
  if (is.null(claim)) {
    return(.pub_read_generation("local", root))
  }
  .prune_check_claim(root, claim)
  state <- .pub_local_generation(root)
  .prune_check_claim(root, claim)
  state
}

.prune_check_claim <- function(root, claim) {
  if (
    is.null(claim) ||
      !identical(.build_lock_read(.build_lock_path(root)), claim)
  ) {
    stop("Archive claim changed during retention.", call. = FALSE)
  }
}

.prune_exists <- function(paths) file.exists(paths) | fs::link_exists(paths)

.prune_versions <- function(versions) {
  if (
    !is.character(versions) ||
      anyNA(versions) ||
      any(
        !grepl(
          "^v?(0|[1-9][0-9]*)[.](0|[1-9][0-9]*)[.](0|[1-9][0-9]*)$",
          versions
        )
      )
  ) {
    stop("Retention requires exact three-part build versions.", call. = FALSE)
  }
  sub("^v", "", versions)
}

.prune_root <- function(def, yml, profile) {
  if (!isTRUE(def[["path-append-label"]] %||% TRUE)) {
    stop(
      "Retention supports ordinary label-prefixed local archives.",
      call. = FALSE
    )
  }
  path <- def$path %||% "_archive"
  if (grepl(.template_token_pattern, path, perl = TRUE)) {
    stop("Retention preview requires a fixed archive path.", call. = FALSE)
  }
  project <- as.character(fs::path_real(.path_get()))
  root <- as.character(fs::path_abs(path.expand(path), start = project))
  .assert_dir_exists_single(root, TRUE)
  if (
    .path_within(project, root) ||
      any(.path_within(
        root,
        file.path(project, c(".git", ".projr", "_projr"))
      ))
  ) {
    stop("Archive overlaps the checkout or its protected state.", call. = FALSE)
  }
  # Check every ancestor before reading archive files.
  if (!identical(root, as.character(fs::path_real(root)))) {
    stop(
      "Archive path must resolve directly without symbolic links.",
      call. = FALSE
    )
  }
  # For a template, its fixed ancestor bounds every possible expansion.
  resolve <- function(path) {
    resolved <- .path_resolve_links(path, allow_broken = TRUE)
    if (.Platform$OS.type == "windows") resolved else sub("^/+", "/", resolved)
  }
  targets <- function(path) {
    path <- as.character(fs::path_abs(path.expand(path), start = project))
    token <- regexpr(.template_token_pattern, path, perl = TRUE)[[1L]]
    if (token < 0L) {
      return(resolve(path))
    }
    fixed <- sub("[^/]*$", "", substr(path, 1L, token - 1L))
    expanded <- tryCatch(.template_expand(path), error = function(e) {
      stop(
        "Cannot establish archive overlap for templated path ",
        path,
        ". ",
        conditionMessage(e),
        call. = FALSE
      )
    })
    c(resolve(fixed), resolve(as.character(fs::path_abs(expanded))))
  }
  configured <- lapply(yml$directories, function(directory) directory[["path"]])
  other <- unlist(
    lapply(c(unlist(configured, use.names = FALSE), "data"), targets),
    use.names = FALSE
  )
  for (archive in yml$remotes$local) {
    path <- archive$path %||% "_archive"
    exact <- as.character(fs::path_abs(path.expand(path), start = project))
    same_layout <- identical(archive$structure %||% "archive", "archive") &&
      isTRUE(archive[["path-append-label"]] %||% TRUE)
    if (!identical(exact, root) || !same_layout) {
      other <- c(other, targets(path))
    }
  }
  if (
    any(
      .path_within(tolower(root), tolower(other)) |
        .path_within(tolower(other), tolower(root))
    )
  ) {
    stop(
      "Archive overlaps a project directory or another archive.",
      call. = FALSE
    )
  }
  if (
    !.path_write_default(root, project) &&
      !.path_write_approved(root, project)
  ) {
    stop(
      "Approve this archive path with projr_path_allow() before previewing retention.",
      call. = FALSE
    )
  }
  .content_cache_protect(root, stores = .content_cache_roots(profile))
  root
}

# Ledger v1 stores only committed retirements. An operation's progress belongs
# in its separate journal, so a ledger entry can never mean "pending".
.prune_retired <- function(root, builds = NULL) {
  path <- file.path(root, .prune_ledger_key)
  .path_check_no_links(root, .prune_ledger_key)
  if (!file.exists(path)) {
    return(.pub_empty_df(c(
      "run_id",
      "build_version",
      "retired_at",
      "operation_id"
    )))
  }
  ledger <- jsonlite::fromJSON(path)
  cols <- c("run_id", "build_version", "retired_at", "operation_id")
  rows <- ledger$retired
  if (
    !identical(ledger$format, 1L) ||
      !is.data.frame(rows) ||
      !all(cols %in% names(rows)) ||
      !all(vapply(rows[cols], is.character, logical(1L))) ||
      anyNA(rows[cols]) ||
      any(!nzchar(unlist(rows[cols]))) ||
      anyDuplicated(rows$run_id) ||
      anyDuplicated(rows$build_version)
  ) {
    stop("Invalid archive retirement ledger.", call. = FALSE)
  }
  version <- .prune_versions(rows$build_version)
  if (
    !identical(version, rows$build_version) ||
      (!is.null(builds) &&
        !identical(
          version,
          sub("^v", "", builds$build_version[match(rows$run_id, builds$run_id)])
        ))
  ) {
    stop("Invalid archive retirement ledger.", call. = FALSE)
  }
  rows[cols]
}

.prune_inventory <- function(root, store, dirs) {
  if (any(!dirs$availability %in% c("available", "empty", "not_published"))) {
    stop("Unsupported archive payload history.", call. = FALSE)
  }
  dirs <- dirs[dirs$availability != "not_published", , drop = FALSE]
  .assert_directory_labels(dirs$directory)
  reserved <- c(
    "version",
    "version-history.csv",
    "build-history.csv",
    "manifest.csv",
    "manifests",
    "changelog.md",
    "projr"
  )
  if (any(tolower(dirs$directory) %in% reserved)) {
    stop(
      "A publication label overlaps reserved archive metadata.",
      call. = FALSE
    )
  }
  dirs$directory_version <- .prune_versions(dirs$directory_version)
  labels <- unique(dirs$directory)
  encoded <- vapply(labels, .path_encode_component, character(1L))
  .path_check_no_links(
    root,
    c(
      labels,
      "manifests/FORMAT",
      "manifests/.versions.lock",
      file.path("manifests", encoded, "versions.csv")
    )
  )
  index <- .manifest_store_index(store, labels)
  key <- paste(index$label, index$version, sep = "/")
  snapshot <- function(version) {
    index$snapshot[match(
      paste(dirs$directory, paste0("v", version), sep = "/"),
      key
    )]
  }
  dirs$snapshot <- snapshot(dirs$build_version)
  donor <- snapshot(dirs$directory_version)
  expected <- file.path(
    dirs$directory,
    paste0(
      "v",
      dirs$directory_version,
      ifelse(dirs$availability == "empty", "-empty", "")
    )
  )
  # Empty publications can record the earlier empty snapshot while also
  # naming a marker created for this build.
  empty_current <- file.path(
    dirs$directory,
    paste0("v", dirs$build_version, "-empty")
  )
  if (
    !nrow(dirs) ||
      anyNA(dirs$snapshot) ||
      anyNA(donor) ||
      any(dirs$snapshot != donor) ||
      any(dirs$availability == "available" & !nzchar(dirs$asset)) ||
      any(
        nzchar(dirs$asset) &
          dirs$asset != expected &
          !(dirs$availability == "empty" & dirs$asset == empty_current)
      ) ||
      any(
        !key %in%
          paste(dirs$directory, paste0("v", dirs$build_version), sep = "/")
      ) ||
      anyDuplicated(
        unique(dirs[nzchar(dirs$asset), c("asset", "availability")])$asset
      ) ||
      anyDuplicated(
        unique(dirs[nzchar(dirs$asset), c("asset", "snapshot")])$asset
      )
  ) {
    stop(
      "Cannot establish archive payload ownership from its history and manifests.",
      call. = FALSE
    )
  }
  # A local archive may represent an empty snapshot by its manifest alone.
  empty_only <- dirs[dirs$availability == "empty" & !nzchar(dirs$asset), ]
  for (i in which(!duplicated(empty_only[c("directory", "snapshot")]))) {
    .prune_manifest(store, empty_only[i, ])
  }
  dirs
}

.prune_protected <- function(dirs, retained, retired, summary, root) {
  # At each retained build, a label may still come from its latest earlier
  # publication. Include all recorded donors with the same snapshot.
  numbers <- numeric_version(dirs$build_version)
  ordered <- order(numbers, decreasing = TRUE)
  required <- unique(unlist(lapply(retained$build_version, function(version) {
    earlier <- ordered[numbers[ordered] <= numeric_version(version)]
    earlier[!duplicated(dirs$directory[earlier])]
  })))
  key <- paste(dirs$directory, dirs$snapshot, sep = "/")
  payload <- nzchar(dirs$asset)
  retired_only <- setdiff(
    dirs$asset[payload & dirs$run_id %in% retired$run_id],
    dirs$asset[payload & !dirs$run_id %in% retired$run_id]
  )
  paths <- file.path(root, retired_only)
  removed <- retired_only[!file.exists(paths) & !fs::link_exists(paths)]
  payload <- payload & !dirs$asset %in% removed
  if (any(!key[required] %in% key[payload | dirs$availability == "empty"])) {
    stop("A retained snapshot has no recorded archive payload.", call. = FALSE)
  }
  lines <- .pub_legacy_lines(summary)
  labels <- sub(": .*", "", lines[-1L])
  if (anyDuplicated(labels) || any(!labels %in% dirs$directory)) {
    stop(
      "Archive VERSION names an unrecorded or ambiguous label.",
      call. = FALSE
    )
  }
  legacy <- vapply(
    unique(dirs$directory),
    function(label) {
      .pub_version_line(summary, label)$version %||% ""
    },
    character(1L)
  )
  current <- dirs$directory_version == legacy[dirs$directory]
  if (
    any(!names(legacy)[nzchar(legacy)] %in% dirs$directory[current & payload])
  ) {
    stop(
      "Archive VERSION names a payload missing from publication history.",
      call. = FALSE
    )
  }
  protected <- payload & (key %in% key[required] | current)
  empty <- unique(key[required[dirs$availability[required] == "empty"]])
  witnesses <- lapply(empty, function(id) {
    rows <- dirs[key == id, ]
    unique(file.path(rows$directory, paste0("v", rows$build_version, "-empty")))
  })
  list(
    paths = unique(data.frame(
      path = dirs$asset[protected],
      reason = ifelse(
        dirs$asset[protected] %in% dirs$asset[current & payload],
        "Current VERSION",
        "Snapshot needed by a retained build"
      )
    )),
    empty = witnesses
  )
}

.prune_check_empty <- function(root, witnesses, verified, hashing) {
  for (markers in witnesses) {
    if (
      any(markers %in% verified) ||
        .get_local_empty_absent(file.path(root, markers))
    ) {
      next
    }
    # An unrecorded marker can witness emptiness, but never becomes a removal.
    existing <- markers[dir.exists(file.path(root, markers))]
    intact <- vapply(
      existing,
      function(marker) {
        !is.na(.prune_verify(root, marker, character(), hashing))
      },
      logical(1L)
    )
    if (!any(intact)) {
      stop(
        "A retained empty snapshot has an obstructed payload path.",
        call. = FALSE
      )
    }
  }
}

# Keep a stable observation of the metadata as well as the verified bytes.
.prune_manifest_observation <- function(store, dirs) {
  rows <- unique(data.frame(label = dirs$directory, snapshot = dirs$snapshot))
  labels <- vapply(unique(rows$label), .path_encode_component, "")
  files <- sort(
    c(
      "FORMAT",
      file.path(labels, "versions.csv"),
      .remote_manifest_snapshots(rows)
    ),
    method = "radix"
  )
  .prune_manifest_digests(store, files)
}

.prune_manifest_digests <- function(store, files) {
  paths <- .path_join_remote(store, files)
  stats::setNames(
    vapply(
      paths,
      function(path) digest::digest(file = path, algo = "sha256"),
      ""
    ),
    files
  )
}

.prune_manifest <- function(store, row) {
  index <- data.frame(
    label = row$directory,
    version = paste0("v", row$build_version),
    snapshot = row$snapshot
  )
  .path_check_no_links(store, .remote_manifest_snapshots(index))
  expected <- .restore_build_files(.manifest_store_expand(index, store))
  if ((row$availability == "empty") != !length(expected)) {
    stop("Payload availability disagrees with its manifest.", call. = FALSE)
  }
  expected
}

.prune_verify <- function(root, asset, expected, hashing, partial = FALSE) {
  path <- file.path(root, asset)
  tryCatch(
    {
      .path_check_no_links(root, asset)
      if (!dir.exists(path)) {
        return(NA_real_)
      }
      actual <- .restore_build_hashes(
        path,
        hashing = hashing,
        expected = expected
      )
      verified <- if (partial) {
        !length(actual) ||
          (all(names(actual) %in% names(expected)) &&
            identical(actual, expected[names(actual)]))
      } else {
        identical(actual, expected)
      }
      if (!verified) {
        return(NA_real_)
      }
      formats <- names(expected) %||% character()
      formats <- formats[basename(formats) == "FORMAT"]
      caches <- dirname(formats)
      caches <- caches[vapply(
        caches,
        function(path) {
          any(
            paste0("/", path) == paste0("/", .content_cache_subtrees) |
              endsWith(path, paste0("/", .content_cache_subtrees))
          )
        },
        logical(1L)
      )]
      if (
        any(vapply(
          file.path(path, caches),
          .content_cache_has_format,
          logical(1L)
        ))
      ) {
        return(NA_real_)
      }
      parents <- unique(dirname(names(expected) %||% character()))
      ancestors <- character()
      while (length(parents <- setdiff(parents, "."))) {
        ancestors <- union(ancestors, parents)
        parents <- unique(dirname(parents))
      }
      subdirs <- fs::dir_ls(
        path,
        all = TRUE,
        recurse = TRUE,
        type = "directory"
      )
      subdirs <- as.character(fs::path_rel(subdirs, path))
      if (
        !all(subdirs %in% ancestors) ||
          (!partial && !setequal(subdirs, ancestors))
      ) {
        return(NA_real_)
      }
      sum(
        file.size(file.path(path, names(actual))),
        na.rm = !length(actual)
      )
    },
    error = function(e) NA_real_
  )
}

.prune_ledger_key <- ".projr/retention.json"
.prune_journal_key <- ".projr/prune.rds"

.prune_is_retired <- function(versions, retired) {
  sub("^v", "", versions) %in% retired$build_version
}

.prune_assert_active <- function(version, retired, archive) {
  if (any(.prune_is_retired(version, retired))) {
    stop(errorCondition(
      paste0(
        "Build ",
        .version_v_add(sub("^v", "", version)),
        " was pruned from ",
        archive,
        "."
      ),
      class = c("projr_remote_pruned", "projr_error"),
      call = NULL
    ))
  }
  invisible(NULL)
}

.prune_check_pending <- function(root) {
  if (.prune_exists(file.path(root, .prune_journal_key))) {
    stop(
      "Archive retention is pending at ",
      root,
      ". Finish it with projr_remote_prune(remote, resume = TRUE).",
      class = "projr_build_locked",
      call. = FALSE
    )
  }
}

.prune_history <- function(lines, retired) {
  if (is.null(retired) || !nrow(retired)) {
    return(lines)
  }
  header <- match("## Retired publications", lines)
  if (!is.na(header)) {
    lines <- lines[seq_len(header - 2L)]
  }
  c(
    lines,
    "",
    "## Retired publications",
    "",
    paste0("- v", retired$build_version, " (", retired$retired_at, ").")
  )
}
