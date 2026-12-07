#' @title Preview retention for a local archive
#' @description Plan which completed publications to retain and which
#'   manifest-owned payloads could be removed from a registered local archive.
#'   The preview verifies files and leaves the archive and checkout unchanged.
#' @param remote character. Registered archive title, optionally prefixed with
#'   `local:`.
#' @param keep_last integer. Number of newest completed builds to keep.
#' @param keep character. Exact versions to keep, with an optional `v` prefix.
#' @param profile character. projr profile(s) used to resolve the archive.
#' @details Supply exactly one of `keep_last` and `keep`. Always keep the
#'   archive's current build. This preview requires an ordinary, label-prefixed
#'   local archive with modern publication history and a fixed path. It
#'   conservatively protects all recorded payloads matching retained snapshots,
#'   including inherited labels, and reports unowned or unverified paths.
#'   Retirement and deletion are future operations. The token identifies the
#'   observed preview and does not grant permission to delete files.
#' @return A list with the archive path, retained and retiring publication rows,
#'   protected payloads and reasons, relative removal paths and logical bytes,
#'   skipped paths and reasons, and the preview token.
#' @export
#' @examples
#' \dontrun{
#' projr_archive_prune("local:archive", keep_last = 3L)
#' }
projr_archive_prune <- function(
  remote,
  keep_last = NULL,
  keep = NULL,
  profile = NULL
) {
  .assert_string(remote, TRUE)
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

  root <- .prune_root(remote, profile)
  store <- file.path(root, "manifests")
  metadata <- c(
    "VERSION",
    .pub_files(),
    "manifests/FORMAT",
    ".projr",
    ".projr/build.lock",
    .pub_generation_key,
    ".projr/retention.json",
    ".projr/prune.json"
  )
  .path_check_no_links(root, metadata)
  generation <- .pub_read_generation("local", root)
  if (file.exists(file.path(root, ".projr/prune.json"))) {
    stop("This archive has an unfinished retention operation.", call. = FALSE)
  }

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
  protected <- .prune_protected(
    dirs,
    retained,
    retired,
    generation$version,
    root
  )
  candidates <- setdiff(
    unique(dirs$asset[dirs$run_id %in% retiring$run_id]),
    c("", protected$path)
  )
  paths <- union(protected$path, candidates)
  units <- dirs[match(paths, dirs$asset), , drop = FALSE]
  hashing <- .yml_settings_hashing(profile)
  bytes <- stats::setNames(
    vapply(
      seq_len(nrow(units)),
      function(i) {
        unit <- units[i, ]
        expected <- .prune_manifest(store, unit)
        .prune_verify(root, unit$asset, expected, hashing)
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
    !identical(generation, .pub_read_generation("local", root)) ||
      !identical(history$seen, .pub_seen("local", root)) ||
      !identical(retired, .prune_retired(root, builds))
  ) {
    stop("The archive changed during preview. Preview it again.", call. = FALSE)
  }
  plan$token <- digest::digest(
    list(schema = 1L, plan, generation, history$seen, retired, dirs),
    algo = "sha256"
  )
  plan
}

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

.prune_root <- function(remote, profile) {
  yml <- .yml_get(profile)
  ref <- .yml_remote_ref_resolve(remote, yml$remotes, "remote")
  def <- .yml_remote_definition(ref$type, ref$title, yml)
  if (
    ref$type != "local" ||
      !identical(def$structure %||% "archive", "archive") ||
      !isTRUE(def[["path-append-label"]] %||% TRUE)
  ) {
    stop(
      "Retention preview supports ordinary label-prefixed local archives.",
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
  resolve <- function(paths) {
    fixed <- paths[!grepl(.template_token_pattern, paths, perl = TRUE)]
    vapply(
      fs::path_abs(path.expand(fixed), start = project),
      .path_resolve_links,
      character(1L)
    )
  }
  configured <- lapply(yml$directories, function(directory) directory[["path"]])
  archives <- lapply(yml$remotes$local, function(archive) {
    archive$path %||% "_archive"
  })
  other <- c(
    resolve(c(unlist(configured, use.names = FALSE), "data")),
    setdiff(resolve(unlist(archives, use.names = FALSE)), root)
  )
  if (any(.path_within(root, other) | .path_within(other, root))) {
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
.prune_retired <- function(root, builds) {
  path <- file.path(root, ".projr", "retention.json")
  .path_check_no_links(root, ".projr/retention.json")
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
      !identical(
        .prune_versions(rows$build_version),
        builds$build_version[match(rows$run_id, builds$run_id)]
      )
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
  unique(data.frame(
    path = dirs$asset[protected],
    reason = ifelse(
      dirs$asset[protected] %in% dirs$asset[current & payload],
      "Current VERSION",
      "Snapshot needed by a retained build"
    )
  ))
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

.prune_verify <- function(root, asset, expected, hashing) {
  path <- file.path(root, asset)
  tryCatch(
    {
      .path_check_no_links(root, asset)
      if (
        !dir.exists(path) ||
          !identical(
            .restore_build_hashes(path, hashing = hashing, expected = expected),
            expected
          )
      ) {
        return(NA_real_)
      }
      parents <- unique(dirname(names(expected)))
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
      if (!setequal(as.character(fs::path_rel(subdirs, path)), ancestors)) {
        return(NA_real_)
      }
      sum(
        file.size(file.path(path, names(expected))),
        na.rm = !length(expected)
      )
    },
    error = function(e) NA_real_
  )
}
