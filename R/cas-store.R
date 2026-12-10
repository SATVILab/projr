# A tree-v1 store consists of immutable files, directory trees, and completed
# snapshot references. Only a full snapshot reference advertises a version.
.cas_store_key_info <- function(key) {
  if (
    !is.character(key) || length(key) != 1L || is.na(key) || endsWith(key, "/")
  ) {
    stop("Invalid CAS object key.", call. = FALSE)
  }
  parts <- strsplit(key, "/", fixed = TRUE)[[1L]]
  if (length(parts) == 3L && identical(parts[1L], "objects")) {
    kind <- "file"
  } else if (
    length(parts) == 4L &&
      identical(parts[2L], "v1") &&
      parts[1L] %in% c("trees", "tree-snapshots", "references")
  ) {
    kind <- if (parts[1L] == "trees") "tree" else "snapshot"
  } else {
    stop("Invalid CAS object key: ", key, call. = FALSE)
  }
  last <- parts[[length(parts)]]
  shard <- parts[[length(parts) - 1L]]
  expected <- if (kind == "file") "^[0-9a-f]{62}$" else "^[0-9a-f]{62}\\.json$"
  if (!grepl("^[0-9a-f]{2}$", shard) || !grepl(expected, last)) {
    stop("Invalid CAS object key: ", key, call. = FALSE)
  }
  list(kind = kind, id = paste0(shard, substr(last, 1L, 62L)))
}

.cas_store_check_key <- function(key, path) {
  obj <- .cas_store_key_info(key)
  if (obj$kind == "file") {
    if (
      !fs::is_file(path, follow = FALSE) ||
        !identical(.cas_hash_file(path), obj$id)
    ) {
      stop("Corrupt CAS file object: ", obj$id, call. = FALSE)
    }
  } else {
    .cas_read_record(obj$id, obj$kind, function(key) path)
  }
  invisible(TRUE)
}

# Verify a copy made by `.cas_copy_hash()`. A file object must match the BLAKE3
# digest of the bytes written; metadata records are small and decoded again.
.cas_store_check_copy <- function(key, path, digests) {
  object <- .cas_store_key_info(key)
  if (object$kind != "file") {
    return(.cas_store_check_key(key, path))
  }
  if (!identical(unname(digests[["blake3"]]), object$id)) {
    stop("Corrupt CAS file object: ", object$id, call. = FALSE)
  }
  invisible(TRUE)
}

# The key has already been validated or comes from a fixed namespace. Never
# follow links below the trusted base, including links at names yet to be written.
.cas_local_path <- function(base, key) {
  if (fs::link_exists(base)) {
    stop("Symbolic link in CAS storage: ", base, call. = FALSE)
  }
  path <- base
  for (part in strsplit(key, "/", fixed = TRUE)[[1L]]) {
    path <- file.path(path, part)
    if (fs::link_exists(path)) {
      stop("Symbolic link in CAS storage: ", path, call. = FALSE)
    }
  }
  path
}

.cas_local_put <- function(base, key, source) {
  .cas_store_key_info(key)
  path <- .cas_local_path(base, key)
  .path_assert_length(path)
  if (file.exists(path)) {
    return(.cas_store_check_key(key, path))
  }
  fs::dir_create(dirname(path))
  stage <- tempfile(".projr-cas-", tmpdir = dirname(path))
  on.exit(unlink(stage, expand = FALSE))
  digests <- .cas_copy_hash(source, stage)
  .cas_store_check_copy(key, stage, digests)
  # Link only the finished private copy. The link is an atomic no-clobber
  # installation even when another writer computed the same object.
  if (!suppressWarnings(file.link(stage, path))) {
    if (!file.exists(path)) {
      stop(
        "Cannot install immutable CAS object at ",
        path,
        ". The store must support hard links.",
        call. = FALSE
      )
    }
    .cas_store_check_key(key, path)
  }
  invisible(TRUE)
}

.cas_local_snapshots <- function(base, namespace = "tree-snapshots/v1") {
  directory <- .cas_local_path(base, namespace)
  if (!file.exists(directory)) {
    return(character())
  }
  shards <- fs::dir_ls(directory, regexp = "/[0-9a-f]{2}$")
  unlist(
    lapply(shards, function(shard) {
      if (!fs::is_dir(shard, follow = FALSE)) {
        stop("Invalid CAS snapshot shard: ", shard, call. = FALSE)
      }
      files <- fs::dir_ls(shard, regexp = "/[0-9a-f]{62}\\.json$")
      if (any(!fs::is_file(files, follow = FALSE))) {
        stop("Invalid CAS snapshot reference in ", shard, call. = FALSE)
      }
      as.character(fs::path_rel(files, base))
    }),
    use.names = FALSE
  )
}

.cas_local_markers <- function() {
  c(".projr/publication", "trees/v1", "tree-snapshots/v1")
}

.cas_local_marked <- function(paths) {
  vapply(
    paths,
    function(path) {
      markers <- dir.exists(file.path(path, .cas_local_markers()))
      # A managed publication may keep its trees in the producer checkout.
      markers[[1L]] || all(markers[-1L])
    },
    TRUE,
    USE.NAMES = FALSE
  )
}

.cas_local_ancestor <- function(path) {
  repeat {
    if (.cas_local_marked(path)) {
      return(path)
    }
    parent <- dirname(path)
    if (identical(parent, path)) {
      return(character())
    }
    path <- parent
  }
}

.cas_local_descendant <- function(path, fail = TRUE) {
  roots <- .path_marker_roots(path, .cas_local_markers(), fail = fail)
  utils::head(roots[.cas_local_marked(roots)], 1L)
}

.cas_store_access <- function(store) {
  if (is.list(store)) {
    return(store)
  }
  if (fs::link_exists(store)) {
    stop("Symbolic link at CAS store root: ", store, call. = FALSE)
  }
  base <- .path_resolve_links(as.character(fs::path_abs(store)))
  list(
    local_root = base,
    get = function(key) {
      .cas_store_key_info(key)
      path <- .cas_local_path(base, key)
      if (!fs::is_file(path, follow = FALSE)) {
        stop("Missing or invalid CAS object: ", key, call. = FALSE)
      }
      path
    },
    put = function(key, path) .cas_local_put(base, key, path),
    list = function() .cas_local_snapshots(base)
  )
}

# Local tree-v1 archives share one blob store. Complete trees and snapshot
# records may be kept in the store, in the publishing checkout, or in both.
.cas_store_placement <- function(
  store,
  project,
  title,
  manifest = NULL,
  write = FALSE
) {
  content <- .cas_store_access(store)
  if (is.null(project)) {
    return(content)
  }
  .cas_store_preflight(content, character(), project)
  metadata <- .cas_locator_base(project, title)
  bases <- c(content$local_root, metadata)
  targets <- switch(
    manifest %||% "auto",
    auto = ,
    remote = bases[1L],
    project = bases[2L],
    both = bases,
    stop("Invalid local CAS manifest placement.", call. = FALSE)
  )
  # A present copy must verify. Once a snapshot is selected, every complete
  # location advertising it must also supply each referenced directory tree.
  locate <- function(key, locations, require_all = FALSE) {
    paths <- vapply(
      locations,
      .cas_local_path,
      "",
      key = key,
      USE.NAMES = FALSE
    )
    present <- file.exists(paths)
    if (!any(present) || (require_all && !all(present))) {
      stop("Missing CAS metadata: ", key, call. = FALSE)
    }
    paths[present]
  }
  read_metadata <- function(key, locations, require_all) {
    if (.cas_store_key_info(key)$kind == "file") {
      return(content$get(key))
    }
    paths <- locate(key, locations, require_all)
    for (path in paths[-1L]) {
      .cas_store_check_key(key, path)
    }
    paths[[1L]]
  }
  # Project-only metadata can outlive a config edit changing future placement.
  list(
    local_root = content$local_root,
    metadata_root = metadata,
    get = function(key) read_metadata(key, bases, FALSE),
    for_snapshot = function(id) {
      key <- .cas_key("snapshot", id)
      locations <- bases[file.exists(vapply(
        bases,
        .cas_local_path,
        "",
        key = key
      ))]
      function(key) read_metadata(key, locations, TRUE)
    },
    list = function() {
      unique(unlist(lapply(bases, .cas_local_snapshots), use.names = FALSE))
    },
    put = function(key, path) {
      if (!write) {
        stop("CAS archive was opened for reading.", call. = FALSE)
      }
      if (.cas_store_key_info(key)$kind == "file") {
        return(content$put(key, path))
      }
      for (target in targets) {
        .cas_local_put(target, key, path)
      }
      invisible(TRUE)
    }
  )
}

.cas_store_preflight <- function(store, directories, project = NULL) {
  access <- .cas_store_access(store)
  base <- access$local_root
  if (is.null(base)) {
    return(invisible(TRUE))
  }
  if (!is.null(project)) {
    project <- .path_resolve_links(as.character(fs::path_abs(project)))
    reserved <- file.path(project, c(".projr", ".git", "_projr"))
    if (fs::path_has_parent(project, base)) {
      stop("CAS store contains the project root: ", base, call. = FALSE)
    }
    if (any(fs::path_has_parent(base, reserved))) {
      stop("CAS store overlaps project state: ", base, call. = FALSE)
    }
  }
  stores <- c(base, access$metadata_root)
  for (directory in directories) {
    path <- .path_resolve_links(as.character(fs::path_abs(directory)))
    if (
      any(fs::path_has_parent(stores, path) | fs::path_has_parent(path, stores))
    ) {
      stop("CAS store overlaps a project directory: ", directory, call. = FALSE)
    }
  }
  invisible(TRUE)
}

.cas_store_list <- function(store) {
  access <- .cas_store_access(store)
  keys <- access$list()
  if (!length(keys)) {
    return(list())
  }
  if (any(!startsWith(keys, "tree-snapshots/v1/")) || anyDuplicated(keys)) {
    stop("Invalid or repeated CAS snapshot reference.", call. = FALSE)
  }
  ids <- vapply(
    keys,
    function(key) .cas_store_key_info(key)$id,
    "",
    USE.NAMES = FALSE
  )
  if (is.function(access$prefetch)) {
    access$prefetch(keys)
  }
  stats::setNames(lapply(ids, .cas_snapshot_read, get = access$get), ids)
}

.cas_store_matches <- function(snapshots, version) {
  if (!length(snapshots)) {
    return(character())
  }
  versions <- vapply(snapshots, `[[`, "", "version")
  numeric <- grepl("^v?[0-9]+([.-][0-9]+)*$", versions)
  numbers <- numeric_version(sub("^v", "", versions[numeric]))
  if (is.null(version)) {
    if (!length(numbers)) {
      stop(
        "CAS has no numeric build version. Supply an exact version.",
        call. = FALSE
      )
    }
    matches <- names(versions[numeric])[numbers == max(numbers)]
  } else if (grepl("^v?[0-9]+([.-][0-9]+)*$", version)) {
    matches <- names(versions[numeric])[
      numbers == numeric_version(sub("^v", "", version))
    ]
  } else {
    matches <- names(versions)[versions == version]
  }
  matches
}

.cas_store_select <- function(
  store,
  version = NULL,
  snapshots = .cas_store_list(store)
) {
  matches <- .cas_store_matches(snapshots, version)
  if (!length(matches)) {
    return(NULL)
  }
  if (length(matches) > 1L) {
    stop(
      "Ambiguous CAS snapshots for version ",
      snapshots[[matches[[1L]]]]$version,
      ": ",
      paste(matches, collapse = ", "),
      call. = FALSE
    )
  }
  matches[[1L]]
}

.cas_store_publish <- function(
  store,
  directories,
  version,
  created_at = NULL,
  exclusions = list()
) {
  if (!length(directories) || is.null(names(directories))) {
    stop("CAS requires labelled directories.", call. = FALSE)
  }
  .cas_names(names(directories))
  access <- .cas_store_access(store)
  .cas_store_preflight(access, directories)
  previous <- .cas_store_select(access, version)
  sent <- new.env(parent = emptyenv())
  put <- function(key, path) {
    if (!is.null(sent[[key]])) {
      return(invisible(TRUE))
    }
    access$put(key, path)
    sent[[key]] <- TRUE
    invisible(TRUE)
  }
  labels <- names(directories)
  roots <- vapply(
    stats::setNames(labels, labels),
    function(label) {
      .cas_tree_ingest(directories[[label]], put, exclusions[[label]])
    },
    ""
  )
  .cas_snapshot_write(
    version,
    roots,
    function(key, path) {
      if (!is.null(previous) && key != .cas_key("snapshot", previous)) {
        stop(
          "A different CAS snapshot already exists for version ",
          version,
          ".",
          call. = FALSE
        )
      }
      put(key, path)
    },
    created_at = created_at
  )
}

.cas_store_read <- function(store, snapshot, label, stage) {
  access <- .cas_store_access(store)
  .cas_store_preflight(access, stage)
  get <- if (is.null(access$for_snapshot)) {
    access$get
  } else {
    access$for_snapshot(snapshot)
  }
  record <- .cas_snapshot_read(snapshot, get)
  labels <- vapply(record$directories, `[[`, "", "label")
  i <- match(.cas_portable_key(label), .cas_portable_key(labels))
  if (is.na(i)) {
    stop(
      "CAS snapshot ",
      snapshot,
      " has no directory ",
      label,
      ".",
      call. = FALSE
    )
  }
  .cas_tree_checkout(
    record$directories[[i]]$tree,
    stage,
    get,
    prefetch = access$prefetch
  )
}

# A tracked project reference contains the same canonical document as the
# completed snapshot and remains readable independently of the publishing machine.
.cas_locator_base <- function(project, title, type = "local") {
  .cas_names(title)
  remote <- .cas_derive("projcli.remote-name.v1", .cas_portable_key(title))
  .cas_local_path(
    as.character(fs::path_real(project)),
    paste0(
      ".projr/remotes/",
      substr(remote, 1L, 2L),
      "/",
      substring(remote, 3L),
      if (type %in% c("hf", "s3")) paste0("/", type)
    )
  )
}

.cas_store_locator <- function(
  project,
  title,
  snapshot,
  store,
  type = "local"
) {
  base <- .cas_locator_base(project, title, type)
  key <- .cas_key("snapshot", snapshot)
  input <- .cas_store_access(store)$get(key)
  .cas_local_put(base, sub("^tree-snapshots/", "references/", key), input)
}


# Checkout references bind empty directories as well as ordinary file contents.
# A selected archive must still contain its complete reference and payload.
.cas_store_bound_snapshot <- function(
  project,
  title,
  version,
  snapshots,
  snapshot = NULL,
  type = "local"
) {
  if (is.null(project) || is.null(title) || identical(type, "github")) {
    return(NULL)
  }
  base <- .cas_locator_base(project, title, type)
  keys <- .cas_local_snapshots(base, "references/v1")
  if (!length(keys)) {
    return(NULL)
  }
  ids <- vapply(
    keys,
    function(key) .cas_store_key_info(key)$id,
    "",
    USE.NAMES = FALSE
  )
  locators <- stats::setNames(
    lapply(ids, .cas_snapshot_read, get = function(key) {
      .cas_local_path(base, sub("^tree-snapshots/", "references/", key))
    }),
    ids
  )
  if (!is.null(snapshot)) {
    pinned <- .cas_store_matches(locators, version)
    if (!length(pinned)) {
      return(NULL)
    }
    if (
      snapshot %in%
        pinned &&
        snapshot %in% .cas_store_matches(snapshots, version)
    ) {
      return(snapshot)
    }
    stop(
      "CAS snapshot disagrees with the checkout's recorded snapshot for ",
      version,
      ".",
      call. = FALSE
    )
  }
  bound <- .cas_store_select(NULL, version, snapshots = locators)
  if (is.null(bound)) {
    return(NULL)
  }
  selected <- .cas_store_select(NULL, version, snapshots = snapshots)
  if (!identical(bound, selected)) {
    stop(
      "CAS archive disagrees with the checkout's recorded snapshot for ",
      version,
      ".",
      call. = FALSE
    )
  }
  bound
}
