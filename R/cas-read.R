# Snapshot references index the archive without opening any directory trees.
# Only a selected tree is materialized. Its file hashes bridge the existing
# checkout manifest and local-edit protections to the BLAKE3 archive format.
.cas_get_source <- function(
  type,
  key,
  def,
  id,
  producer,
  workspace,
  project = producer$root,
  snapshot = NULL
) {
  target <- def %||% list()
  target$id <- id
  if (type == "local") {
    target$id <- as.character(fs::path_abs(
      fs::path_expand(id),
      start = project %||% getwd()
    ))
  } else if (type == "github") {
    target$repo <- def$repo %||% producer$repo %||% .gh_repo_get()
  }
  stage <- tempfile("cas-metadata-", tmpdir = workspace)
  fs::dir_create(stage)
  # A direct producer read is pinned to one Git commit. Fetch its tracked
  # project locator from the same commit used for YAML and ordinary manifests.
  if (type == "github" && !is.null(producer$read) && is.null(project)) {
    # The locator is built from the resolved project path (/private/var on
    # macOS), so resolve it here too.
    project <- fs::dir_create(file.path(stage, "producer"))
    project <- as.character(fs::path_real(project))
    locator <- .cas_gh_locator(project, key, snapshot)
    contents <- producer$read(as.character(fs::path_rel(locator, project)))
    if (!is.null(contents)) {
      fs::dir_create(dirname(locator))
      writeBin(charToRaw(contents), locator)
    }
  }
  store <- .cas_open(
    type,
    target,
    key,
    workspace = stage,
    project = project,
    write = FALSE,
    snapshot = snapshot
  )$store
  store <- .cas_store_access(store)
  snapshots <- if (is.null(snapshot)) {
    .cas_store_list(store)
  } else {
    stats::setNames(list(.cas_snapshot_read(snapshot, store$get)), snapshot)
  }
  entries <- lapply(names(snapshots), function(id) {
    ref <- snapshots[[id]]
    if (
      !length(ref$directories) ||
        (is.null(snapshot) && !grepl("^v?[0-9]+([.-][0-9]+)*$", ref$version))
    ) {
      return(NULL)
    }
    data.frame(
      version = .cas_version(ref$version),
      label = vapply(ref$directories, `[[`, "", "label"),
      tree = vapply(ref$directories, `[[`, "", "tree"),
      reference = id
    )
  })
  list(
    type = type,
    key = key,
    root = target$id,
    structure = "cas",
    cas = store,
    project = project,
    refs = snapshots,
    snapshot = snapshot,
    selected = new.env(parent = emptyenv()),
    index = do.call(rbind, entries),
    store = file.path(stage, "manifests"),
    csv = file.path(stage, "manifest.csv"),
    preferred = def$source
  )
}

.cas_version <- function(version) {
  if (grepl("^v?[0-9]+([.-][0-9]+)*$", version)) {
    .version_v_add(version)
  } else {
    version
  }
}

.cas_pinned_version <- function(source, version) {
  actual <- .cas_version(source$refs[[source$snapshot]]$version)
  if (!is.null(version) && !identical(version, actual)) {
    stop(
      "CAS snapshot records ",
      actual,
      ", not requested version ",
      version,
      ".",
      call. = FALSE
    )
  }
  actual
}

.get_source_index <- function(source, label = NULL) {
  if (.manifest_store_ready(source$store) && is.null(source$cas)) {
    return(.manifest_store_index(source$store, label))
  }
  index <- if (!is.null(source$cas)) {
    source$index
  } else {
    .manifest_read(source$csv)
  }
  if (!is.null(label)) {
    index <- index[index$label %in% label, , drop = FALSE]
  }
  index
}

.cas_get_reference <- function(source, version, label) {
  if (!exists(version, source$selected, inherits = FALSE)) {
    id <- .cas_store_select(source$cas, version, source$refs)
    .cas_store_bound_snapshot(
      source$project,
      source$key,
      version,
      source$refs,
      snapshot = source$snapshot,
      type = source$type
    )
    assign(version, id, source$selected)
  }
  id <- source$selected[[version]]
  if (
    is.null(id) ||
      !any(source$index$reference == id & source$index$label == label)
  ) {
    return(NULL)
  }
  id
}

.cas_get_stage <- function(
  source,
  label,
  version,
  stage,
  hashing,
  expected = NULL
) {
  id <- .cas_get_reference(source, version, label)
  if (is.null(id)) {
    stop("No CAS snapshot for ", label, " at ", version, ".", call. = FALSE)
  }
  verified <- .cas_store_read(source$cas, id, label, stage)
  spec <- .hash_spec_detect(expected)
  algorithm <- spec$algorithm %||% hashing$algorithm %||% "blake3"
  files <- if (identical(algorithm, "blake3") && !isTRUE(spec$mixed)) {
    stats::setNames(
      paste0("blake3:", verified, recycle0 = TRUE),
      names(verified)
    )
  } else {
    .restore_build_hashes(stage, hashing, expected = expected)
  }
  if (!grepl("^v?[0-9]+([.-][0-9]+)*$", version)) {
    # Downloading an explicitly identified foreign snapshot also works with a
    # free-text version. Projr's versioned history uses numeric versions.
    return(list(files = files, versions = version))
  }
  rows <- if (length(files)) {
    data.frame(
      label = label,
      fn = names(files),
      version = version,
      hash = unname(files)
    )
  } else {
    .empty_tbl_get_manifest(label, version)
  }
  .manifest_store_write(rows, source$store, source$csv)
  .restore_build_snapshot(source$store, source$csv, label, version)
}

.cas_read_dirs <- function(path, exclude = NULL) {
  if (!dir.exists(path)) {
    return(character())
  }
  if (is.null(exclude)) {
    dirs <- fs::dir_ls(path, recurse = TRUE, all = TRUE, type = "directory")
    return(sort(as.character(fs::path_rel(dirs, path)), method = "radix"))
  }
  entries <- .content_cache_entries(path, exclude)
  dirs <- file.path(path, entries)
  dirs <- dirs[fs::is_dir(dirs, follow = FALSE)]
  nested <- if (length(dirs)) {
    fs::dir_ls(dirs, recurse = TRUE, all = TRUE, type = "directory")
  }
  parents <- character()
  current <- setdiff(dirname(entries), ".")
  while (length(current)) {
    parents <- c(parents, current)
    current <- setdiff(dirname(current), ".")
  }
  relative <- as.character(fs::path_rel(c(dirs, nested), path))
  sort(unique(c(relative, parents)), method = "radix")
}
