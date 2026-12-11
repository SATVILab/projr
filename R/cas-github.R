# GitHub carries a closed tree-v1 store in one immutable ZIP. A locator in
# the checkout binds the exact release, ZIP bytes and snapshot membership.
.cas_gh_keys <- function(paths, directory = FALSE) {
  prefix <- "(objects|trees/v1|tree-snapshots/v1)"
  pattern <- if (directory) {
    paste0("^((trees|tree-snapshots)|", prefix, "(/[0-9a-f]{2})?)/\\z")
  } else {
    paste0(
      "^(objects/[a-f0-9]{2}/[a-f0-9]{62}|",
      "(trees|tree-snapshots)/v1/[a-f0-9]{2}/[a-f0-9]{62}\\.json)\\z"
    )
  }
  if (anyNA(paths) || !all(grepl(pattern, paths, perl = TRUE))) {
    stop("Unsupported or unsafe GitHub CAS tree store member.", call. = FALSE)
  }
}

.cas_gh_reference <- function(binding, repo, api, tag) {
  binding <- .cas_fields(binding, c("schema", "repository", "api", "reference"))
  ref <- .cas_fields(
    binding$reference,
    c("schema", "structure", "tag", "asset", "hash", "length", "snapshots")
  )
  .cas_digests(.cas_string(ref$hash))
  if (
    !identical(binding$schema, "projcli.cas-github-project.v1") ||
      !identical(binding$repository, repo) ||
      !identical(binding$api, api) ||
      !identical(ref$tag, tag) ||
      !identical(ref$schema, "projcli.cas-github-reference.v1") ||
      !identical(ref$structure, "cas") ||
      !identical(ref$asset, paste0("proj-cas-store-", ref$hash, ".zip")) ||
      !is.numeric(ref$length) ||
      length(ref$length) != 1L ||
      !is.finite(ref$length) ||
      ref$length != floor(ref$length) ||
      ref$length < 1 ||
      ref$length >= 2^31
  ) {
    stop(
      "Invalid GitHub CAS binding for the configured repository, API, tag or ZIP.",
      call. = FALSE
    )
  }
  ids <- names(ref$snapshots)
  .cas_digests(ids)
  if (
    !is.list(ref$snapshots) ||
      !length(ids) ||
      length(ids) > 1e5 ||
      anyDuplicated(ids) ||
      !all(vapply(ref$snapshots, identical, logical(1), "tree"))
  ) {
    stop(
      "Unsupported or duplicate GitHub CAS snapshot bindings.",
      call. = FALSE
    )
  }
  ref
}

# Inventory every stored file once, including objects not reached by the newest
# snapshot. Verify the metadata IDs and their references before accepting it.
.cas_gh_manifest <- function(store, paths) {
  .cas_gh_keys(paths)
  paths <- sort(paths, method = "radix")
  if (anyDuplicated(paths)) {
    stop("Duplicate CAS export member.", call. = FALSE)
  }
  ids <- sub(
    "\\.json$",
    "",
    gsub("/", "", sub("^(objects/|(trees|tree-snapshots)/v1/)", "", paths))
  )
  members <- file.path(store, paths)
  info <- fs::file_info(members, follow = FALSE, fail = FALSE)
  invalid <- which(is.na(info$type) | info$type != "file")
  if (length(invalid)) {
    stop(
      "CAS object is not a regular file: ",
      members[invalid[[1L]]],
      call. = FALSE
    )
  }
  hashes <- .hash_file_batch(members, "cpp", "blake3")
  blobs <- startsWith(paths, "objects/")
  if (!identical(hashes[blobs], ids[blobs])) {
    stop("Corrupt CAS file object in GitHub export.", call. = FALSE)
  }
  tree_ids <- ids[startsWith(paths, "trees/")]
  snapshot_ids <- ids[startsWith(paths, "tree-snapshots/")]
  if (!length(snapshot_ids)) {
    stop("CAS export contains no snapshots.", call. = FALSE)
  }
  get <- function(key) file.path(store, key)
  keys <- list2env(
    stats::setNames(as.list(rep(TRUE, length(paths))), paths),
    parent = emptyenv()
  )
  present <- function(kind, id) {
    if (!exists(.cas_key(kind, id), envir = keys, inherits = FALSE)) {
      stop("Missing CAS ", kind, " in export: ", id, call. = FALSE)
    }
  }
  for (id in tree_ids) {
    tree <- .cas_read_record(id, "tree", get)
    for (entry in tree$entries) {
      present(entry$kind, entry$hash)
    }
  }
  for (id in snapshot_ids) {
    snapshot <- .cas_snapshot_read(id, get)
    for (directory in snapshot$directories) {
      present("tree", directory$tree)
    }
  }
  list(
    schema = "projcli.cas-export.v1",
    files = stats::setNames(
      Map(
        function(hash, size) list(hash = hash, length = size),
        hashes,
        as.numeric(info$size)
      ),
      paths
    ),
    snapshots = stats::setNames(
      as.list(rep("tree", length(snapshot_ids))),
      snapshot_ids
    )
  )
}

.cas_gh_read_json <- function(path) {
  if (
    as.character(fs::file_info(path, follow = FALSE)$type) != "file" ||
      file.size(path) > 16 * 1024^2
  ) {
    stop("Missing, linked or oversized GitHub CAS metadata.", call. = FALSE)
  }
  jsonlite::parse_json(
    rawToChar(readBin(path, "raw", n = file.size(path))),
    simplifyVector = FALSE
  )
}

.cas_gh_same_map <- function(actual, expected) {
  keys <- names(actual)
  is.list(expected) &&
    !anyDuplicated(names(expected)) &&
    setequal(names(expected), keys) &&
    identical(actual, expected[keys])
}

.cas_gh_export <- function(store, tag, workspace) {
  paths <- as.character(fs::path_rel(fs::dir_ls(store, all = TRUE), store))
  paths <- setdiff(paths, ".projr")
  entries <- fs::dir_info(
    file.path(store, paths),
    all = TRUE,
    recurse = TRUE,
    follow = FALSE
  )
  if (
    !all(entries$type %in% c("directory", "file")) ||
      !all(
        fs::file_info(file.path(store, paths), follow = FALSE)$type ==
          "directory"
      )
  ) {
    stop("CAS store contains a linked or special entry.", call. = FALSE)
  }
  .cas_gh_keys(paste0(paths, "/"), directory = TRUE)
  items <- as.character(fs::path_rel(entries$path, store))
  .cas_gh_keys(
    paste0(items[entries$type == "directory"], "/", recycle0 = TRUE),
    directory = TRUE
  )
  members <- items[entries$type == "file"]
  if (
    length(items) + length(paths) >= 1e5 ||
      sum(as.numeric(entries$size[entries$type == "file"])) > 8 * 1024^3
  ) {
    stop("GitHub CAS export exceeds its size or member limit.", call. = FALSE)
  }
  manifest <- .cas_gh_manifest(store, members)
  metadata <- file.path(store, "cas-export.json")
  on.exit(unlink(metadata, expand = FALSE))
  jsonlite::write_json(manifest, metadata, auto_unbox = TRUE, digits = NA)
  if (file.size(metadata) > 16 * 1024^2) {
    stop("Oversized GitHub CAS inventory.", call. = FALSE)
  }
  archive <- tempfile("cas-export-", tmpdir = workspace, fileext = ".zip")
  zip::zipr(
    archive,
    c(names(manifest$files), "cas-export.json"),
    root = store,
    include_directories = FALSE,
    mode = "mirror"
  )
  hash <- .cas_hash_file(archive)
  list(
    archive = archive,
    reference = list(
      schema = "projcli.cas-github-reference.v1",
      structure = "cas",
      tag = tag,
      asset = paste0("proj-cas-store-", hash, ".zip"),
      hash = hash,
      length = as.numeric(file.size(archive)),
      snapshots = manifest$snapshots
    )
  )
}

.cas_gh_import <- function(archive, ref, store) {
  if (
    file.size(archive) != ref$length ||
      !identical(.cas_hash_file(archive), ref$hash)
  ) {
    stop(
      "GitHub CAS ZIP size or digest differs from the trusted checkout locator.",
      call. = FALSE
    )
  }
  entries <- zip::zip_list(archive)
  directories <- entries$type == "directory"
  metadata <- entries$filename == "cas-export.json"
  size <- entries$uncompressed_size
  if (
    !nrow(entries) ||
      nrow(entries) > 1e5 ||
      anyDuplicated(entries$filename) ||
      !all(entries$type %in% c("file", "directory")) ||
      !all(entries$encryption %in% "none") ||
      !all(is.finite(size) & size >= 0) ||
      sum(size) > 8 * 1024^3 ||
      any(size[directories] != 0) ||
      sum(metadata) != 1L ||
      size[metadata] > 16 * 1024^2
  ) {
    stop(
      "Invalid ZIP member, entry type or size in GitHub CAS export.",
      call. = FALSE
    )
  }
  .cas_gh_keys(entries$filename[directories], directory = TRUE)
  members <- entries$filename[!directories & !metadata]
  .cas_gh_keys(members)
  # Only generated ASCII store keys passed the checks above. Always unpack in
  # a fresh private directory, never into the project or a previous store.
  if (!dir.create(store, mode = "0700")) {
    stop("Cannot create private CAS store.", call. = FALSE)
  }
  complete <- FALSE
  on.exit(if (!complete) unlink(store, recursive = TRUE, expand = FALSE))
  zip::unzip(archive, exdir = store, overwrite = FALSE)
  envelope <- file.path(store, "cas-export.json")
  manifest <- .cas_fields(
    .cas_gh_read_json(envelope),
    c("schema", "files", "snapshots")
  )
  actual <- .cas_gh_manifest(store, members)
  # JSON parsers use integers for small lengths and doubles for long files.
  manifest$files <- lapply(manifest$files, function(file) {
    file <- .cas_fields(file, c("hash", "length"))
    if (!is.numeric(file$length) || length(file$length) != 1L) {
      stop("Invalid CAS inventory length.", call. = FALSE)
    }
    file$length <- as.numeric(file$length)
    file
  })
  if (
    !identical(manifest$schema, actual$schema) ||
      !.cas_gh_same_map(actual$files, manifest$files) ||
      !.cas_gh_same_map(actual$snapshots, manifest$snapshots) ||
      !.cas_gh_same_map(actual$snapshots, ref$snapshots)
  ) {
    stop(
      "GitHub CAS ZIP contents disagree with the inventory or snapshot locator.",
      call. = FALSE
    )
  }
  fs::file_delete(envelope)
  complete <- TRUE
  invisible(store)
}

.cas_gh_locator_key <- function(title, snapshot = NULL) {
  hash <- .cas_derive(
    "projcli.remote-name.v1",
    .cas_portable_key(.cas_string(title))
  )
  key <- if (is.null(snapshot)) {
    "current.json"
  } else {
    .cas_digests(.cas_string(snapshot))
    file.path(
      "snapshots",
      substr(snapshot, 1L, 2L),
      paste0(substring(snapshot, 3L), ".json")
    )
  }
  file.path(
    ".projr",
    "remotes",
    substr(hash, 1L, 2L),
    substring(hash, 3L),
    "cas-github",
    "v1",
    key
  )
}

.cas_gh_locator <- function(project, title, snapshot = NULL) {
  .cas_local_path(fs::path_real(project), .cas_gh_locator_key(title, snapshot))
}

.cas_gh_locator_max_bytes <- 16 * 1024^2

.cas_gh_locator_bytes <- function(path) {
  if (is.null(path) || !file.exists(path)) {
    return(NULL)
  }
  info <- fs::file_info(path, follow = FALSE)
  if (
    as.character(info$type) != "file" || info$size > .cas_gh_locator_max_bytes
  ) {
    stop("Invalid GitHub CAS project locator.", call. = FALSE)
  }
  readBin(path, "raw", n = file.size(path))
}

.cas_gh_asset <- function(release, name) {
  matches <- Filter(function(asset) identical(asset$name, name), release$assets)
  if (length(matches) > 1L) {
    stop("Ambiguous GitHub CAS archive asset: ", name, call. = FALSE)
  }
  if (length(matches)) matches[[1L]]
}

.cas_gh_download <- function(
  repo,
  api,
  token,
  release,
  reference,
  workspace,
  store
) {
  asset <- .cas_gh_asset(release, reference$asset)
  if (
    is.null(asset) ||
      !identical(as.numeric(asset$size), as.numeric(reference$length))
  ) {
    stop(
      "GitHub CAS asset is missing or its size differs from the trusted locator.",
      call. = FALSE
    )
  }
  archive <- .remote_file_get_all_github_httr(
    repo,
    reference$tag,
    reference$asset,
    workspace,
    api,
    token,
    asset = asset,
    max_bytes = reference$length
  )
  on.exit(unlink(archive, expand = FALSE), add = TRUE)
  .cas_gh_import(archive, reference, store)
}

.cas_gh_save_locator <- function(path, bytes) {
  .path_assert_length(path)
  fs::dir_create(dirname(path))
  stage <- tempfile("binding-", tmpdir = dirname(path))
  on.exit(unlink(stage, expand = FALSE))
  writeBin(bytes, stage)
  fs::file_move(stage, path)
}

.cas_github_store <- function(
  target,
  title,
  workspace,
  project,
  write = FALSE,
  snapshot = NULL,
  locator_bytes = NULL
) {
  if (
    !requireNamespace("zip", quietly = TRUE) ||
      utils::packageVersion("zip") < "3.0.0"
  ) {
    stop(
      "GitHub CAS archives require the zip package (>= 3.0.0).",
      call. = FALSE
    )
  }
  repo <- target$repo %||% .gh_repo_get()
  .assert_detect_single(
    repo,
    .init_github_repo_pattern,
    TRUE,
    nm = "GitHub repository"
  )
  if (basename(repo) %in% c(".", "..")) {
    stop("Invalid GitHub repository.", call. = FALSE)
  }
  api <- .github_api_base()
  tag <- .cas_string(target$id)
  if (!nzchar(tag) || grepl("[[:cntrl:]]|@version", tag)) {
    stop("GitHub CAS requires a stable release tag.", call. = FALSE)
  }
  scope <- .pub_github_scope(repo, tag, api)
  token <- scope$token %||%
    .with_github_repo(
      repo,
      .auth_get_github_pat_find(api),
      token = target$token %||% getOption("projr.github.token_name")
    )
  if (write && (is.null(project) || !is.null(snapshot))) {
    stop("GitHub CAS publishing requires the current checkout.", call. = FALSE)
  }
  locator <- if (!is.null(project)) .cas_gh_locator(project, title, snapshot)
  original <- if (is.null(locator)) {
    locator_bytes
  } else {
    .cas_gh_locator_bytes(locator)
  }
  if (length(original) > .cas_gh_locator_max_bytes) {
    stop("Invalid GitHub CAS project locator.", call. = FALSE)
  }
  key <- digest::digest(list(repo, api, tag, title), algo = "sha256")
  recovery <- if (!is.null(project)) {
    .cas_local_path(
      fs::path_real(project),
      paste0(".projr/recovery/cas-github/", key, ".json")
    )
  }
  reference <- if (!is.null(original)) {
    .cas_gh_reference(jsonlite::parse_json(rawToChar(original)), repo, api, tag)
  }
  release <- .gh_read_release(repo, tag, token, api)
  exports <- grep("^proj-cas-store-", names(release$assets), value = TRUE)
  recovered <- NULL
  base <- original
  if (is.null(reference) && length(exports)) {
    intent <- .cas_gh_locator_bytes(recovery)
    if (!is.null(intent)) {
      intent <- .cas_fields(
        jsonlite::parse_json(rawToChar(intent)),
        c("snapshot", "binding")
      )
      .cas_digests(.cas_string(intent$snapshot))
      reference <- .cas_gh_reference(intent$binding, repo, api, tag)
    }
    if (
      is.null(reference) ||
        !identical(exports, reference$asset) ||
        !intent$snapshot %in% names(reference$snapshots)
    ) {
      stop(
        "GitHub CAS exports exist without a trusted checkout locator. Recover the locator from Git.",
        call. = FALSE
      )
    }
    recovered <- intent$snapshot
    base <- .cas_encode(intent$binding)
  }
  if (!is.null(snapshot) && !snapshot %in% names(reference$snapshots)) {
    stop(
      "Trusted checkout locator for the requested CAS snapshot is missing.",
      call. = FALSE
    )
  }
  # The version check and publication share the first fully verified store.
  # Read the release again under the claim so a replaced asset or changed
  # checkout locator cannot silently become the publication base.
  run <- if (!is.null(project) && is.null(snapshot)) .config_run(project)
  store <- tempfile("cas-store-", tmpdir = workspace)
  if (!is.null(run)) {
    cache <- file.path(dirname(run$path), "github-cas", key)
    stamp <- file.path(cache, "base")
    fs::dir_create(cache, mode = "0700")
    asset <- if (!is.null(reference)) .cas_gh_asset(release, reference$asset)
    if (
      !is.null(reference) &&
        (is.null(asset) || as.numeric(asset$size) != reference$length)
    ) {
      stop(
        "The trusted GitHub CAS base asset disappeared or changed size.",
        call. = FALSE
      )
    }
    observed <- digest::digest(list(base, asset$id), algo = "sha256")
    if (
      file.exists(stamp) && !identical(readLines(stamp, warn = FALSE), observed)
    ) {
      stop(
        "GitHub CAS base changed since this build's preflight.",
        call. = FALSE
      )
    }
    store <- file.path(cache, "store")
    if (dir.exists(store) && !file.exists(stamp)) {
      unlink(store, recursive = TRUE, expand = FALSE)
    }
  }
  if (!dir.exists(store)) {
    if (!is.null(reference)) {
      .cas_gh_download(repo, api, token, release, reference, workspace, store)
    } else {
      fs::dir_create(store, mode = "0700")
    }
    if (!is.null(run)) writeLines(observed, stamp)
  }
  if (write && !is.null(run)) {
    # Hand ownership to this writer. A subsequent reader gets a verified base.
    writer <- tempfile("write-", tmpdir = cache)
    fs::file_move(store, writer)
    store <- writer
  }
  save <- function(snapshot, bytes, previous) {
    history <- .cas_gh_locator(project, title, snapshot)
    existing <- .cas_gh_locator_bytes(history)
    if (!is.null(existing)) {
      old <- .cas_gh_reference(
        jsonlite::parse_json(rawToChar(existing)),
        repo,
        api,
        tag
      )
      if (!snapshot %in% names(old$snapshots)) {
        stop("GitHub CAS snapshot locator conflicts.", call. = FALSE)
      }
    }
    if (!identical(.cas_gh_locator_bytes(locator), previous)) {
      stop("GitHub CAS base locator changed during publication.", call. = FALSE)
    }
    if (is.null(existing)) {
      .cas_gh_save_locator(history, bytes)
    }
    .cas_gh_save_locator(locator, bytes)
    if (is.null(previous)) {
      unlink(recovery, expand = FALSE)
    }
    invisible(snapshot)
  }
  if (write && !is.null(recovered)) {
    # Only the writer holding the publication claim promotes the recovered,
    # verified ZIP. Preflight and ordinary retrieval leave the checkout alone.
    save(recovered, base, original)
    original <- base
  }
  publish <- function(snapshot) {
    if (!write) {
      stop("GitHub CAS store was opened for reading.", call. = FALSE)
    }
    .cas_digests(.cas_string(snapshot))
    if (!identical(.cas_gh_locator_bytes(locator), original)) {
      stop("GitHub CAS base locator changed during publication.", call. = FALSE)
    }
    export <- .cas_gh_export(store, tag, workspace)
    on.exit(unlink(export$archive, expand = FALSE))
    binding <- list(
      schema = "projcli.cas-github-project.v1",
      repository = repo,
      api = api,
      reference = export$reference
    )
    ref <- .cas_gh_reference(binding, repo, api, tag)
    if (!all(names(reference$snapshots) %in% names(ref$snapshots))) {
      stop(
        "A previously bound snapshot disappeared from the GitHub CAS export.",
        call. = FALSE
      )
    }
    if (!snapshot %in% names(ref$snapshots)) {
      stop("New snapshot is absent from the CAS store.", call. = FALSE)
    }
    release <- .gh_read_release(repo, tag, token, api)
    if (is.null(release)) {
      if (!is.null(original)) {
        stop("Previously bound GitHub release is missing.", call. = FALSE)
      }
      .gh_release_create_httr(
        repo,
        tag,
        tag,
        api,
        token,
        target_commitish = target$branch
      )
      release <- .gh_release_for_upload(repo, tag, api, token)
    }
    if (
      is.null(original) &&
        any(startsWith(
          names(release$assets) %||% character(),
          "proj-cas-store-"
        ))
    ) {
      stop(
        "GitHub CAS release acquired exports without a trusted base.",
        call. = FALSE
      )
    }
    bytes <- .cas_encode(binding)
    if (is.null(original)) {
      # Save the locally computed identity before even the first upload. An
      # acknowledged upload and its readback can fail independently.
      .cas_gh_save_locator(
        recovery,
        .cas_encode(list(snapshot = snapshot, binding = binding))
      )
    }
    if (is.null(.cas_gh_asset(release, ref$asset))) {
      .gh_release_asset_upload_httr(
        repo,
        tag,
        export$archive,
        ref$asset,
        overwrite = FALSE,
        api_url = api,
        token = token
      )
    }
    checked <- tempfile("cas-check-", tmpdir = workspace)
    on.exit(unlink(checked, recursive = TRUE, expand = FALSE), add = TRUE)
    release <- .gh_read_release(repo, tag, token, api)
    .cas_gh_download(repo, api, token, release, ref, workspace, checked)
    function() save(snapshot, bytes, original)
  }
  list(store = store, publish = publish)
}
