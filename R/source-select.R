# Selecting files within a remote label
# =====================================
#
# A `build.source` (or `get`) content entry can select files within the remote
# label: `{from: <remote label>, root: <folder>, files: [<glob>, ...]}`. Only
# files under `root` are candidates and `root` is removed when installing;
# `files` then filters them, in order, with `!` excluding. Paths below `root`
# are kept, so no two files can land on the same name. Change detection,
# verification and the fetch record use the selected files only.

.source_select_keys <- c("from", "root", "files")

# One content entry's value: a remote label, NULL (same name) or a selection.
.source_select_parse <- function(value, ours, key) {
  key <- paste0(key, ".", ours)
  if (is.null(value)) {
    return(list(from = ours))
  }
  if (is.character(value) && length(value) == 1L && !is.na(value)) {
    return(list(from = value))
  }
  if (!is.list(value) || is.null(names(value)) || any(!nzchar(names(value)))) {
    stop(
      key,
      " must be a remote label or a mapping with from, root or files.",
      call. = FALSE
    )
  }
  .assert_in(names(value), .source_select_keys, nm = key)
  from <- value[["from"]] %||% ours
  .assert_string(from, TRUE, nm = paste0(key, ".from"))
  root <- value[["root"]]
  if (!is.null(root)) {
    .assert_string(root, TRUE, nm = paste0(key, ".root"))
    root <- sub("/+$", "", root)
    .source_select_check_path(root, paste0(key, ".root"), glob = FALSE)
  }
  files <- value[["files"]]
  if (!is.null(files)) {
    files <- unlist(files, use.names = FALSE)
    if (!length(files)) {
      stop(key, ".files must list at least one pattern.", call. = FALSE)
    }
    .assert_chr(files, TRUE, nm = paste0(key, ".files"))
    for (pattern in files) {
      .source_select_check_path(
        sub("^!", "", pattern),
        paste0(key, ".files"),
        glob = TRUE
      )
    }
    if (all(startsWith(files, "!"))) {
      files <- c("**", files)
    }
  }
  Filter(Negate(is.null), list(from = from, root = root, files = files))
}

.source_select_check_path <- function(path, key, glob) {
  segments <- strsplit(path, "/", fixed = TRUE)[[1L]]
  if (
    !nzchar(path) ||
      startsWith(path, "/") ||
      grepl("\\\\", path) ||
      grepl("^[A-Za-z]:", path) ||
      any(!nzchar(segments)) ||
      any(segments %in% c(".", "..")) ||
      (!glob && grepl("[*?]", path))
  ) {
    stop(
      key,
      ": ",
      sQuote(path),
      " must be a relative path with / separators",
      if (!glob) " and no * or ?",
      ", without . or .. segments.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

# `*` and `?` match within one path segment; `**` matches any number of
# segments. Names starting with "." match too.
.source_glob_regex <- function(pattern, extended = FALSE) {
  braces <- 0L
  out <- character()
  i <- 1L
  chars <- strsplit(pattern, "", fixed = TRUE)[[1L]]
  while (i <= length(chars)) {
    char <- chars[[i]]
    if (extended && char == "[") {
      end <- i + match("]", chars[-seq_len(i)])
      if (is.na(end)) {
        stop("Unclosed character class in render pattern: ", pattern)
      }
      if (chars[[i + 1L]] == "!") {
        chars[[i + 1L]] <- "^"
      }
      out <- c(out, paste(chars[i:end], collapse = ""))
      i <- end + 1L
      next
    }
    if (extended && (char == "{" || (braces && char %in% c(",", "}")))) {
      braces <- braces + (char == "{") - (char == "}")
      out <- c(out, switch(char, "{" = "(", "," = "|", "}" = ")"))
      i <- i + 1L
      next
    }
    if (char == "*" && i < length(chars) && chars[[i + 1L]] == "*") {
      # `**/` also matches no folder at all.
      if (i + 1L < length(chars) && chars[[i + 2L]] == "/") {
        out <- c(out, "(.*/)?")
        i <- i + 3L
      } else {
        out <- c(out, ".*")
        i <- i + 2L
      }
      next
    }
    out <- c(
      out,
      switch(
        char,
        "*" = "[^/]*",
        "?" = "[^/]",
        .regex_escape(char)
      )
    )
    i <- i + 1L
  }
  paste0("^", paste(out, collapse = ""), "$")
}

# Select `paths` (relative to the remote label) under `root` and matching
# `files`. Returns the remote paths, named by their installed paths.
.source_select <- function(
  paths,
  root = NULL,
  files = NULL,
  context = "",
  require_match = TRUE
) {
  if (!is.null(root)) {
    under <- startsWith(paths, paste0(root, "/"))
    if (!any(under)) {
      stop(context, ": root ", sQuote(root), " matches nothing.", call. = FALSE)
    }
    paths <- paths[under]
    relative <- substring(paths, nchar(root) + 2L)
  } else {
    relative <- paths
  }
  if (!is.null(files)) {
    keep <- logical(length(relative))
    for (pattern in files) {
      exclude <- startsWith(pattern, "!")
      matched <- grepl(
        .source_glob_regex(sub("^!", "", pattern)),
        relative,
        perl = TRUE
      )
      if (require_match && !exclude && !any(matched)) {
        stop(
          context,
          ": ",
          sQuote(pattern),
          " matches nothing",
          if (!is.null(root)) paste0(" under ", sQuote(root)),
          ".",
          call. = FALSE
        )
      }
      keep[matched] <- !exclude
    }
    paths <- paths[keep]
    relative <- relative[keep]
  }
  stats::setNames(paths, relative)
}

# The configured selection for our `label`, or NULL for the whole label.
.source_select_for <- function(source, label) {
  select <- source[["select"]][[label]]
  if (!is.null(select[["root"]]) || !is.null(select[["files"]])) {
    select
  }
}

# On the receiving side the root has already been stripped. A pattern may
# match a missing file, so require matches only against the source manifest.
.source_scope <- function(source, label, paths) {
  patterns <- .source_select_for(source, label)$files
  if (is.null(patterns) || !length(paths)) {
    return(paths)
  }
  selected <- .source_select(
    unname(paths),
    files = patterns,
    require_match = FALSE
  )
  paths[paths %in% selected]
}

.source_receiver <- function(
  source,
  label,
  candidates = NULL,
  request = FALSE
) {
  group <- .yml_files_get(candidates = candidates, expand = !request)[[label]]
  if (!is.null(group)) {
    paths <- unname(group$paths)
    # A changed declaration must invalidate a pin even when the files on
    # disk still match. Remote filters apply to names, not glob expressions.
    if (request && any(grepl("[*?]", paths))) {
      return(paths)
    }
    .source_scope(source, label, paths)
  }
}

.source_selection_matches <- function(record, source, label) {
  identical(record$from %||% label, .source_from(source, label)) &&
    identical(record$selection, .source_selection_digest(source, label)) &&
    identical(
      unlist(record$receiver, use.names = FALSE),
      .source_receiver(source, label, request = TRUE)
    )
}

.source_present <- function(source, ref, label, local) {
  paths <- .source_receiver(source, label, request = TRUE)
  present <- names(local) %||% local
  if (is.null(paths)) {
    if (length(local)) return(TRUE)
  } else if (!any(grepl("[*?]", paths)) && all(paths %in% present)) {
    return(TRUE)
  }
  # An exact pin can establish which missing names were absent upstream,
  # including a verified empty directory or a partial literal group.
  if (!isTRUE(grepl("^[0-9]+[.][0-9]+[.][0-9]+$", source$version))) {
    return(FALSE)
  }
  record <- .source_pinned_record(
    source,
    ref,
    label,
    .version_v_add(source$version)
  )
  if (is.null(record)) {
    return(FALSE)
  }
  if (is.null(paths)) {
    return(!length(record$files))
  }
  all(names(record$files) %in% present)
}

# Identifies a selection in fetch records, so changing it counts as a change.
.source_selection_digest <- function(source, label) {
  select <- .source_select_for(source, label)
  if (!is.null(select)) {
    digest::digest(list(
      .source_from(source, label),
      select[["root"]],
      select[["files"]]
    ))
  }
}

# The snapshot ID a manifest would record for a named vector of file hashes.
.source_files_snapshot <- function(files) {
  canonical <- tempfile()
  on.exit(unlink(canonical, expand = FALSE))
  .manifest_store_write_files(
    data.frame(fn = names(files), hash = unname(files)),
    canonical
  )
  digest::digest(file = canonical, algo = "sha256")
}

.source_target_record <- function(type, title, def, record) {
  if (is.null(record$destinations[[type]][[title]]$destination)) {
    return(record)
  }
  previous <- .yml_remote_definition(type, title, record$yml)
  # Keep recorded template expansions only while the configured address
  # still describes the same source.
  if (.source_address_changed(type, previous, def)) {
    record$destinations[[type]][[title]] <- NULL
  }
  record
}

.source_address_changed <- function(type, previous, def, payload = FALSE) {
  keys <- switch(
    type,
    local = "path",
    github = c("repo", "tag", "title"),
    s3 = c("bucket", "endpoint", "prefix"),
    hf = c("repo", "repo-type", "revision", "prefix"),
    character()
  )
  # The same concrete destination can serve a different layout or label set.
  if (payload) {
    keys <- union(
      keys,
      c("path", "prefix", "structure", "path-append-label", "content", "source")
    )
  }
  any(vapply(
    keys,
    function(key) !identical(previous[[key]], def[[key]]),
    logical(1)
  ))
}

.source_remote_identity <- function(type, title, def, record, version) {
  def[c("get", "send", "content", "token")] <- NULL
  address <- if (type == "project") {
    def$repo %||% as.character(fs::path_abs(def$path, start = .path_get()))
  } else {
    .get_remote_target(
      type,
      title,
      def,
      record,
      version,
      .template_checkout_head(),
      optional = TRUE
    )
  }
  if (is.null(address)) {
    return(NULL)
  }
  if (type == "local") {
    address <- as.character(fs::path_abs(address, start = .path_get()))
  }
  if (type == "github" && !identical(def$transport, "zenodo")) {
    def$repo <- def$repo %||% with_dir(.path_get(), .gh_repo_get())
  }
  list(type = type, definition = def, address = address)
}

.source_identity <- function(source) {
  type <- source$type
  if (type %in% c("url", "zenodo")) {
    def <- .yml_get(NULL)$remotes[[type]][[source$title]]
    def[c("get", "send", "token")] <- NULL
    return(list(type = type, definition = def))
  }
  # Archive history is resolved in the consumer's current context. The pin
  # selects a producer version within that concrete archive.
  record <- if (type != "project") .buildlog_record(NULL)
  current <- if (type != "project") {
    record$version %||%
      tryCatch(.restore_build_version(NULL), error = function(e) NULL)
  }
  def <- .yml_remote_definition(type, source$title)
  tryCatch(
    .source_remote_identity(
      type,
      source$title,
      def,
      .source_target_record(type, source$title, def, record),
      current
    ),
    error = function(e) NULL
  )
}

.source_identity_key <- function(source, label, version) {
  if (
    source$type %in%
      c("url", "zenodo") ||
      identical(.source_project_def(source)$stage, "dev")
  ) {
    return(NULL)
  }
  identity <- .source_identity(source)
  if (!is.null(identity)) {
    .stage_digest(list(
      identity,
      .source_from(source, label),
      version,
      .source_selection_digest(source, label)
    ))
  }
}

# A verified unfiltered listing for the same root resolves a new pattern
# without remote discovery. Never expand one filtered list into another.
.source_cached_subset <- function(source, label, version) {
  patterns <- .source_select_for(source, label)$files
  if (is.null(patterns)) {
    return(NULL)
  }
  source$select[[label]]$files <- NULL
  key <- .source_identity_key(source, label, version)
  record <- .content_cache_record_read(.content_cache_record("source", key))
  if (is.null(record) || isTRUE(record$cas) || .source_empty_mismatch(record)) {
    return(NULL)
  }
  paths <- .source_select(
    names(record$files),
    files = patterns,
    context = label
  )
  record$files <- record$files[unname(paths)]
  record$label_snapshot <- record$label_snapshot %||% record$snapshot
  record$snapshot <- .source_files_snapshot(record$files)
  record
}
