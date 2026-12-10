# projcli tree-v1: file IDs hash the bytes. Directory and snapshot IDs hash
# the compact JSON of a validated, ordered record with a separate BLAKE3 context.
.cas_derive <- function(context, bytes) {
  if (is.character(bytes)) {
    bytes <- charToRaw(enc2utf8(bytes))
  }
  cas_blake3_derive(context, bytes)
}

.cas_hash_file <- function(path) {
  if (
    !identical(as.character(fs::file_info(path, follow = FALSE)$type), "file")
  ) {
    stop("CAS object is not a regular file: ", path, call. = FALSE)
  }
  .hash_file_batch(path, "cpp", "blake3")
}

# Copy `from` to the new file `to` (never overwriting) and return the BLAKE3
# and, if requested, SHA-256 hex digests of the bytes written. A failed copy
# leaves no partial destination.
.cas_copy_hash <- function(from, to, sha256 = FALSE) {
  copy_hash_cpp(enc2utf8(from), enc2utf8(to), sha256)
}

.cas_portable_key <- function(names) {
  stringi::stri_trans_nfc(stringi::stri_trans_toupper(names, locale = "root"))
}

.cas_names <- function(names, files = FALSE) {
  if (
    anyNA(names) ||
      any(!validUTF8(names)) ||
      any(nchar(names, type = "bytes") > 1024L) ||
      any(grepl("[/:\\\\]|[[:cntrl:]]|[. ]$|^$", names)) ||
      anyDuplicated(.cas_portable_key(names))
  ) {
    stop("Unsafe or duplicate portable CAS name.", call. = FALSE)
  }
  if (files && any(.path_windows_device(.cas_portable_key(names)))) {
    stop("Reserved CAS device name.", call. = FALSE)
  }
  invisible(names)
}

.cas_digests <- function(ids) {
  if (
    !is.character(ids) ||
      anyNA(ids) ||
      any(!grepl("^[a-f0-9]{64}\\z", ids, perl = TRUE))
  ) {
    stop("Invalid BLAKE3 CAS object ID.", call. = FALSE)
  }
}

.cas_key <- function(kind, id) {
  .cas_digests(id)
  prefix <- switch(
    kind,
    file = "objects",
    tree = "trees/v1",
    snapshot = "tree-snapshots/v1",
    stop("Unknown CAS object kind.", call. = FALSE)
  )
  file.path(
    prefix,
    substr(id, 1L, 2L),
    paste0(substring(id, 3L), if (kind != "file") ".json")
  )
}

.cas_fields <- function(record, fields) {
  if (!is.list(record) || !identical(sort(names(record)), sort(fields))) {
    stop("Invalid CAS metadata fields.", call. = FALSE)
  }
  # Selecting known fields also establishes serde's struct field order.
  record[fields]
}

.cas_string <- function(value) {
  if (
    !is.character(value) ||
      length(value) != 1L ||
      is.na(value) ||
      !validUTF8(value)
  ) {
    stop("Invalid CAS metadata string.", call. = FALSE)
  }
  enc2utf8(value)
}

.cas_records <- function(records, fields, limit, files = FALSE) {
  if (
    !is.list(records) || !is.null(names(records)) || length(records) > limit
  ) {
    stop(
      "Invalid CAS metadata entry list or entry limit exceeded.",
      call. = FALSE
    )
  }
  records <- lapply(records, function(row) {
    lapply(.cas_fields(row, fields), .cas_string)
  })
  keys <- vapply(records, `[[`, "", fields[1])
  hashes <- vapply(records, `[[`, "", fields[length(fields)])
  if (sum(nchar(keys, type = "bytes")) + 64 * length(hashes) > 8 * 1024^2) {
    stop("CAS metadata text limit exceeded.", call. = FALSE)
  }
  .cas_names(keys, files)
  .cas_digests(hashes)
  if (files && !all(vapply(records, `[[`, "", "kind") %in% c("tree", "file"))) {
    stop("Unknown CAS tree entry kind.", call. = FALSE)
  }
  records[order(keys, method = "radix")]
}

.cas_tree <- function(entries) {
  list(
    schema = "projcli.directory-tree.v1",
    hash_algorithm = "blake3",
    entries = .cas_records(
      entries,
      c("name", "kind", "hash"),
      100000L,
      files = TRUE
    )
  )
}

# chrono canonicalizes supplied RFC3339 dates to UTC with 0/3/6/9 digits.
# Keep subseconds as text so that a nanosecond cannot round onto another ID.
.cas_date <- function(value) {
  value <- .cas_string(value)
  if (nchar(value, type = "bytes") > 128L) {
    stop("Invalid CAS snapshot date.", call. = FALSE)
  }
  pattern <- paste0(
    "^([0-9]{4}-[0-9]{2}-[0-9]{2})[Tt ]([0-9]{2}:[0-9]{2}):([0-9]{2})",
    "(?:\\.([0-9]+))?([zZ]|[+-][0-9]{2}:[0-9]{2})\\z"
  )
  parts <- regmatches(value, regexec(pattern, value, perl = TRUE))[[1L]]
  if (length(parts) != 6L || as.integer(parts[4L]) > 60L) {
    stop("Invalid CAS snapshot date.", call. = FALSE)
  }
  leap <- identical(parts[4L], "60")
  local <- paste0(parts[2L], "T", parts[3L], ":", if (leap) "59" else parts[4L])
  time <- as.POSIXct(strptime(local, "%Y-%m-%dT%H:%M:%S", tz = "UTC"))
  # Some platforms format years before 1000 without RFC3339's leading zeros.
  utc_prefix <- function(time) {
    year <- as.POSIXlt(time, tz = "UTC")$year + 1900L
    year <- sprintf(if (year < 0L || year > 9999L) "%+05d" else "%04d", year)
    paste0(year, format(time, "-%m-%dT%H:%M:", tz = "UTC"))
  }
  if (
    is.na(time) ||
      paste0(utc_prefix(time), format(time, "%S", tz = "UTC")) != local
  ) {
    stop("Invalid CAS snapshot date.", call. = FALSE)
  }
  zone <- parts[6L]
  if (!zone %in% c("Z", "z")) {
    hours <- as.integer(substr(zone, 2, 3))
    minutes <- as.integer(substr(zone, 5, 6))
    if (hours > 23L || minutes > 59L) {
      stop("Invalid CAS snapshot time zone.", call. = FALSE)
    }
    offset <- 3600 * hours + 60 * minutes
    time <- time + if (startsWith(zone, "+")) -offset else offset
  }
  nanos <- substr(paste0(parts[5L], "000000000"), 1, 9)
  frac <- sub("(000)+$", "", nanos)
  paste0(
    utc_prefix(time),
    if (leap) "60" else format(time, "%S", tz = "UTC"),
    if (nzchar(frac)) paste0(".", frac),
    "Z"
  )
}

.cas_snapshot <- function(version, directories, created_at = NULL) {
  version <- .cas_string(version)
  if (
    !nzchar(version) ||
      nchar(version, type = "bytes") > 256L ||
      grepl("[[:cntrl:]]", version)
  ) {
    stop("Invalid CAS snapshot version.", call. = FALSE)
  }
  result <- list(
    schema = "projcli.tree-snapshot.v1",
    hash_algorithm = "blake3",
    version = version
  )
  if (!is.null(created_at)) {
    result$created_at <- .cas_date(created_at)
  }
  result$directories <- .cas_records(directories, c("label", "tree"), 4096L)
  result
}

.cas_encode <- function(record) {
  json <- jsonlite::toJSON(record, auto_unbox = TRUE)
  # jsonlite optionally escapes the slash in "</", while serde_json leaves it literal.
  bytes <- charToRaw(enc2utf8(gsub("<\\/", "</", json, fixed = TRUE)))
  if (length(bytes) > 16 * 1024^2) {
    stop("CAS metadata byte limit exceeded.", call. = FALSE)
  }
  bytes
}

.cas_identity <- function(record) {
  .cas_derive(record$schema, .cas_encode(record))
}

.cas_decode <- function(bytes, kind, id) {
  if (length(bytes) > 16 * 1024^2) {
    stop("CAS metadata byte limit exceeded.", call. = FALSE)
  }
  json <- rawToChar(bytes)
  Encoding(json) <- "UTF-8"
  if (!validUTF8(json)) {
    stop("Invalid UTF-8 in CAS metadata.", call. = FALSE)
  }
  # jsonlite discards text after an escaped NUL and substitutes lone surrogates.
  # Neither loss is admissible when the parsed text determines the object ID.
  # Skip literal backslashes and well-formed UTF-16 pairs before checking.
  invalid_escape <- paste0(
    r"(\\\\(*SKIP)(*F)|\\u[dD][89a-bA-B][[:xdigit:]]{2}\\u[dD][c-fC-F][[:xdigit:]]{2}(*SKIP)(*F))",
    r"(|\\u(?:0000|[dD][89a-fA-F][[:xdigit:]]{2}))"
  )
  if (grepl(invalid_escape, json, perl = TRUE, useBytes = TRUE)) {
    stop("Invalid Unicode escape in CAS metadata.", call. = FALSE)
  }
  record <- jsonlite::parse_json(json, simplifyVector = FALSE)
  if (kind == "tree") {
    record <- .cas_fields(record, c("schema", "hash_algorithm", "entries"))
    canonical <- .cas_tree(record$entries)
  } else if (kind == "snapshot") {
    fields <- c(
      "schema",
      "hash_algorithm",
      "version",
      intersect(names(record), "created_at"),
      "directories"
    )
    record <- .cas_fields(record, fields)
    canonical <- .cas_snapshot(
      record$version,
      record$directories,
      record$created_at
    )
  } else {
    stop("Unknown CAS metadata kind.", call. = FALSE)
  }
  if (
    !identical(record$schema, canonical$schema) ||
      !identical(record$hash_algorithm, "blake3")
  ) {
    stop("Unsupported CAS schema or hash algorithm.", call. = FALSE)
  }
  if (!identical(.cas_identity(canonical), unname(id))) {
    stop("Corrupt CAS ", kind, " identity: ", id, call. = FALSE)
  }
  canonical
}

.cas_read_record <- function(id, kind, get) {
  path <- get(.cas_key(kind, id))
  info <- fs::file_info(path, follow = FALSE)
  if (!identical(as.character(info$type), "file") || info$size > 16 * 1024^2) {
    stop("Missing, linked or oversized CAS ", kind, ": ", id, call. = FALSE)
  }
  bytes <- readBin(path, "raw", n = as.integer(info$size) + 1L)
  .cas_decode(bytes, kind, id)
}

.cas_put_record <- function(record, kind, put) {
  bytes <- .cas_encode(record)
  id <- .cas_derive(record$schema, bytes)
  path <- tempfile()
  on.exit(unlink(path, expand = FALSE))
  writeBin(bytes, path)
  put(.cas_key(kind, id), path)
  id
}

.cas_snapshot_write <- function(version, roots, put, created_at = NULL) {
  if (!length(roots) || is.null(names(roots))) {
    stop("CAS requires labelled roots.", call. = FALSE)
  }
  directories <- unname(Map(
    function(label, tree) list(label = label, tree = tree),
    names(roots),
    roots
  ))
  .cas_put_record(
    .cas_snapshot(version, directories, created_at),
    "snapshot",
    put
  )
}

.cas_snapshot_read <- function(id, get) {
  .cas_read_record(id, "snapshot", get)
}

# Each occurrence of a reused subtree counts towards the expanded graph limits.
.cas_graph_budget <- function() {
  count <- 0
  size <- 0
  function(prefix, names, depth) {
    count <<- count + length(names)
    size <<- size +
      sum(nchar(names, type = "bytes")) +
      length(names) * nchar(prefix, type = "bytes")
    if (
      depth > 64L ||
        (depth == 64L && length(names) > 0L) ||
        count > 100000L ||
        size > 16 * 1024^2 ||
        any(
          nchar(names, type = "bytes") + nchar(prefix, type = "bytes") > 4096L
        )
    ) {
      stop("CAS expanded graph limit exceeded.", call. = FALSE)
    }
  }
}

.cas_tree_ingest <- function(directory, put, exclude = NULL) {
  budget <- .cas_graph_budget()
  walk <- function(path, prefix, depth) {
    if (
      !identical(
        as.character(fs::file_info(path, follow = FALSE)$type),
        "directory"
      )
    ) {
      stop("Missing or linked CAS source directory: ", path, call. = FALSE)
    }
    entries <- fs::dir_info(path, all = TRUE, follow = FALSE)
    names <- enc2utf8(as.character(fs::path_file(entries$path)))
    if (!is.null(exclude)) {
      relative <- paste0(prefix, names, recycle0 = TRUE)
      keep <- relative %in% .path_filter_spec(relative, exclude)
      entries <- entries[keep, ]
      names <- names[keep]
    }
    .cas_names(names, files = TRUE)
    budget(prefix, names, depth)
    if (!all(entries$type %in% c("file", "directory"))) {
      stop(
        "Unsupported link or special file in CAS source: ",
        path,
        call. = FALSE
      )
    }
    children <- lapply(seq_along(names), function(i) {
      child <- entries$path[[i]]
      name <- names[[i]]
      if (entries$type[[i]] == "directory") {
        return(list(
          name = name,
          kind = "tree",
          hash = walk(child, paste0(prefix, name, "/"), depth + 1L)
        ))
      }
      id <- .cas_hash_file(child)
      put(.cas_key("file", id), child)
      list(name = name, kind = "file", hash = id)
    })
    .cas_put_record(.cas_tree(children), "tree", put)
  }
  walk(directory, "", 0L)
}

# The caller owns the private stage. Return the BLAKE3 digest of each staged
# file after verifying the copy against the tree.
.cas_tree_checkout <- function(id, directory, get, prefetch = NULL) {
  fs::dir_create(directory)
  if (
    as.character(fs::file_info(directory, follow = FALSE)$type) !=
      "directory" ||
      length(fs::dir_ls(directory, all = TRUE))
  ) {
    stop(
      "CAS checkout staging directory must be empty and unlinked.",
      call. = FALSE
    )
  }
  budget <- .cas_graph_budget()
  metadata_size <- 0
  file_size <- 0
  limit <- .size_limit()
  trees <- new.env(parent = emptyenv())
  files <- new.env(parent = emptyenv())
  walk <- function(id, path, prefix, depth) {
    tree <- trees[[id]]
    if (is.null(tree)) {
      tree <- .cas_read_record(id, "tree", get)
      metadata_size <<- metadata_size + length(.cas_encode(tree))
      if (metadata_size > 64 * 1024^2) {
        stop("CAS tree metadata budget exceeded.", call. = FALSE)
      }
      trees[[id]] <- tree
    }
    names <- vapply(tree$entries, `[[`, "", "name")
    budget(prefix, names, depth)
    if (!is.null(prefetch) && length(names)) {
      keys <- vapply(
        tree$entries,
        function(entry) {
          .cas_key(entry$kind, entry$hash)
        },
        ""
      )
      prefetch(unique(keys))
    }
    lapply(tree$entries, function(entry) {
      target <- file.path(path, entry$name)
      if (entry$kind == "tree") {
        if (!dir.create(target)) {
          stop("Cannot create CAS directory: ", target, call. = FALSE)
        }
        walk(entry$hash, target, paste0(prefix, entry$name, "/"), depth + 1L)
      } else {
        source <- files[[entry$hash]] %||% get(.cas_key("file", entry$hash))
        info <- fs::file_info(source, follow = FALSE)
        if (!identical(as.character(info$type), "file")) {
          stop("Missing or linked CAS file object: ", entry$hash, call. = FALSE)
        }
        file_size <<- file_size + as.numeric(info$size)
        if (file_size > limit) {
          stop(.size_limit_message("The restored CAS directory"), call. = FALSE)
        }
        hash <- .cas_copy_hash(source, target)[["blake3"]]
        if (!identical(hash, entry$hash)) {
          stop("Corrupt CAS file object: ", entry$hash, call. = FALSE)
        }
        files[[hash]] <- target
        stats::setNames(hash, paste0(prefix, entry$name))
      }
    })
  }
  .cas_digests(id)
  verified <- unlist(walk(id, directory, "", 0L), use.names = TRUE) %||%
    character()
  invisible(verified[order(names(verified) %||% character(), method = "radix")])
}
