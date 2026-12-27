.hash_dir <- function(
  path_dir,
  version = NULL,
  dir_exc = NULL,
  engine = .yml_settings_hash_engine(),
  cores = .yml_settings_hash_cores(),
  algorithm = .yml_settings_hash_algorithm(),
  prefix = TRUE
) {
  .assert_string(path_dir, TRUE)
  .assert_dir_exists(path_dir, TRUE)
  files <- .hash_dir_files(path_dir, dir_exc)
  if (!length(files)) {
    return(.zero_tbl_get_hash())
  }
  out_tbl <- data.frame(
    fn = files,
    version = .version_v_add(version %||% .version_get()),
    hash = .hash_file(
      .hash_path_join(path_dir, files),
      engine = engine,
      cores = cores,
      algorithm = algorithm,
      prefix = prefix
    )
  )
  rownames(out_tbl) <- NULL
  out_tbl
}

# Older R versions try to translate even native filenames in UTF-8 locales.
.hash_path_join <- function(directory, names) {
  if (.Platform$OS.type != "windows" && getRversion() < "4.3.0") {
    return(paste(directory, names, sep = "/", recycle0 = TRUE))
  }
  file.path(directory, names)
}

.hash_dir_files <- function(path_dir, dir_exc = NULL, allow_links = TRUE) {
  if (!allow_links && fs::link_exists(path_dir)) {
    stop("Cannot verify symbolic links in ", path_dir, ".", call. = FALSE)
  }
  if (!dir.exists(path_dir)) {
    return(character())
  }
  root <- as.character(fs::path_real(path_dir))
  if (.Platform$OS.type != "windows" || l10n_info()$`UTF-8`) {
    # One C++ pass lists the tree. It raises `fallback` for links, special
    # files, unusual names and listing errors, which the walker below judges.
    # Literal exclusions are pruned during the pass; a literal match is also a
    # regex match, so pruning never drops a path the walker would keep.
    exc <- gsub("/+$|^\\^", "", dir_exc %||% character())
    literal <- isTRUE(all(grepl("^[A-Za-z0-9 ._/~,@%=#&'-]*$", exc)))
    listing <- tryCatch(
      dir_walk_cpp(
        root,
        if (literal) exc else character(),
        l10n_info()$`UTF-8`
      ),
      error = function(error) NULL
    )
    if (isFALSE(listing$fallback)) {
      files <- listing$files
      if (!is.null(dir_exc)) {
        # Apply the walker's rule: keep a file when neither it nor any of its
        # parent directories matches an exclusion.
        dirs <- listing$dirs
        excluded <- dirs[!dirs %in% .path_filter_spec(dirs, dir_exc)]
        files <- .path_filter_spec(files, dir_exc)
        parent <- files
        inside <- logical(length(files))
        repeat {
          nested <- !inside & grepl("/", parent, fixed = TRUE)
          if (!length(excluded) || !any(nested)) {
            break
          }
          parent[nested] <- sub("/[^/]*$", "", parent[nested])
          inside[nested] <- parent[nested] %in% excluded
        }
        files <- files[!inside]
      }
      files <- sort(files)
      # With collation ties, keep the order from the per-directory listing.
      if (!is.unsorted(files, strictly = TRUE)) {
        return(files)
      }
    }
  }

  # Exclusions prune subtrees, and links and filesystem errors need the
  # original per-directory checks.
  walk <- function(directory, prefix, ancestors) {
    # list.files() silently returns an empty result on a failed listing.
    # dir_map() reports the error and keeps native names before fs normalizes them.
    entries <- as.character(fs::dir_map(directory, identity, all = TRUE))
    # On Windows libuv returns UTF-8, but dir_map() leaves the bytes unmarked.
    if (.Platform$OS.type == "windows") {
      Encoding(entries) <- "UTF-8"
    }
    names <- sort(basename(entries))
    # Only list.files() preserves the historical order of collation ties.
    if (is.unsorted(names, strictly = TRUE)) {
      listed <- list.files(directory, all.files = TRUE, no.. = TRUE)
      if (!setequal(names, listed)) {
        stop(
          "Directory listing changed during scan: ",
          directory,
          call. = FALSE
        )
      }
      names <- listed
    }
    paths <- if (nzchar(prefix)) .hash_path_join(prefix, names) else names
    paths <- .path_filter_spec(paths, dir_exc)
    if (!length(paths)) {
      return(character())
    }
    # fs treats a literal Unix backslash as a separator and could inspect
    # a different file or directory. Check native names after exclusions.
    if (!.is_windows()) {
      unsafe <- grepl("\\", paths, fixed = TRUE, useBytes = TRUE)
      if (any(unsafe)) {
        stop(
          "Cannot verify a filename with a literal backslash: ",
          encodeString(paths[unsafe][[1L]]),
          call. = FALSE
        )
      }
    }
    # Keep basename() from expanding a literal leading tilde to a home path.
    children <- .hash_path_join(
      directory,
      basename(.hash_path_join(".", paths))
    )
    if (.Platform$OS.type != "windows" && l10n_info()$`UTF-8`) {
      # fs converts to UTF-8. Keep native bytes for paths that are already
      # in a UTF-8 locale but contain malformed sequences.
      native <- Encoding(children) == "unknown" & !validUTF8(children)
      Encoding(children[native]) <- "UTF-8"
    }
    types <- as.character(fs::file_info(children, follow = FALSE)$type)
    links <- types == "symlink"
    if (any(links)) {
      if (!allow_links) {
        stop("Cannot verify symbolic links in ", directory, ".", call. = FALSE)
      }
      # Historical manifests include aliases of files inside their directory
      # and skip dangling links. Resolve each alias before following it.
      types[links] <- "missing"
      live <- links & file.exists(children)
      children[live] <- as.character(fs::path_real(children[live]))
      if (any(!.path_within(children[live], root))) {
        stop(
          "Symbolic link leaves the selected directory: ",
          directory,
          call. = FALSE
        )
      }
      types[live] <- as.character(
        fs::file_info(children[live], follow = FALSE)$type
      )
    }
    if (!all(types %in% c("file", "directory", "missing"))) {
      stop("Special file in selected directory: ", directory, call. = FALSE)
    }
    directories <- which(types == "directory")
    if (any(children[directories] %in% ancestors)) {
      stop("Directory link cycle in ", directory, ".", call. = FALSE)
    }
    nested <- lapply(directories, function(i) {
      walk(children[i], paths[i], c(ancestors, children[i]))
    })
    c(paths[types == "file"], unlist(nested, use.names = FALSE))
  }
  sort(walk(root, "", root))
}

.hash_file <- function(
  fn,
  engine = .yml_settings_hash_engine(),
  cores = .yml_settings_hash_cores(),
  algorithm = .yml_settings_hash_algorithm(),
  prefix = TRUE
) {
  if (is.null(fn)) {
    return(character())
  }
  .assert_string(algorithm, TRUE, nm = "algorithm")
  .assert_in(algorithm, c("blake3", "sha256", "md5"), nm = "algorithm")
  if (!length(fn)) {
    out <- character()
    names(out) <- names(fn) %||% fn
    return(out)
  }
  workers <- min(as.integer(cores), length(fn))
  hashes <- if (workers <= 1L || identical(engine, "cpp")) {
    .hash_file_batch(fn, engine, algorithm, threads = workers)
  } else {
    .hash_file_parallel(fn, engine, algorithm, workers)
  }
  if (isTRUE(prefix) && length(hashes)) {
    hashes <- paste0(algorithm, ":", hashes)
  }
  names(hashes) <- names(fn) %||% fn
  hashes
}

# Socket workers on every platform: forked workers (`mclapply()`) are not
# reaped when processx (callr) has replaced the SIGCHLD handler, which delays
# R's exit and makes parallel report that it cannot terminate them.
.hash_file_parallel <- function(fn, engine, algorithm, workers) {
  chunks <- lapply(parallel::splitIndices(length(fn), workers), function(i) {
    fn[i]
  })
  pool <- parallel::makePSOCKcluster(workers)
  on.exit(parallel::stopCluster(pool), add = TRUE)
  parallel::clusterCall(pool, setwd, getwd())
  parallel::clusterCall(pool, .libPaths, .libPaths())
  # Use the exact loaded DLL, including when pkgload is running from source.
  worker <- .hash_file_batch
  environment(worker) <- baseenv()
  dll <- getLoadedDLLs()[["projr"]][["path"]]
  parts <- parallel::parLapply(pool, chunks, worker, engine, algorithm, dll)
  unlist(parts, use.names = FALSE)
}

.hash_file_batch <- function(
  fn,
  engine,
  algorithm = "blake3",
  dll = NULL,
  threads = 1L
) {
  switch(
    engine,
    cpp = {
      paths <- path.expand(fn)
      threads <- as.integer(threads)
      if (is.null(dll)) {
        return(hash_files_cpp(paths, algorithm, threads))
      }
      routine <- getDLLRegisteredRoutines(dyn.load(dll))$.Call[[
        "_projr_hash_files_cpp"
      ]]
      do.call(.Call, list(routine, paths, algorithm, threads))
    },
    legacy = vapply(
      fn,
      digest::digest,
      character(1),
      algo = algorithm,
      file = TRUE,
      serialize = FALSE
    ),
    stop("Unknown hash engine: ", engine, call. = FALSE)
  )
}

.hash_spec_detect <- function(hashes) {
  values <- unname(as.character(hashes))
  values <- values[.hash_is_valid(values)]
  if (!length(values)) {
    return(NULL)
  }
  first <- .hash_spec_one(values[[1L]])
  # A bare MD5 has the empty prefix. Compare formats in one pass without
  # allocating a separate metadata list for every file in the snapshot.
  formats <- sub("[0-9a-f]+$", "", values)
  if (any(formats != formats[[1L]])) {
    return(list(mixed = TRUE, default = first))
  }
  first
}

.hash_is_valid <- function(hashes) {
  grepl(
    "^(blake3:[0-9a-f]{64}|sha256:[0-9a-f]{64}|md5:[0-9a-f]{32}|[0-9a-f]{32})$",
    hashes
  )
}

.hash_spec_one <- function(value) {
  if (!is.character(value) || length(value) != 1L || is.na(value)) {
    return(NULL)
  }
  if (grepl("^blake3:[a-f0-9]{64}$", value)) {
    return(list(algorithm = "blake3", prefix = TRUE))
  }
  if (grepl("^sha256:[a-f0-9]{64}$", value)) {
    return(list(algorithm = "sha256", prefix = TRUE))
  }
  if (grepl("^md5:[a-f0-9]{32}$", value)) {
    return(list(algorithm = "md5", prefix = TRUE))
  }
  if (grepl("^[a-f0-9]{32}$", value)) {
    return(list(algorithm = "md5", prefix = FALSE))
  }
  NULL
}

.zero_tbl_get_hash <- function() {
  out_df <- data.frame(
    fn = character(0),
    version = character(0),
    hash = character(0)
  )
  rownames(out_df) <- NULL
  out_df
}
