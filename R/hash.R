.hash_dir <- function(
  path_dir,
  version = NULL,
  dir_exc = NULL,
  engine = .yml_settings_hash_engine(),
  cores = .yml_settings_hash_cores()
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
    hash = .hash_file(file.path(path_dir, files), engine, cores)
  )
  rownames(out_tbl) <- NULL
  out_tbl
}

.hash_dir_files <- function(path_dir, dir_exc = NULL, allow_links = TRUE) {
  if (!allow_links && fs::link_exists(path_dir)) {
    stop("Cannot verify symbolic links in ", path_dir, ".", call. = FALSE)
  }
  if (!dir.exists(path_dir)) {
    return(character())
  }
  root <- as.character(fs::path_real(path_dir))
  walk <- function(directory, prefix, ancestors) {
    names <- list.files(directory, all.files = TRUE, no.. = TRUE)
    paths <- if (nzchar(prefix)) file.path(prefix, names) else names
    paths <- .path_filter_spec(paths, dir_exc)
    if (!length(paths)) {
      return(character())
    }
    children <- file.path(directory, basename(paths))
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
  cores = .yml_settings_hash_cores()
) {
  if (is.null(fn)) {
    return(character())
  }
  workers <- min(cores, length(fn))
  hashes <- if (workers <= 1L) {
    .hash_file_batch(fn, engine)
  } else {
    chunks <- lapply(parallel::splitIndices(length(fn), workers), function(i) {
      fn[i]
    })
    if (.Platform$OS.type == "windows") {
      pool <- parallel::makePSOCKcluster(workers)
      on.exit(parallel::stopCluster(pool), add = TRUE)
      parallel::clusterCall(pool, setwd, getwd())
      parallel::clusterCall(pool, .libPaths, .libPaths())
      # Use the exact loaded DLL, including when pkgload is running from source.
      worker <- .hash_file_batch
      environment(worker) <- baseenv()
      dll <- getLoadedDLLs()[["projr"]][["path"]]
      parts <- parallel::parLapply(pool, chunks, worker, engine, dll)
    } else {
      parts <- parallel::mclapply(
        chunks,
        function(paths) {
          tryCatch(.hash_file_batch(paths, engine), error = identity)
        },
        mc.cores = workers,
        mc.set.seed = FALSE
      )
      for (part in parts) {
        if (inherits(part, "error")) {
          stop(part)
        }
        if (!is.character(part) || inherits(part, "try-error")) {
          stop(
            "A file hashing worker exited without returning hashes.",
            call. = FALSE
          )
        }
      }
    }
    unlist(parts, use.names = FALSE)
  }
  names(hashes) <- names(fn) %||% fn
  hashes
}

.hash_file_batch <- function(fn, engine, dll = NULL) {
  switch(
    engine,
    cpp = {
      paths <- path.expand(fn)
      if (is.null(dll)) {
        return(hash_files_cpp(paths))
      }
      routine <- getDLLRegisteredRoutines(dyn.load(dll))$.Call[[
        "_projr_hash_files_cpp"
      ]]
      do.call(.Call, list(routine, paths))
    },
    legacy = vapply(
      fn,
      digest::digest,
      character(1),
      algo = "md5",
      file = TRUE,
      serialize = FALSE
    ),
    stop("Unknown hash engine: ", engine, call. = FALSE)
  )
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
