# The store contains only immutable file copies. Associations with builds and
# source versions belong to the checkout, even when the store is external.
.content_cache_subtree <- ".projr/cache"
.content_cache_subtrees <- c(
  .content_cache_subtree,
  "content",
  ".projr/content/cache"
)

.content_cache_default <- function(profile = NULL) {
  settings <- .yml_get(profile)[["settings"]]
  if ("cache-content" %in% names(settings)) {
    .assert_flag(
      settings[["cache-content"]],
      TRUE,
      nm = "settings.cache-content"
    )
  }
  isTRUE(settings[["cache-content"]])
}

.content_cache_enabled <- function(labels, profile = NULL) {
  directories <- .yml_dir_get(profile)
  default <- .content_cache_default(profile)
  stats::setNames(
    vapply(
      labels,
      function(label) {
        directory <- directories[[label]]
        if ("cache" %in% names(directory)) {
          .assert_flag(
            directory[["cache"]],
            TRUE,
            nm = paste0("directories.", label, ".cache")
          )
          return(default && directory[["cache"]])
        }
        default
      },
      logical(1)
    ),
    labels
  )
}

.content_cache_label <- function(directories) {
  for (label in names(directories)) {
    .yml_dir_check_cache_flag(directories[[label]], label, "cache-store")
  }
  selected <- .yml_dir_check_cache_single(directories, "cache-store")
  if (length(selected)) selected[[1L]]
}

.content_cache_root <- function(
  profile = NULL,
  directories = .yml_dir_get(profile)
) {
  label <- .content_cache_label(directories)
  if (!.content_cache_default(profile)) {
    return(NULL)
  }
  root <- as.character(.path_get())
  if (is.null(label)) {
    return(.path_join_remote(root, .content_cache_subtree))
  }
  path <- .path_resolve_root(.yml_dir_get_path(label, profile))
  path <- .path_resolve_links(as.character(fs::path_abs(path)))
  if (
    .path_within(root, path) ||
      any(.path_within(
        path,
        file.path(root, c(".git", "_projr", "renv"))
      )) ||
      .path_within(path, file.path(root, ".projr"))
  ) {
    stop(
      "Content cache location overlaps protected project state: ",
      path,
      call. = FALSE
    )
  }
  .path_join_remote(path, .content_cache_subtree)
}

.content_cache_state <- function() {
  root <- as.character(.path_get())
  path <- ".projr/source/content-cache"
  .content_cache_check_path(root, path)
}

.content_cache_roots <- function(
  profile = NULL,
  active = .content_cache_root(profile)
) {
  if (is.null(.path_project_root(required = FALSE))) {
    return(character())
  }
  # Remember old locations across config/profile changes so an ordinary clean
  # cannot erase a store previously used by this checkout.
  state <- file.path(.content_cache_state(), "locations")
  paths <- list.files(state, pattern = "^[a-f0-9]{64}$", full.names = TRUE)
  old <- vapply(
    paths,
    function(file) {
      .path_check_no_links(
        dirname(state),
        file.path("locations", basename(file))
      )
      path <- jsonlite::read_json(file)
      if (
        !.is_string(path) ||
          !any(endsWith(path, paste0("/", .content_cache_subtrees))) ||
          !fs::is_absolute_path(path) ||
          basename(file) != .stage_digest(path)
      ) {
        stop("Invalid content cache location record: ", file, call. = FALSE)
      }
      path
    },
    ""
  )
  unique(vapply(
    c(active, unname(old)),
    .path_resolve_links,
    "",
    allow_broken = TRUE
  ))
}

# A directory can contain the managed child alongside ordinary files. Any
# deeper overlap is ambiguous and must fail before modifying the directory.
.content_cache_protect <- function(
  path,
  allow_parent = FALSE,
  stores = .content_cache_roots()
) {
  path <- .path_resolve_links(
    as.character(fs::path_abs(path)),
    allow_broken = TRUE
  )
  # A producer or another checkout can expose an already initialized store
  # without the current checkout having a location record for it.
  for (child in file.path(
    path,
    .content_cache_subtrees
  )) {
    if (.content_cache_has_format(child)) {
      stores <- unique(c(stores, .path_resolve_links(child)))
    }
  }
  parent <- path
  repeat {
    if (
      any(endsWith(parent, paste0("/", .content_cache_subtrees))) &&
        .content_cache_has_format(parent)
    ) {
      stores <- unique(c(stores, parent))
    }
    next_parent <- dirname(parent)
    if (identical(next_parent, parent)) {
      break
    }
    parent <- next_parent
  }
  staging <- NULL
  if (allow_parent) {
    # A different checkout or inactive profile may own staging deeper
    # in this tree. Replacing a parent would discard their work.
    nested <- setdiff(.path_marker_roots(path, .staging_subtree), path)
    if (length(nested)) {
      stop(
        "Directory ",
        path,
        " contains nested build staging at ",
        file.path(nested[[1L]], .staging_subtree),
        ". Choose a separate directory.",
        call. = FALSE
      )
    }
    if (file.exists(file.path(path, .staging_subtree))) {
      staging <- .staging_subtree
    }
  }
  if (!length(stores)) {
    return(staging)
  }
  overlap <- .path_within(path, stores) | .path_within(stores, path)
  if (!any(overlap)) {
    return(staging)
  }
  stores <- stores[overlap]
  if (allow_parent && all(.path_within(stores, path))) {
    relative <- as.character(fs::path_rel(stores, path))
    if (
      length(relative) == 1L &&
        tolower(relative) %in% .content_cache_subtrees
    ) {
      return(c(relative, staging))
    }
  }
  stop("Directory overlaps the managed content cache: ", path, call. = FALSE)
}

.content_cache_check_dirs <- function(profile, directories) {
  active <- .content_cache_root(profile, directories)
  stores <- .content_cache_roots(profile, active)
  if (!length(stores)) {
    return(invisible(NULL))
  }
  for (label in names(directories)) {
    path <- .path_resolve_root(.yml_dir_get_path(label, profile))
    if (
      identical(as.character(fs::path_abs(path)), as.character(.path_get())) &&
        identical(label, "docs")
    ) {
      next
    }
    .content_cache_protect(
      path,
      .yml_dir_label_class_detect_cache(label),
      stores
    )
  }
  build <- .path_resolve_root(.dir_get_build_root(profile))
  .content_cache_protect(build, stores = stores)
  invisible(NULL)
}

.content_cache_ignore <- function() {
  root <- .path_get()
  stores <- .content_cache_roots()
  inside <- stores[.path_within(stores, root)]
  if (!length(stores)) {
    return(invisible(NULL))
  }
  paths <- as.character(fs::path_rel(inside, root))
  rules <- vapply(paths, .ignore_directory_pattern, "", type = "git")
  .ignore_auto_file_git(c("/.projr/source/content-cache/", rules))
  if (length(paths)) {
    rules <- vapply(paths, .ignore_directory_pattern, "", type = "rbuild")
    .ignore_auto_path_add(rules, .path_get(".Rbuildignore"))
  }
}

.content_cache_atomic <- function(path, write) {
  fs::dir_create(dirname(path), mode = "0700")
  stage <- tempfile(".projr-content-", tmpdir = dirname(path))
  on.exit(unlink(stage, expand = FALSE))
  write(stage)
  if (!file.rename(stage, path)) {
    stop("Could not save content cache file: ", path, call. = FALSE)
  }
}

.content_cache_put <- function(root, path, files, approved = FALSE) {
  if (is.null(root)) {
    return(invisible(NULL))
  }
  if (!approved) {
    .path_write_require(root, "write content cache files in")
  }
  .content_cache_check_path(root)
  fs::dir_create(root, mode = "0700")
  lockpath <- .content_cache_check_path(root, ".lock")
  lock <- filelock::lock(lockpath)
  on.exit(filelock::unlock(lock))
  format <- .content_cache_check_path(root, "FORMAT")
  if (!file.exists(format)) {
    if (
      length(setdiff(list.files(root, all.files = TRUE, no.. = TRUE), ".lock"))
    ) {
      stop("Content cache directory is already in use: ", root, call. = FALSE)
    }
    .content_cache_atomic(format, function(path) {
      writeLines("projr-content-v1", path)
    })
  }
  .content_cache_check_format(root)
  state <- .content_cache_state()
  for (directory in c(root, state)) {
    ignore <- .content_cache_check_path(directory, ".gitignore")
    if (!file.exists(ignore)) {
      .content_cache_atomic(ignore, function(path) writeLines("*", path))
    }
  }
  location <- .content_cache_check_path(
    state,
    file.path("locations", .stage_digest(root))
  )
  if (!file.exists(location)) {
    .content_cache_atomic(location, function(path) {
      jsonlite::write_json(root, path, auto_unbox = TRUE)
    })
  }
  indices <- which(!duplicated(unname(files)))
  for (i in indices) {
    object <- .content_cache_object(root, files[[i]])
    if (.content_cache_matches(object, files[[i]])) {
      next
    }
    .content_cache_atomic(object, function(stage) {
      fs::file_copy(.content_cache_check_path(path, names(files)[i]), stage)
      if (!.content_cache_matches(stage, files[[i]])) {
        stop("Input changed while caching: ", names(files)[i], call. = FALSE)
      }
    })
  }
  invisible(TRUE)
}

.content_cache_check_format <- function(root) {
  .content_cache_check_path(root, "FORMAT")
  if (!.content_cache_has_format(root)) {
    stop("Invalid content cache at ", root, call. = FALSE)
  }
}

.content_cache_has_format <- function(root) {
  format <- file.path(root, "FORMAT")
  !fs::link_exists(root) &&
    fs::is_file(format, follow = FALSE) &&
    tryCatch(
      identical(readLines(format, n = 2L, warn = FALSE), "projr-content-v1"),
      error = function(e) FALSE
    )
}

.content_cache_object <- function(root, hash) {
  spec <- .hash_spec_one(hash)
  if (is.null(spec)) {
    stop("Invalid content cache hash.", call. = FALSE)
  }
  digest <- sub("^[a-z0-9]+:", "", hash)
  .content_cache_check_path(
    root,
    file.path(
      "objects",
      spec$algorithm,
      substr(digest, 1L, 2L),
      substring(digest, 3L)
    )
  )
}

.content_cache_matches <- function(path, hash) {
  if (!fs::is_file(path, follow = FALSE)) {
    return(FALSE)
  }
  spec <- .hash_spec_one(hash)
  identical(
    unname(.hash_file(
      path,
      engine = "legacy",
      cores = 1L,
      algorithm = spec$algorithm,
      prefix = spec$prefix
    )),
    hash
  )
}

.content_cache_check_path <- function(root, paths = character()) {
  class <- "projr_content_cache_unsafe"
  if (length(paths)) {
    .path_join_remote(root, paths, class = class)
  } else {
    .path_check_no_links(root, class = class)
  }
}

.content_cache_try <- function(code, fallback) {
  tryCatch(
    code,
    error = function(e) {
      if (inherits(e, "projr_content_cache_unsafe")) {
        stop(e)
      }
      fallback(e)
    }
  )
}

.content_cache_retain <- function(root, path, files) {
  .path_write_require(root, "write content cache files in")
  .content_cache_try(
    .content_cache_put(root, path, files, approved = TRUE),
    function(e) {
      .cli_info(
        "Could not retain verified files in the content cache ({conditionMessage(e)})."
      )
      FALSE
    }
  )
}

.content_cache_stage <- function(root, dest, files, dirs = NULL, tree = NULL) {
  missing <- .content_cache_try(
    .content_cache_materialize(root, dest, files, dirs, tree),
    function(e) {
      .cli_info(
        "Content cache unavailable ({conditionMessage(e)})."
      )
      c(names(files), if (!length(files)) "<directory tree>")
    }
  )
  if (length(missing)) {
    paths <- paste(utils::head(missing, 5L), collapse = ", ")
    suffix <- if (length(missing) > 5L) " and other paths" else ""
    .cli_info(
      "Cache missing or corrupt for {paths}{suffix}. Trying the archive."
    )
  }
  missing
}

# Return affected relative paths for a miss. The caller owns a private stage.
.content_cache_materialize <- function(
  root,
  dest,
  files,
  dirs = NULL,
  tree = NULL
) {
  .content_cache_check_path(root, "FORMAT")
  objects <- vapply(files, function(hash) .content_cache_object(root, hash), "")
  if (length(files)) {
    if (!file.exists(file.path(root, "FORMAT"))) {
      return(names(files))
    }
    .content_cache_check_format(root)
  }
  .path_assert_length(file.path(dest, c(dirs, names(files))))
  .content_cache_check_path(dest, dirs)
  fd <- fs::dir_create(dest)
  missing <- !fs::is_file(objects, follow = FALSE)
  if (any(missing)) {
    present <- which(!missing & !duplicated(objects))
    corrupt <- vapply(
      present,
      function(i) {
        !.content_cache_matches(objects[[i]], files[[i]])
      },
      logical(1)
    )
    return(names(files)[missing | objects %in% objects[present[corrupt]]])
  }
  if (length(files)) {
    targets <- .content_cache_check_path(fd, names(files))
    fs::dir_create(unique(dirname(targets)))
    fs::file_copy(objects, targets)
  }
  if (length(dirs)) {
    fs::dir_create(.content_cache_check_path(fd, dirs))
  }
  actual <- .restore_build_hashes(fd, expected = files)
  wrong <- names(files)[
    is.na(actual[names(files)]) | actual[names(files)] != files
  ]
  if (
    !length(wrong) &&
      !is.null(tree) &&
      !identical(.cas_tree_ingest(fd, function(key, path) NULL), tree)
  ) {
    return("<directory tree>")
  }
  wrong
}

.content_cache_record <- function(kind, key) {
  if (is.null(key)) {
    return(NULL)
  }
  .content_cache_check_path(
    .content_cache_state(),
    file.path(kind, paste0(key, ".json"))
  )
}

.content_cache_record_write <- function(path, value) {
  if (!is.null(path)) {
    .content_cache_try(
      .content_cache_atomic(path, function(stage) {
        jsonlite::write_json(value, stage, auto_unbox = TRUE, null = "null")
      }),
      function(e) {
        .cli_info(
          "Could not save the content cache record ({conditionMessage(e)})."
        )
      }
    )
  }
}

.content_cache_record_read <- function(path) {
  if (is.null(path) || !file.exists(path)) {
    return(NULL)
  }
  tryCatch(.content_cache_record_decode(path), error = function(e) NULL)
}

.content_cache_record_decode <- function(path) {
  value <- jsonlite::read_json(path)
  files <- unlist(value$files) %||% character()
  value$files <- if (length(files)) {
    .restore_build_files(data.frame(
      fn = names(files) %||% "",
      hash = unname(files)
    ))
  } else {
    files
  }
  value$directories <- unlist(value$directories, use.names = FALSE) %||%
    character()
  if (!is.null(value$tree)) {
    .cas_digests(value$tree)
  }
  value
}

.content_cache_error <- function(e, misses) {
  if (!length(misses)) {
    stop(e)
  }
  details <- vapply(
    names(misses),
    function(label) {
      paths <- misses[[label]]
      paste0(
        label,
        ": ",
        paste(utils::head(paths, 5L), collapse = ", "),
        if (length(paths) > 5L) paste0(" (and ", length(paths) - 5L, " more)")
      )
    },
    ""
  )
  stop(
    "Content cache missing or corrupt for ",
    paste(details, collapse = "; "),
    ". Archive fallback failed: ",
    conditionMessage(e),
    call. = FALSE
  )
}

.content_cache_source_write <- function(root, record, stage, files, plan) {
  if (!isTRUE(.content_cache_retain(root, stage, files))) {
    return(invisible(NULL))
  }
  # Bind the verified directory shape separately from the flat file list.
  # Filtered selections use the shape of their materialized subset.
  shape <- if (isTRUE(plan$cas)) {
    .stage_digest(as.list(plan$directories %||% character()))
  }
  .content_cache_record_write(
    record,
    list(
      files = as.list(files),
      snapshot = plan$snapshot,
      label_snapshot = plan$label_snapshot,
      cas = isTRUE(plan$cas),
      directories = as.list(plan$directories),
      shape = shape,
      tree = if (isTRUE(plan$cas) && is.null(plan$selection)) plan$snapshot
    )
  )
}

.content_cache_check_payload <- function(
  path,
  reserved,
  description = "content cache directory",
  destination = NULL
) {
  if (length(reserved) > 1L) {
    for (entry in reserved) {
      .content_cache_check_payload(path, entry, description, destination)
    }
    return(invisible(NULL))
  }
  if (identical(reserved, .staging_subtree)) {
    description <- "build staging directory"
  }
  if (!length(reserved) || !dir.exists(path)) {
    return(invisible(NULL))
  }
  .path_check_no_links(path, reserved)
  parts <- strsplit(reserved, "/", fixed = TRUE)[[1L]]
  for (part in utils::head(parts, -1L)) {
    if (!is.null(destination)) {
      archived <- list.files(path, all.files = TRUE, no.. = TRUE)
      actual <- list.files(destination, all.files = TRUE, no.. = TRUE)
      aliases <- setdiff(archived[tolower(archived) == tolower(part)], actual)
      conflicts <- aliases[fs::dir_exists(file.path(destination, aliases))]
      destination <- file.path(destination, part)
      if (length(conflicts)) {
        stop(
          "Snapshot entry ",
          conflicts[[1L]],
          " conflicts with the casing of ",
          "a parent of the reserved ",
          description,
          ": ",
          destination,
          call. = FALSE
        )
      }
    }
    path <- file.path(path, part)
    if (file.exists(path) && !dir.exists(path)) {
      stop(
        "Snapshot obstructs the reserved ",
        description,
        ": ",
        path,
        call. = FALSE
      )
    }
  }
  target <- file.path(path, utils::tail(parts, 1L))
  if (file.exists(target)) {
    stop(
      "Snapshot includes the reserved ",
      description,
      ": ",
      target,
      call. = FALSE
    )
  }
}

.content_cache_entries <- function(path, reserved) {
  if (!dir.exists(path)) {
    return(character())
  }
  top <- list.files(path, all.files = TRUE, no.. = TRUE)
  if (!length(reserved)) {
    return(top)
  }
  .path_check_no_links(path, reserved)
  child <- sub("/.*$", "", reserved)
  # Resolve every spelling against the original entries before walking a child.
  disk_child <- vapply(
    unique(child),
    function(entry) {
      if (!entry %in% top && fs::file_exists(file.path(path, entry))) {
        alternative <- top[tolower(top) == tolower(entry)]
        if (length(alternative) == 1L) {
          return(alternative)
        }
      }
      entry
    },
    character(1L)
  )[child]
  top <- setdiff(top, disk_child)
  for (entry in unique(disk_child)) {
    selected <- disk_child == entry
    if (!any(reserved[selected] == child[selected])) {
      nested <- .content_cache_entries(
        file.path(path, entry),
        substring(reserved[selected], nchar(child[selected]) + 2L)
      )
      top <- c(top, file.path(entry, nested))
    }
  }
  top
}
