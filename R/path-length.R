# Path length
# ===========
#
# Without long-path support, Windows rejects a file path of 260 characters or
# more (259 usable, as the limit counts the terminating null) and a directory
# path of 248 or more (room is kept for an 8.3 file name). Check planned file
# paths before writing, so a restore, fetch or extraction stops with a clear
# message instead of a low-level error partway through.

# Stop if a planned file, or the directory holding it, is too long.
.path_assert_length <- function(paths) {
  if (!length(paths)) {
    return(invisible(TRUE))
  }
  if (.path_long_ok()) {
    # A Unix path can be truncated during expansion. Measure the literal
    # names first so distinct transfer targets cannot collapse to one path.
    if (.Platform$OS.type != "windows") {
      limit <- path_byte_limit_cpp()
      longest <- max(nchar(paths, type = "bytes"), 0L, na.rm = TRUE)
      if (longest >= limit) {
        stop(
          "Planned path exceeds the host path limit of ",
          limit - 1L,
          " usable bytes. The longest path has ",
          longest,
          " bytes. Shorten the directory or file names.",
          call. = FALSE
        )
      }
    }
    return(invisible(TRUE))
  }
  # fs refuses paths at the limit on Windows, so make them absolute with base R.
  paths <- gsub("\\", "/", path.expand(as.character(paths)), fixed = TRUE)
  relative <- !grepl("^([A-Za-z]:)?/", paths)
  paths[relative] <- file.path(
    gsub("\\", "/", getwd(), fixed = TRUE),
    paths[relative]
  )
  # base::dirname() rejects paths >= 260 chars on Windows R < 4.2.
  parents <- unique(sub("/[^/]+$", "", sub("/+$", "", paths)))
  over <- c(paths[nchar(paths) >= 260L], parents[nchar(parents) >= 248L])
  if (!length(over)) {
    return(invisible(TRUE))
  }
  longest <- over[which.max(nchar(over))]
  stop(
    length(over),
    " planned path(s) exceed Windows' path limit (260 characters for a ",
    "file, 248 for a folder). The longest has ",
    nchar(longest),
    " characters:\n",
    longest,
    "\nMove the project to a shorter location, or enable long paths: set ",
    "LongPathsEnabled to 1 under ",
    "HKLM\\SYSTEM\\CurrentControlSet\\Control\\FileSystem (R >= 4.2) and run ",
    "`git config --global core.longpaths true`. ",
    "PROJR_CHECK_PATH_LENGTH=FALSE skips this check.",
    call. = FALSE
  )
}

# Whether this R session can use long paths.
.path_long_ok <- function() {
  if (
    !.is_windows() || toupper(Sys.getenv("PROJR_CHECK_PATH_LENGTH")) == "FALSE"
  ) {
    return(TRUE)
  }
  getRversion() >= "4.2.0" && .path_long_registry()
}

# An unreadable setting counts as disabled.
.path_long_registry <- function() {
  isTRUE(tryCatch(
    # readRegistry() exists only on Windows.
    suppressWarnings(getExportedValue("utils", "readRegistry")(
      "SYSTEM\\CurrentControlSet\\Control\\FileSystem",
      hive = "HLM"
    ))$LongPathsEnabled ==
      1L,
    error = function(e) FALSE
  ))
}
