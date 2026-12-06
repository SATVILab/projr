# Largest download, and largest unpacked archive, that projr accepts, in
# bytes. PROJR_MAX_DOWNLOAD_SIZE sets it ("50GB", "500MB" or a byte count) or
# removes it ("none"); the default is 20 GB.
.size_limit <- function() {
  value <- trimws(Sys.getenv("PROJR_MAX_DOWNLOAD_SIZE"))
  if (!nzchar(value)) {
    return(20 * 1024^3)
  }
  if (tolower(value) %in% c("none", "inf", "off")) {
    return(Inf)
  }
  .size_parse(value, "PROJR_MAX_DOWNLOAD_SIZE", ", or \"none\"")
}

# Bytes in a size such as "50GB", "500MB" or a byte count.
.size_parse <- function(value, key, other = "") {
  pattern <- "^([0-9]+(\\.[0-9]+)?) *([KMGT]?)B?$"
  if (!.is_string(value) && !.is_number(value)) {
    value <- ""
  }
  value <- trimws(as.character(value))
  if (!grepl(pattern, value, ignore.case = TRUE)) {
    stop(key, " must be a size such as \"50GB\"", other, ".", call. = FALSE)
  }
  number <- as.numeric(sub(pattern, "\\1", value, ignore.case = TRUE))
  unit <- toupper(sub(pattern, "\\3", value, ignore.case = TRUE))
  number * 1024^(match(unit, c("", "K", "M", "G", "T")) - 1L)
}

.size_limit_message <- function(what) {
  limit <- .size_limit()
  paste0(
    what,
    " is larger than projr's size limit (",
    format(structure(limit, class = "object_size"), units = "auto"),
    "). Set PROJR_MAX_DOWNLOAD_SIZE to a larger size, such as \"100GB\", ",
    "or to \"none\" to remove the limit."
  )
}

# Stop before unpacking a ZIP archive whose listed contents (or the listed
# `files` in it) exceed the limit.
.size_check_zip <- function(
  path,
  files = NULL,
  entries = utils::unzip(path, list = TRUE)
) {
  limit <- .size_limit()
  if (!is.finite(limit)) {
    return(invisible(TRUE))
  }
  if (!is.null(files)) {
    entries <- entries[entries$Name %in% files, , drop = FALSE]
  }
  if (sum(as.numeric(entries$Length)) > limit) {
    stop(
      .size_limit_message(paste0("Unpacked, ", basename(path))),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

# Preflight every member before extracting a whole remote archive.
.unzip_remote <- function(path, directory) {
  entries <- utils::unzip(path, list = TRUE)
  .size_check_zip(path, entries = entries)
  paths <- sub("/$", "", entries$Name)
  .path_assert_length(file.path(directory, paths))
  .path_join_remote(directory, paths)
  if (anyDuplicated(paths)) {
    stop("Duplicate member in ZIP archive: ", basename(path), call. = FALSE)
  }
  withCallingHandlers(
    utils::unzip(path, exdir = directory),
    warning = function(w) stop(conditionMessage(w), call. = FALSE)
  )
}

# Run a download, replacing libcurl's error for a file over the limit with
# one that says how to change it.
.size_download <- function(expr, filename) {
  tryCatch(
    expr,
    error = function(e) {
      if (grepl("file size", conditionMessage(e), ignore.case = TRUE)) {
        stop(
          .size_limit_message(paste0("The download of ", filename)),
          call. = FALSE
        )
      }
      stop(e)
    }
  )
}
