# break the specified file into three parts: the top, the projr-managed
# section, and the bottom. The projr-managed section is the content between
# the "Start of projr section" and "End of projr section" comments.
.ignore_path_get_list <- function(path, ignore, override) {
  file_vec <- .ignore_path_read(path)
  ind_vec <- .ignore_path_get_ind(file_vec, path)

  start_end_list <- .ignore_path_get_startend(
    ind_vec[["top"]],
    ind_vec[["bot"]],
    file_vec
  )

  content <- .ignore_path_get_content(
    ind_vec[["top"]],
    ind_vec[["bot"]],
    file_vec
  )

  list(
    start = start_end_list[["start"]],
    content = content,
    end = start_end_list[["end"]]
  )
}

.ignore_path_lines <- function(text, path) {
  if (
    basename(path) == ".gitignore" &&
      grepl("\r(?!\n)", text, perl = TRUE, useBytes = TRUE)
  ) {
    stop(
      "Git cannot separate rules at a bare CR in .gitignore. Convert line endings to LF or CRLF before updating it.",
      call. = FALSE
    )
  }
  strsplit(
    text,
    "(?<=\\n)|(?<=\\r)(?!\\n)",
    perl = TRUE,
    useBytes = TRUE
  )[[1L]]
}

# read the content of the specified file
.ignore_path_read <- function(path) {
  if (!file.exists(path)) {
    return(character(0))
  }
  raw_bytes <- readBin(path, "raw", file.size(path))
  if (any(raw_bytes == as.raw(0))) {
    return(suppressWarnings(readLines(path)))
  }
  bom <- as.raw(c(0xef, 0xbb, 0xbf))
  if (identical(utils::head(raw_bytes, 3L), bom)) {
    raw_bytes <- utils::tail(raw_bytes, -3L)
  }
  if (!length(raw_bytes)) {
    return(character(0))
  }
  text <- rawToChar(raw_bytes)
  lines <- .ignore_path_lines(text, path)
  sub("[\\r\\n]+$", "", lines, perl = TRUE, useBytes = TRUE)
}

# get the indices of the projr-managed section from the specified file
.ignore_path_get_ind <- function(file_vec, path) {
  .ignore_path_get_check(
    match_str_top,
    match_str_bottom,
    file_vec,
    path
  )

  ind_top <- which(grepl(match_str_top, file_vec))
  ind_bot <- which(grepl(match_str_bottom, file_vec))
  if (.is_len_0(ind_top)) {
    ind_top <- NA_integer_
  }
  if (.is_len_0(ind_bot)) {
    ind_bot <- NA_integer_
  }
  c("top" = ind_top, "bot" = ind_bot)
}

# check that the projr-managed section in the specified file is well-formed
.ignore_path_get_check <- function(
  match_str_top,
  match_str_bottom,
  file_vec,
  path
) {
  # Validate that the projr-managed section in .gitignore is well-formed
  ignore_ind_bot <- which(grepl(match_str_bottom, file_vec))
  ignore_ind_top <- which(grepl(match_str_top, file_vec))

  if (
    length(ignore_ind_top) > 1 ||
      length(ignore_ind_bot) > 1
  ) {
    stop(paste0(
      "Multiple projr sections found in ",
      basename(path)
    ))
  }

  found_top <- length(ignore_ind_top) == 1
  found_bottom <- length(ignore_ind_bot) == 1

  if (found_top && !found_bottom) {
    stop(paste0(
      "Found start of projr section but not end in ",
      basename(path)
    ))
  }

  if (!found_top && found_bottom) {
    stop(paste0(
      "Found end of projr section but not start in ",
      basename(path)
    ))
  }

  if (found_top && found_bottom) {
    if (ignore_ind_top > ignore_ind_bot) {
      stop(paste0(
        "Start of projr section found after end in ",
        basename(path)
      ))
    }
  }

  invisible(TRUE)
}

# get lines before and after the projr-managed section
.ignore_path_get_startend <- function(ind_top, ind_bot, file_vec) {
  if (is.na(ind_top)) {
    start <- c(
      file_vec,
      "# Start of projr section: do not edit by hand (update with projr_ignore_auto())"
    )
    end <- "# End of projr section"
  } else {
    start <- file_vec[seq_len(ind_top)]
    end <- file_vec[seq(ind_bot, length(file_vec))]
  }
  list(start = start, end = end)
}

# get lines in the projr-managed section
.ignore_path_get_content <- function(ind_top, ind_bot, file_vec) {
  if (is.na(ind_top)) {
    character(0)
  } else if (ind_top >= ind_bot - 1) {
    # If markers are adjacent or overlapping, there's no content between them
    character(0)
  } else {
    file_vec[seq(ind_top + 1, ind_bot - 1)]
  }
}

# write to the specified file
.ignore_check_git_file <- function(path) {
  if (fs::link_exists(path)) {
    stop(
      "Git does not follow a symbolic link at .gitignore. ",
      "Replace it with a regular file before building.",
      call. = FALSE
    )
  }
}

.ignore_path_write <- function(
  file_vec,
  path,
  refresh_directories = TRUE,
  generated = NULL,
  root = .path_get(),
  remove = NULL
) {
  if (basename(path) == ".gitignore") {
    .ignore_check_git_file(path)
  }
  ignore_file <- basename(path) %in% c(".gitignore", ".Rbuildignore")
  if (
    refresh_directories &&
      ignore_file &&
      (!is.null(generated) || file.exists(.yml_get_path("default")))
  ) {
    file_vec <- .ignore_diryml_update(file_vec, path, generated)
  }
  # A second line in a filename could negate a user's Git ignore rule.
  if (ignore_file && any(grepl("[\r\n]", file_vec, useBytes = TRUE))) {
    stop("Cannot write an ignore rule containing a newline.", call. = FALSE)
  }
  # Keep the unchanged lines byte-for-byte, including their original line endings.
  exists <- file.exists(path)
  original <- if (exists) readBin(path, "raw", file.size(path)) else raw()
  if (any(original == as.raw(0))) {
    stop(
      path,
      " contains a NUL byte. Check the file encoding before updating its rules.",
      call. = FALSE
    )
  }
  bom <- as.raw(c(0xef, 0xbb, 0xbf))
  has_bom <- identical(utils::head(original, 3L), bom)
  text <- rawToChar(if (has_bom) utils::tail(original, -3L) else original)
  lines <- .ignore_path_lines(text, path)
  old <- sub("[\\r\\n]+$", "", lines, perl = TRUE, useBytes = TRUE)
  endings <- sub("^[^\\r\\n]*", "", lines, perl = TRUE, useBytes = TRUE)
  eol <- if (any(nzchar(endings))) endings[which(nzchar(endings))[1L]] else "\n"
  result <- paste0(file_vec, eol, recycle0 = TRUE)
  common_start <- function(a, b) {
    n <- min(length(a), length(b))
    match(FALSE, a[seq_len(n)] == b[seq_len(n)], nomatch = n + 1L) - 1L
  }
  first <- common_start(old, file_vec)
  last <- min(
    common_start(rev(old), rev(file_vec)),
    length(file_vec) - first,
    length(old) - first
  )
  result[seq_len(first)] <- utils::head(lines, first)
  if (last) {
    result[seq.int(length(result) - last + 1L, length(result))] <- utils::tail(
      lines,
      last
    )
  }
  # A directory refresh and appended exceptions can move the manual tail
  # away from both ends. Align it on the managed block's end marker.
  old_end <- grep(match_str_bottom, old, useBytes = TRUE)
  new_end <- grep(match_str_bottom, file_vec, useBytes = TRUE)
  if (length(old_end) == 1L && length(new_end) == 1L) {
    from <- old_end:length(old)
    to <- from - old_end + new_end
    if (max(to) < length(file_vec) && identical(old[from], file_vec[to])) {
      keep <- nzchar(endings[from])
      result[to[keep]] <- lines[from[keep]]
    }
  }
  if (first && first < length(result) && endings[first] == "") {
    result[first] <- paste0(result[first], eol)
  }
  if (!is.null(remove)) {
    # Duplicate rules may surround unrelated lines with different endings.
    if (!identical(old, file_vec)) {
      stop("Ignore rules changed before removal.", call. = FALSE)
    }
    result <- lines[!remove]
  }
  bytes <- c(if (has_bom) bom, charToRaw(paste0(result, collapse = "")))

  if (exists && identical(bytes, original)) {
    return(invisible(path))
  }

  .project_write_path(path, root)
  target <- if (exists) fs::path_real(path) else path
  tmp <- tempfile(".projr-ignore-", tmpdir = dirname(target))
  on.exit(unlink(tmp))
  writeBin(bytes, tmp)
  if (exists) {
    Sys.chmod(tmp, file.info(target)$mode, use_umask = FALSE)
  }
  fs::file_move(tmp, target)
  invisible(path)
}

match_str_top <- "^# Start of projr section(:.*)?[[:blank:]]*$"
match_str_bottom <- "^# End of projr section[[:blank:]]*$"
