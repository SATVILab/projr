#' @title Set Project Version
#' @rdname projr_version_set
#'
#' @description
#' Updates the `Version` field of `DESCRIPTION` when present. Otherwise,
#' stores the project version in a root `VERSION` file.
#' This is useful in cases where you need to increment the version manually, for example,
#' if a collaborator has pushed changes and you want to manually set your version before merging.
#'
#' @param version A character string specifying the version to set.
#'   It may include a development component (e.g., "1.2.3-dev") or just the stable version (e.g., "1.2.3").
#' @param only_if_exists A logical flag indicating whether to update the `VERSION` file
#'   only if it already exists (`TRUE`) or to create it if it doesn't exist (`FALSE`).
#'   Defaults to `TRUE`.
#'
#' @return Invisibly returns `TRUE` if successful.
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-version-set")
#' dir.create(dir)
#' old_wd <- setwd(dir)
#' writeLines(
#'   c("directories:", "  output:", "    path: _output"),
#'   "_projr.yml"
#' )
#' writeLines("0.1.0", "VERSION")
#'
#' projr_version_set("0.2.0")
#' readLines("VERSION")
#'
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
#' @export
projr_version_set <- function(version, only_if_exists = TRUE) {
  .assert_flag(only_if_exists, TRUE)
  .version_history_check()
  .project_write_path(.path_get(c("DESCRIPTION", "VERSION")))
  .config_state$description <- NULL
  if (!is.null(.version_read_desc())) {
    .version_set_desc(version)
    .version_set_file(version, only_if_exists = only_if_exists)
  } else {
    .version_set_file(version, only_if_exists = FALSE)
  }
  invisible(TRUE)
}

.version_copy_dir <- function(path_dir) {
  # @title Copy Project Version to a Directory
  #
  # @description
  # Copies the current project version to a specified directory
  # by creating or updating
  # a `VERSION` file. This ensures that the specified directory
  # aligns with the project's version.
  #
  # @param path_dir. character.
  # Specifies the directory path to copy the version to.
  .assert_string(path_dir, TRUE)
  .version_get() |>
    .version_set_file(path_dir = path_dir)
}


.version_set_desc <- function(version) {
  .version_check(version)
  desc_file <- .desc_get()
  desc_file[, "Version"] <- .version_v_rm(version)
  write.dcf(desc_file, file = .path_get("DESCRIPTION"))
}

.version_check <- function(version, current = FALSE) {
  if (missing(version)) {
    stop("version must be supplied")
  }
  .assert_string(version, TRUE)
  if (grepl("^v", version)) {
    version <- gsub("^v", "", version)
  }
  .version_format_check(version, current = current)
}

.version_check_error_free <- function(version) {
  tryCatch(
    {
      .version_check(version)
      TRUE
    },
    error = function(e) {
      FALSE
    }
  )
}


.version_set_file <- function(
  version,
  path_dir = NULL,
  only_if_exists = FALSE
) {
  .version_check(version)
  .assert_string(path_dir)
  .assert_flag(only_if_exists)
  version <- version |> .version_v_add()
  path_file <- if (is.null(path_dir)) {
    .path_get("VERSION")
  } else {
    .dir_create(path_dir)
    file.path(path_dir, "VERSION")
  }
  if (!file.exists(path_file) && only_if_exists) {
    return(invisible(FALSE))
  }
  writeLines(version, con = path_file)
  invisible(TRUE)
}

projr_name_get <- function() basename(.path_get())

.version_history_releases <- function() {
  store <- .manifest_project_dir()
  rows <- if (.manifest_store_ready(store)) {
    .manifest_store_index(store)
  } else {
    .manifest_read(.path_get("manifest.csv"))
  }
  legacy <- lapply(.buildlog_legacy_paths, .buildlog_legacy_versions)
  versions <- unique(c(.buildlog_versions(), unlist(legacy), rows$version))
  grep("^v?[0-9]+([.][0-9]+)*$", versions, value = TRUE)
}

# A stable release can parse as a development version under a shorter format.
# Compare the recorded release names before interpreting the current version.
.version_history_check <- function() {
  versions <- .version_history_releases()
  if (!length(versions)) {
    return(invisible(NULL))
  }
  format <- .yml_metadata_get_version_format(NULL)
  .yml_version_format_set_check(format)
  count <- lengths(strsplit(versions, ".", fixed = TRUE))
  if (length(unique(count)) > 1L) {
    stop(
      "Recorded releases use different stable components (",
      paste(versions[!duplicated(count)], collapse = ", "),
      "). No single version format fits this history. Check the build records ",
      "and use the corresponding checkout for each release.",
      call. = FALSE
    )
  }
  if (count[[1L]] != length(.version_format_list_get(NULL)$sep)) {
    stable <- c("major", "major.minor", "major.minor.patch")[count[[1L]]]
    if (is.na(stable)) {
      stop("Unsupported recorded release ", versions[[1L]], call. = FALSE)
    }
    stop(
      "Recorded release ",
      versions[[1L]],
      " uses ",
      stable,
      ". Set settings.version-format to ",
      stable,
      "-dev or keep ",
      "the same stable components with another development suffix. ",
      "The active format ",
      format,
      " would reinterpret this history.",
      call. = FALSE
    )
  }
  invisible(NULL)
}

.version_format_check <- function(version, profile = NULL, current = FALSE) {
  version_format <- .yml_metadata_get_version_format(profile)
  .yml_version_format_set_check(version_format)
  # Only the last separator and development component are optional.
  pattern <- sub("([.-])(dev|1|9000)$", "(\\1\\2)?", version_format)
  pattern <- gsub(".", "[.]", pattern, fixed = TRUE)
  pattern <- gsub("major|minor|patch|dev", "[0-9]+", pattern)
  if (!grepl(paste0("^", pattern, "$"), version)) {
    hint <- "Supply the stable components or change the format in _projr.yml."
    if (current && grepl("^[0-9]+([.][0-9]+)*[.-][0-9]+$", version)) {
      parts <- strsplit(version, "[.-]")[[1L]]
      format <- .version_format_list_get(profile)
      if (length(parts) == length(format$component)) {
        last <- length(parts)
        if (format$component[last] != "dev") {
          parts[last] <- format$component[last]
        }
        selected <- Sys.getenv("PROJR_PROFILE")
        hint <- paste0(
          "In this project",
          if (nzchar(selected)) {
            paste0(
              ", with PROJR_PROFILE set to ",
              encodeString(selected, quote = '"')
            )
          },
          ', run projr::projr_version_set("',
          .version_concat(parts, format$sep),
          '").'
        )
      }
    }
    stop(
      "Version ",
      version,
      " does not match settings.version-format: ",
      version_format,
      ". ",
      hint,
      call. = FALSE
    )
  }
  if (any(as.numeric(strsplit(version, "[.-]")[[1L]]) > .Machine$integer.max)) {
    stop(
      "Version components cannot exceed ",
      .Machine$integer.max,
      call. = FALSE
    )
  }
  invisible(TRUE)
}

.version_initial <- function() {
  switch(length(.version_format_list_get(NULL)$sep), "0", "0.0", "0.0.0")
}

.version_initial_dev <- function() {
  .version_run_onwards_get_dev(
    as.integer(strsplit(.version_initial(), "[.-]")[[1L]]),
    .version_format_list_get(NULL)$sep
  )$desc[["run"]]
}

.version_current_vec_get <- function(dev_force = FALSE, initial = NULL) {
  version <- if (!is.null(initial) && !.version_exists()) {
    initial
  } else {
    .version_read_desc() %||% .version_read_file()
  }
  .version_check(version, current = TRUE)
  version_vec_init <- strsplit(.version_v_rm(version), "[.-]")[[1L]]
  if (dev_force) {
    version_vec_init <- .version_run_onwards_get_dev_append_dev(
      version_vec_init,
      .version_format_list_get(NULL)$sep
    )
  }
  as.integer(version_vec_init)
}

.version_current_vec_get_dev <- function(version_format) {
  if ("dev" == version_format[length(version_format)]) {
    return("1")
  }
  version_format[length(version_format)]
}

.version_read_desc <- function() {
  path <- .path_get("DESCRIPTION")
  bytes <- .config_file_bytes(path)
  if (is.null(bytes)) {
    return(NULL)
  }
  previous <- if (isTRUE(getOption("projr.cache", TRUE))) {
    .config_state$description
  }
  if (identical(previous$path, path) && identical(previous$bytes, bytes)) {
    return(previous$version)
  }
  input <- rawConnection(bytes)
  on.exit(close(input))
  field <- read.dcf(input, fields = "Version")[, "Version"]
  version <- if (length(field) && !is.na(field[[1L]]) && nzchar(field[[1L]])) {
    field[[1L]]
  }
  if (isTRUE(getOption("projr.cache", TRUE))) {
    .config_state$description <- list(
      path = path,
      bytes = bytes,
      version = version
    )
  }
  version
}

.version_read_file <- function() {
  path <- .path_get("VERSION")
  if (!file.exists(path)) {
    stop("VERSION file not found")
  }
  version_file <- readLines(path, warn = FALSE)
  if (length(version_file) == 0) {
    stop("VERSION file is empty")
  }
  version_file <- trimws(version_file[[1]])
  if (is.na(version_file) || version_file == "") {
    stop("VERSION file contains invalid content")
  }
  .version_v_rm(version_file)
}

.version_run_onwards_get <- function(bump_component, initial = NULL) {
  development <- is.null(bump_component) || bump_component == "dev"
  version_orig_vec <- .version_current_vec_get(
    dev_force = !development,
    initial = initial
  )
  version_format_list <- .version_format_list_get(NULL)

  if (development) {
    last <- length(version_orig_vec)
    if (
      !is.null(bump_component) && version_format_list$component[last] == "dev"
    ) {
      version_orig_vec <- .version_run_onwards_get_bump_update_vec(
        version_orig_vec,
        version_format_list$component,
        bump_component
      )
    }
    return(
      .version_run_onwards_get_dev(
        version_orig_vec,
        version_format_list$sep
      )
    )
  }

  .version_run_onwards_get_bump(
    version_orig_vec,
    version_format_list$component,
    version_format_list$sep,
    bump_component
  )
}

.version_run_onwards_get_dev <- function(version_vec, version_format_sep) {
  version_vec <- .version_run_onwards_get_dev_append_dev(
    version_vec,
    version_format_sep
  )
  version <- .version_concat(version_vec, version_format_sep)
  list(
    "desc" = c(
      "run" = version,
      "failure" = version,
      "success" = version
    )
  )
}

.version_run_onwards_get_dev_append_dev <- function(
  version_vec,
  version_format_sep
) {
  if (length(version_vec) == length(version_format_sep) + 1) {
    return(version_vec)
  }
  version_format <- .version_format_list_get(NULL)[["component"]]
  version_dev_append <- .version_current_vec_get_dev(version_format)
  c(version_vec, version_dev_append)
}

.version_concat <- function(version_vec, split_vec) {
  # First check if version_vec is empty before type validation
  if (length(version_vec) == 0) {
    stop("version_vec must have at least one element")
  }

  # Convert numeric to character if needed
  if (is.numeric(version_vec)) {
    version_vec <- as.character(version_vec)
  }

  # Validate input types
  .assert_chr(version_vec, required = TRUE)

  # Special case: single element version (no separators needed)
  if (.is_len_1(version_vec)) {
    return(version_vec)
  }

  # For multi-element versions, validate split_vec
  if (length(split_vec) == 0) {
    stop(
      "split_vec must have at least one element when version_vec has more than one element"
    )
  }
  .assert_chr(split_vec, required = TRUE)

  paste0(
    c("", split_vec[seq_len(length(version_vec) - 1L)]),
    version_vec,
    collapse = ""
  )
}

.version_run_onwards_get_bump <- function(
  version_vec,
  version_format_comp,
  version_format_sep,
  bump_component
) {
  version_update_vec <- .version_run_onwards_get_bump_update_vec(
    version_vec[-length(version_vec)],
    version_format_comp,
    bump_component
  )
  version_failure <- .version_concat(version_vec, version_format_sep)
  version_run <- .version_concat(version_update_vec, version_format_sep)
  version_success <- version_run
  list(
    "desc" = c(
      "run" = version_run,
      "failure" = version_failure,
      "success" = version_success
    )
  )
}

.version_run_onwards_get_bump_update_vec <- function(
  version_vec,
  version_format_comp,
  bump_component
) {
  i <- match(bump_component, version_format_comp)
  if (is.na(i)) {
    stop(
      "Cannot bump ",
      bump_component,
      " because settings.version-format ",
      .yml_metadata_get_version_format(NULL),
      " has no ",
      bump_component,
      " component.",
      call. = FALSE
    )
  }
  if (version_vec[i] == .Machine$integer.max) {
    stop(
      "Cannot bump ",
      bump_component,
      " beyond ",
      .Machine$integer.max,
      call. = FALSE
    )
  }
  version_vec[i] <- version_vec[i] + 1L
  version_vec[seq_along(version_vec) > i] <- 0L
  version_vec
}

#' @title Returns project version
#'
#' @description
#' Returns project version
#'
#' @return Character.
#'
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-version-get")
#' dir.create(dir)
#' old_wd <- setwd(dir)
#' writeLines(
#'   c("directories:", "  output:", "    path: _output"),
#'   "_projr.yml"
#' )
#' writeLines("0.1.0", "VERSION")
#'
#' projr_version_get()
#'
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
#' @export
projr_version_get <- function() {
  .version_get(FALSE)
}

.version_get <- function(dev_force = FALSE) {
  if (!dev_force && !is.null(.pub_state$version)) {
    return(.pub_state$version)
  }
  .version_current_vec_get(dev_force = dev_force) |>
    .version_chr_get()
}

.version_chr_get <- function(version) {
  .version_concat(version, .version_format_list_get(NULL)$sep)
}


.version_bump_dev <- function() {
  .version_bump("dev")
}

.version_bump_major <- function() {
  .version_bump("major")
}
.version_bump_minor <- function() {
  .version_bump("minor")
}
.version_bump_patch <- function() {
  .version_bump("patch")
}

.version_bump <- function(bump_component) {
  version_new <- .version_run_onwards_get(bump_component)$desc[["run"]]
  projr_version_set(version_new)
  version_new
}

.version_comp_min_check <- function(bump_component, version_min) {
  version_comp_vec_min <- .version_comp_vec_min_get(version_min)
  bump_component %in% version_comp_vec_min
}

.version_comp_vec_min_get <- function(version_min) {
  version_vec_possible <- c("major", "minor", "patch")
  switch(
    version_min,
    "any" = version_vec_possible,
    version_vec_possible[seq_len(which(version_vec_possible == version_min))]
  )
}

.version_v_rm <- function(x) {
  # Convert package_version/numeric_version to character
  if (inherits(x, "package_version") || inherits(x, "numeric_version")) {
    x <- as.character(x)
  }
  .assert_string(x, required = TRUE)
  gsub("^v+", "", tolower(x))
}

.version_v_add <- function(x) {
  # Convert package_version/numeric_version to character
  if (inherits(x, "package_version") || inherits(x, "numeric_version")) {
    x <- as.character(x)
  }
  .assert_string(x, required = TRUE)
  x_rm <- .version_v_rm(x)
  paste0("v", x_rm)
}

.version_normalize <- function(version) {
  # Normalize version string for package_version() by padding with .0
  # package_version() requires at least 2 components (major.minor)
  # This function ensures versions have enough components
  .assert_string(version, required = TRUE)

  # Split by . or - to get components (escape - to match literal dash)
  components <- strsplit(version, "[.\\-]")[[1]]

  # package_version() needs at least 2 components
  if (length(components) == 1) {
    components <- c(components, "0")
  }

  # Reconstruct with dots (package_version handles dots)
  paste(components, collapse = ".")
}

.version_get_earliest <- function(x) {
  .assert_chr(x, required = TRUE)
  if (length(x) == 0) {
    stop("x must have at least one element")
  }
  # Apply .version_v_rm to each element and normalize
  x_clean <- vapply(x, .version_v_rm, character(1), USE.NAMES = FALSE)
  x_normalized <- vapply(
    x_clean,
    .version_normalize,
    character(1),
    USE.NAMES = FALSE
  )
  x_normalized |>
    unique() |>
    package_version() |>
    min() |>
    utils::tail(1)
}

.version_append <- function(path) {
  .assert_string(path, required = TRUE)
  run <- .config_run()
  version <- if (is.null(run)) .template_version() else run$version
  file.path(path, version %||% .version_v_add(.version_initial_dev()))
}

.version_exists <- function() {
  file.exists(.path_get("VERSION")) ||
    !is.null(.version_read_desc())
}

.version_get_v <- function(required = TRUE) {
  if (!required && !.version_exists()) {
    return(NULL)
  }
  paste0("v", projr_version_get())
}

.version_get_latest <- function(x) {
  .assert_chr(x, required = TRUE)
  if (length(x) == 0) {
    stop("x must have at least one element")
  }
  # Apply .version_v_rm to each element and normalize
  x_clean <- vapply(x, .version_v_rm, character(1), USE.NAMES = FALSE)
  x_normalized <- vapply(
    x_clean,
    .version_normalize,
    character(1),
    USE.NAMES = FALSE
  )
  x_normalized |>
    unique() |>
    package_version() |>
    max() |>
    utils::tail(1)
}

.version_is_earlier <- function(version_a, version_b) {
  .assert_string(version_a, required = TRUE)
  .assert_string(version_b, required = TRUE)
  version_a_clean <- .version_v_rm(version_a)
  version_b_clean <- .version_v_rm(version_b)
  version_a_normalized <- .version_normalize(version_a_clean)
  version_b_normalized <- .version_normalize(version_b_clean)
  package_version(version_a_normalized) < package_version(version_b_normalized)
}
