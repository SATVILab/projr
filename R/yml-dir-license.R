#' Set license for a directory
#'
#' @description
#' Set license configuration for a specific directory label in `_projr.yml`.
#' Licenses are automatically generated during builds.
#'
#' @param type character.
#' License type. Supported types: "CC-BY", "CC0", "Apache-2.0", "MIT", "Proprietary".
#' Common variations are also accepted (e.g., "ccby", "apache", "mit").
#'
#' @param label character.
#' Directory label (e.g., "output", "raw-data", "docs", "cache").
#'
#' @param authors character vector.
#' Authors or copyright holders. If `NULL`, projr uses literal `person()` records
#' in `Authors@R` from DESCRIPTION, or `"Project Authors"` when unavailable.
#'
#' @param year integer.
#' Copyright year. If NULL, uses current year.
#'
#' @param profile character.
#' Profile to use. Default is "default".
#'
#' @return
#' Invisible TRUE if license was set successfully.
#'
#' @export
#'
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-license-set")
#' dir.create(dir)
#' old_wd <- setwd(dir)
#' writeLines(
#'   c(
#'     "directories:",
#'     "  raw-data:",
#'     "    path: _raw_data",
#'     "  output:",
#'     "    path: _output"
#'   ),
#'   "_projr.yml"
#' )
#'
#' # Simple format: just the licence type
#' projr_yml_dir_license_set("CC-BY", "output")
#'
#' # Full format with authors and year
#' projr_yml_dir_license_set(
#'   "MIT",
#'   "raw-data",
#'   authors = c("Jane Doe", "John Smith"),
#'   year = 2024
#' )
#' projr_yml_dir_license_get("raw-data")
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_yml_dir_license_set <- function(
  type,
  label,
  authors = NULL,
  year = NULL,
  profile = "default"
) {
  .assert_string(type, TRUE)
  .assert_string(label, TRUE)
  .assert_chr(authors)
  .assert_number(year)
  .assert_string(profile)

  # Validate license type
  type <- .license_type_normalize(type)

  # Create license config
  if (is.null(authors) && is.null(year)) {
    # Simple format
    license_config <- type
  } else {
    # Full format
    license_config <- list(type = type)
    if (!is.null(authors)) {
      license_config[["authors"]] <- authors
    }
    if (!is.null(year)) {
      license_config[["year"]] <- year
    }
  }

  # Set in yml
  .yml_dir_set_license(license_config, label, profile)

  invisible(TRUE)
}

#' Get license configuration for a directory
#'
#' @description
#' Get license configuration for a specific directory label from `_projr.yml`.
#'
#' @param label character.
#' Directory label (e.g., "output", "raw-data", "docs", "cache").
#'
#' @param profile character.
#' Profile to use. Default is "default".
#'
#' @return
#' License configuration (character or list) or NULL if no license is configured.
#'
#' @export
#'
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-license-get")
#' dir.create(dir)
#' old_wd <- setwd(dir)
#' writeLines(
#'   c(
#'     "directories:",
#'     "  output:",
#'     "    path: _output"
#'   ),
#'   "_projr.yml"
#' )
#'
#' projr_yml_dir_license_set("CC-BY", "output")
#' projr_yml_dir_license_get("output")
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_yml_dir_license_get <- function(label, profile = "default") {
  .assert_string(label, TRUE)
  .assert_string(profile)

  .yml_dir_get_license(label, profile)
}

#' Remove license configuration for a directory
#'
#' @description
#' Remove license configuration for a specific directory label from `_projr.yml`.
#'
#' @param label character.
#' Directory label (e.g., "output", "raw-data", "docs", "cache").
#'
#' @param profile character.
#' Profile to use. Default is "default".
#'
#' @return
#' Invisible TRUE if license configuration was removed.
#'
#' @export
#'
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-license-rm")
#' dir.create(dir)
#' old_wd <- setwd(dir)
#' writeLines(
#'   c(
#'     "directories:",
#'     "  output:",
#'     "    path: _output"
#'   ),
#'   "_projr.yml"
#' )
#'
#' projr_yml_dir_license_set("CC-BY", "output")
#' projr_yml_dir_license_rm("output")
#' projr_yml_dir_license_get("output")
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_yml_dir_license_rm <- function(label, profile = "default") {
  .assert_string(label, TRUE)
  .assert_string(profile)

  .yml_dir_set_license(NULL, label, profile)

  invisible(TRUE)
}

#' Update LICENSE files with current DESCRIPTION authors
#'
#' @description
#' Regenerates LICENSE files for directories with existing license configurations,
#' using literal `Authors@R` records from DESCRIPTION. When these are missing
#' or require computation, the default author is `"Project Authors"`.
#'
#' @param labels character vector.
#' Directory labels to update. If NULL (default), updates all directories
#' with license configurations.
#'
#' @param profile character.
#' Profile to use. Default is "default".
#'
#' @return
#' Invisible character vector of labels that were updated.
#'
#' @export
#'
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-license-update")
#' dir.create(dir)
#' old_wd <- setwd(dir)
#' writeLines(
#'   c(
#'     "directories:",
#'     "  raw-data:",
#'     "    path: _raw_data",
#'     "  output:",
#'     "    path: _output"
#'   ),
#'   "_projr.yml"
#' )
#'
#' projr_yml_dir_license_set("CC-BY", "raw-data")
#' dir.create("_raw_data")
#'
#' # Write LICENSE files into every directory with a licence configured
#' projr_yml_dir_license_update()
#' file.exists("_raw_data/LICENSE")
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_yml_dir_license_update <- function(labels = NULL, profile = "default") {
  .assert_chr(labels)
  .assert_string(profile)

  # Get all directory labels if not specified
  if (is.null(labels)) {
    labels <- setdiff(
      names(.yml_dir_get(profile)),
      names(.config_direct_inputs())
    )
  } else {
    .dir_require_writable_labels(labels, "update a license for")
  }

  # Track which labels were updated
  updated_labels <- character()

  for (label in labels) {
    license_config <- .yml_dir_get_license(label, profile)

    # Skip if no license configured
    if (is.null(license_config)) {
      next
    }

    # Parse config to get current settings
    parsed_config <- .license_config_parse(license_config)

    # Update authors from DESCRIPTION
    new_authors <- .license_get_default_authors()

    # Create updated config with new authors
    if (is.character(license_config) && length(license_config) == 1) {
      # Simple format - convert to full format with new authors
      new_config <- list(
        type = parsed_config$type,
        authors = new_authors,
        year = parsed_config$year
      )
    } else {
      # Full format - update authors
      new_config <- license_config
      new_config[["authors"]] <- new_authors
    }

    # Set updated config
    .yml_dir_set_license(new_config, label, profile)

    # Regenerate LICENSE file
    path_dir <- projr_path_get_dir(label, staged = FALSE)
    if (dir.exists(path_dir)) {
      .license_dir_write(path_dir, new_config)
    }

    updated_labels <- c(updated_labels, label)
  }

  if (length(updated_labels) > 0) {
    .cli_info(
      "Updated license settings for: {paste(updated_labels, collapse = ', ')}"
    )
  } else {
    .cli_debug("No directories with license configurations found")
  }

  invisible(updated_labels)
}

#' Manually create LICENSE files without YAML configuration
#'
#' @description
#' Creates LICENSE files in directories without adding license configuration
#' to `_projr.yml`. This allows manual editing of licenses without them being
#' overwritten during builds. If a license configuration exists in the YAML
#' for a directory, it will take precedence and overwrite the manual license.
#'
#' @param type character.
#' License type. Supported types: "CC-BY", "CC0", "Apache-2.0", "MIT", "Proprietary".
#'
#' @param labels character vector.
#' Directory labels to create licenses for. If NULL, creates for all
#' raw data directories (raw-data, cache).
#'
#' @param authors character vector.
#' Authors or copyright holders. If `NULL`, projr uses literal `person()` records
#' in `Authors@R` from DESCRIPTION, or `"Project Authors"` when unavailable.
#'
#' @param year integer.
#' Copyright year. If NULL, uses current year.
#'
#' @param profile character.
#' Profile to use. Default is "default".
#'
#' @return
#' Invisible character vector of labels where licenses were created.
#'
#' @export
#'
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-license-manual")
#' dir.create(dir)
#' old_wd <- setwd(dir)
#' writeLines(
#'   c(
#'     "directories:",
#'     "  raw-data:",
#'     "    path: _raw_data",
#'     "  output:",
#'     "    path: _output"
#'   ),
#'   "_projr.yml"
#' )
#'
#' dir.create("_raw_data")
#' # A LICENSE file in the raw data directory, without changing _projr.yml
#' projr_license_create_manual("MIT", "raw-data", authors = "Jane Doe")
#' readLines("_raw_data/LICENSE", n = 3)
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_license_create_manual <- function(
  type,
  labels = NULL,
  authors = NULL,
  year = NULL,
  profile = "default"
) {
  .assert_string(type, TRUE)
  .assert_chr(labels)
  .assert_chr(authors)
  .assert_number(year)
  .assert_string(profile)

  # Validate license type
  type <- .license_type_normalize(type)

  # Get default labels if not specified (all raw data directories)
  if (is.null(labels)) {
    labels <- setdiff(
      .yml_dir_get_label_in(profile),
      names(.config_direct_inputs())
    )
  } else {
    .dir_require_writable_labels(labels, "create a license for")
  }

  # Create license config (without adding to YAML)
  license_config <- list(
    type = type,
    authors = authors %||% .license_get_default_authors(),
    year = year %||% .license_get_default_year()
  )

  # Track created licenses
  created_labels <- character()

  for (label in labels) {
    # Check if YAML config exists - if so, warn and skip
    if (!is.null(.yml_dir_get_license(label, profile))) {
      warning(
        "Directory '",
        label,
        "' has license config in YAML. ",
        "Use projr_yml_dir_license_set() to modify it, or remove the config first.",
        call. = FALSE
      )
      next
    }

    # Get directory path
    path_dir <- projr_path_get_dir(label, staged = FALSE)
    if (!dir.exists(path_dir)) {
      dir.create(path_dir, recursive = TRUE, showWarnings = FALSE)
    }

    # Check if LICENSE already exists
    license_path <- file.path(path_dir, "LICENSE")
    if (file.exists(license_path)) {
      warning(
        "LICENSE file already exists in '",
        label,
        "' directory. ",
        "Skipping to avoid overwriting manual edits.",
        call. = FALSE
      )
      next
    }

    # Create license
    .license_dir_write(path_dir, license_config)
    created_labels <- c(created_labels, label)
  }

  if (length(created_labels) > 0) {
    .cli_info(
      "Created LICENSE files for: {paste(created_labels, collapse = ', ')}"
    )
    .cli_info(
      "These licenses are not in YAML config and can be manually edited. They will not be overwritten during builds."
    )
  } else {
    .cli_debug("No LICENSE files created")
  }

  invisible(created_labels)
}
