# Dev-level YAML configuration functions
# For handling the top-level "dev" key in _projr.yml

.yml_dev_get <- function(profile) {
  .yml_get(profile)[["dev"]] %||% NULL
}

.yml_dev_get_scripts <- function(profile) {
  .yml_scripts_normalize(.yml_dev_get(profile)[["scripts"]], "dev.scripts")
}

.yml_dev_get_hooks <- function(profile) {
  .yml_dev_get(profile)[["hooks"]] %||% NULL
}

# Whether development builds delete earlier build folders (`.projr/v*`,
# `.projr/dev`) after a successful run.
.yml_dev_get_clear_old_builds <- function(profile) {
  isTRUE(.yml_dev_get(profile)[["clear-old-builds"]])
}

# Development staging cleanup is independent of the production output policy.
.build_get_clear_staging <- function(clear_staging, output_run = FALSE) {
  if (output_run) {
    return(TRUE)
  }
  value <- clear_staging %||%
    .yml_dev_get(NULL)[["clear-staging"]] %||%
    TRUE
  .staging_clear_value(value, "clear_staging")
}

.staging_clear_value <- function(value, nm) {
  if (is.null(value) || isTRUE(value) || isFALSE(value)) {
    return(value)
  }
  # yaml::read_yaml() represents an explicit empty sequence as list().
  if (identical(value, list())) {
    return(character())
  }
  if (!is.character(value) || anyNA(value) || any(!nzchar(value))) {
    stop(
      nm,
      " must be true, false, or a character vector of regular expressions.",
      call. = FALSE
    )
  }
  for (pattern in sub("^!", "", value)) {
    tryCatch(
      {
        if (!nzchar(pattern)) {
          stop("empty pattern")
        }
        withCallingHandlers(
          grepl(pattern, "", perl = TRUE),
          warning = function(w) stop(conditionMessage(w))
        )
      },
      error = function(e) {
        stop(
          nm,
          " contains an invalid regular expression: ",
          pattern,
          " (",
          conditionMessage(e),
          ").",
          call. = FALSE
        )
      }
    )
  }
  unname(value)
}
