# Keep the most recently used checkout bounded in memory. Resolve paths afresh
# because a root configuration can replace the same profile under .projr/config.
.config_state <- new.env(parent = emptyenv())

.config_inputs <- function(profiles, root) {
  paths <- vapply(profiles, .yml_get_path, character(1), root = root)
  bytes <- lapply(paths, .config_file_bytes)
  list(paths = paths, bytes = bytes)
}

.config_file_bytes <- function(path) {
  size <- file.size(path)
  if (!is.na(size)) readBin(path, "raw", n = size)
}

.config_parse <- function(inputs) {
  Map(
    function(bytes, path) {
      if (is.null(bytes)) {
        return(list())
      }
      text <- rawToChar(bytes)
      Encoding(text) <- "UTF-8"
      .yml_parse(text, path)
    },
    inputs$bytes,
    inputs$paths
  )
}

.config_live <- function(root = .path_project_root(), starter = NULL) {
  env_profile <- Sys.getenv("PROJR_PROFILE")
  previous <- if (isTRUE(getOption("projr.cache", TRUE))) .config_state$live
  base <- .config_inputs(c("default", "local"), root)
  if (
    is.null(starter) &&
      identical(previous$root, root) &&
      identical(previous$env_profile, env_profile) &&
      identical(base, previous$base)
  ) {
    named <- .config_inputs(previous$profiles, root)
    if (identical(previous$named, named)) return(previous)
  }
  layers <- .config_parse(base)
  if (is.null(base$bytes$default) && !is.null(starter)) {
    layers$default <- starter
  }
  settings <- lapply(layers, function(layer) {
    .profile_config_value(layer[["profile"]])
  })
  projr <- .profile_config_projr_resolve(settings, base$paths, root)
  profiles <- .profile_resolve_projr(env_profile, projr)
  named <- .config_inputs(profiles, root)
  layers <- c(layers, .config_parse(named))
  merged <- .config_merge_layers(layers, profiles)
  # Tool profiles can vary independently across the selected layers.
  settings[profiles] <- lapply(layers[profiles], function(layer) {
    .profile_config_value(layer[["profile"]])
  })
  settings <- settings[c("local", profiles, "default")]
  paths <- c(base$paths, named$paths)
  profile_settings <- list(
    projr = projr,
    quarto = .profile_tool_resolve("quarto", settings, paths, root),
    renv = .profile_tool_resolve("renv", settings, paths, root)
  )
  value <- list(
    root = root,
    env_profile = env_profile,
    profiles = profiles,
    profile_settings = profile_settings,
    layers = layers,
    merged = merged,
    base = base,
    named = named
  )
  if (is.null(starter) && isTRUE(getOption("projr.cache", TRUE))) {
    .config_state$live <- value
  }
  value
}

.config_merge_layers <- function(layers, profiles) {
  normalized <- Map(.yml_normalize_profile, layers, names(layers))
  .yml_merge(
    normalized$default,
    .yml_profiles_merge(profiles, function(name) normalized[[name]]),
    normalized$local
  ) |>
    .yml_build_dest_resolve()
}

# A build child loads the parent's immutable snapshot once. A nested call in
# another checkout must resolve that checkout's configuration.
.config_run <- function(root = .path_project_root(required = FALSE)) {
  path <- Sys.getenv("PROJR_RUN_CONFIG")
  if (!nzchar(path) || is.null(root)) {
    return(NULL)
  }
  run <- .config_state$run
  if (!file.exists(path)) {
    .cli_debug(
      "The build configuration snapshot is missing; reading the project files."
    )
    return(NULL)
  }
  if (!identical(run$path, path)) {
    run <- tryCatch(readRDS(path), error = function(e) NULL)
    if (!is.list(run) || !identical(run$path, path)) {
      .cli_debug(
        "The build configuration snapshot could not be read; reading the project files."
      )
      return(NULL)
    }
    .config_state$run <- run
  }
  if (
    identical(run$root, root) &&
      identical(run$uuid, Sys.getenv("PROJR_BUILD_UUID"))
  ) {
    return(run)
  }
  .cli_debug(
    "The configuration snapshot belongs to another checkout or build; reading the project files."
  )
  NULL
}

.config_current <- function(required = TRUE) {
  root <- .path_project_root(required = required)
  if (is.null(root)) {
    return(NULL)
  }
  scoped <- .config_state$scoped
  if (identical(scoped$root, root)) {
    return(scoped)
  }
  .config_run(root) %||% .config_live(root)
}

# Validation and path resolution each consume one view of the settings.
.config_scope <- function(value) {
  old <- .config_state$scoped
  .config_state$scoped <- value
  function() {
    .config_state$scoped <- old
  }
}

.config_start_run <- function(
  direct_inputs = NULL,
  steps = NULL,
  files_excluded = NULL,
  quarto_output = NULL
) {
  previous <- Sys.getenv("PROJR_RUN_CONFIG", unset = NA_character_)
  run <- .config_live()
  .build_renv_profile_validate(run$root)
  version <- Sys.getenv("PROJR_BUILD_VERSION")
  run$version <- if (nzchar(version)) version
  run$uuid <- Sys.getenv("PROJR_BUILD_UUID")
  run$direct_inputs <- direct_inputs
  run$steps <- steps
  run$files_excluded <- files_excluded
  run$quarto_output <- quarto_output
  folder <- .dir_create_private("projr-config-", tempdir())
  tryCatch(.config_publish_run(run, folder), error = function(e) {
    unlink(folder, recursive = TRUE, expand = FALSE)
    stop(e)
  })
  function() {
    unlink(folder, recursive = TRUE, expand = FALSE)
    .config_state$run <- NULL
    if (is.na(previous)) {
      Sys.unsetenv("PROJR_RUN_CONFIG")
    } else {
      Sys.setenv(PROJR_RUN_CONFIG = previous)
    }
  }
}

# Startup can disable Git operations or register a one-off archive. Apply only
# those edits to the captured default layer, keeping other edits for the next run.
.config_update_run <- function(update) {
  run <- .config_run()
  if (is.null(run)) {
    return(invisible(NULL))
  }
  run$layers$default <- utils::modifyList(
    run$layers$default %||% list(),
    update
  )
  run$merged <- .config_merge_layers(run$layers, run$profiles)
  .config_publish_run(run, dirname(run$path))
}

.config_direct_inputs <- function(config = .config_current(required = FALSE)) {
  config$direct_inputs %||% character()
}

# Hand children a new filename only after the complete snapshot is on disk.
.config_publish_run <- function(run, folder) {
  run$path <- tempfile(tmpdir = folder, fileext = ".rds")
  saveRDS(run, run$path)
  .config_state$run <- run
  Sys.setenv(PROJR_RUN_CONFIG = run$path)
  invisible(NULL)
}
