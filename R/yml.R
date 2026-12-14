#' @title Read project settings
#'
#' @description
#' With `profile = NULL`, local settings in `_projr-local.yml` override the
#' active profile settings, which override the defaults in `_projr.yml`.
#' Supply a profile name to read its own configuration.
#'
#' @param profile A profile name, or `NULL` for the merged active settings.
#'   Use `"default"` to read the base configuration, `"local"` to read local
#'   overrides, or a named profile to read `_projr-<profile>.yml`.
#' @param check Whether to validate the settings and report an error if they
#'   are invalid. Defaults to `FALSE`.
#' @seealso [projr_yml_check()]
#' @return A named list of project settings.
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-yml-get")
#' dir.create(dir)
#' old_wd <- setwd(dir)
#' writeLines(
#'   c("directories:", "  output:", "    path: _output"),
#'   "_projr.yml"
#' )
#'
#' projr_yml_get()
#'
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
#' @export
projr_yml_get <- function(profile = NULL, check = FALSE) {
  .assert_flag(check, TRUE)
  if (check) {
    projr_yml_check(profile)
  }
  .yml_get(profile)
}

#' @title Read project settings without validation
#' @inherit projr_yml_get description return
#' @param profile A profile name, or `NULL` for the merged active settings.
#' @seealso [projr_yml_get()], [projr_yml_check()]
#' @keywords internal
.yml_get <- function(profile) {
  if (!is.null(profile)) {
    return(.yml_get_profile(profile))
  }
  .yml_get_null()
}

.yml_get_profile <- function(profile) {
  .assert_string(profile)
  switch(
    profile,
    "local" = .yml_get_local(),
    "default" = .yml_get_default(),
    .yml_get_profile_spec(profile)
  )
}

.yml_get_null <- function(profile = NULL) {
  if (is.null(profile)) {
    return(.config_current()$merged)
  }
  yml_projr_root <- .yml_get_default()
  profiles <- .profile_resolve_projr(profile, .profile_config("projr"))
  yml_projr_profile <- .yml_profiles_merge(profiles, .yml_get_profile_ind)
  yml_projr_local <- .yml_get_local()

  .yml_merge(
    yml_projr_root,
    yml_projr_profile,
    yml_projr_local
  ) |>
    .yml_build_dest_resolve()
}

.yml_merge <- function(
  yml_projr_root_default,
  yml_projr_profile,
  yml_projr_local,
  parents = character()
) {
  nm_vec <- names(yml_projr_root_default) |>
    c(names(yml_projr_profile), names(yml_projr_local)) |>
    unique()
  lapply(nm_vec, function(nm) {
    elem_default <- yml_projr_root_default[[nm]]
    elem_profile <- yml_projr_profile[[nm]]
    elem_local <- yml_projr_local[[nm]]
    if (
      nm == "scripts" &&
        ((length(parents) == 1L && parents %in% c("build", "dev")) ||
          (length(parents) == 2L && parents[[1L]] == "pipelines") ||
          (length(parents) == 4L &&
            parents[[1L]] == "pipelines" &&
            parents[[3L]] == "stages"))
    ) {
      # A profile chooses one ordered script sequence, including an explicit [].
      return(elem_local %||% elem_profile %||% elem_default)
    }
    if (
      (nm == "not_behind_remote" &&
        identical(parents, c("build", "restrictions"))) ||
        (nm %in% c("dest", "source") && identical(parents, "build")) ||
        (nm %in% c("repos", "projects") && identical(parents, "comp")) ||
        (nm == "paths" && length(parents) == 2L && parents[[1L]] == "files") ||
        (nm == "clear-staging" && identical(parents, "dev")) ||
        (nm == "pipeline" &&
          length(parents) == 1L &&
          parents %in% c("build", "dev"))
    ) {
      # A profile selects the complete set of archive titles to check.
      return(elem_local %||% elem_profile %||% elem_default)
    }
    # A YAML sequence of mappings has no names to merge by: the
    # highest-precedence one replaces the others whole, as for plain lists.
    top <- elem_local %||% elem_profile %||% elem_default
    if (is.list(top) && length(top) && is.null(names(top))) {
      return(top)
    }
    # return early if highest-precedence element
    # is not a list.
    # Otherwise, make any lower-precedence elements
    # NULL.
    # if local is a list, then make others
    # empty lists if not lists
    if (is.list(elem_local)) {
      if (!is.list(elem_profile)) {
        elem_profile <- list()
      }
      if (!is.list(elem_default)) {
        elem_default <- list()
      }
    } else {
      # if elem_local is not a list and is not NULL,
      # then simply return elem_local
      if (!is.null(elem_local)) {
        return(elem_local)
      } else {
        # if elem_local is not a list and is NULL,
        # then consider what elem_profile is
        if (is.list(elem_profile)) {
          if (!is.list(elem_default)) {
            elem_default <- list()
          }
        } else {
          # if elem_profile is not a list and is not NULL,
          # then simply return elem_profile
          if (!is.null(elem_profile)) {
            return(elem_profile)
          } else {
            # if elem_profile is not a list and is NULL,
            # then it must be that elem_default is not NULL
            # (otherwise we would not have a name entry here)
            if (!is.list(elem_default)) {
              return(elem_default)
            }
          }
        }
      }
    }
    # carry on if no return has been made
    # because the highest-precedence element was not a list
    .yml_merge(elem_default, elem_profile, elem_local, c(parents, nm))
  }) |>
    stats::setNames(nm_vec)
}

.yml_get_default_raw <- function() {
  path_yml <- .yml_get_path("default")
  if (!file.exists(path_yml)) {
    return(list())
  }
  yaml::read_yaml(path_yml, eval.expr = FALSE, readLines.warn = FALSE)
}

.yml_get_default <- function() {
  .yml_get_profile_ind("default") |>
    .yml_get_filter_top_level()
}


.yml_get_profile_spec <- function(profile) {
  if (!.is_given_mid(profile)) {
    profile_vec <- .profile_get_var()
  } else {
    .assert_string(profile)
    profile_vec <- vapply(profile, trimws, character(1)) |>
      setdiff(c("default", "local", "")) |>
      stats::setNames(NULL)
  }
  .yml_profiles_merge(profile_vec, .yml_get_profile_ind)
}

.yml_profiles_merge <- function(profile_vec, read_profile) {
  if (!length(profile_vec)) {
    return(list())
  }
  if (length(profile_vec) == 1L) {
    return(read_profile(profile_vec))
  }

  # read in with at least 3
  profile_list <- .yml_get_profile_list_min_3(profile_vec, read_profile)

  yml_projr_profile <- .yml_merge_list(profile_list[1:3])

  if (length(profile_list) == 3L) {
    return(yml_projr_profile)
  }

  n_done <- 3
  # merge next two in at a time
  while (n_done < length(profile_list)) {
    end_iter <- min(n_done + 2, length(profile_list))
    end_iter_max <- n_done + 2
    if (end_iter < end_iter_max) {
      profile_list <- profile_list |>
        append(lapply(1, function(x) list()))
    }
    yml_projr_profile <- .yml_merge_list_add(
      yml_projr_profile,
      profile_list[(n_done + 1):end_iter_max]
    )
    n_done <- end_iter_max
  }
  yml_projr_profile
}

.yml_get_profile_ind <- function(profile) {
  .yml_normalize_profile(.yml_get_profile_ind_raw(profile), profile)
}

.yml_normalize_profile <- function(yml, profile) {
  if ("profile" %in% names(yml) && !profile %in% c("default", "local")) {
    stop(
      "The profile key is read only from the default and local files, ",
      "not from ",
      basename(.yml_get_path(profile)),
      ".",
      call. = FALSE
    )
  }
  # Normalize the original spelling before merging profiles so their precedence holds.
  settings <- yml[["settings"]]
  if (is.list(settings) && "hash-engine" %in% names(settings)) {
    hashing <- settings[["hashing"]] %||% list()
    if (is.list(hashing)) {
      hashing[["approach"]] <- hashing[["approach"]] %||%
        settings[["hash-engine"]]
      settings[["hashing"]] <- hashing
    }
    settings[["hash-engine"]] <- NULL
    yml[["settings"]] <- settings
  }
  if (is.list(yml[["build"]])) {
    # Keep old YAML files readable after retiring the unused build key.
    yml[["build"]][["package"]] <- NULL
    restrictions <- yml[["build"]][["restrictions"]]
    if ("not_behind" %in% names(restrictions)) {
      restrictions[["not_behind_git"]] <- .yml_restrictions_git_value(
        restrictions[["not_behind_git"]],
        restrictions[["not_behind"]]
      )
      restrictions[["not_behind"]] <- NULL
      yml[["build"]][["restrictions"]] <- restrictions
    }
  }
  # A shorthand group supplies paths and inherits the other settings.
  if ("files" %in% names(yml)) {
    yml[["files"]] <- .yml_files_normalize(yml[["files"]])
  }
  .yml_get_filter_top_level(yml)
}

.yml_get_profile_ind_raw <- function(profile) {
  .assert_string(profile)
  path_profile <- .yml_get_path(profile)
  if (!file.exists(path_profile)) {
    return(list())
  }
  yaml::read_yaml(path_profile, eval.expr = FALSE, readLines.warn = FALSE)
}

.yml_get_profile_list_min_3 <- function(
  profile_vec,
  read_profile = .yml_get_profile_ind
) {
  profile_list <- lapply(profile_vec, read_profile)
  if (length(profile_list) == 3L) {
    return(profile_list)
  }
  # ensure we have at least three
  rem <- 3 - length(profile_list) %% 3
  profile_list |>
    append(lapply(seq_len(rem), function(x) list()))
}

.yml_merge_list <- function(profile_list) {
  .yml_merge(
    yml_projr_root_default = profile_list[[3]],
    yml_projr_profile = profile_list[[2]],
    yml_projr_local = profile_list[[1]]
  )
}

.yml_merge_list_add <- function(yml_projr_profile, profile_list) {
  .yml_merge(
    yml_projr_root_default = profile_list[[2]],
    yml_projr_profile = profile_list[[1]],
    yml_projr_local = yml_projr_profile
  )
}

.yml_get_local <- function() {
  # YAML reads a comments-only template as NULL.
  .yml_get_profile_ind("local") %||% list()
}

# Top-level keys projr reads; `projr_yml_check()` rejects any other.
.yml_top_level_names <- function() {
  list(
    "directories",
    "files",
    "remotes",
    "build",
    "dev",
    "settings",
    par_nm_vec,
    "metadata",
    "profile",
    "pipelines",
    "comp"
  )
}

.yml_get_filter_top_level <- function(yml) {
  nm_list <- .yml_top_level_names()

  pos_list <- lapply(nm_list, .yml_get_filter_top_level_ind, yml = yml)
  pos_vec <- unlist(Filter(Negate(is.null), pos_list), use.names = FALSE)

  yml[pos_vec]
}


.yml_get_filter_top_level_ind <- function(yml, nm) {
  idx <- match(nm, names(yml), nomatch = 0)
  idx <- idx[idx > 0]
  if (length(idx) > 0) idx[1] else NULL
}

.yml_set <- function(list_save, profile = "default") {
  # Merged settings expand build.dest into build.<type>; never save that form.
  .yml_build_legacy_stop(list_save[["build"]])
  path_yml <- .yml_get_path(profile)
  yaml::write_yaml(list_save, .project_write_path(path_yml))
  .newline_append(path_yml)
  .config_state$live <- NULL
  invisible(TRUE)
}

# Root files take precedence. New configurations are created at the root.
# Inside a config directory, `<profile>.yml` (`default.yml` for the base
# file) is accepted beside `_projr-<profile>.yml`.
.yml_get_path <- function(profile, root = .path_get()) {
  if (!.is_given_mid(profile)) {
    profile <- "default"
  }
  .profile_check(profile)
  filename <- if (profile == "default") {
    "_projr.yml"
  } else {
    paste0("_projr-", profile, ".yml")
  }
  paths <- file.path(root, filename)
  for (dir in c(".projr/config", "_projr/config")) {
    candidates <- file.path(root, dir, c(filename, paste0(profile, ".yml")))
    present <- candidates[file.exists(candidates)]
    if (length(present) > 1L) {
      stop(
        "Both ",
        paste(basename(present), collapse = " and "),
        " exist in ",
        dir,
        "/. Keep one.",
        call. = FALSE
      )
    }
    paths <- c(paths, present)
  }
  paths[match(TRUE, file.exists(paths), nomatch = 1L)]
}

.yml_config_files <- function(root = .path_get()) {
  files <- c(
    list.files(root, pattern = "^_projr(-[[:alnum:]_-]+)?\\.yml$"),
    list.files(
      file.path(root, c(".projr/config", "_projr/config")),
      pattern = "^[[:alnum:]_-]+\\.yml$",
      full.names = TRUE
    ) |>
      fs::path_rel(root)
  )
  as.character(files)
}

# The profile a config file belongs to: "default", "local" or a profile name.
.yml_config_file_profile <- function(files) {
  name <- sub("\\.yml$", "", basename(files))
  name <- sub("^_projr-", "", name)
  name[name == "_projr"] <- "default"
  name
}

.yml_set_root <- function(list_save) {
  path_yml <- .yml_get_path("default")
  yaml::write_yaml(list_save, .project_write_path(path_yml))
  .newline_append(path_yml)
  .config_state$live <- NULL
  invisible(TRUE)
}

.desc_get <- function() {
  if (!file.exists(.path_get("DESCRIPTION"))) {
    stop("DESCRIPTION file not found")
  }
  path_desc <- .path_get("DESCRIPTION")
  read.dcf(path_desc)
}

.yml_complete <- function(yml, nm, default) {
  switch(
    class(default)[[1]],
    "NULL" = .yml_complete_null(yml, nm),
    .yml_complete_default(yml, nm, default)
  )
}

.yml_complete_default <- function(yml, nm, default) {
  yml[[nm]] <- yml[[nm]] %||% default
  yml
}

.yml_complete_null <- function(yml, nm) {
  if (!nm %in% names(yml)) {
    yml <- yml |> append(list(NULL) |> stats::setNames(nm))
  }
  yml
}

.yml_order <- function(yml) {
  nm_vec <- character(0L)
  order_vec <- c(
    "directories",
    par_nm_vec,
    "build"
  )
  for (x in order_vec) {
    if (x %in% names(yml)) {
      nm_vec <- c(nm_vec, x)
    }
  }
  nm_vec <- c(nm_vec, setdiff(names(yml), nm_vec))
  yml[nm_vec]
}
