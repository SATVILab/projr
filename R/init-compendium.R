#' Initialize a compendium
#'
#' Write only the supplied entries under `comp` in the selected YAML file.
#' Repository lines are passed verbatim to `repos clone`. Projects build in
#' the order supplied. Use an empty vector or list to clear an inherited entry.
#'
#' @param repos Character vector of repos.list lines.
#' @param projects Character vector of project directories or a list of
#'   directories and mappings with `project`, `profile` and `build` fields.
#' @param profile Configuration file to update. A fresh compendium needs
#'   the default file before adding a named profile.
#' @param project Directory to configure. Defaults to the enclosing projr root
#'   or the working directory for a new compendium.
#' @return Invisibly, the path to the updated YAML file.
#' @seealso [projr_comp_clone()], [projr_init_workspace()]
#' @export
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-compendium")
#' dir.create(dir)
#' old_wd <- setwd(dir)
#' writeLines(
#'   c(
#'     "directories:"
#'   ),
#'   "_projr.yml"
#' )
#'
#' projr_init_compendium(
#'   repos = "owner/analysis analysis",
#'   projects = "analysis"
#' )
#' projr_yml_get()$comp
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_init_compendium <- function(
  repos = NULL,
  projects = NULL,
  profile = "default",
  project = NULL
) {
  .assert_chr_min(repos)
  if (length(repos)) {
    .assert_chr_mid(repos)
  }
  .init_profile_name(profile)
  root <- .init_project_root(project)
  if (profile != "default" && !file.exists(.yml_get_path("default", root))) {
    stop(
      "Initialize the default compendium configuration first.",
      call. = FALSE
    )
  }
  path <- .init_project_file(root, .yml_get_path(profile, root))
  config <- .config_parse(list(
    paths = list(path),
    bytes = list(
      .config_file_bytes(path)
    )
  ))[[1L]]
  comp <- config[["comp"]]
  .yml_check_remote_mapping(comp, "comp", c("repos", "projects"))
  if (!is.null(repos)) {
    comp[["repos"]] <- unname(as.list(repos))
  }
  if (!is.null(projects)) {
    comp[["projects"]] <- unname(as.list(projects))
  }
  .comp_check(comp)
  config["comp"] <- list(comp %||% structure(list(), names = character()))
  .init_write(path, function(file) yaml::write_yaml(config, file))
  .config_state$live <- NULL
  invisible(path)
}

.init_profile_name <- function(profile) {
  .assert_detect_single(profile, "^[[:alnum:]_-]+$", TRUE, nm = "profile")
}

# The setup helpers merge current contents into a new regular file. Replacing
# a link this way could copy the target's private contents into a tracked file.
.init_project_file <- function(root, path) {
  if (fs::link_exists(path)) {
    stop(
      "Refusing to replace a setup file that is a symbolic link: ",
      path,
      call. = FALSE
    )
  }
  .project_write_path(path, root)
}

.init_write <- function(path, write) {
  fs::dir_create(dirname(path))
  staged <- tempfile(tmpdir = dirname(path))
  on.exit(unlink(staged))
  write(staged)
  fs::file_move(staged, path)
  invisible(path)
}
