#' Initialize a VS Code workspace
#'
#' Use explicit local folders or repos.list lines. With neither supplied,
#' read the active compendium's repository list, then fall back to
#' `repos.list`. Repository lines require `repos workspace` on the PATH.
#' Existing settings, folder names, and extra folders are retained.
#'
#' @param folders Local folder paths, relative to the workspace root or absolute.
#' @param repos Character vector of repos.list lines.
#' @param profile Compendium profile to read. An explicit profile also names
#'   the workspace file.
#' @param project Workspace root. Defaults to the enclosing projr root or the
#'   working directory when there is no projr configuration.
#' @return Invisibly, the path to the workspace file.
#' @export
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-workspace")
#' dir.create(dir)
#' old_wd <- setwd(dir)
#' writeLines(
#'   c(
#'     "directories:"
#'   ),
#'   "_projr.yml"
#' )
#'
#' projr_init_workspace(folders = c("analysis", "report"))
#' list.files(all.files = TRUE, no.. = TRUE)
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_init_workspace <- function(
  folders = NULL,
  repos = NULL,
  profile = NULL,
  project = NULL
) {
  .assert_chr_min(folders)
  .assert_chr_min(repos)
  if (length(folders)) {
    .assert_chr(folders)
  }
  if (length(repos)) {
    .assert_chr_mid(repos)
  }
  if (!is.null(profile)) {
    .init_profile_name(profile)
  }
  if (!is.null(folders) && !is.null(repos)) {
    stop("Supply either folders or repos.", call. = FALSE)
  }
  root <- .init_project_root(project)
  if (is.null(folders) && is.null(repos)) {
    if (file.exists(.yml_get_path("default", root))) {
      repos <- .comp_get(profile, root)$repos
    }
    if (!length(repos) && file.exists(file.path(root, "repos.list"))) {
      repos <- readLines(file.path(root, "repos.list"), warn = FALSE)
    }
  }
  if (length(repos)) {
    folders <- .workspace_repo_folders(repos, root)
  }
  # Resolve both sides so an absolute folder spelled differently from the
  # root (links, /private/var, Windows short names) stays relative (#1199).
  resolve <- function(paths) {
    vapply(
      as.character(paths),
      .path_resolve_links,
      character(1L),
      allow_broken = TRUE,
      USE.NAMES = FALSE
    )
  }
  root_resolved <- resolve(root)
  relative <- function(paths) {
    paths <- resolve(fs::path_abs(paths, start = root))
    as.character(fs::path_rel(paths, start = root_resolved))
  }
  paths <- unique(relative(c(".", folders)))
  filename <- if (is.null(profile)) {
    "entire-project.code-workspace"
  } else {
    paste0(profile, ".code-workspace")
  }
  path <- file.path(root, filename)
  legacy <- file.path(root, "EntireProject.code-workspace")
  if (is.null(profile) && !file.exists(path) && file.exists(legacy)) {
    path <- legacy
  }
  path <- .init_project_file(root, path)
  config <- .init_json_read(path)
  existing <- config[["folders"]] %||% list()
  existing_paths <- vapply(
    existing,
    function(folder) {
      if (is.null(folder[["path"]])) "" else relative(folder[["path"]])
    },
    character(1)
  )
  additions <- lapply(setdiff(paths, existing_paths), function(path) {
    list(path = path)
  })
  config[["folders"]] <- c(existing, additions)
  if (length(additions) || !file.exists(path)) {
    .init_json_write(path, config)
  }
  invisible(path)
}

.workspace_repo_folders <- function(repos, root) {
  if (!nzchar(Sys.which("repos"))) {
    stop(
      "Generating workspace folders from repository lines needs repos on the PATH.",
      call. = FALSE
    )
  }
  scratch <- .dir_create_tmp_random()
  on.exit(unlink(scratch, recursive = TRUE))
  # repos uses the working directory name as a parser default.
  stage <- fs::dir_create(file.path(scratch, basename(root)))
  writeLines(repos, file.path(stage, "repos.list"))
  processx::run("repos", c("workspace", "--file", "repos.list"), wd = stage)
  config <- .init_json_read(file.path(stage, "entire-project.code-workspace"))
  if (is.null(config[["folders"]])) {
    stop("repos workspace did not produce a folder list.", call. = FALSE)
  }
  vapply(config[["folders"]], `[[`, character(1), "path")
}

.init_json_read <- function(path) {
  if (!file.exists(path)) {
    return(list())
  }
  input <- rawToChar(.config_file_bytes(path))
  # Protect JSON strings while stripping JSONC comments and trailing commas.
  quoted <- '"(?:[^"\\\\]|\\\\.)*"(*SKIP)(*F)|'
  input <- gsub(
    paste0(quoted, "//[^\\r\\n]*|/\\*[^*]*\\*+(?:[^/*][^*]*\\*+)*/"),
    "",
    input,
    perl = TRUE
  )
  input <- gsub(paste0(quoted, ",(?=\\s*[]}])"), "", input, perl = TRUE)
  value <- jsonlite::fromJSON(input, simplifyVector = FALSE)
  if (!is.list(value) || (length(value) && is.null(names(value)))) {
    stop("Expected a JSON object in ", path, ".", call. = FALSE)
  }
  value
}

.init_json_write <- function(path, value) {
  .init_write(path, function(file) {
    jsonlite::write_json(
      value,
      file,
      auto_unbox = TRUE,
      pretty = TRUE,
      null = "null",
      digits = NA
    )
  })
}
