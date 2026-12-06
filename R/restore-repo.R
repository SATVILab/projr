#' @title Clone a project and fetch its directories
#' @description
#' `projr_restore_repo()` clones a GitHub repository and fetches its
#' directories with [projr_source()]. `projr_restore_repo_wd()` clones into
#' the current directory.
#'
#' @param repo character. GitHub repository, as `"owner/repo"`, or `"repo"`
#'   for one owned by the authenticated user.
#' @param path character. Directory to clone into. Defaults to the
#'   repository name.
#' @inheritParams projr_source
#' @return Invisibly returns `TRUE` after fetching, or `FALSE` with a message
#'   if the clone or fetch fails.
#' @seealso [projr_source()], [projr_restore()]
#' @export
#' @examples
#' \dontrun{
#' # Needs Git and network access to GitHub
#' # Clone a repository into a subdirectory and restore its raw inputs
#' projr_restore_repo("owner/repo")
#' projr_restore_repo("owner/repo", path = "my-project")
#' # Clone into the current directory
#' projr_restore_repo_wd("owner/repo")
#' projr_restore_repo("owner/repo", label = "raw-data", remote = "github:archive")
#' projr_restore_repo("owner/repo", version = "1.0.0")
#' }
projr_restore_repo <- function(
  repo,
  path = NULL,
  label = NULL,
  remote = NULL,
  version = NULL
) {
  .assert_string(repo, TRUE)
  .assert_string(path)
  .assert_chr(label)
  .assert_string(remote)
  .assert_string(version)
  if (
    !is.null(version) &&
      !version %in% c("latest", "current") &&
      !grepl("^[0-9]+(\\.[0-9]+){0,2}$", version)
  ) {
    stop(
      "version must be latest, current or an x, x.y or x.y.z version.",
      call. = FALSE
    )
  }

  result <- tryCatch(
    {
      path <- path %||% basename(repo)
      .git_clone(repo, path)
      .restore_repo_labels(path, label, remote, version)
    },
    error = function(e) {
      .cli_info("Error in projr_restore_repo: {e$message}")
      return(FALSE)
    }
  )
  invisible(result)
}

#' @rdname projr_restore_repo
#' @export
projr_restore_repo_wd <- function(
  repo,
  label = NULL,
  remote = NULL,
  version = NULL
) {
  projr_restore_repo(
    repo,
    path = ".",
    label = label,
    remote = remote,
    version = version
  )
}

.restore_repo_labels <- function(path, label, remote, version = NULL) {
  orig_wd <- getwd()
  on.exit(setwd(orig_wd), add = TRUE)
  setwd(path)
  projr_source(
    label,
    remote,
    version = version,
    cue = "always",
    conflict = "error"
  )
}
