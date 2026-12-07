# =========================================
# local
# =========================================

#' @title Add a local directory as a destination
#'
#' @description
#' Register a local directory as an archive and select it for production
#' builds. The address and transfer settings are written under
#' `remotes.local.<title>`, and the selection, with its `content`, under
#' `build.dest`.
#'
#' @param title character.
#' Required name for this local archive under `remotes.local`.
#' Supply this name as `title` when selecting the configuration for a restore.
#' @param content character vector.
#' Labels of directories to include in the upload.
#' Options are the labels of directories
#' in the active `projr` configuration.
#' @param path character.
#' Path to the directory.
#' If a relative path is given, then it is taken as
#' relative to the project home directory.
#' Must be supplied.
#' @param structure "archive" (default), "latest", or "cas" for a content-addressed tree archive.
#' Structure of the remote.
#' If "latest", then `path` simply contains
#' the latest versions of the contents.
#' If "archive", then `path` will contain
#' a directory for each version.
#' If not supplied, will be `archive`.
#' @param overwrite logical.
#' Whether to rewrite an existing archive of the same
#' title in the specified `projr` configuration file.
#' Default is TRUE.
#' @param send_cue "always" or "if-change".
#' When to send to the remote. The default sends changed content.
#' @param send_strategy "upload-all", "upload-missing",
#' "sync-purge" or "sync-diff".
#' How to synchronise to the remote. Default is NULL.
#' @param send_inspect "manifest" , "file" or "none".
#' What to look at to find what are the
#' files on the remote, and their versions. Default is NULL.
#' @param profile character.
#' Profile to write the settings to.
#' If "default", then written to `_projr.yml`,
#' otherwise written to `_projr-<profile>.yml`.
#' The default is "default".
#'
#' @return Invisibly returns `TRUE` after updating the configuration file.
#' @export
#' @rdname projr_yml_dest_add
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-dest-local")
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
#' projr_yml_dest_add_local("archive", content = "output", path = "_archive")
#' projr_yml_get()$build$dest
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_yml_dest_add_local <- function(
  title,
  content,
  path,
  structure = NULL,
  overwrite = TRUE,
  #  get_strategy = NULL,
  #  get_conflict = NULL,
  send_cue = NULL,
  send_strategy = NULL,
  send_inspect = NULL,
  profile = "default"
) {
  .assert_string(title, TRUE)
  .assert_len_1(title, TRUE)
  .assert_chr(content, TRUE)
  .dir_check_label_found(content, NULL)
  .assert_string(path, TRUE)

  .yml_dest_add(
    role = "destination",
    type = "local",
    title = title,
    content = content,
    path = path,
    path_append_label = NULL,
    structure = structure,
    get_strategy = NULL,
    get_conflict = NULL,
    send_cue = send_cue,
    send_strategy = send_strategy,
    send_inspect = send_inspect,
    profile = profile,
    overwrite = overwrite
  )
}

# =========================================
# github
# =========================================

#' @title Add a GitHub release as a destination
#'
#' @description
#' Register a GitHub release as an archive and select it for production
#' builds. The release settings are written under `remotes.github.<title>`,
#' and the selection, with its `content`, under `build.dest`.
#'
#' @param title character. Name of the archive under `remotes.github`, also
#'   used as the GitHub release tag and title. It can contain
#'   `@branch`, `@version`, and `@uuid`.
#' @param branch character or NULL. GitHub branch whose current commit a new
#'   release should target. Use `@branch` for the current checkout branch.
#'   The default uses GitHub's release target.
#' @param content character vector.
#' Labels of directories to include in the upload.
#' Options are the labels of directories
#' in the active `projr` configuration,
#' or `code` for the source archive GitHub provides with a release tag.
#' @param structure "archive" (default), "latest", or "cas" for a content-addressed tree archive.
#' Structure of the remote. Default is NULL.
#' @param overwrite logical.
#' Whether to rewrite an existing entry. Default is TRUE.
#' @param send_cue "always" or "if-change".
#' When to send to the remote. The default sends changed content.
#' @param send_strategy "upload-all", "upload-missing",
#' "sync-purge" or "sync-diff".
#' How to synchronise to the remote. Default is NULL.
#' @param send_inspect "manifest" , "file" or "none".
#' What to look at to find files on the remote. Default is NULL.
#' @param profile character.
#' Profile to write the settings to. Default is "default".
#' @return Invisibly returns `TRUE` after updating the configuration file.
#' @export
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-dest-github")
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
#' # Publishes to a GitHub release of the project's repository at builds
#' projr_yml_dest_add_github("archive", content = "output")
#' projr_yml_get()$remotes$github
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_yml_dest_add_github <- function(
  title,
  content,
  structure = NULL,
  overwrite = TRUE,
  # get_strategy = NULL,
  # get_conflict = NULL,
  send_cue = NULL,
  send_strategy = NULL,
  send_inspect = NULL,
  profile = "default",
  branch = NULL
) {
  .assert_string(title, TRUE)
  # as GitHub automatically does this anyway
  title <- gsub(" ", "-", title)
  .assert_len_1(title, TRUE)
  .assert_chr(content, TRUE)
  .assert_in(
    content,
    .yml_dir_get(NULL) |> names() |> c("code") |> unique()
  )

  .yml_dest_add(
    role = "destination",
    type = "github",
    branch = branch,
    title = title,
    content = content,
    path = NULL,
    structure = structure,
    get_strategy = NULL,
    get_conflict = NULL,
    send_cue = send_cue,
    send_strategy = send_strategy,
    send_inspect = send_inspect,
    profile = profile,
    overwrite = overwrite
  )
}

# =========================================
# s3
# =========================================

#' @title Add an S3-compatible bucket as a destination
#'
#' @description
#' Register an S3-compatible bucket (AWS S3, Hugging Face Storage Buckets,
#' Cloudflare R2, MinIO and others) as an archive and select it for
#' production builds. The address is written under `remotes.s3.<title>`, and
#' the selection, with its `content`, under `build.dest`. To register without
#' selecting, use `projr_yml_remote_add_s3()`.
#'
#' @inheritParams projr_yml_remote_add_s3
#' @param content character vector. Labels of directories to publish.
#' @param overwrite logical. Whether to replace an existing remote of the same
#'   title. Default is TRUE.
#' @param send_cue,send_strategy,send_inspect Send settings for this
#'   destination; see `projr_yml_dest_add()`.
#' @return Invisibly returns `TRUE`.
#' @export
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-dest-s3")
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
#' projr_yml_dest_add_s3("bucket", content = "output", bucket = "my-bucket")
#' projr_yml_get()$remotes$s3
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_yml_dest_add_s3 <- function(
  title,
  content,
  bucket,
  prefix = NULL,
  endpoint = NULL,
  region = NULL,
  aws_profile = NULL,
  path_style = NULL,
  structure = NULL,
  path_append_label = NULL,
  overwrite = TRUE,
  send_cue = NULL,
  send_strategy = NULL,
  send_inspect = NULL,
  profile = "default"
) {
  .assert_chr(content, TRUE)
  projr_yml_remote_add_s3(
    title,
    bucket = bucket,
    prefix = prefix,
    endpoint = endpoint,
    region = region,
    aws_profile = aws_profile,
    path_style = path_style,
    structure = structure,
    path_append_label = path_append_label,
    overwrite = overwrite,
    dest = FALSE,
    profile = profile
  )
  projr_yml_dest_add(
    paste0("s3:", title),
    content = content,
    send_cue = send_cue,
    send_strategy = send_strategy,
    send_inspect = send_inspect,
    profile = profile
  )
}

# =========================================
# hf
# =========================================

#' @title Add a Hugging Face Hub repository or bucket as a destination
#'
#' @description
#' Register a Hugging Face dataset, model repository or storage bucket and
#' select it for production builds. The address is written under
#' `remotes.hf.<title>`, and the selection, with its `content`, under
#' `build.dest`. To register without selecting, use
#' `projr_yml_remote_add_hf()`. Publishing needs Python with
#' `huggingface_hub` and `hf_xet` (`pip install "huggingface_hub[hf_xet]"`).
#'
#' @inheritParams projr_yml_remote_add_hf
#' @param content character vector. Labels of directories to publish.
#' @param overwrite logical. Whether to replace an existing remote of the same
#'   title. Default is TRUE.
#' @param send_cue,send_strategy,send_inspect Send settings for this
#'   destination; see `projr_yml_dest_add()`.
#' @return Invisibly returns `TRUE`.
#' @export
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-dest-hf")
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
#' projr_yml_dest_add_hf(
#'   "hub",
#'   content = "output",
#'   repo = "owner/data",
#'   repo_type = "dataset"
#' )
#' projr_yml_get()$remotes$hf
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_yml_dest_add_hf <- function(
  title,
  content,
  repo,
  repo_type = NULL,
  revision = NULL,
  prefix = NULL,
  token = NULL,
  structure = NULL,
  path_append_label = NULL,
  overwrite = TRUE,
  send_cue = NULL,
  send_strategy = NULL,
  send_inspect = NULL,
  profile = "default"
) {
  .assert_chr(content, TRUE)
  projr_yml_remote_add_hf(
    title,
    repo = repo,
    repo_type = repo_type,
    revision = revision,
    prefix = prefix,
    token = token,
    structure = structure,
    path_append_label = path_append_label,
    overwrite = overwrite,
    dest = FALSE,
    profile = profile
  )
  projr_yml_dest_add(
    paste0("hf:", title),
    content = content,
    send_cue = send_cue,
    send_strategy = send_strategy,
    send_inspect = send_inspect,
    profile = profile
  )
}
