# Registering remotes and selecting them
# =====================================
#
# `projr_yml_remote_add_*()` register a remote under `remotes.<type>.<title>`.
# `projr_yml_dest_add()` and `projr_yml_source_add()` select a registered
# remote under `build.dest` or `build.source`. The older
# `projr_yml_dest_add_local()`/`_github()`/`_s3()`/`_hf()` do both in one call.

#' @title Register a remote
#'
#' @description
#' Register a local directory, GitHub release, S3-compatible bucket or
#' Hugging Face Hub repository under `remotes.<type>.<title>` in
#' `_projr.yml`, without selecting it for builds.
#' A registered remote can be read from (`projr_get()`, `projr_restore()`,
#' `projr_source()`), and selected for publishing with `projr_yml_dest_add()`
#' or as a source of raw inputs with `projr_yml_source_add()`.
#'
#' In an interactive session, these ask whether to also publish to the new
#' remote in production builds. Set `dest` to choose without being asked.
#'
#' @param title character. Name of the remote under `remotes.<type>`.
#' @param path character. Local directory, absolute or relative to the
#'   project root.
#' @param repo character or NULL. For GitHub, the repository (`owner/repo`);
#'   defaults to the project's own repository. For Hugging Face (required),
#'   the Hub repository or bucket (`namespace/name`), which must already exist.
#' @param tag character or NULL. GitHub release tag; defaults to `title`.
#' @param branch character or NULL. Branch a new release tag targets.
#' @param bucket character. S3 bucket, which must already exist.
#' @param prefix character or NULL. Key prefix in the bucket, or path prefix
#'   in the Hugging Face repository or bucket; the root by default. For GitHub, the
#'   start of every asset name (`<prefix>-output-v1.2.3.zip`), so several
#'   projects can share one release; none by default.
#' @param repo_type "dataset", "model" or "bucket". Hugging Face storage type.
#'   Default (NULL) is "dataset".
#' @param revision character or NULL. Hugging Face branch to publish to and
#'   read from. Default (NULL) is "main" for repositories. Omit for buckets.
#' @param token character or NULL. The name of the token this remote uses,
#'   never the token itself, so `_projr.yml` can be shared: each person stores
#'   their own token under the same name. The name is upper-cased, with other
#'   characters as `_`, in the environment variables below.
#'   * GitHub: `GITHUB_PAT_<NAME>`, else git's credential store entry for
#'     `https://<name>@github.com` (saved by `projr_init_github()`), else the
#'     usual lookup (`GITHUB_PAT`, gh, git's credential store, `GH_TOKEN`,
#'     `GITHUB_TOKEN`).
#'   * Hugging Face: `HF_TOKEN_<NAME>`, else the token stored under that name
#'     by `projr_init_hf()` or `hf auth login`, else `HF_TOKEN` and the active
#'     login.
#'
#'   Start the name with a letter or digit. The remaining characters can be
#'   letters, digits, periods, underscores or hyphens.
#'   Default (NULL) uses the usual lookup directly.
#' @param endpoint character or NULL. HTTPS URL of an S3-compatible service,
#'   such as `https://<namespace>.s3.hf.co`. Omit for AWS. HTTP is supported
#'   for a local emulator on `localhost`, `127.0.0.1` or `[::1]`. Supply
#'   credentials separately and omit query strings and fragments.
#' @param region character or NULL. Defaults to `us-east-1`.
#' @param aws_profile character or NULL. Profile in your AWS credentials file.
#'   Credentials are never written to `_projr.yml`.
#' @param path_style logical or NULL. TRUE puts the bucket in the URL path.
#'   NULL uses path style with an explicit `endpoint` and the SDK default
#'   otherwise. FALSE requests a bucket hostname where supported. Custom
#'   endpoints require HTTPS, a compatible bucket name and a version of
#'   `paws.storage` that supports `s3_virtual_address` for bucket hostnames.
#' @param structure "archive" (default), "latest", or "cas" for a content-addressed tree archive.
#' @param path_append_label logical or NULL. Whether each label gets its own
#'   directory. Default (NULL) is TRUE.
#' @param content character vector or NULL. Labels or wildcard patterns
#'   (`*` and `?`) for what the remote already holds
#'   (`remotes.<type>.<title>.content`). This does not select it for
#'   publishing.
#' @param send_cue,send_strategy,send_inspect Default send settings for this
#'   remote (`remotes.<type>.<title>.send`). See `projr_yml_dest_add()`.
#' @param overwrite logical. Whether to replace a remote already registered
#'   with this title. Default is FALSE.
#' @param dest logical or NULL. Whether to also select the remote under
#'   `build.dest`. NULL asks in an interactive session and otherwise does not.
#' @param profile character. projr profile to write to. "default" writes to
#'   `_projr.yml`.
#'
#' @return Invisibly returns `TRUE`.
#' @export
#' @rdname projr_yml_remote_add
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-remote-add")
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
#' # Register remotes; none is published to until selected with
#' # projr_yml_dest_add()
#' projr_yml_remote_add_local("archive", path = "_archive")
#' projr_yml_remote_add_github("reports", repo = "owner/analysis", tag = "archive")
#' projr_yml_remote_add_s3("bucket", bucket = "my-bucket", prefix = "study")
#' projr_yml_remote_add_hf("hub", repo = "owner/data")
#' names(projr_yml_get()$remotes)
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_yml_remote_add_local <- function(
  title,
  path,
  structure = NULL,
  path_append_label = NULL,
  content = NULL,
  send_cue = NULL,
  send_strategy = NULL,
  send_inspect = NULL,
  overwrite = FALSE,
  dest = NULL,
  profile = "default"
) {
  .assert_string(path, TRUE)
  .yml_remote_add_common(
    "local",
    title,
    list(path = path),
    structure,
    path_append_label,
    content,
    send_cue,
    send_strategy,
    send_inspect,
    overwrite,
    dest,
    profile
  )
}

#' @export
#' @rdname projr_yml_remote_add
projr_yml_remote_add_github <- function(
  title,
  repo = NULL,
  tag = NULL,
  branch = NULL,
  token = NULL,
  prefix = NULL,
  structure = NULL,
  content = NULL,
  send_cue = NULL,
  send_strategy = NULL,
  send_inspect = NULL,
  overwrite = FALSE,
  dest = NULL,
  profile = "default"
) {
  .assert_string(repo)
  .assert_string(tag)
  .assert_string(branch)
  .assert_string(token)
  .assert_string(prefix)
  .yml_remote_add_common(
    "github",
    title,
    list(
      repo = repo,
      tag = tag,
      branch = branch,
      token = token,
      prefix = prefix
    ),
    structure,
    NULL,
    content,
    send_cue,
    send_strategy,
    send_inspect,
    overwrite,
    dest,
    profile
  )
}

#' @export
#' @rdname projr_yml_remote_add
projr_yml_remote_add_s3 <- function(
  title,
  bucket,
  prefix = NULL,
  endpoint = NULL,
  region = NULL,
  aws_profile = NULL,
  path_style = NULL,
  structure = NULL,
  path_append_label = NULL,
  content = NULL,
  send_cue = NULL,
  send_strategy = NULL,
  send_inspect = NULL,
  overwrite = FALSE,
  dest = NULL,
  profile = "default"
) {
  .assert_string(bucket, TRUE)
  .yml_remote_add_common(
    "s3",
    title,
    list(
      bucket = bucket,
      prefix = prefix,
      endpoint = endpoint,
      region = region,
      "aws-profile" = aws_profile,
      "path-style" = path_style
    ),
    structure,
    path_append_label,
    content,
    send_cue,
    send_strategy,
    send_inspect,
    overwrite,
    dest,
    profile
  )
}

#' @export
#' @rdname projr_yml_remote_add
projr_yml_remote_add_hf <- function(
  title,
  repo,
  repo_type = NULL,
  revision = NULL,
  prefix = NULL,
  token = NULL,
  structure = NULL,
  path_append_label = NULL,
  content = NULL,
  send_cue = NULL,
  send_strategy = NULL,
  send_inspect = NULL,
  overwrite = FALSE,
  dest = NULL,
  profile = "default"
) {
  .assert_string(repo, TRUE)
  .yml_remote_add_common(
    "hf",
    title,
    list(
      repo = repo,
      "repo-type" = repo_type,
      revision = revision,
      prefix = prefix,
      token = token
    ),
    structure,
    path_append_label,
    content,
    send_cue,
    send_strategy,
    send_inspect,
    overwrite,
    dest,
    profile
  )
}

#' Register a read-only source
#'
#' Register a download or producer project in the selected configuration.
#' Use [projr_yml_source_add()] to select it for builds and map directory
#' labels, e.g. `content = c("raw-data" = "output")`.
#'
#' @param title Remote name.
#' @param url HTTPS URL.
#' @param path For a URL, the downloaded file name. For a project, the
#'   producer's path relative to this project or an absolute path.
#' @param sha256 Expected SHA-256 of the downloaded file.
#' @param extract Extract downloaded archives when TRUE.
#' @param record Exact Zenodo record number.
#' @param concept Zenodo concept number, used instead of `record`.
#' @param draft Unpublished Zenodo deposition ID, used instead of `record` or
#'   `concept`. Requires a token with access to the draft. With
#'   `cue: if-change`, projr fetches the files again and verifies the MD5
#'   supplied by Zenodo for each file.
#' @param files Zenodo file names or wildcard patterns (`*` and `?`) to
#'   download. NULL downloads every file.
#' @param token Name of the Zenodo token. For example, `token = "lab"` requires
#'   `ZENODO_TOKEN_LAB`. Omit the name to use `ZENODO_TOKEN` when set or to
#'   read public records anonymously. projr sends the token only to the
#'   configured HTTPS API host and port.
#' @param repo GitHub producer as `owner/repo` or `owner/repo@branch`,
#'   used instead of `path`.
#' @param producer_profile Profile(s) to read in a local producer.
#' @param stage `"output"` (the default) or `"dev"` for a local producer.
#' @param profile Configuration file to write.
#' @param overwrite Replace an existing registration of the same type and title.
#' @return Invisibly, TRUE.
#' @export
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-remote-read")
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
#' # Read-only sources for raw data
#' projr_yml_remote_add_url("reference", url = "https://example.org/data.zip")
#' projr_yml_remote_add_zenodo("published", record = "123456")
#' projr_yml_remote_add_project("producer", path = "../producer", stage = "dev")
#' projr_yml_get()$remotes
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_yml_remote_add_url <- function(
  title,
  url,
  path = NULL,
  sha256 = NULL,
  extract = NULL,
  profile = "default",
  overwrite = FALSE
) {
  .yml_register_source(
    "url",
    title,
    list(url = url, path = path, sha256 = sha256, extract = extract),
    overwrite,
    profile
  )
}

#' @rdname projr_yml_remote_add_url
#' @export
projr_yml_remote_add_zenodo <- function(
  title,
  record = NULL,
  concept = NULL,
  files = NULL,
  extract = NULL,
  token = NULL,
  profile = "default",
  overwrite = FALSE,
  draft = NULL
) {
  .assert_chr(files)
  .yml_register_source(
    "zenodo",
    title,
    list(
      record = record,
      concept = concept,
      draft = draft,
      files = files,
      extract = extract,
      token = token
    ),
    overwrite,
    profile
  )
}

#' @rdname projr_yml_remote_add_url
#' @export
projr_yml_remote_add_project <- function(
  title,
  path = NULL,
  repo = NULL,
  producer_profile = NULL,
  stage = NULL,
  profile = "default",
  overwrite = FALSE
) {
  .assert_chr(producer_profile)
  .yml_register_source(
    "project",
    title,
    list(path = path, repo = repo, profile = producer_profile, stage = stage),
    overwrite,
    profile
  )
}

.yml_register_source <- function(type, title, settings, overwrite, profile) {
  .assert_string(title, TRUE)
  .assert_flag(overwrite, TRUE)
  .init_profile_name(profile)
  settings <- Filter(Negate(is.null), settings)
  definitions <- stats::setNames(list(settings), title)
  if (type == "project") {
    .yml_check_remote_project(definitions)
  } else {
    .yml_check_remote_download(type, definitions)
  }
  .yml_remote_register(type, title, settings, overwrite, profile)
}

#' @title Select a registered remote for publishing or as a source
#'
#' @description
#' `projr_yml_dest_add()` selects a remote registered under `remotes` (see
#' `projr_yml_remote_add_local()` and friends) for production builds to
#' publish to, under `build.dest`. `projr_yml_source_add()` selects one as a
#' source of raw inputs, under `build.source`.
#'
#' @param title character. A remote registered under `remotes`, by its title or
#'   as `<type>:<title>` when the title is used by more than one type.
#' @param content character vector or NULL. Labels or wildcard patterns
#'   (`*` and `?`) to publish or fetch. NULL uses the configured default
#'   (`content` for publishing or `get.content` for fetching), or else every
#'   eligible label.
#' @param send_cue "always" or "if-change". When to send.
#' @param send_strategy "upload-all", "upload-missing", "sync-purge" or
#'   "sync-diff". How to synchronise.
#' @param send_inspect "manifest", "file" or "none". What to compare against.
#' @param version character or NULL. `"latest"` or an x, x.y or x.y.z version
#'   to fetch.
#' @param cue,inspect,strategy,conflict Fetch settings for this source; see
#'   `vignette("configuration")`.
#' @param profile character. projr profile to write to. "default" writes to
#'   `_projr.yml`.
#' @return Invisibly returns `TRUE`.
#' @export
#' @rdname projr_yml_select_remote
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-dest-add")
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
#' projr_yml_remote_add_local("archive", path = "_archive")
#' # Publish the output to it at each production build
#' projr_yml_dest_add("archive", content = "output")
#' # Fetch raw data from it at each build
#' projr_yml_source_add("archive", content = "raw-data")
#' projr_yml_get()$build
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_yml_dest_add <- function(
  title,
  content = NULL,
  send_cue = NULL,
  send_strategy = NULL,
  send_inspect = NULL,
  profile = "default"
) {
  .yml_remote_select(
    "dest",
    title,
    list(
      content = content,
      cue = send_cue,
      strategy = send_strategy,
      inspect = send_inspect
    ),
    profile
  )
}

#' @export
#' @rdname projr_yml_select_remote
projr_yml_source_add <- function(
  title,
  content = NULL,
  version = NULL,
  cue = NULL,
  inspect = NULL,
  strategy = NULL,
  conflict = NULL,
  profile = "default"
) {
  .yml_remote_select(
    "source",
    title,
    list(
      content = content,
      version = version,
      cue = cue,
      inspect = inspect,
      strategy = strategy,
      conflict = conflict
    ),
    profile
  )
}

# Internals
# ---------

.yml_remote_add_common <- function(
  type,
  title,
  address,
  structure,
  path_append_label,
  content,
  send_cue,
  send_strategy,
  send_inspect,
  overwrite,
  dest,
  profile
) {
  .assert_string(title, TRUE)
  .assert_flag(overwrite, TRUE)
  .assert_flag(dest)
  .assert_string(profile, TRUE)
  .assert_chr(content)
  send <- Filter(
    Negate(is.null),
    list(cue = send_cue, strategy = send_strategy, inspect = send_inspect)
  )
  settings <- Filter(
    Negate(is.null),
    c(
      address,
      list(
        structure = structure,
        "path-append-label" = path_append_label,
        content = if (!is.null(content)) as.list(content),
        send = if (length(send)) send
      )
    )
  )
  .yml_remote_register(type, title, settings, overwrite, profile)
  if (is.null(dest)) {
    dest <- .yml_remote_ask_dest(type, title)
  }
  if (isTRUE(dest)) {
    .yml_remote_select("dest", paste0(type, ":", title), list(), profile)
  }
  invisible(TRUE)
}

.yml_remote_ask_dest <- function(type, title) {
  if (!.is_interactive_and_not_test()) {
    .cli_info(
      "Registered {type} remote '{title}'. To publish to it, run projr_yml_dest_add(\"{title}\")."
    )
    return(FALSE)
  }
  choice <- utils::menu(
    c("Yes", "No"),
    title = paste0(
      "Publish to '",
      title,
      "' in production builds? (adds it to build.dest)"
    )
  )
  identical(choice, 1L)
}

# Write `remotes.<type>.<title>`, then check the whole configuration and put
# the previous one back if the new entry is invalid.
.yml_remote_register <- function(type, title, settings, overwrite, profile) {
  types <- c(.opt_remote_get_type(), .opt_remote_source_type())
  .assert_in_single(type, types, TRUE)
  config <- .yml_get(profile)
  if (!overwrite && title %in% names(config[["remotes"]][[type]])) {
    stop(
      "remotes.",
      type,
      ".",
      title,
      " already exists. Use overwrite = TRUE to replace it.",
      call. = FALSE,
      class = "projr_invalid_input"
    )
  }
  inherited <- if (profile != "default") .yml_get_default()
  registry <- .yml_merge(inherited, config, list())[["remotes"]]
  others <- Filter(
    function(other) title %in% names(registry[[other]]),
    setdiff(types, type)
  )
  config[["remotes"]][[type]][title] <- list(
    if (length(settings)) settings else structure(list(), names = character())
  )
  # A bare selection of the other type's remote would now be ambiguous.
  if (length(others)) {
    for (role in c("dest", "source")) {
      selection <- config[["build"]][[role]] %||% inherited[["build"]][[role]]
      qualified <- .yml_selection_qualify(
        selection,
        role,
        title,
        others[[1L]]
      )
      if (!identical(selection, qualified)) {
        config[["build"]][[role]] <- qualified
      }
    }
  }
  .yml_set_checked(config, profile)
}

# Rename a bare `title` in `build.<role>` to `<type>:<title>`.
.yml_selection_qualify <- function(value, role, title, type) {
  if (is.null(value)) {
    return(value)
  }
  if (is.character(value)) {
    value[value == title] <- paste0(type, ":", title)
    return(value)
  }
  keys <- names(value) %||% rep("", length(value))
  for (i in seq_along(value)) {
    if (identical(keys[[i]], title)) {
      keys[[i]] <- paste0(type, ":", title)
    } else if (!nzchar(keys[[i]]) && identical(value[[i]], title)) {
      value[[i]] <- paste0(type, ":", title)
    } else if (
      !nzchar(keys[[i]]) &&
        is.list(value[[i]]) &&
        identical(names(value[[i]]), title)
    ) {
      names(value[[i]]) <- paste0(type, ":", title)
    }
  }
  if (!is.null(names(value))) {
    names(value) <- keys
  }
  value
}

# Add `title` (a registered remote) to `build.dest` or `build.source`, with
# its selection settings. An existing selection of it is replaced.
.yml_remote_select <- function(role, title, settings, profile) {
  .assert_string(title, TRUE)
  .assert_string(profile, TRUE)
  config <- .yml_get(profile)
  registry <- .yml_merge(.yml_get_default(), config, list())[["remotes"]]
  key <- paste0("build.", role)
  ref <- .yml_remote_ref_resolve(title, registry, key)
  others <- Filter(
    function(other) ref$title %in% names(registry[[other]]),
    setdiff(c(.opt_remote_get_type(), .opt_remote_source_type()), ref$type)
  )
  name <- if (length(others)) paste0(ref$type, ":", ref$title) else ref$title
  value <- config[["build"]][[role]] %||%
    .yml_get_default()[["build"]][[role]] %||%
    list()
  parsed <- if (role == "dest") {
    .yml_build_role_parse(value, key, c("content", .opt_build_send_names()))
  } else {
    .yml_build_source_parse(value)
  }
  selection <- c(
    parsed[["global"]],
    lapply(parsed[["remotes"]], function(x) {
      if (length(x)) x else structure(list(), names = character())
    })
  )
  selection <- selection[
    !names(selection) %in% c(ref$title, paste0(ref$type, ":", ref$title))
  ]
  settings <- Filter(Negate(is.null), settings)
  if (!is.null(settings[["content"]])) {
    settings[["content"]] <- as.list(settings[["content"]])
  }
  selection[name] <- list(
    if (length(settings)) settings else structure(list(), names = character())
  )
  config[["build"]][[role]] <- selection
  .yml_set_checked(config, profile)
}

.yml_set_checked <- function(config, profile) {
  path <- .yml_get_path(profile)
  previous <- .config_file_bytes(path)
  .yml_set(config, profile)
  tryCatch(
    projr_yml_check(if (profile == "default") NULL else profile),
    error = function(e) {
      if (is.null(previous)) {
        unlink(path)
      } else {
        writeBin(previous, path)
      }
      .config_state$live <- NULL
      stop(e)
    }
  )
  invisible(TRUE)
}
