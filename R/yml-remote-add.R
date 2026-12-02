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
#'   the Hub repository (`namespace/name`), which must already exist.
#' @param tag character or NULL. GitHub release tag; defaults to `title`.
#' @param branch character or NULL. Branch a new release tag targets.
#' @param bucket character. S3 bucket, which must already exist.
#' @param prefix character or NULL. Key prefix in the bucket, or path prefix
#'   in the Hugging Face repository; the root by default.
#' @param repo_type "dataset" or "model". Hugging Face repository type.
#'   Default (NULL) is "dataset".
#' @param revision character or NULL. Hugging Face branch to publish to and
#'   read from. Default (NULL) is "main".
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
#'   Default (NULL) uses the usual lookup directly.
#' @param endpoint character or NULL. Service URL of an S3-compatible
#'   provider, such as `https://<namespace>.s3.hf.co` for Hugging Face. Omit
#'   for AWS.
#' @param region character or NULL. Defaults to `us-east-1`.
#' @param aws_profile character or NULL. Profile in your AWS credentials file.
#'   Credentials are never written to `_projr.yml`.
#' @param path_style logical or NULL. Path-style requests; on by default when
#'   `endpoint` is set.
#' @param structure "archive" (default), "latest", or "cas" for a content-addressed tree archive.
#' @param path_append_label logical or NULL. Whether each label gets its own
#'   directory. Default (NULL) is TRUE.
#' @param content character vector or NULL. Labels the remote already holds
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
#' @examples
#' \dontrun{
#' projr_yml_remote_add_s3(
#'   "archive",
#'   bucket = "my-analysis",
#'   endpoint = "https://my-namespace.s3.hf.co"
#' )
#' projr_yml_dest_add("archive", content = c("raw-data", "output"))
#' projr_yml_remote_add_hf("hub", repo = "my-namespace/my-analysis-data")
#' }
#' @export
#' @rdname projr_yml_remote_add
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
  .yml_remote_add_common(
    "github",
    title,
    list(repo = repo, tag = tag, branch = branch, token = token),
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
#' @param content character vector or NULL. Labels to publish or fetch. NULL
#'   uses the remote's declared `content`, or else every eligible label.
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
#' @examples
#' \dontrun{
#' projr_yml_dest_add("archive", content = "output")
#' projr_yml_source_add("archive", content = "raw-data")
#' }
#' @export
#' @rdname projr_yml_select_remote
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
  .assert_in_single(type, .opt_remote_get_type(), TRUE)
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
  others <- Filter(
    function(other) title %in% names(config[["remotes"]][[other]]),
    setdiff(.opt_remote_get_type(), type)
  )
  config[["remotes"]][[type]][title] <- list(
    if (length(settings)) settings else structure(list(), names = character())
  )
  # A bare selection of the other type's remote would now be ambiguous.
  if (length(others)) {
    for (role in c("dest", "source")) {
      config[["build"]][[role]] <- .yml_selection_qualify(
        config[["build"]][[role]],
        role,
        title,
        others[[1L]]
      )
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
  key <- paste0("build.", role)
  ref <- .yml_remote_ref_resolve(title, config[["remotes"]], key)
  others <- Filter(
    function(other) ref$title %in% names(config[["remotes"]][[other]]),
    setdiff(.opt_remote_get_type(), ref$type)
  )
  name <- if (length(others)) paste0(ref$type, ":", ref$title) else ref$title
  options <- if (role == "dest") {
    c("content", .opt_build_send_names())
  } else {
    c("content", names(.opt_remote_fetch_get()))
  }
  parsed <- .yml_build_role_parse(
    config[["build"]][[role]] %||% list(),
    key,
    options
  )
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
  previous <- .yml_get(profile)
  .yml_set(config, profile)
  tryCatch(
    projr_yml_check(if (profile == "default") NULL else profile),
    error = function(e) {
      .yml_set(previous, profile)
      stop(e)
    }
  )
  invisible(TRUE)
}
