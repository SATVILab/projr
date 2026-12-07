#' @title Set up Hugging Face repositories and buckets for publishing
#'
#' @description
#' Prepares everything an `hf` remote needs, asking only about what is
#' missing, so it is safe to run again:
#'
#' 1. **A runner for projr's helper.** A Python with `huggingface_hub`
#'    (>= 1.0 for repositories, >= 2.6.0 for buckets) and `hf_xet`, or else uv,
#'    which provides Python and the packages itself. Without either, projr
#'    offers to install uv (`projr_uv_install()`).
#' 2. **The remote.** With `repo`, registers `remotes.hf.<title>` unless it
#'    exists. Without it, checks every `hf` remote in the configuration (or
#'    only `title`).
#' 3. **A token.** Each remote's `token` key names its token. projr uses the
#'    environment variable `HF_TOKEN_<NAME>` (the name in upper case, other
#'    characters as `_`; for CI), else the token stored under that name, else
#'    `HF_TOKEN` or the active `hf auth login`. When none works, projr asks
#'    for a token without showing it, checks it with Hugging Face and stores it
#'    under the name in `huggingface_hub`'s token store (`stored_tokens` in
#'    the Hugging Face cache directory), which the `hf` command-line tool and
#'    other Python tools share. It does not change the active login. A remote
#'    without a `token` key gets one named after the repository's namespace.
#'    Tokens are never written to `_projr.yml`.
#' 4. **The repository or bucket.** Checks it exists, offering to create it
#'    (private by default), and that the token can write to it.
#'
#' Outside an interactive session it only checks, and stops at the first
#' problem with instructions.
#'
#' @param title character or NULL. Name of the remote under `remotes.hf`.
#'   With `repo`, defaults to `"hf"`. Without `repo`, `NULL` checks every `hf`
#'   remote.
#' @param repo character or NULL. Hub repository or bucket (`namespace/name`) to
#'   register as `title`.
#' @param repo_type "dataset", "model" or "bucket". Used when registering or creating.
#'   Default is "dataset".
#' @param token character or NULL. Name of the token for a newly registered
#'   remote. Default (NULL) names it after the repository's namespace.
#' @param private logical. Whether a repository projr creates is private.
#'   Default is TRUE.
#' @param create logical or NULL. Whether to create a missing repository.
#'   NULL (default) asks in an interactive session and otherwise stops.
#' @param dest logical or NULL. Whether a newly registered remote is also
#'   selected for publishing (`build.dest`). NULL (default) asks in an
#'   interactive session.
#' @param profile character. Configuration profile to update. Default is
#'   "default".
#'
#' @return Invisibly, a data frame with one row per remote: `title`, `repo`,
#'   `account`, `token_source` and `writable`.
#' @seealso [projr_yml_remote_add_hf()], [projr_uv_install()]
#' @export
#' @examples
#' \dontrun{
#' # Needs network access and a Hugging Face token
#' projr_init_hf("hub", repo = "owner/data", token = "projr")
#' }
projr_init_hf <- function(
  title = NULL,
  repo = NULL,
  repo_type = "dataset",
  token = NULL,
  private = TRUE,
  create = NULL,
  dest = NULL,
  profile = "default"
) {
  .assert_string(title)
  .assert_string(repo)
  .assert_in_single(repo_type, c("dataset", "model", "bucket"), TRUE)
  .assert_string(token)
  .assert_flag(private, TRUE)
  .assert_flag(create)
  .assert_flag(dest)
  .assert_string(profile, TRUE)

  # Find a runner for each configured remote (offers to install uv).
  .hf_state$runner <- NULL
  .hf_state$runner_bucket <- NULL
  .hf_state$checked <- NULL

  # 2. The remotes.
  if (!is.null(repo)) {
    title <- title %||% "hf"
    existing <- .yml_get(profile)[["remotes"]][["hf"]][[title]]
    if (is.null(existing)) {
      .with_hf_target(list("repo-type" = repo_type), .hf_helper_check())
      projr_yml_remote_add_hf(
        title,
        repo = repo,
        repo_type = if (repo_type != "dataset") repo_type,
        token = token %||% .hf_init_token_default(repo),
        dest = dest,
        profile = profile
      )
    } else if (
      !identical(existing[["repo"]], repo) ||
        (!missing(repo_type) && !identical(.hf_repo_type(existing), repo_type))
    ) {
      stop(
        "remotes.hf.",
        title,
        " already points to the ",
        .hf_repo_type(existing),
        " ",
        existing[["repo"]],
        ". Choose another title.",
        call. = FALSE,
        class = "projr_invalid_input"
      )
    }
  }
  remotes <- .yml_get(profile)[["remotes"]][["hf"]]
  titles <- if (is.null(title)) names(remotes) else title
  missing <- setdiff(titles, names(remotes))
  if (length(missing) || !length(titles)) {
    stop(
      if (length(missing)) {
        paste0("remotes.hf.", missing[[1]], " is not registered. ")
      } else {
        "No hf remotes are registered. "
      },
      "Give `repo` to register one.",
      call. = FALSE,
      class = "projr_invalid_input"
    )
  }

  rows <- lapply(titles, function(nm) {
    .hf_init_remote(nm, remotes[[nm]], private, create, profile)
  })
  out <- do.call(rbind, rows)
  invisible(out)
}

.hf_init_token_default <- function(repo) {
  sub("/.*$", "", repo)
}

.hf_init_remote <- function(title, settings, private, create, profile) {
  repo <- settings[["repo"]]
  repo_type <- settings[["repo-type"]] %||% "dataset"
  .with_hf_target(settings, .hf_helper_check())
  args <- list(repo = repo, repo_type = repo_type)

  # A remote without a token name gets one, so its token can be stored.
  token_name <- settings[["token"]]
  if (is.null(token_name)) {
    token_name <- .hf_init_token_default(repo)
    .hf_init_set_token_name(title, token_name, profile)
  }
  args$token_name <- token_name

  # 3. A token that works and can write.
  who <- tryCatch(.hf_helper_run("whoami", args), error = function(e) e)
  access <- if (!inherits(who, "error")) .hf_helper_run("access", args)
  if (
    inherits(who, "error") || isFALSE(access$write) && isTRUE(access$exists)
  ) {
    problem <- if (inherits(who, "error")) {
      "no working token was found"
    } else {
      paste0("the token (", who$source, ") cannot write to ", repo)
    }
    if (!.is_interactive_and_not_test()) {
      stop(
        "hf remote '",
        title,
        "': ",
        problem,
        ". Run projr_init_hf() in an ",
        "interactive session to store a token named '",
        token_name,
        "', or ",
        "set the environment variable ",
        .hf_token_env_name(token_name),
        ".",
        call. = FALSE,
        class = c("projr_hf_auth", "projr_hf_error")
      )
    }
    .cli_info("hf remote '{title}': {problem}.")
    .hf_init_store_token(token_name, repo)
    who <- .hf_helper_run("whoami", args)
    access <- .hf_helper_run("access", args)
  }

  # 4. The repository.
  if (!isTRUE(access$exists)) {
    .hf_init_create(title, args, private, create)
    access <- .hf_helper_run("access", args)
  }
  if (!isTRUE(access$write)) {
    stop(
      "hf remote '",
      title,
      "': the token (",
      who$source,
      ") cannot write ",
      "to ",
      repo,
      ". Give it write access to that repository on ",
      "huggingface.co/settings/tokens, or store another token named '",
      token_name,
      "'.",
      call. = FALSE,
      class = c("projr_hf_auth", "projr_hf_error")
    )
  }
  .cli_success(
    "hf remote '{title}': {repo} is writable as {who$name} ({who$source})"
  )
  data.frame(
    title = title,
    repo = repo,
    account = who$name %||% NA_character_,
    token_source = who$source %||% NA_character_,
    writable = TRUE
  )
}

.hf_token_env_name <- function(token_name) {
  paste0("HF_TOKEN_", toupper(gsub("[^A-Za-z0-9]", "_", token_name)))
}

.hf_init_set_token_name <- function(title, token_name, profile) {
  config <- .yml_get(profile)
  config[["remotes"]][["hf"]][[title]][["token"]] <- token_name
  .yml_set_checked(config, profile)
  .cli_info("Set remotes.hf.{title}.token to '{token_name}'")
}

# Ask for a token without echoing it, check it and store it under its name.
.hf_init_store_token <- function(token_name, repo) {
  prompt <- paste0(
    "Paste a Hugging Face token with write access to ",
    repo,
    " (input is hidden; create one at huggingface.co/settings/tokens): "
  )
  value <- .hf_init_read_secret(prompt)
  if (!nzchar(value)) {
    stop("No token was entered.", call. = FALSE, class = "projr_hf_auth")
  }
  .hf_helper_run("save", list(token = value, token_name = token_name))
  .cli_success(
    "Stored the token as '{token_name}' in huggingface_hub's token store"
  )
  invisible(TRUE)
}

# askpass hides the input in the console, RStudio and Positron.
.hf_init_read_secret <- function(prompt) {
  askpass::askpass(prompt) %||% ""
}

.hf_init_create <- function(title, args, private, create) {
  if (is.null(create)) {
    create <- .is_interactive_and_not_test() &&
      identical(
        utils::menu(
          c("Yes", "No"),
          title = paste0(
            args$repo,
            " does not exist. Create it as a ",
            if (private) "private " else "public ",
            args$repo_type,
            "?"
          )
        ),
        1L
      )
  }
  if (!isTRUE(create)) {
    stop(
      "hf remote '",
      title,
      "': ",
      args$repo,
      " does not exist. Create it ",
      "on huggingface.co or run projr_init_hf(create = TRUE).",
      call. = FALSE,
      class = c("projr_hf_not_found", "projr_hf_error")
    )
  }
  .hf_helper_run("create", c(args, list(private = private)))
  .cli_success("Created {args$repo_type} {args$repo}")
  invisible(TRUE)
}
