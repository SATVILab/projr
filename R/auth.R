# github
.auth_get_github_pat <- function(
  init = FALSE,
  use_gh_if_available = TRUE,
  use_gitcreds_if_needed = TRUE
) {
  pat <- .auth_get_github_pat_find(
    use_gh_if_available = use_gh_if_available,
    use_gitcreds_if_needed = use_gitcreds_if_needed
  )
  if (.is_string(pat)) {
    return(invisible(pat))
  }
  .auth_get_github_pat_warn(init)
  pat
}


.auth_get_github_pat_find <- function(
  api_url = NULL,
  use_gh_if_available = TRUE,
  use_gitcreds_if_needed = TRUE
) {
  # A Zenodo archive sent through the GitHub layer uses its Zenodo token.
  if (.zen_active()) {
    return(.zen_token() %||% "")
  }
  # 0. The named token of the remote in scope (`remotes.github.<title>.token`)
  name <- getOption("projr.github.token_name")
  if (.is_string(name)) {
    pat <- .auth_github_named_token(name, api_url)
    if (.is_string(pat)) {
      return(pat)
    }
  }

  # 1. Direct env vars we explicitly honour
  pat <- .auth_token_normalize(Sys.getenv("GITHUB_PAT", unset = ""))
  if (.is_string(pat)) {
    return(pat)
  }

  # 2. Prefer gh if installed, but do not require it
  if (requireNamespace("gh", quietly = TRUE) && use_gh_if_available) {
    token <- tryCatch(
      suppressWarnings(gh::gh_token(api_url)) |>
        .auth_token_normalize(),
      error = function(e) ""
    )
    if (nzchar(token)) {
      return(token)
    }
  }

  # 3. Fallback: the git credential store, via gitcreds
  if (use_gitcreds_if_needed) {
    token <- .auth_get_github_pat_find_gitcreds(api_url)
    if (nzchar(token)) {
      return(token)
    }
  }

  # 4. Fallback to GH_TOKEN
  token <- Sys.getenv("GH_TOKEN", "") |>
    .auth_token_normalize()
  if (nzchar(token)) {
    return(token)
  }

  # 5. Fallback to GITHUB_TOKEN
  token <- Sys.getenv("GITHUB_TOKEN", "") |>
    .auth_token_normalize()
  if (nzchar(token)) {
    return(token)
  }

  # 6. Final fallback: stored token (keyring / protected file)
  .auth_token_read_stored("github")
}


# The web host for an API URL: github.com, or a GitHub Enterprise host.
.auth_github_host <- function(api_url = NULL) {
  url <- .github_api_base(api_url)
  origin <- .https_origin(url, "GitHub")
  if (identical(origin, "api.github.com:443")) {
    "https://github.com"
  } else if (grepl("^api[.][a-z0-9-]+[.]ghe[.]com:443$", origin)) {
    paste0("https://", sub(":443$", "", substring(origin, 5L)))
  } else {
    # For Enterprise, strip the /api/v3 suffix (and optional trailing slash)
    sub("/api/v3/?$", "", url)
  }
}

.auth_get_github_pat_find_gitcreds <- function(api_url = NULL, name = NULL) {
  if (!is.null(name) && !.auth_token_name_valid(name)) {
    stop("Invalid token name: ", name, call. = FALSE)
  }
  host <- .auth_github_host(api_url)
  # A named token is the credential stored for that user name on the host,
  # https://<name>@github.com. Skip gitcreds' per-host cache, which does not
  # distinguish user names.
  url <- if (is.null(name)) host else sub("://", paste0("://", name, "@"), host)
  creds <- tryCatch(
    suppressWarnings(gitcreds::gitcreds_get(
      url,
      use_cache = is.null(name),
      set_cache = is.null(name)
    )),
    gitcreds_nogit_error = function(e) NULL,
    gitcreds_no_credentials = function(e) NULL,
    error = function(e) NULL,
    # Catch any other condition types
    condition = function(e) NULL
  )

  if (is.null(creds)) "" else .auth_token_normalize(creds$password)
}

# Named GitHub tokens
# -------------------
#
# A GitHub remote's `token` names the token it uses, so `_projr.yml` holds no
# secret and each person stores their own token under the same name. projr
# uses the environment variable GITHUB_PAT_<NAME> (name in upper case, other
# characters as `_`; for CI), else git's credential store entry for
# https://<name>@github.com, else the usual chain (GITHUB_PAT, gh, gitcreds,
# GH_TOKEN, GITHUB_TOKEN).

.auth_github_token_env_name <- function(name) {
  paste0("GITHUB_PAT_", toupper(gsub("[^A-Za-z0-9]", "_", name)))
}

.auth_github_named_token <- function(name, api_url = NULL) {
  pat <- .auth_token_normalize(Sys.getenv(.auth_github_token_env_name(name)))
  if (.is_string(pat)) {
    return(pat)
  }
  gh_var <- paste0("GH_TOKEN_", toupper(gsub("[^A-Za-z0-9]", "_", name)))
  pat <- .auth_token_normalize(Sys.getenv(gh_var))
  if (.is_string(pat)) {
    return(pat)
  }
  pat <- .auth_get_github_pat_find_gitcreds(api_url, name = name)
  if (.is_string(pat)) {
    return(pat)
  }
  .auth_token_read_stored("github", name)
}

# Run `code` with `name` as the GitHub token name for API calls.
.with_github_token <- function(name, code) {
  previous <- options(projr.github.token_name = name)
  on.exit(options(previous))
  force(code)
}

# Store `token` in git's credential store as https://<name>@<host>, or for
# the host itself when `name` is NULL.
.auth_github_store_token <- function(token, name = NULL, api_url = NULL) {
  host <- sub("^https?://", "", .auth_github_host(api_url))
  creds <- list(
    protocol = "https",
    host = host,
    username = name %||% "PersonalAccessToken",
    password = token
  )
  gitcreds::gitcreds_approve(creds)
  invisible(TRUE)
}

# Helper function to normalize authentication tokens
# Ensures consistent representation of empty/missing tokens as ""
.auth_token_normalize <- function(token) {
  if (is.null(token) || length(token) != 1L || is.na(token)) {
    return("")
  }
  if (!is.character(token)) {
    return("")
  }
  token
}

.auth_get_github_pat_warn <- function(init = FALSE) {
  warning(
    "No GitHub authentication could be found.\n", # nolint
    "\n", # nolint
    .auth_get_github_pat_instr(),
    "\n", # nolint
    .auth_get_github_pat_instr_init(init),
    call. = FALSE
  )
}

.auth_get_github_pat_instr <- function() {
  c(
    "GitHub authentication is required to create or use a GitHub ", # nolint
    "repository.\n", # nolint
    "\n", # nolint
    "You can set this up in under two minutes:\n", # nolint
    "1. If you do not have a GitHub account, create one at ", # nolint
    "https://github.com\n", # nolint
    "2. Create a personal access token at ", # nolint
    "https://github.com/settings/tokens\n", # nolint
    "3. In R, run gitcreds::gitcreds_set()\n", # nolint
    "4. Paste the token you copied from your browser into the R ", # nolint
    "   console and press Enter\n", # nolint
    "\n", # nolint
    "After this, projr will automatically detect your GitHub ", # nolint
    "credentials when needed.\n", # nolint
    "\n", # nolint
    "For more details, see https://happygitwithr.com/https-pat#tldr\n" # nolint
  )
}

.auth_get_github_pat_instr_init <- function(init = TRUE) {
  if (!init) {
    return(NULL)
  }
  c(
    "After doing the above:\n", # nolint
    "1. In R, rerun projr::projr_init()\n", # nolint
    "It will skip what's been done already and try set up GitHub again." # nolint
  )
}

#' @title Two-minutes or less authorisation instructions
#'
#' @description Print easy-to-follow,
#' step-by-step instructions for authorisation
#' to GitHub.
#' @return Invisibly returns `NULL`, called for its side effect of printing
#'   authentication instructions.
#' @export
#' @rdname instr_auth
#' @examples
#' projr_instr_auth_github()
projr_instr_auth_github <- function() {
  .cli_info(
    "{instr}",
    instr = paste(.auth_get_github_pat_instr(), collapse = " ")
  )
}

# auth check functions (throw errors if auth is missing)
# ------------------------------------------------------

#' Check GitHub authentication
#'
#' @description
#' Checks if GitHub authentication is available. Throws an error if not.
#' Used internally before making GitHub API calls.
#'
#' @param context Character string describing the operation context for error messages.
#' Default is NULL.
#'
#' @return Invisible TRUE if authentication is available.
#' @keywords internal
.auth_check_github <- function(context = NULL) {
  pat <- .auth_get_github_pat_find()
  if (.is_string(pat)) {
    return(invisible(TRUE))
  }
  .auth_check_github_error(context)
}

.auth_check_github_error <- function(context = NULL) {
  context_msg <- if (!is.null(context)) {
    paste0("GitHub authentication is required for: ", context, "\n\n")
  } else {
    "GitHub authentication is required.\n\n"
  }

  stop(
    context_msg,
    paste(.auth_get_github_pat_instr(), collapse = ""),
    call. = FALSE
  )
}

# Token names select environment variables and stored credentials.
.auth_token_name_valid <- function(name) {
  grepl("^[A-Za-z0-9][A-Za-z0-9._-]*$", name)
}
