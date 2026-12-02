# GitHub tokens for projr_init_github()
# =====================================
#
# The default token (GITHUB_PAT, gh, git's credential store, GH_TOKEN,
# GITHUB_TOKEN) creates the project's repository. Each GitHub remote with a
# `token` key uses the token of that name instead (see `R/auth.R`). In an
# interactive session, projr asks for a missing token without showing it,
# checks it with GitHub and stores it in git's credential store, where git
# and other tools find it too. Outside one, it reports what is missing.

.init_github_token_default <- function() {
  if (nzchar(.auth_get_github_pat_find())) {
    return(invisible(TRUE))
  }
  if (!.is_interactive_and_not_test()) {
    return(invisible(FALSE))
  }
  .cli_info("No GitHub token was found.")
  token <- .init_github_token_read(
    "Paste a GitHub token (input is hidden; create one at https://github.com/settings/tokens): "
  )
  login <- .init_github_token_login(token)
  .auth_github_store_token(token)
  .cli_success("Stored the GitHub token for {login} in git's credential store")
  invisible(TRUE)
}

# Check every GitHub remote that names a token; returns a data frame.
.init_github_token_remotes <- function(profile = "default") {
  remotes <- .yml_get(profile)[["remotes"]][["github"]]
  rows <- list()
  for (title in names(remotes)) {
    name <- remotes[[title]][["token"]]
    if (!.is_string(name)) {
      next
    }
    repo <- remotes[[title]][["repo"]] %||%
      tryCatch(.gh_repo_get(), error = function(e) NULL)
    rows[[title]] <- .init_github_token_remote(title, name, repo)
  }
  if (!length(rows)) {
    return(invisible(NULL))
  }
  invisible(do.call(rbind, rows))
}

.init_github_token_remote <- function(title, name, repo) {
  token <- .auth_github_named_token(name)
  if (!.is_string(token)) {
    if (!.is_interactive_and_not_test()) {
      .cli_info(
        "GitHub remote '{title}': no token named '{name}'. Set {.auth_github_token_env_name(name)} or run projr_init_github() interactively."
      )
      return(.init_github_token_row(title, repo, name, NA, FALSE))
    }
    token <- .init_github_token_read(paste0(
      "Paste the GitHub token to store as '",
      name,
      "' for remote '",
      title,
      "' (input is hidden): "
    ))
    .init_github_token_login(token)
    .auth_github_store_token(token, name = name)
    .cli_success(
      "Stored the GitHub token '{name}' in git's credential store"
    )
  }
  login <- .init_github_token_login(token)
  can_push <- if (.is_string(repo)) .init_github_token_can_push(token, repo)
  if (isFALSE(can_push)) {
    .cli_info(
      "GitHub remote '{title}': the token '{name}' ({login}) cannot push to {repo}."
    )
  } else {
    .cli_success("GitHub remote '{title}': using token '{name}' ({login})")
  }
  .init_github_token_row(title, repo, name, login, isTRUE(can_push))
}

.init_github_token_row <- function(title, repo, name, login, writable) {
  data.frame(
    title = title,
    repo = repo %||% NA_character_,
    token = name,
    account = login %||% NA_character_,
    writable = writable
  )
}

# askpass hides the input in the console, RStudio and Positron.
.init_github_token_read <- function(prompt) {
  token <- askpass::askpass(prompt) %||% ""
  if (!nzchar(token)) {
    stop("No token was entered.", call. = FALSE, class = "projr_invalid_input")
  }
  token
}

.init_github_token_get <- function(path, token) {
  url <- paste0(.github_api_base(NULL), path)
  resp <- .gh_request(
    "GET",
    url,
    c(
      Accept = "application/vnd.github+json",
      Authorization = paste("token", token)
    )
  )
  list(
    status = resp$status,
    body = tryCatch(.gh_response_json(resp), error = function(e) NULL)
  )
}

# The account a token belongs to; stops if GitHub rejects the token.
.init_github_token_login <- function(token) {
  out <- .init_github_token_get("/user", token)
  if (!identical(out$status, 200L)) {
    stop(
      "GitHub rejected the token (HTTP ",
      out$status,
      ").",
      call. = FALSE,
      class = "projr_invalid_input"
    )
  }
  out$body$login
}

# Whether the token can push to `repo` (owner/name); NA if unknown.
.init_github_token_can_push <- function(token, repo) {
  out <- .init_github_token_get(paste0("/repos/", repo), token)
  if (!identical(out$status, 200L)) {
    return(if (identical(out$status, 404L)) FALSE else NA)
  }
  isTRUE(out$body$permissions$push)
}
