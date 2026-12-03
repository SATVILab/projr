# github
# --------------------------
#' @rdname projr_init
#' @param user Character or `NULL`. GitHub username to use when creating the
#'   remote. Defaults to the authenticated user.
#' @param org Character or `NULL`. GitHub organisation that will own the
#'   repository. If supplied, it takes precedence over `user`.
#' @details
#' `projr_init_github()` also sets up GitHub tokens. Without a default token,
#' an interactive session asks for one (input hidden), checks it with GitHub
#' and stores it in git's credential store. Each GitHub remote whose `token`
#' key names a token (see `projr_yml_remote_add_github()`) is checked the same
#' way: a missing token is asked for and stored as `https://<name>@github.com`
#' in git's credential store, and projr reports whether it can push to the
#' remote's repository. Outside an interactive session it only reports what
#' is missing.
#' @export
projr_init_github <- function(
  user = NULL,
  org = NULL,
  public = FALSE,
  create_repo = TRUE,
  git_commit = TRUE
) {
  .assert_string(user)
  .assert_string(org)
  .assert_flag(public, TRUE)
  .assert_flag(create_repo, TRUE)
  .assert_flag(git_commit, TRUE)
  if (!.git_repo_check_exists()) {
    # offer create repository if it does not exist
    if (create_repo) {
      projr_init_git(git_commit)
    }
  }
  .init_github_token_default()
  result <- .init_github(TRUE, user, org, public)
  .init_github_token_remotes()
  invisible(result)
}

.git_gh_check_auth <- function(
  use_gh_if_available = TRUE,
  use_gitcreds_if_needed = TRUE
) {
  if (
    nzchar(.auth_get_github_pat(
      use_gh_if_available = use_gh_if_available,
      use_gitcreds_if_needed = use_gitcreds_if_needed
    ))
  ) {
    return(invisible(TRUE))
  }
  warning(
    "GitHub token not found.\n",
    "\n",
    "To allow creating a GitHub repository, please set it.\n",
    "\n",
    "To easily set it in less than two minutes, do the following:\n",
    "1. If you do not have a GitHub account, create one here: https://github.com\n", # nolint: line_length_linter.
    "2. Create a token at https://github.com/settings/tokens\n",
    "3. In R, run gitcreds::gitcreds_set()\n",
    "4. Paste the token from step 1 into the R command line (terminal), and press enter\n", # nolint: line_length_linter.
    "For more details, see https://happygitwithr.com/https-pat#tldr\n",
    "\n",
    "After doing the above:\n",
    "1. In R, rerun projr::projr_init()\n",
    "It will skip what's been done already and try set up GitHub again.\n",
    call. = FALSE
  )
  invisible(FALSE)
}

# ========================================
# GitHub
# ========================================

.init_github <- function(
  github,
  user,
  org,
  public,
  prompt = .is_interactive_and_not_test()
) {
  if (!github) {
    return(invisible(FALSE))
  }
  if (!.git_repo_check_exists()) {
    .cli_info(
      "Local Git repository does not exist, so skipping creation of GitHub repo."
    ) # nolint
    return(invisible(FALSE))
  }
  if (.git_remote_check_exists()) {
    .cli_info("GitHub remote already set, so skipping creation of GitHub repo.") # nolint
    return(invisible(FALSE))
  }
  .init_github_impl(user, org, public, prompt)
}

.init_github_impl <- function(
  user,
  org,
  public,
  prompt = .is_interactive_and_not_test()
) {
  if (is.null(org)) {
    .init_github_impl_user(user, public, prompt)
  } else {
    .init_github_impl_org(public, org, prompt)
  }
  invisible(TRUE)
}

.init_github_impl_user <- function(
  user,
  public,
  prompt = .is_interactive_and_not_test()
) {
  .auth_check_github("creating GitHub repository")
  token <- .auth_get_github_pat_find()
  login <- NULL
  if (is.null(user)) {
    login <- .init_github_token_login(token)
    user <- login
  }
  if (!.is_string(user)) {
    stop(
      "Failed to get GitHub user information. Please check your GitHub authentication."
    ) # nolint line_length_linter.
  }
  repo_name <- .init_project_name()
  if (
    .init_github_handle_existing_repo(
      owner = user,
      repo = repo_name,
      prompt = prompt
    )
  ) {
    return(invisible(FALSE))
  }

  login <- login %||% .init_github_token_login(token)
  if (!.is_string(login) || tolower(user) != tolower(login)) {
    stop(
      "The GitHub token does not belong to the requested user.",
      call. = FALSE
    )
  }
  .cli_info("Creating GitHub remote for user {user}")
  .init_github_create(
    repo_name,
    org = NULL,
    public,
    owner = user,
    token = token
  )
}

#' Check if GitHub repository exists
#'
#' @description
#' Uses the GitHub API to check if a repository exists for a given owner.
#'
#' @param owner Character string. Repository owner (username or organization).
#' @param repo Character string. Repository name.
#' @param api_url Character string. Optional GitHub API URL for enterprise instances.
#' @param token Character string. Optional GitHub token.
#'
#' @return Logical TRUE/FALSE if repository exists/doesn't exist.
#' @keywords internal
.gh_repo_check_exists_httr <- function(
  owner,
  repo,
  api_url = NULL,
  token = NULL
) {
  .assert_string(owner, required = TRUE)
  .assert_string(repo, required = TRUE)
  if (
    !grepl("^[A-Za-z0-9][A-Za-z0-9_-]*$", owner) ||
      !grepl("^[A-Za-z0-9_.-]+$", repo) ||
      repo %in% c(".", "..")
  ) {
    stop("Invalid GitHub repository owner or name.", call. = FALSE)
  }

  base <- .github_api_base(api_url)
  url <- sprintf("%s/repos/%s/%s", base, owner, repo)

  tok <- token %||% .auth_get_github_pat_find(api_url = api_url)
  headers <- c("Accept" = "application/vnd.github+json")
  if (.is_string(tok)) {
    headers["Authorization"] <- paste("token", tok)
  }

  resp <- .gh_request("GET", url, headers)
  status <- resp$status

  if (status == 200L) {
    TRUE
  } else if (status == 404L) {
    FALSE
  } else if (status == 401L || status == 403L) {
    stop(
      "GitHub API authentication error (status ",
      status,
      ") ",
      "when checking repository existence for '",
      owner,
      "/",
      repo,
      "'. ",
      "Please check your GITHUB_PAT is set correctly.",
      call. = FALSE
    )
  } else {
    stop(
      "Unexpected HTTP status from GitHub API: ",
      status,
      " (url: ",
      url,
      ")",
      call. = FALSE
    )
  }
}

#' Handle existing GitHub repository
#'
#' @description
#' Checks if a GitHub repository exists and prompts user to set it as remote
#' if it does. In non-interactive contexts, throws an error.
#'
#' @param owner Character string. Repository owner (username or organization).
#' @param repo Character string. Repository name.
#'
#' @param prompt Whether to ask before connecting an existing remote.
#' @return Invisible TRUE if repository doesn't exist or user chose to set remote.
#'   Otherwise stops with error.
#' @keywords internal
.init_github_handle_existing_repo <- function(
  owner,
  repo,
  prompt = .is_interactive_and_not_test()
) {
  .assert_string(owner, required = TRUE)
  .assert_string(repo, required = TRUE)

  if (!.gh_repo_check_exists_httr(owner = owner, repo = repo)) {
    return(invisible(FALSE))
  }

  repo_url <- sprintf("%s/%s/%s", .auth_github_host(), owner, repo)

  if (prompt) {
    .cli_info("GitHub repository already exists: {repo_url}")
    response <- utils::menu(
      c("Yes", "No"),
      title = paste0(
        "The repository '",
        owner,
        "/",
        repo,
        "' already exists on GitHub.\n",
        "Do you want to set it as the Git remote for this project?"
      )
    )

    if (response == 1L) {
      # Set the remote
      tryCatch(
        .git_remote_add("origin", repo_url),
        error = function(e) {
          stop(
            "Failed to set GitHub remote: ",
            conditionMessage(e),
            call. = FALSE
          )
        }
      )
      .cli_success("Set {repo_url} as Git remote 'origin'")
      return(invisible(TRUE))
    } else {
      stop(
        "GitHub repository '",
        owner,
        "/",
        repo,
        "' already exists. ",
        "Please choose a different repository name or set it as remote manually.",
        call. = FALSE
      )
    }
  } else {
    stop(
      "GitHub repository '",
      owner,
      "/",
      repo,
      "' already exists at ",
      repo_url,
      ". ",
      "Cannot proceed in non-interactive mode. ",
      "Either use a different repository name or set it as remote manually with:\n",
      "  git remote add origin ",
      repo_url,
      call. = FALSE
    )
  }
}

.init_github_impl_org <- function(
  public,
  org,
  prompt = .is_interactive_and_not_test()
) {
  .cli_info("Creating GitHub remote for organisation {org}")
  repo_name <- .init_project_name()
  if (
    .init_github_handle_existing_repo(
      owner = org,
      repo = repo_name,
      prompt = prompt
    )
  ) {
    return(invisible(FALSE))
  }
  .init_github_create(repo = repo_name, org = org, public = public)
}

# Create the GitHub repository, add it as `origin` and push the current
# branch to it with upstream tracking (what usethis::use_github() did).
.init_github_create <- function(repo, org, public, owner = org, token = NULL) {
  created <- tryCatch(
    .gh_repo_create_httr(
      name = repo,
      org = org,
      private = !public,
      token = token,
      description = .init_github_repo_description()
    ),
    error = function(e) {
      msg <- conditionMessage(e)
      .cli_info("Failed to create GitHub remote: {msg}")
      .cli_info("Can try again later with:")
      if (is.null(org)) {
        .cli_info("projr::projr_init_github(public = {public})")
      } else {
        .cli_info(
          "projr::projr_init_github(org = '{org}', public = {public})"
        )
      }
      NULL
    }
  )
  if (is.null(created)) {
    return(invisible(FALSE))
  }
  html_url <- created[["html_url"]]
  clone_url <- created[["clone_url"]]
  expected <- paste(sub("/$", "", .auth_github_host()), owner, repo, sep = "/")
  if (
    !identical(tolower(html_url), tolower(expected)) ||
      !identical(tolower(clone_url), tolower(paste0(expected, ".git"))) ||
      !identical(created[["private"]], !public)
  ) {
    stop(
      "GitHub returned a different repository URL or visibility than requested.",
      call. = FALSE
    )
  }
  .cli_success("Created GitHub repository {html_url}")
  branch <- .git_branch_get()
  pushed <- tryCatch(
    {
      .cli_info("Setting remote origin to {clone_url}")
      .git_remote_add("origin", clone_url)
      .cli_info(
        "Pushing {branch} branch to GitHub and setting origin/{branch} as upstream branch."
      )
      .git_push_set_upstream("origin", branch)
      TRUE
    },
    error = function(e) {
      msg <- conditionMessage(e)
      .cli_info("Failed to set up or push to the GitHub remote: {msg}")
      .cli_info("Can try again later with:")
      if (!.is_string(.git_remote_url_get("origin"))) {
        .cli_info("git remote add origin {clone_url}")
      }
      .cli_info("git push --set-upstream origin {branch}")
      FALSE
    }
  )
  if (pushed) {
    .cli_success("GitHub remote created successfully!")
  }
  invisible(pushed)
}

# GitHub repository description: a package's Title, as usethis used.
.init_github_repo_description <- function() {
  if (!.init_is_package()) {
    return("")
  }
  title <- tryCatch(
    desc::desc_get_field(
      "Title",
      default = "",
      file = .path_get("DESCRIPTION")
    ),
    error = function(e) ""
  )
  # skip the unfilled placeholder in projr's DESCRIPTION template
  if (!.is_string(title) || grepl("{{", title, fixed = TRUE)) {
    return("")
  }
  gsub("\n", " ", title)
}

#' Create a GitHub repository
#'
#' @description
#' Creates a repository for the authenticated user (`POST /user/repos`) or for
#' an organisation (`POST /orgs/{org}/repos`).
#'
#' @param name Character string. Repository name.
#' @param org Character string or `NULL`. Organisation to own the repository.
#' @param private Logical. Whether the repository is private.
#' @param description Character string. Repository description.
#' @param api_url Character string. Optional GitHub API URL for enterprise instances.
#' @param token Character string. Optional GitHub token.
#'
#' @return The created repository, as parsed from GitHub's response
#'   (including `html_url` and `clone_url`).
#' @keywords internal
.gh_repo_create_httr <- function(
  name,
  org = NULL,
  private = TRUE,
  description = "",
  api_url = NULL,
  token = NULL
) {
  .assert_string(name, required = TRUE)
  .assert_string(org)
  .assert_flag(private, required = TRUE)
  base <- .github_api_base(api_url)
  url <- if (is.null(org)) {
    paste0(base, "/user/repos")
  } else {
    sprintf("%s/orgs/%s/repos", base, utils::URLencode(org, reserved = TRUE))
  }
  tok <- token %||% .auth_get_github_pat_find(api_url = api_url)
  if (!.is_string(tok)) {
    stop("No GitHub token found to create the repository.", call. = FALSE)
  }
  body <- list(name = name, description = description, private = private)
  resp <- .gh_api_post(url, body, tok)
  if (identical(resp$status, 201L)) {
    return(resp$body)
  }
  detail <- resp$body[["message"]]
  errors <- vapply(
    resp$body[["errors"]] %||% list(),
    function(x) if (is.list(x)) x[["message"]] %||% "" else as.character(x),
    character(1)
  )
  detail <- paste(c(detail, errors[nzchar(errors)]), collapse = "; ")
  stop(
    "GitHub could not create repository '",
    org %||% "<user>",
    "/",
    name,
    "' (HTTP ",
    resp$status,
    ")",
    if (nzchar(detail)) paste0(": ", detail),
    call. = FALSE
  )
}

# POST `body` as JSON to a GitHub API `url`; the request seam for tests.
.gh_api_post <- function(url, body, token) {
  resp <- .gh_request(
    "POST",
    url,
    c(
      Accept = "application/vnd.github+json",
      Authorization = paste("token", token)
    ),
    body_json = body
  )
  list(
    status = resp$status,
    body = tryCatch(.gh_response_json(resp), error = function(e) NULL)
  )
}
