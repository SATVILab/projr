#' Configure remote authentication tokens
#'
#' @description
#' Store and verify authentication tokens for GitHub (`projr_auth_gh()`),
#' Hugging Face (`projr_auth_hf()`), and Zenodo (`projr_auth_zenodo()`), and
#' inspect active credential sources (`projr_auth_status()`).
#'
#' Tokens are never written into `_projr.yml` or repository files. Storage
#' adapts to the platform:
#'
#' - **Unscoped GitHub:** prefers `gitcreds` (native Windows Credential Manager,
#'   macOS Keychain, or configured Git credential helper), falling back to a
#'   user-private (`0600`) token file.
#' - **Hugging Face, Zenodo, and suffixed tokens:** uses the OS keyring via the
#'   optional `keyring` package when available; otherwise stores a `0600` token
#'   file under `tools::R_user_dir("projr", "config")/auth/`.
#'
#' Setting `suffix` creates a project-scoped token (for example,
#' `projr_auth_hf(suffix = "projr")` sets `HF_TOKEN_PROJR` and stores
#' `huggingface_projr.token`) without overwriting default credentials.
#'
#' @param token Character scalar or `NULL`. Token value to store. When `NULL`
#'   in an interactive session, prompts with masked input via
#'   [askpass::askpass()].
#' @param suffix Character scalar or `NULL`. Optional token name/suffix for
#'   project-scoped credentials (e.g. `"projr"` -> `HF_TOKEN_PROJR`).
#' @param store Storage backend: `"auto"` (default), `"gitcreds"` (GitHub only),
#'   `"keyring"`, `"file"`, or `"env"` (current R session only).
#' @param verify Logical. For `projr_auth_gh()`, whether to verify the token
#'   against the GitHub API before storing. Defaults to `TRUE` in interactive
#'   sessions and `FALSE` otherwise.
#' @param api_url Character scalar or `NULL`. Optional GitHub API base URL for
#'   GitHub Enterprise.
#'
#' @return
#' `projr_auth_gh()`, `projr_auth_hf()`, and `projr_auth_zenodo()` invisibly
#' return a named list with `service`, `suffix`, `env_var`, and `store` (never
#' the secret value). `projr_auth_status()` returns a data frame with columns
#' `service`, `suffix`, `env_var`, `available`, and `source`.
#'
#' @seealso [projr_devcontainer_auth_forward()], [projr_init_github()],
#'   [projr_init_hf()]
#' @name projr_auth
#' @examples
#' \dontrun{
#' # Stores credentials; asks for tokens interactively
#' projr_auth_gh()
#' projr_auth_hf(suffix = "projr")
#' projr_auth_zenodo()
#' projr_auth_status()
#' }
NULL

#' @rdname projr_auth
#' @export
projr_auth_gh <- function(
  token = NULL,
  suffix = NULL,
  store = c("auto", "gitcreds", "keyring", "file", "env"),
  verify = .is_interactive_and_not_test(),
  api_url = NULL
) {
  store <- match.arg(store)
  .assert_string(token)
  .assert_string(suffix)
  .assert_flag(verify, TRUE)
  .assert_string(api_url)
  suffix_norm <- .auth_suffix_normalize(suffix)

  token <- .auth_resolve_input_token(
    token,
    prompt = .auth_token_prompt(
      "GitHub",
      suffix_norm,
      "https://github.com/settings/tokens"
    )
  )
  if (isTRUE(verify)) {
    login <- .init_github_token_login(token)
    .cli_info("Verified GitHub token for account '{login}'")
  }

  env_var <- if (is.null(suffix_norm)) {
    "GITHUB_PAT"
  } else {
    .auth_github_token_env_name(suffix_norm)
  }

  used_store <- .auth_persist_github(
    token = token,
    suffix = suffix_norm,
    store = store,
    api_url = api_url
  )
  .auth_setenv(env_var, token)
  if (is.null(suffix_norm) && !nzchar(Sys.getenv("GH_TOKEN", unset = ""))) {
    .auth_setenv("GH_TOKEN", token)
  }
  .cli_success(
    "Configured GitHub authentication ({env_var}, store: {used_store})"
  )
  invisible(list(
    service = "github",
    suffix = suffix_norm,
    env_var = env_var,
    store = used_store
  ))
}

#' @rdname projr_auth
#' @export
projr_auth_hf <- function(
  token = NULL,
  suffix = NULL,
  store = c("auto", "keyring", "file", "env")
) {
  store <- match.arg(store)
  .assert_string(token)
  .assert_string(suffix)
  suffix_norm <- .auth_suffix_normalize(suffix)

  token <- .auth_resolve_input_token(
    token,
    prompt = .auth_token_prompt(
      "Hugging Face",
      suffix_norm,
      "https://huggingface.co/settings/tokens"
    )
  )

  env_var <- if (is.null(suffix_norm)) {
    "HF_TOKEN"
  } else {
    .hf_token_env_name(suffix_norm)
  }
  pat_var <- if (is.null(suffix_norm)) {
    "HF_PAT"
  } else {
    paste0("HF_PAT_", suffix_norm)
  }

  used_store <- .auth_persist_generic(
    service = "huggingface",
    token = token,
    suffix = suffix_norm,
    store = store
  )
  .auth_setenv(env_var, token)
  .auth_setenv(pat_var, token)
  .cli_success(
    "Configured Hugging Face authentication ({env_var}, store: {used_store})"
  )
  invisible(list(
    service = "huggingface",
    suffix = suffix_norm,
    env_var = env_var,
    store = used_store
  ))
}

#' @rdname projr_auth
#' @export
projr_auth_zenodo <- function(
  token = NULL,
  suffix = NULL,
  store = c("auto", "keyring", "file", "env")
) {
  store <- match.arg(store)
  .assert_string(token)
  .assert_string(suffix)
  suffix_norm <- .auth_suffix_normalize(suffix)

  token <- .auth_resolve_input_token(
    token,
    prompt = .auth_token_prompt(
      "Zenodo",
      suffix_norm,
      "https://zenodo.org/account/settings/applications/tokens/new/"
    )
  )

  env_var <- .auth_zenodo_token_env_name(suffix_norm)
  used_store <- .auth_persist_generic(
    service = "zenodo",
    token = token,
    suffix = suffix_norm,
    store = store
  )
  .auth_setenv(env_var, token)
  .cli_success(
    "Configured Zenodo authentication ({env_var}, store: {used_store})"
  )
  invisible(list(
    service = "zenodo",
    suffix = suffix_norm,
    env_var = env_var,
    store = used_store
  ))
}

#' @rdname projr_auth
#' @export
projr_auth_status <- function(suffix = NULL) {
  .assert_string(suffix)
  suffix_norm <- .auth_suffix_normalize(suffix)

  gh_info <- .auth_status_github(suffix_norm)
  hf_info <- .auth_status_hf(suffix_norm)
  zen_info <- .auth_status_zenodo(suffix_norm)

  data.frame(
    service = c("github", "hf", "zenodo"),
    suffix = rep(suffix_norm %||% NA_character_, 3L),
    env_var = c(gh_info$env_var, hf_info$env_var, zen_info$env_var),
    available = c(gh_info$available, hf_info$available, zen_info$available),
    source = c(gh_info$source, hf_info$source, zen_info$source),
    stringsAsFactors = FALSE
  )
}

# Internal helpers
# ----------------

.auth_suffix_normalize <- function(suffix) {
  if (is.null(suffix)) {
    return(NULL)
  }
  s <- trimws(suffix)
  if (!nzchar(s)) {
    return(NULL)
  }
  if (!.auth_token_name_valid(s)) {
    stop(
      "Invalid token suffix '",
      suffix,
      "'. Use letters, digits, '.', '_' or '-'.",
      call. = FALSE
    )
  }
  toupper(gsub("[^A-Za-z0-9]", "_", s))
}

.auth_zenodo_token_env_name <- function(suffix = NULL) {
  if (is.null(suffix)) {
    return("ZENODO_TOKEN")
  }
  paste0("ZENODO_TOKEN_", toupper(gsub("[^A-Za-z0-9]", "_", suffix)))
}

.auth_token_prompt <- function(service_label, suffix, url) {
  scope <- if (is.null(suffix)) "" else paste0(" (", suffix, ")")
  paste0(
    "Paste a ",
    service_label,
    " token",
    scope,
    " (input is hidden; create one at ",
    url,
    "): "
  )
}

.auth_resolve_input_token <- function(token, prompt) {
  if (is.null(token)) {
    if (!.is_interactive_and_not_test()) {
      stop(
        "No token supplied in a non-interactive session. Pass `token` explicitly or set the environment variable.",
        call. = FALSE
      )
    }
    token <- askpass::askpass(prompt) %||% ""
  }
  token <- trimws(token)
  if (!nzchar(token) || grepl("[[:space:][:cntrl:]]", token)) {
    stop(
      "Token must be a non-empty string without whitespace or control characters.",
      call. = FALSE
    )
  }
  token
}

.auth_setenv <- function(var, value) {
  args <- list(value)
  names(args) <- var
  do.call(Sys.setenv, args)
  invisible(TRUE)
}

.auth_dir <- function() {
  opt <- getOption("projr.auth.dir")
  if (.is_string(opt)) {
    return(opt)
  }
  file.path(tools::R_user_dir("projr", "config"), "auth")
}

.auth_token_filename <- function(service, suffix = NULL) {
  if (is.null(suffix)) {
    paste0(service, ".token")
  } else {
    paste0(service, "_", tolower(gsub("[^A-Za-z0-9]", "_", suffix)), ".token")
  }
}

.auth_token_file_path <- function(service, suffix = NULL) {
  file.path(.auth_dir(), .auth_token_filename(service, suffix))
}

.auth_token_file_write <- function(service, token, suffix = NULL) {
  dir <- .auth_dir()
  if (!dir.exists(dir)) {
    dir.create(dir, recursive = TRUE, showWarnings = FALSE, mode = "0700")
  }
  if (!identical(.Platform$OS.type, "windows")) {
    try(Sys.chmod(dir, mode = "0700"), silent = TRUE)
  }
  path <- .auth_token_file_path(service, suffix)
  writeLines(token, path, useBytes = TRUE)
  if (!identical(.Platform$OS.type, "windows")) {
    try(Sys.chmod(path, mode = "0600"), silent = TRUE)
  }
  invisible(path)
}

.auth_token_file_read <- function(service, suffix = NULL) {
  candidates <- .auth_token_file_path(service, suffix)
  # Interoperable read fallback for setupmjr-managed protected token files.
  if (is.null(getOption("projr.auth.dir"))) {
    home <- path.expand("~")
    setupmjr_path <- file.path(
      home,
      ".config",
      "setupmjr",
      "auth",
      .auth_token_filename(service, suffix)
    )
    candidates <- c(candidates, setupmjr_path)
  }
  for (p in candidates) {
    if (file.exists(p)) {
      lines <- tryCatch(
        readLines(p, n = 1L, warn = FALSE),
        error = function(e) character()
      )
      if (length(lines) == 1L) {
        val <- trimws(lines)
        if (nzchar(val)) {
          return(val)
        }
      }
    }
  }
  ""
}

.auth_keyring_key <- function(service, suffix = NULL) {
  if (is.null(suffix)) {
    service
  } else {
    paste0(service, ":", tolower(gsub("[^A-Za-z0-9]", "_", suffix)))
  }
}

.auth_keyring_available <- function() {
  if (!isTRUE(getOption("projr.auth.use_keyring", TRUE))) {
    return(FALSE)
  }
  requireNamespace("keyring", quietly = TRUE) &&
    isTRUE(tryCatch(keyring::has_keyring_support(), error = function(e) FALSE))
}

.auth_keyring_write <- function(service, token, suffix = NULL) {
  keyring::key_set_with_value(
    service = "projr",
    username = .auth_keyring_key(service, suffix),
    password = token
  )
  invisible(TRUE)
}

.auth_keyring_read <- function(service, suffix = NULL) {
  if (!.auth_keyring_available()) {
    return("")
  }
  val <- tryCatch(
    keyring::key_get(
      service = "projr",
      username = .auth_keyring_key(service, suffix)
    ),
    error = function(e) ""
  )
  .auth_token_normalize(trimws(val))
}

.auth_offer_keyring_install <- function() {
  if (!.is_interactive_and_not_test()) {
    return(FALSE)
  }
  sysname <- tolower(Sys.info()[["sysname"]] %||% "")
  if (!sysname %in% c("windows", "darwin")) {
    return(FALSE)
  }
  if (requireNamespace("keyring", quietly = TRUE)) {
    return(FALSE)
  }
  choice <- utils::menu(
    c(
      "Install 'keyring' (recommended on Windows/macOS)",
      "Use protected token file"
    ),
    title = "Store token in the OS keyring?"
  )
  if (!identical(choice, 1L)) {
    return(FALSE)
  }
  tryCatch(
    {
      utils::install.packages("keyring")
      .auth_keyring_available()
    },
    error = function(e) FALSE
  )
}

.auth_persist_github <- function(token, suffix, store, api_url) {
  if (identical(store, "env")) {
    return("env")
  }
  if (store %in% c("auto", "gitcreds")) {
    ok <- tryCatch(
      {
        .auth_github_store_token(token, name = suffix, api_url = api_url)
        TRUE
      },
      error = function(e) {
        if (identical(store, "gitcreds")) {
          stop(
            "Failed to store GitHub token via gitcreds: ",
            conditionMessage(e),
            call. = FALSE
          )
        }
        FALSE
      }
    )
    if (ok) {
      return("gitcreds")
    }
  }
  .auth_persist_generic(
    service = "github",
    token = token,
    suffix = suffix,
    store = if (identical(store, "gitcreds")) "file" else store
  )
}

.auth_persist_generic <- function(service, token, suffix, store) {
  if (identical(store, "env")) {
    return("env")
  }
  if (identical(store, "keyring")) {
    if (!.auth_keyring_available()) {
      stop(
        "OS keyring is not available. Install 'keyring' on a system with keyring support, or use `store = \"file\"`.",
        call. = FALSE
      )
    }
    .auth_keyring_write(service, token, suffix)
    return("keyring")
  }
  if (identical(store, "auto")) {
    if (.auth_keyring_available() || .auth_offer_keyring_install()) {
      ok <- tryCatch(
        {
          .auth_keyring_write(service, token, suffix)
          TRUE
        },
        error = function(e) FALSE
      )
      if (ok) {
        return("keyring")
      }
    }
  }
  .auth_token_file_write(service, token, suffix)
  "file"
}

.auth_token_read_stored <- function(service, suffix = NULL) {
  val <- .auth_keyring_read(service, suffix)
  if (nzchar(val)) {
    return(val)
  }
  .auth_token_file_read(service, suffix)
}

.auth_get_zenodo_token <- function(name = NULL) {
  var <- .auth_zenodo_token_env_name(name)
  val <- .auth_token_normalize(trimws(Sys.getenv(var, unset = "")))
  if (nzchar(val)) {
    return(val)
  }
  val <- .auth_token_read_stored("zenodo", name)
  if (nzchar(val)) {
    return(val)
  }
  ""
}

.auth_get_hf_token <- function(name = NULL) {
  vars <- if (is.null(name)) {
    c("HF_TOKEN", "HF_PAT")
  } else {
    c(
      .hf_token_env_name(name),
      paste0("HF_PAT_", toupper(gsub("[^A-Za-z0-9]", "_", name)))
    )
  }
  for (v in vars) {
    val <- .auth_token_normalize(trimws(Sys.getenv(v, unset = "")))
    if (nzchar(val)) {
      return(val)
    }
  }
  val <- .auth_token_read_stored("huggingface", name)
  if (nzchar(val)) {
    return(val)
  }
  ""
}

.auth_status_github <- function(suffix) {
  env_var <- if (is.null(suffix)) {
    "GITHUB_PAT"
  } else {
    .auth_github_token_env_name(suffix)
  }
  if (!is.null(suffix)) {
    if (nzchar(Sys.getenv(env_var, unset = ""))) {
      return(list(
        env_var = env_var,
        available = TRUE,
        source = paste0("env:", env_var)
      ))
    }
    gh_scoped <- paste0("GH_TOKEN_", suffix)
    if (nzchar(Sys.getenv(gh_scoped, unset = ""))) {
      return(list(
        env_var = env_var,
        available = TRUE,
        source = paste0("env:", gh_scoped)
      ))
    }
    if (nzchar(.auth_get_github_pat_find_gitcreds(name = suffix))) {
      return(list(env_var = env_var, available = TRUE, source = "gitcreds"))
    }
    if (nzchar(.auth_keyring_read("github", suffix))) {
      return(list(env_var = env_var, available = TRUE, source = "keyring"))
    }
    if (nzchar(.auth_token_file_read("github", suffix))) {
      return(list(env_var = env_var, available = TRUE, source = "file"))
    }
    return(list(env_var = env_var, available = FALSE, source = NA_character_))
  }

  for (v in c("GITHUB_PAT", "GH_TOKEN", "GITHUB_TOKEN")) {
    if (nzchar(Sys.getenv(v, unset = ""))) {
      return(list(
        env_var = env_var,
        available = TRUE,
        source = paste0("env:", v)
      ))
    }
  }
  if (nzchar(.auth_get_github_pat_find_gitcreds())) {
    return(list(env_var = env_var, available = TRUE, source = "gitcreds"))
  }
  if (nzchar(.auth_keyring_read("github"))) {
    return(list(env_var = env_var, available = TRUE, source = "keyring"))
  }
  if (nzchar(.auth_token_file_read("github"))) {
    return(list(env_var = env_var, available = TRUE, source = "file"))
  }
  list(env_var = env_var, available = FALSE, source = NA_character_)
}

.auth_status_hf <- function(suffix) {
  env_var <- if (is.null(suffix)) "HF_TOKEN" else .hf_token_env_name(suffix)
  pat_var <- if (is.null(suffix)) "HF_PAT" else paste0("HF_PAT_", suffix)
  for (v in c(env_var, pat_var)) {
    if (nzchar(Sys.getenv(v, unset = ""))) {
      return(list(
        env_var = env_var,
        available = TRUE,
        source = paste0("env:", v)
      ))
    }
  }
  if (nzchar(.auth_keyring_read("huggingface", suffix))) {
    return(list(env_var = env_var, available = TRUE, source = "keyring"))
  }
  if (nzchar(.auth_token_file_read("huggingface", suffix))) {
    return(list(env_var = env_var, available = TRUE, source = "file"))
  }
  list(env_var = env_var, available = FALSE, source = NA_character_)
}

.auth_status_zenodo <- function(suffix) {
  env_var <- .auth_zenodo_token_env_name(suffix)
  if (nzchar(Sys.getenv(env_var, unset = ""))) {
    return(list(
      env_var = env_var,
      available = TRUE,
      source = paste0("env:", env_var)
    ))
  }
  if (nzchar(.auth_keyring_read("zenodo", suffix))) {
    return(list(env_var = env_var, available = TRUE, source = "keyring"))
  }
  if (nzchar(.auth_token_file_read("zenodo", suffix))) {
    return(list(env_var = env_var, available = TRUE, source = "file"))
  }
  list(env_var = env_var, available = FALSE, source = NA_character_)
}
