#' Initialize an R devcontainer
#'
#' Select an exact R version. The default searches the image catalogue for
#' a plain-R SATVILab image first, then Rocker. Existing configurations are
#' preserved unless `overwrite = TRUE`.
#'
#' @param r_version Exact R version (defaults to the running R), or
#'   `"lockfile"` to read `renv.lock`.
#' @param image Explicit container image. Overrides catalogue selection.
#' @param provider Image catalogue preference. `"auto"` selects plain R.
#' @param extensions VS Code extension IDs. The defaults include R, Quarto,
#'   YAML, Air, GitHub Actions, Python, and Jupyter. An empty vector omits
#'   extensions.
#' @param overwrite Replace an existing devcontainer configuration.
#' @param project Checkout root. Defaults to the enclosing projr root or
#'   the working directory.
#' @return Invisibly, the configuration path.
#' @export
#' @examples
#' \dontrun{
#' # Looks up the container image over the network
#' projr_init_devcontainer(r_version = "lockfile")
#' }
projr_init_devcontainer <- function(
  r_version = NULL,
  image = NULL,
  provider = c("auto", "satvilab", "rocker", "bioconductor"),
  extensions = c(
    "REditorSupport.r",
    "quarto.quarto",
    "redhat.vscode-yaml",
    "Posit.air-vscode",
    "GitHub.vscode-github-actions",
    "ms-python.python",
    "ms-toolsai.jupyter"
  ),
  overwrite = FALSE,
  project = NULL
) {
  .assert_string(r_version)
  .assert_string(image)
  .assert_chr_min(extensions)
  .assert_flag(overwrite, TRUE)
  provider <- match.arg(provider)
  root <- .init_project_root(project)
  path <- .init_project_file(
    root,
    file.path(root, ".devcontainer", "devcontainer.json")
  )
  if (file.exists(path) && !overwrite) {
    return(invisible(path))
  }
  lockfile <- file.path(root, "renv.lock")
  locked <- if (file.exists(lockfile)) {
    jsonlite::fromJSON(lockfile, simplifyVector = FALSE)[["R"]][["Version"]]
  }
  version <- r_version %||% as.character(getRversion())
  if (identical(version, "lockfile")) {
    if (is.null(locked)) {
      stop("renv.lock does not record an R version.", call. = FALSE)
    }
    version <- locked
  }
  .assert_detect_single(
    version,
    "^[0-9]+\\.[0-9]+\\.[0-9]+$",
    TRUE,
    nm = "R version"
  )
  if (!is.null(locked) && !identical(locked, version)) {
    warning(
      "renv.lock records R ",
      locked,
      "; requested R is ",
      version,
      ".",
      call. = FALSE
    )
  }
  config <- list(image = image %||% .devcontainer_image(version, provider))
  if (length(extensions)) {
    config[["customizations"]] <- list(
      vscode = list(extensions = as.list(extensions))
    )
  }
  .init_json_write(path, config)
}

.init_project_root <- function(project) {
  .assert_string(project)
  root <- fs::path_abs(project %||% .path_project_root(FALSE) %||% getwd())
  if (!dir.exists(root)) {
    stop("Project directory does not exist: ", root, call. = FALSE)
  }
  root
}

.devcontainer_image <- function(version, provider) {
  catalogue <- utils::read.csv(
    system.file("templates", "devcontainer-images.csv", package = "projr"),
    colClasses = "character"
  )
  providers <- switch(
    provider,
    auto = c("satvilab", "rocker"),
    bioconductor = c("bioconductor", "satvilab-bioc"),
    provider
  )
  for (choice in providers) {
    found <- catalogue[catalogue$r == version & catalogue$provider == choice, ]
    if (nrow(found)) {
      return(paste0(found$image[[1L]], "@", found$digest[[1L]]))
    }
    if (choice == "rocker") {
      published <- .devcontainer_rocker_image(version)
      if (!is.null(published)) return(published)
    }
  }
  stop(
    "No verified ",
    provider,
    " image for R ",
    version,
    ". Supply an explicit image.",
    call. = FALSE
  )
}

# Verify other exact Rocker tags against the public registry.
.devcontainer_rocker_image <- function(version) {
  tryCatch(
    {
      request <- .http_handle()
      curl::handle_setopt(
        request,
        connecttimeout_ms = 800L,
        timeout_ms = 2000L,
        followlocation = FALSE
      )
      token <- .http_fetch(
        "https://auth.docker.io/token?service=registry.docker.io&scope=repository:rocker/r-ver:pull",
        request
      )
      if (token$status_code != 200L) {
        return(NULL)
      }
      token <- jsonlite::fromJSON(rawToChar(token$content))[["token"]]
      curl::handle_setheaders(
        request,
        Authorization = paste("Bearer", token),
        Accept = paste(
          "application/vnd.oci.image.index.v1+json",
          "application/vnd.docker.distribution.manifest.list.v2+json",
          "application/vnd.oci.image.manifest.v1+json",
          "application/vnd.docker.distribution.manifest.v2+json",
          sep = ", "
        )
      )
      curl::handle_setopt(request, nobody = TRUE)
      response <- .http_fetch(
        paste0(
          "https://registry-1.docker.io/v2/rocker/r-ver/manifests/",
          version
        ),
        request
      )
      if (response$status_code != 200L) {
        return(NULL)
      }
      digest <- curl::parse_headers_list(response$headers)[[
        "docker-content-digest"
      ]]
      if (length(digest) == 1L && grepl("^sha256:[0-9a-f]{64}$", digest)) {
        paste0("docker.io/rocker/r-ver:", version, "@", digest)
      }
    },
    error = function(e) NULL
  )
}

#' Add or update repository permissions for new GitHub Codespaces
#'
#' Request access to repositories under the same owner as the host repository.
#' GitHub prompts the user to authorize the requested access when creating a
#' new Codespace. Existing Codespaces retain their current authorization.
#'
#' Prefer Codespaces' native credential forwarding. For cross-owner private
#' repositories use separately authorized credentials, for example via opt-in
#' `setupmjr` authentication.
#'
#' @param repositories Character vector of explicit `owner/repo` names.
#'   Defaults to the other same-owner GitHub repositories listed in the
#'   selected project's active `comp.repos`.
#' @param permissions Named character vector with explicit read or write scopes.
#'   Updates replace the scopes for each named repository.
#' @param repository The host `owner/repo`. Defaults to the GitHub origin.
#' @param project Checkout root containing `.devcontainer/devcontainer.json`.
#' @return Invisibly, the configuration path.
#' @export
#' @examples
#' \dontrun{
#' # Needs a GitHub repository for the Codespace
#' projr_devcontainer_add_codespace(repositories = "owner/data")
#' }
projr_devcontainer_add_codespace <- function(
  repositories = NULL,
  permissions = c(contents = "read"),
  repository = NULL,
  project = NULL
) {
  .devcontainer_codespace(
    repositories,
    permissions,
    repository,
    project,
    update = FALSE
  )
}

#' @rdname projr_devcontainer_add_codespace
#' @export
projr_devcontainer_update_codespace <- function(
  repositories = NULL,
  permissions = c(contents = "read"),
  repository = NULL,
  project = NULL
) {
  .devcontainer_codespace(
    repositories,
    permissions,
    repository,
    project,
    update = TRUE
  )
}

.devcontainer_codespace <- function(
  repositories,
  permissions,
  repository,
  project,
  update
) {
  .assert_chr(repositories, required = !is.null(repositories))
  .assert_chr(permissions, TRUE)
  root <- .init_project_root(project)
  repository <- .init_github_repository(root, repository)
  owner <- tolower(sub("/.*", "", repository))
  if (is.null(repositories)) {
    repos <- trimws(.comp_get(root = root)$repos)
    targets <- sub("[[:space:]].*$", "", repos)
    targets <- sub(.init_github_remote_prefix, "", targets, ignore.case = TRUE)
    targets <- sub("@.*$", "", targets)
    targets <- sub("\\.git$", "", tolower(targets))
    repositories <- targets[
      grepl(.init_github_repo_pattern, targets) &
        startsWith(targets, paste0(owner, "/")) &
        targets != tolower(repository)
    ]
    if (!length(repositories)) {
      stop(
        "Supply repositories or list additional same-owner GitHub repositories in comp.repos.",
        call. = FALSE
      )
    }
  }
  if (
    any(!grepl(.init_github_repo_pattern, repositories)) ||
      any(tolower(sub("/.*", "", repositories)) != owner)
  ) {
    stop(
      "Codespaces requires explicit repositories owned by ",
      owner,
      ".",
      call. = FALSE
    )
  }
  scopes <- c(
    "actions",
    "checks",
    "contents",
    "deployments",
    "discussions",
    "issues",
    "packages",
    "pages",
    "pull_requests",
    "repository_projects",
    "statuses",
    "workflows"
  )
  keys <- names(permissions)
  if (
    is.null(keys) ||
      anyDuplicated(keys) ||
      any(!keys %in% scopes) ||
      any(!permissions %in% c("read", "write")) ||
      any(keys == "packages" & permissions != "read") ||
      any(keys == "workflows" & permissions != "write")
  ) {
    stop(
      "Supply supported Codespaces permissions as named read or write scopes.",
      call. = FALSE
    )
  }
  path <- .init_project_file(
    root,
    file.path(root, ".devcontainer", "devcontainer.json")
  )
  if (!file.exists(path)) {
    stop("Initialize .devcontainer/devcontainer.json first.", call. = FALSE)
  }
  config <- .init_json_read(path)
  entries <- config[["customizations"]][["codespaces"]][["repositories"]]
  for (target in unique(tolower(repositories))) {
    key <- names(entries)[match(
      target,
      tolower(names(entries) %||% character())
    )]
    exists <- length(key) && !is.na(key)
    if (exists != update) {
      stop(
        target,
        if (exists) " already has" else " has no",
        " Codespaces entry.",
        call. = FALSE
      )
    }
    if (!exists) {
      key <- target
    }
    entries[[key]][["permissions"]] <- as.list(permissions)
  }
  config[["customizations"]][["codespaces"]][["repositories"]] <- entries
  .init_json_write(path, config)
}

#' Forward local auth token environment variables into a devcontainer
#'
#' Adds `${localEnv:<VAR>}` entries under `remoteEnv` in
#' `.devcontainer/devcontainer.json` so host tokens are forwarded into local
#' devcontainers without writing any literal secrets into the repository.
#'
#' @param tokens Character vector of environment variable names (e.g.
#'   `"HF_TOKEN_PROJR"`, `"ZENODO_TOKEN"`) or service shortcuts (`"github"` /
#'   `"gh"`, `"hf"` / `"huggingface"`, `"zenodo"`).
#' @param suffix Character scalar or `NULL`. Optional suffix appended to
#'   service shortcuts (e.g. `tokens = "hf", suffix = "projr"` forwards
#'   `HF_TOKEN_PROJR` and `HF_PAT_PROJR`).
#' @param overwrite Logical. Whether to overwrite existing `remoteEnv` entries
#'   for the same variable names. Default is `TRUE`.
#' @param project Checkout root containing `.devcontainer/devcontainer.json`.
#'   Defaults to the enclosing projr root or the working directory.
#' @return Invisibly, the configuration path.
#' @seealso [projr_init_devcontainer()], [projr_auth_gh()], [projr_auth_hf()],
#'   [projr_auth_zenodo()]
#' @export
#' @examples
#' \dontrun{
#' # Forwards your local credentials into the container
#' projr_devcontainer_auth_forward(c("GITHUB_PAT", "HF_TOKEN"))
#' }
projr_devcontainer_auth_forward <- function(
  tokens,
  suffix = NULL,
  overwrite = TRUE,
  project = NULL
) {
  .assert_chr(tokens, TRUE)
  .assert_string(suffix)
  .assert_flag(overwrite, TRUE)
  suffix_norm <- .auth_suffix_normalize(suffix)
  vars <- .devcontainer_auth_expand_vars(tokens, suffix_norm)

  root <- .init_project_root(project)
  path <- .init_project_file(
    root,
    file.path(root, ".devcontainer", "devcontainer.json")
  )
  if (!file.exists(path)) {
    stop("Initialize .devcontainer/devcontainer.json first.", call. = FALSE)
  }

  config <- .init_json_read(path)
  remote_env <- config[["remoteEnv"]]
  if (is.null(remote_env)) {
    remote_env <- list()
  }
  for (v in vars) {
    if (!overwrite && !is.null(remote_env[[v]])) {
      next
    }
    remote_env[[v]] <- paste0("${localEnv:", v, "}")
  }
  config[["remoteEnv"]] <- remote_env
  .init_json_write(path, config)
}

.devcontainer_auth_expand_vars <- function(tokens, suffix = NULL) {
  out <- character()
  add_with_suffix <- function(bases) {
    if (is.null(suffix)) bases else paste0(bases, "_", suffix)
  }
  for (tok in tokens) {
    t_trim <- trimws(tok)
    if (!nzchar(t_trim)) {
      stop("Token name cannot be empty.", call. = FALSE)
    }
    lower <- tolower(t_trim)
    expanded <- switch(
      lower,
      gh = ,
      github = add_with_suffix(c("GH_TOKEN", "GITHUB_PAT")),
      hf = ,
      huggingface = add_with_suffix(c("HF_TOKEN", "HF_PAT")),
      zenodo = add_with_suffix("ZENODO_TOKEN"),
      {
        if (!grepl("^[A-Za-z_][A-Za-z0-9_]*$", t_trim)) {
          stop(
            "Invalid environment variable name '",
            t_trim,
            "'.",
            call. = FALSE
          )
        }
        t_trim
      }
    )
    out <- c(out, expanded)
  }
  unique(out)
}

.init_github_repo_pattern <- "^[A-Za-z0-9][A-Za-z0-9-]*/[A-Za-z0-9_.-]+$"
.init_github_remote_prefix <- "^(https?://github\\.com/|git@github\\.com:|ssh://git@github\\.com/)"

.init_github_repository <- function(root, repository = NULL) {
  if (is.null(repository)) {
    result <- processx::run(
      "git",
      c("remote", "get-url", "origin"),
      wd = root,
      error_on_status = FALSE
    )
    origin <- trimws(result$stdout)
    if (grepl(.init_github_remote_prefix, origin)) {
      repository <- sub(
        "\\.git$",
        "",
        sub(.init_github_remote_prefix, "", origin)
      )
    }
  }
  .assert_detect_single(
    repository,
    .init_github_repo_pattern,
    TRUE,
    nm = "GitHub repository (owner/repo)"
  )
  repository
}
