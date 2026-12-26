.build_checkout <- function(project, initialize = TRUE) {
  .assert_string(project)
  start <- project %||% getwd()
  .assert_dir_exists_single(start, TRUE, nm = "project")
  start <- as.character(fs::path_real(start))
  root <- tryCatch(
    rprojroot::find_root(.projr_root_criterion, path = start),
    error = function(e) NULL
  )
  needs_config <- is.null(root)
  if (needs_config && !initialize) {
    stop("No pending publication in an existing projr checkout.", call. = FALSE)
  }
  if (needs_config) {
    markers <- rprojroot::criteria$is_vcs_root |
      rprojroot::has_file("VERSION") |
      rprojroot::has_file("DESCRIPTION") |
      rprojroot::criteria$is_rstudio_project |
      rprojroot::has_file("renv.lock", '"Packages":\\s*\\{') |
      rprojroot::has_file("_quarto.yml") |
      rprojroot::has_file("_quarto.yaml") |
      rprojroot::has_file("_bookdown.yml") |
      rprojroot::has_dir(".projr/config") |
      rprojroot::has_dir("_projr/config")
    root <- tryCatch(
      rprojroot::find_root(markers, path = start),
      error = function(e) start
    )
  }
  root <- as.character(fs::path_real(root))
  .path_check_no_links(file.path(root, ".projr"))
  list(root = root, start = start, needs_config = needs_config)
}

# Resolve and authorize the checkout before creating the starter or migrating files.
.build_prepare_project <- function(
  project,
  initialize = TRUE,
  defer_writes = FALSE,
  approve = FALSE
) {
  .assert_flag(approve, TRUE)
  checkout <- .build_checkout(project, initialize)
  root <- checkout$root
  start <- checkout$start
  needs_config <- checkout$needs_config
  # Refuse even an inherited claim before approval or planning. Acquisition
  # after preflight still has to be exclusive in case a writer arrives later.
  if (initialize && file.exists(.build_lock_path(root))) {
    .build_lock_blocked(root)
  }
  interactive <- .build_is_interactive()
  explicit <- !is.null(project)
  if (start != root && (approve || (!interactive && explicit))) {
    stop(
      "The project root is ",
      root,
      ". Pass project = ",
      encodeString(root, quote = '"'),
      " to authorize a build there.",
      call. = FALSE
    )
  }
  if (!approve && (interactive || !explicit)) {
    marker <- .build_project_approval_file(root)
    if (is.null(marker) || !utils::file_test("-f", marker)) {
      if (!interactive) {
        stop(
          "This checkout has no saved build approval: ",
          root,
          ". To authorize this run, pass project = ",
          encodeString(root, quote = '"'),
          " to the build function.",
          call. = FALSE
        )
      }
      if (
        !isTRUE(utils::askYesNo(
          .build_project_consent_prompt(root),
          default = FALSE
        ))
      ) {
        stop("Build cancelled.", call. = FALSE)
      }
      .build_project_approve(root)
    }
  }
  if (!defer_writes) {
    if (needs_config) {
      .build_init_config(root)
    }
    .project_state_upgrade(root)
  }
  root
}

# Consent depends on the R session, independently of testing or project settings.
.build_is_interactive <- function() {
  interactive() && !isTRUE(.build_user_state$current$executing)
}

.build_project_consent_prompt <- function(root) {
  paste0(
    "Allow projr builds in ",
    root,
    "?\n",
    "Builds run configured scripts and hooks, may modify or clear files, ",
    "may install missing packages for build dependencies, push Git commits, or publish to remotes ",
    "(some external paths require separate approval).\n",
    "To preview the build, run projr_build_plan() or projr_build_plan(\"dev\")."
  )
}

.build_project_approval_file <- function(root) {
  root <- as.character(fs::path_real(root))
  user_config <- tools::R_user_dir("projr", "config")
  key <- digest::digest(enc2utf8(root), algo = "sha256", serialize = FALSE)
  file <- file.path(user_config, "build-approvals", key)
  # A checkout cannot grant itself permission using files under its own root.
  actual <- .path_allow_resolve(file)
  if (!.path_within(actual, root)) actual
}

.build_project_approve <- function(root) {
  marker <- .build_project_approval_file(root)
  if (is.null(marker)) {
    message(
      "Approval applies to this run because the user configuration directory is inside the checkout."
    )
    return(invisible(FALSE))
  }
  fs::dir_create(dirname(marker), mode = "u=rwx")
  fs::file_create(marker, mode = "u=rw")
  invisible(TRUE)
}
