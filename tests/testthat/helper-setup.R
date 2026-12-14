.test_setup_project <- function(
  git = TRUE,
  github = FALSE,
  set_env_var = TRUE,
  base_name = "test_projr",
  env = rlang::caller_env(),
  rm_engine = FALSE
) {
  force(env)
  path_dir_test <- .test_setup_project_dir(base_name, env)
  .test_setup_project_env_var(set_env_var, env)
  .test_setup_project_github(github, path_dir_test, env)
  .test_setup_project_files_copy(path_dir_test)
  .test_setup_project_files_create_ignore(path_dir_test)
  .test_setup_project_files_git(git && !github, path_dir_test)
  .test_rm_engine(rm_engine, path_dir_test)
  if (!github) {
    .test_setup_project_github_unset(path_dir_test)
    .test_setup_project_git_unset_push(path_dir_test)
  }
  # Helpers can also be loaded outside testthat. Keep fixture approvals in the
  # disposable test config directory established by setup.R.
  config <- Sys.getenv("R_USER_CONFIG_DIR")
  if (
    dir.exists(config) &&
      fs::path_has_parent(fs::path_real(config), fs::path_real(tempdir()))
  ) {
    .build_project_approve(path_dir_test)
  }
  invisible(path_dir_test)
}

.test_local_renv_project <- function() {
  env <- parent.frame()
  project <- .test_setup_project(git = FALSE, set_env_var = FALSE, env = env)
  # Restore the working directory before the fixture's deferred removal.
  withr::local_dir(project, .local_envir = env)
}

.test_should_run_renv <- function() {
  val <- tolower(Sys.getenv("PROJR_TEST_RENV", "false"))
  val %in% c("true", "1", "yes", "y")
}


.test_rm_engine <- function(rm_engine, path_dir_test) {
  if (rm_engine) {
    .file_rm(file.path(path_dir_test, "_bookdown.yml"))
    .file_rm(file.path(path_dir_test, "index.Rmd"))
    return(invisible(TRUE))
  }
  invisible(FALSE)
}

.test_setup_project_dir <- function(base_name, env) {
  # set up directory
  base_name <- .test_setup_project_basename(base_name)
  path_dir_test <- tempfile(pattern = base_name)
  withr::defer(unlink(path_dir_test, recursive = TRUE), envir = env)
  .dir_create(path_dir_test)
  path_dir_test
}

.test_setup_project_basename <- function(base_name = NULL) {
  if (is.null(base_name)) {
    base_name <- "Auto"
  }
  paste0("ProjrGitHubTest", base_name, signif(stats::rnorm(1), 6))
}

.test_setup_project_env_var <- function(set_env_var, env) {
  if (set_env_var) {
    .test_set()
    withr::defer(.test_unset(), envir = env)
  }
  invisible(TRUE)
}

.test_setup_project_lit_docs <- function(engine, path_dir_test = NULL) {
  if (engine == "bookdown") {
    return(invisible(FALSE))
  }
  wd <- path_dir_test %||% .path_get()
  fn_vec <- file.path(wd, c("_output.yml", "_bookdown.yml"))
  for (x in fn_vec) {
    if (file.exists(x)) {
      invisible(file.remove(x))
    }
  }
  switch(
    engine,
    "quarto_project" = .test_setup_project_lit_docs_quarto_project(
      wd
    ),
    "quarto" = .test_setup_project_lit_docs_quarto(wd),
    "rmarkdown" = NULL
  )
}

.test_setup_project_lit_docs_quarto_project <- function(path_dir_test) {
  .test_setup_project_lit_docs_quarto(path_dir_test)
  .test_setup_project_lit_docs_quarto_yml(path_dir_test)
}

.test_setup_project_lit_docs_quarto <- function(path_dir_test) {
  fn <- file.path(path_dir_test, "index.Rmd")
  if (file.exists(fn)) {
    invisible(file.remove(fn))
  }
  writeLines(
    c(
      "---",
      "title: \"My first Quarto doc\"",
      "format: html",
      "---",
      "",
      "# introduction",
      "",
      "This file was generated from R with `writeLines()`."
    ),
    file.path(path_dir_test, "index.qmd")
  )
}

.test_setup_project_lit_docs_quarto_yml <- function(path_dir_test) {
  writeLines(
    c(
      "project:",
      "  type: website",
      "",
      "website:",
      "  title: \"demo site\"",
      "  navbar:",
      "    left:",
      "      - index.qmd"
    ),
    file.path(path_dir_test, "_quarto.yml")
  )
}

.test_setup_project_git_config <- function(repo = getwd()) {
  if (
    !dir.exists(file.path(repo, ".git")) ||
      !fs::path_has_parent(fs::path_real(repo), fs::path_real(tempdir()))
  ) {
    stop("Set the test Git identity only in a temporary fixture repository.")
  }
  gert::git_config_set("user.name", "DarthVader", repo = repo)
  gert::git_config_set(
    "user.email",
    "number_one_fan@tellytubbies.com",
    repo = repo
  )
  invisible(TRUE)
}

.test_setup_project_github <- function(github, path_dir, env, debug = FALSE) {
  if (!github) {
    .test_setup_project_github_unset(path_dir)
    return(invisible(FALSE))
  }
  .test_skip_if_cannot_modify_github()
  .test_github_repo_create()
}

.test_setup_project_github_unset <- function(path_dir) {
  path_yml <- file.path(path_dir, "_projr.yml")
  if (!file.exists(path_yml)) {
    return(invisible(FALSE))
  }
  yml_projr <- yaml::read_yaml(path_yml)
  yml_projr[["build"]][["dest"]] <- NULL
  yml_projr[["remotes"]] <- NULL
  yaml::write_yaml(yml_projr, path_yml)
  invisible(TRUE)
}

.test_setup_project_git_unset_push <- function(path_dir_test) {
  path_yml <- file.path(path_dir_test, "_projr.yml")
  if (!file.exists(path_yml)) {
    return(invisible(FALSE))
  }
  yml_projr <- yaml::read_yaml(path_yml)
  yml_git <- yml_projr[["build"]][["git"]]
  if (is.null(yml_git) || isFALSE(yml_git)) {
    return(invisible(FALSE))
  }
  if (isTRUE(yml_git)) {
    yml_git <- list(
      "commit" = TRUE,
      "push" = FALSE
    )
  } else {
    yml_git[["push"]] <- FALSE
  }
  yml_projr[["build"]][["git"]] <- yml_git
  yaml::write_yaml(yml_projr, path_yml)
  invisible(TRUE)
}

.test_setup_project_files_copy <- function(path_dir) {
  for (x in list.files(testthat::test_path("./project_structure"))) {
    fs::file_copy(
      file.path(testthat::test_path("./project_structure"), x),
      file.path(path_dir, x),
      overwrite = TRUE
    )
  }
  invisible(TRUE)
}

.test_setup_project_files_create_ignore <- function(path_dir) {
  # create .gitignore and .Rbuildignore
  gitignore <- c(
    "# R",
    ".Rproj.user",
    ".Rhistory",
    ".RData",
    ".Ruserdata",
    "",
    "# docs",
    "docs/*"
  )
  writeLines(gitignore, file.path(path_dir, ".gitignore"))

  rbuildignore <- c("^.*\\.Rproj$", "^\\.Rproj\\.user$", "^docs$")
  writeLines(rbuildignore, file.path(path_dir, ".Rbuildignore"))
  invisible(TRUE)
}

.test_setup_project_files_git <- function(git, path_dir) {
  if (!git) {
    path_yml <- file.path(path_dir, "_projr.yml")
    if (!file.exists(path_yml)) {
      return(invisible(FALSE))
    }
    yml_projr <- yaml::read_yaml(path_yml)
    yml_projr[["build"]][["git"]] <- FALSE
    yaml::write_yaml(yml_projr, path_yml)
    return(invisible(TRUE))
  }
  # Package should be installed via Suggests
  .dep_install_only("gert")
  gert::git_init(path_dir)
  .test_setup_project_git_config(path_dir)
  gert::git_add(".", repo = path_dir)
  gert::git_commit(
    message = "Initial commit",
    repo = path_dir
  )
  invisible(TRUE)
}


.test_content_setup_dir <- function(
  path_dir = NULL,
  dir_sub_lvl = 2,
  dir_sub_prefix = "subdir"
) {
  if (is.null(path_dir)) {
    path_dir <- file.path(tempdir(), signif(stats::rnorm(1), 6))
  }
  if (dir.exists(path_dir)) {
    unlink(path_dir, recursive = TRUE)
  }
  dir.create(path_dir, recursive = TRUE)
  # create files
  file.create(file.path(path_dir, "abc.txt"))
  file.create(file.path(path_dir, ".hidden.txt"))
  if (dir_sub_lvl > 0) {
    path_dir_sub1 <- file.path(path_dir, paste0(dir_sub_prefix, "1"))
    dir.create(path_dir_sub1)
    file.create(file.path(path_dir_sub1, "def.txt"))
  }
  if (dir_sub_lvl > 1) {
    path_dir_sub2 <- file.path(path_dir_sub1, paste0(dir_sub_prefix, "2"))
    dir.create(path_dir_sub2)
    file.create(file.path(path_dir_sub2, "ghi.txt"))
  }
  path_dir |> invisible()
}

.test_content_setup_label <- function(
  label,
  safe = FALSE,
  dir_sub_lvl = 2,
  dir_sub_prefix = "subdir"
) {
  path_vec <- vapply(
    label,
    function(x) projr_path_get(x, safe = safe),
    character(1L)
  )
  for (x in path_vec) {
    .test_content_setup_dir(
      path_dir = x,
      dir_sub_lvl = dir_sub_lvl,
      dir_sub_prefix = dir_sub_prefix
    )
  }
  path_vec
}

.test_content_adjust_dir <- function(
  path_dir = NULL,
  safe = FALSE,
  dir_sub_lvl = 2,
  dir_sub_prefix = "subdir"
) {
  if (is.null(path_dir)) {
    path_dir <- file.path(tempdir(), signif(stats::rnorm(1), 6))
  }
  if (!dir.exists(path_dir)) {
    dir.create(path_dir, recursive = TRUE)
  }
  file.create(file.path(path_dir, "file1.txt"))
  if (dir_sub_lvl == 1) {
    path_dir_sub1 <- file.path(path_dir, paste0(dir_sub_prefix, "1"))
    if (!dir.exists(path_dir_sub1)) {
      dir.create(path_dir_sub1)
    }
    file.create(file.path(path_dir_sub1, "file2.txt"))
  }
  if (dir_sub_lvl == 2) {
    path_dir_sub2 <- file.path(
      path_dir,
      paste0(dir_sub_prefix, "1"),
      paste0(dir_sub_prefix, "2")
    )
    if (!dir.exists(path_dir_sub2)) {
      dir.create(path_dir_sub2, recursive = TRUE)
    }
    file.create(file.path(path_dir_sub2, "file3.txt"))
  }
  .file_ls(path_dir) |> invisible()
}

.test_content_adjust_label <- function(
  label,
  safe = FALSE,
  dir_sub_lvl = 2,
  dir_sub_prefix = "subdir"
) {
  .test_content_adjust_dir(
    path_dir = projr_path_get(label, safe = safe),
    safe = safe,
    dir_sub_lvl = dir_sub_lvl,
    dir_sub_prefix = dir_sub_prefix
  )
}


.test_dir_create_random <- function(base = tempdir(), create = TRUE) {
  suffix <- .test_random_string_get()
  path_dir <- file.path(base, "test", suffix)
  if (dir.exists(path_dir)) {
    unlink(path_dir, recursive = TRUE)
  }
  if (create) {
    dir.create(path_dir, recursive = TRUE)
  }
  path_dir
}

.test_random_string_get <- function(prefix = "ProjrOSFTest") {
  random_chr <- signif(stats::rnorm(1))
  if (is.null(prefix)) random_chr else paste0(prefix, random_chr)
}

.test_yml_dest_remote_rm <- function() {
  yml_projr <- projr_yml_get()
  type_vec <- c("local", "github", "osf")
  type_vec <- type_vec[type_vec %in% names(yml_projr[["build"]])]
  for (i in seq_along(type_vec)) {
    yml_projr[["build"]] <- yml_projr[["build"]][
      -which(names(yml_projr[["build"]]) == type_vec[i])
    ]
  }
  .yml_set(yml_projr)
}

.test_coverage <- function() {
  devtools::load_all()
  # Packages should be installed via Suggests
  .dep_install_only("covr")
  .dep_install_only("DT")
  .dep_install_only("htmltools")
  .dir_rm("_tmp/coverage")
  .dir_create("_tmp/coverage")
  .test_unset_select()
  withr::with_envvar(
    c(NOT_CRAN = "true"),
    {
      covr::report(
        covr::package_coverage(),
        file = "_tmp/coverage/report.html",
        browse = FALSE
      )
    }
  )
  .file_rm("_tmp/coverage.zip")
  .zip_dir(
    .path_get("_tmp/coverage"),
    .path_get("_tmp/coverage.zip")
  )
}

# ============================
# test initialization helper functions
# ============================

# Minimal initialization for tests
# Used in tests that need a basic projr setup
.init <- function() {
  .init_yml_std(TRUE)

  # Create initial VERSION if needed
  if (
    !file.exists(.path_get("VERSION")) &&
      !file.exists(.path_get("DESCRIPTION"))
  ) {
    projr_version_set("0.0.0-1")
  }

  # Initialize directories
  .init_dir_std(TRUE)

  invisible(TRUE)
}

# Full initialization for tests
# Used in tests that need a complete projr setup with all features
.init_full <- function() {
  .init_yml_std(TRUE)

  # Create initial VERSION if needed
  if (
    !file.exists(.path_get("VERSION")) &&
      !file.exists(.path_get("DESCRIPTION"))
  ) {
    projr_version_set("0.0.0-1")
  }

  # Initialize directories
  .init_dir_std(TRUE)

  invisible(TRUE)
}


.has_internet <- function() {
  .test_can_modify_github() &&
    !is.null(curl::nslookup("captive.apple.com", error = FALSE))
}

# Resolve symlinks and Windows short names (macOS /var -> /private/var,
# RUNNER~1 -> runneradmin) so paths compare equal across platforms.
.test_path_real <- function(path) {
  normalizePath(as.character(path), winslash = "/", mustWork = FALSE)
}

.test_add_legacy_script <- function(
  path,
  title,
  stage,
  cue = NULL,
  profile = "default"
) {
  scripts <- .yml_script_get(profile)
  scripts[[title]] <- list(stage = stage, path = path)
  scripts[[title]][["cue"]] <- cue
  .yml_script_set(scripts, profile)
}

.test_git_init_branch <- function(branch, path = ".", bare = FALSE) {
  processx::run("git", c("init", if (bare) "--bare", path))
  processx::run(
    "git",
    c("-C", path, "symbolic-ref", "HEAD", paste0("refs/heads/", branch))
  )
}
