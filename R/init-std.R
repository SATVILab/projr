#' Initialize a projr project
#'
#' `projr_init()` creates the standard project files. In an interactive session
#' it offers to collect missing metadata and set up Git and GitHub.
#' `projr_init_full()` also offers optional steps including renv, citation files,
#' an R package DESCRIPTION, a license and literate documentation. Existing
#' project files are reused.
#'
#' @param git Whether to initialize local Git. In a non-interactive session a
#'   new repository requires `git = TRUE`.
#' @param git_commit Whether to commit the initial project files. Defaults to
#'   `FALSE` when no answer is collected.
#' @param github Whether to create or connect a GitHub repository. Defaults to
#'   `FALSE` when no answer is collected. Requires a local Git repository.
#' @param github_public Whether a new GitHub repository is public (default
#'   `FALSE`).
#' @param github_user,github_org GitHub login or organisation name. The
#'   organisation takes precedence. By default use the authenticated account.
#' @param dir Whether to create the configured directories (default `TRUE`).
#' @param readme Whether to create a README (default `TRUE`).
#' @param readme_rmd Whether to create an R Markdown README (default `TRUE`).
#'   Use `FALSE` for plain Markdown.
#' @param desc Whether to create a package DESCRIPTION (default `FALSE`).
#' @param license License to apply, or `FALSE` to skip the choice in the full
#'   setup. Supported names include `"ccby"`, `"apache"`, `"cc0"`, and
#'   `"proprietary"`.
#' @param projr_yml Whether to create the configuration if missing (default
#'   `TRUE`).
#' @param lit_doc Literate documentation scaffold, one of `"bookdown"`,
#'   `"project"` (a Quarto project), `"quarto"` (a single document), or
#'   `"rmd"`. Use `FALSE` to skip the choice in the full setup.
#' @param interactive Whether to offer prompts in an interactive R session.
#'   Non-interactive sessions always use the supplied arguments and defaults.
#' @param title,description Optional project title and description.
#' @param authors Optional list of author mappings with fields `given-name`,
#'   `family-name`, `email`, `role`, `orcid`, and `affiliation`.
#' @param renv Whether to initialize renv (default `FALSE`).
#' @param bioc Whether to include Bioconductor during renv setup (default
#'   `TRUE`).
#' @param cite Whether to create citation files (default `FALSE`).
#' @param yml_path_from Path to a custom configuration template for a new
#'   project.
#' @param paths Optional named list of paths for the configured directory labels.
#'   A concrete path supplied here or at the guided setup prompt authorizes
#'   creating that directory for this setup. Missing directories whose paths
#'   come from configuration use the rules in [projr_path_allow()].
#' @param ... Arguments to `projr_init()`.
#' @param commit Whether to commit the initial project files when calling
#'   `projr_init_git()` directly (default `TRUE`).
#' @param public Whether a new GitHub repository is public when calling
#'   `projr_init_github()` directly (default `FALSE`).
#' @param create_repo Whether `projr_init_github()` may initialize local Git
#'   (default `TRUE`).
#'
#' @details Analysis projects store descriptive fields under `metadata` in
#'   the base projr configuration. For an existing R package, DESCRIPTION
#'   supplies the title, description and authors for a new README. Use literal
#'   `person()` records in `Authors@R`, including `c(person(...), person(...))`.
#'   If the field requires computation, setup uses `metadata.authors` when
#'   available. Generated R Markdown displays project metadata as text.
#'   Package citation generation uses literal author and citation records
#'   and omits fields or citation files that require other R code. Setup reuses
#'   existing DESCRIPTION, README, licence and citation files.
#'
#' @return Invisibly returns `TRUE` after initialization. Individual setup
#'   helpers may return `FALSE` for a skipped step.
#'
#' @export
#' @examples
#' dir <- file.path(tempdir(), "projr-example-init")
#' dir.create(dir)
#' old_wd <- setwd(dir)
#'
#' # The standard project files, without Git or prompts
#' projr_init(git = FALSE, interactive = FALSE)
#' list.files(all.files = TRUE, no.. = TRUE)
#'
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
#'
#' \dontrun{
#' # Needs Git, and GitHub credentials for the repository
#' projr_init(git = TRUE, github = TRUE)
#' }
projr_init <- function(
  git = NULL,
  git_commit = NULL,
  github = NULL,
  github_public = NULL,
  github_user = NULL,
  github_org = NULL,
  dir = NULL,
  readme = NULL,
  readme_rmd = NULL,
  desc = NULL,
  license = NULL,
  projr_yml = NULL,
  lit_doc = NULL,
  interactive = base::interactive(),
  title = NULL,
  description = NULL,
  authors = NULL,
  renv = NULL,
  bioc = NULL,
  cite = NULL,
  yml_path_from = NULL,
  paths = NULL
) {
  .init_project(
    git,
    git_commit,
    github,
    github_public,
    github_user,
    github_org,
    dir,
    readme,
    readme_rmd,
    desc,
    license,
    projr_yml,
    lit_doc,
    interactive,
    title,
    description,
    authors,
    renv,
    bioc,
    cite,
    yml_path_from,
    paths
  )
}

#' @rdname projr_init
#' @export
projr_init_full <- function(..., interactive = base::interactive()) {
  .init_project(..., interactive = interactive, full = TRUE)
}

#' @rdname projr_init
#' @export
projr_init_all <- function(
  github = TRUE,
  github_org = NULL,
  license = NULL,
  lit_doc = NULL
) {
  .Deprecated("projr_init_full")
  projr_init(
    git = TRUE,
    git_commit = TRUE,
    github = github,
    github_public = FALSE,
    github_org = github_org,
    desc = TRUE,
    license = license,
    projr_yml = TRUE,
    lit_doc = lit_doc
  )
}

#' @rdname projr_init
#' @export
projr_init_renv <- function(bioc = TRUE) {
  .init_renv_std(TRUE, bioc)
}

#' @rdname projr_init
#' @export
projr_init_cite <- function() {
  .init_cite_std(TRUE)
}

#' @rdname projr_init
#' @export
projr_init_git <- function(commit = TRUE) {
  .init_git(TRUE, commit)
}


# ========================================
# Directories
# ========================================

.init_dir_std <- function(init_dir, explicit = NULL) {
  if (!init_dir) {
    return(invisible(FALSE))
  }
  .init_dir_std_impl(explicit)
}

.init_dir_std_impl <- function(explicit = NULL) {
  labels <- names(.yml_dir_get(NULL))
  labels <- labels[grepl("^raw|^output|^cache", .dir_label_strip(labels))]
  if (length(labels)) {
    .cli_info("Preparing directories for {paste(labels, collapse = ', ')}")
    paths <- vapply(
      labels,
      projr_path_get,
      character(1L),
      create = FALSE,
      format = "absolute"
    )
    missing <- unique(paths[!dir.exists(paths)])
    resolved <- vapply(missing, .path_allow_resolve, character(1L))
    root <- as.character(fs::path_real(.path_get()))
    .project_write_path(missing[.path_within(resolved, root)], root)
    # Only the concrete locations the caller supplied authorize this setup.
    # Resolve them as `resolved` was, so links, /private/var on macOS and
    # Windows short names compare equal (#1199).
    supplied <- vapply(
      fs::path_abs(as.character(unlist(explicit)), start = root),
      .path_allow_resolve,
      character(1L)
    )
    case <- if (.Platform$OS.type == "windows") tolower else identity
    .path_write_require(
      missing[!case(resolved) %in% case(supplied)],
      "create project directories in"
    )
    .dir_create(paths)
  }
  invisible(TRUE)
}

# ========================================
# README
# ========================================

.init_readme_std <- function(readme, readme_rmd) {
  if (!.init_readme_std_check(readme, readme_rmd)) {
    return(invisible(FALSE))
  }
  .init_readme_std_impl(readme_rmd)
}

.init_readme_std_impl <- function(readme_rmd) {
  .cli_info("Creating README file.")
  .init_readme_write(readme_rmd)
  .init_readme_std_impl_render()
  invisible(TRUE)
}


.init_readme_std_impl_render <- function(generated = FALSE) {
  if (file.exists(.path_get("README.Rmd"))) {
    .dep_install_only("rmarkdown")
    rmarkdown::render(
      .readme_render_path(),
      output_format = if (generated) {
        rmarkdown::md_document()
      } else {
        "md_document"
      },
      quiet = TRUE
    )
    .cli_info("Rendered README.Rmd.")
  }
}

.init_readme_std_check <- function(init_readme, readme_rmd) {
  if (!init_readme) {
    return(invisible(FALSE))
  }
  if (readme_rmd) {
    if (file.exists(.path_get("README.Rmd"))) {
      .cli_debug(
        "README.Rmd already exists, so not creating and not overwriting."
      )
      .init_readme_std_impl_render()
      return(invisible(FALSE))
    }
  } else {
    if (file.exists(.path_get("README.md"))) {
      .cli_debug("README.md already exists, so skipping.")
      return(invisible(FALSE))
    }
  }
  invisible(TRUE)
}

# ========================================
# renv
# ========================================

.init_renv_std <- function(renv, renv_bioc) {
  if (!renv) {
    return(invisible(FALSE))
  }
  .init_renv_std_impl(renv_bioc)
  invisible(TRUE)
}

.init_renv_std_impl <- function(bioc) {
  .renv_init_rscript_impl(bioc)
  try(source("renv/activate.R"), silent = TRUE)
  invisible(TRUE)
}

# =========================================
# DESCRIPTION
# =========================================

.init_desc_std <- function(desc) {
  if (!desc) {
    return(invisible(FALSE))
  }
  if (file.exists(.path_get("DESCRIPTION"))) {
    .cli_debug("DESCRIPTION already exists, so skipping.")
    return(invisible(FALSE))
  }
  .init_desc_std_impl()
}

.init_desc_std_impl <- function() {
  .init_desc_std_impl_get_contents() |>
    writeLines(con = .project_write_path(.path_get("DESCRIPTION")))
  if (file.exists(.path_get("VERSION"))) {
    readLines(.path_get("VERSION"), warn = FALSE) |>
      projr_version_set()
  }
  .cli_info("Created DESCRIPTION.")
  invisible(TRUE)
}

.init_desc_std_impl_get_contents <- function() {
  c(
    paste0("Package: ", basename(.path_get())),
    .init_desc_std_contents()[-1]
  )
}

# ========================================
# License
# ========================================

.init_license_std <- function(license) {
  if (is.null(license)) {
    return(invisible(FALSE))
  }

  .init_license_std_impl(license)
}

.init_license_std_impl <- function(x) {
  .cli_info("Creating LICENSE file.")
  opt_vec <- c(
    "ccby",
    "CC-BY",
    "apache",
    "Apache 2.0",
    "cc0",
    "CC0",
    "proprietary",
    "Proprietary"
  )
  .assert_in(x, opt_vec, TRUE)
  if (tolower(x) == "proprietary") {
    .cli_info(
      "Replace [First Name] [Last Name] with your name in LICENSE file."
    )
  }
  .init_license_write(x, "[First Name] [Last Name]")
}

# ========================================
# Citation
# ========================================

.init_cite_std <- function(cite) {
  if (!cite) {
    return(invisible(FALSE))
  }
  if (!file.exists(.path_get("DESCRIPTION"))) {
    return(.init_project_citation(.yml_metadata_get("default")))
  }
  .init_cite_std_impl()
}

.init_cite_std_impl <- function() {
  .cli_info("Setting up citation files.")
  .init_cite_cff()
  .init_cite_codemeta()
}

.init_cite_std_readme <- function() {
  if (file.exists("README.Rmd")) {
    .init_cite_citation_readme_add_file(.path_get("README.Rmd"))
  } else if (file.exists("README.md")) {
    .init_cite_citation_readme_add_file(.path_get("README.md"))
  } else {
    .cli_debug(
      "README.[R]md does not exist, so skipping citation entry in README."
    ) # nolint
    return(invisible(FALSE))
  }
  invisible(TRUE)
}

# ========================================
# projr.yml
# ========================================

.init_yml_std <- function(init_yml) {
  if (!init_yml) {
    return(invisible(FALSE))
  }
  if (!is.null(.path_project_root(required = FALSE))) {
    return(invisible(FALSE))
  }
  .init_yml_std_impl()
}

.init_yml_std_impl <- function() {
  .init_yml()
}

# ========================================
# Lit docs
# ========================================

.init_engine_std <- function(lit_doc) {
  if (is.null(lit_doc)) {
    return(invisible(FALSE))
  }
  .assert_in(lit_doc, c("bookdown", "project", "quarto", "rmd"))
  switch(
    lit_doc,
    "bookdown" = .init_engine_std_bookdown(),
    "project" = .init_engine_std_quarto_project(),
    "quarto" = .init_engine_std_quarto(),
    "rmd" = .init_engine_std_rmd()
  )
}

# bookdown
.init_engine_std_bookdown <- function() {
  .dep_install("bookdown")
  .init_engine_std_bookdown_bookdown()
  .init_engine_std_bookdown_output()
  .init_engine_std_bookdown_index()
}

.init_engine_std_bookdown_bookdown <- function() {
  if (file.exists(.path_get("_bookdown.yml"))) {
    .cli_debug("_bookdown.yml already exists, so skipping.")
    return(invisible(FALSE))
  }
  # Read the template from inst/project_structure
  yml_bd <- yaml::read_yaml(system.file(
    "project_structure",
    "_bookdown.yml",
    package = "projr"
  ))
  .yml_bd_set(yml_bd)
  .cli_info("Created _bookdown.yml.")
  invisible(TRUE)
}

.init_engine_std_bookdown_output <- function() {
  path_yml <- .project_write_path(.path_get("_output.yml"))
  if (file.exists(path_yml)) {
    .cli_debug("_output.yml already exists, so skipping.")
    return(invisible(FALSE))
  }
  init_engine_bookdown_contents_output() |>
    yaml::write_yaml(path_yml)
  .newline_append(path_yml)
  .cli_info("Created _output.yml.")
  invisible(TRUE)
}

.init_engine_std_bookdown_index <- function() {
  path_index <- .project_write_path(.path_get("index.Rmd"))
  if (file.exists(path_index)) {
    .cli_debug("index.Rmd already exists, so skipping.")
    return(invisible(FALSE))
  }
  init_engine_bookdown_contents_index() |>
    writeLines(con = path_index)
  .cli_info("Created index.Rmd.")
  invisible(TRUE)
}

# quarto project
.init_engine_std_quarto_project <- function() {
  .dep_install("quarto")
  path_yml <- .project_write_path(.path_get("_quarto.yml"))
  if (file.exists(path_yml)) {
    .cli_debug("_quarto.yml already exists, so skipping.")
    skipped <- 1
  } else {
    .init_engine_quarto_projects_content_yml() |>
      yaml::write_yaml(path_yml)
    .cli_info("Created _quarto.yml.")
    skipped <- 0
  }
  path_index <- .project_write_path(.path_get("index.qmd"))
  if (file.exists(path_index)) {
    .cli_debug("index.qmd already exists, so skipping.")
    skipped <- skipped + 1
  } else {
    .init_engine_quarto_project_index() |>
      writeLines(con = path_index)
    .cli_info("Created index.qmd.")
  }
  invisible(try(skipped < 2, silent = TRUE))
}

# quarto doc
.init_engine_std_quarto <- function() {
  .dep_install("quarto")
  path_qmd <- .project_write_path(.path_get("intro.qmd"))
  if (file.exists(path_qmd)) {
    .cli_debug("intro.qmd already exists, so skipping.")
    return(invisible(FALSE))
  }
  c(
    "---",
    "title: [Title]",
    "author: [Author]",
    "format:",
    "  html:",
    "    embed-resources: true",
    "---",
    "",
    "# Introduction",
    ""
  ) |>
    writeLines(path_qmd)
  .cli_info("Created intro.qmd.")
  invisible(TRUE)
}

# rmd
.init_engine_std_rmd <- function() {
  .dep_install("rmarkdown")
  path_rmd <- .project_write_path(.path_get("intro.Rmd"))
  if (file.exists(path_rmd)) {
    .cli_debug("intro.Rmd already exists, so skipping.")
    return(invisible(FALSE))
  }
  c(
    "---",
    "title: [Title]",
    "output: html_document",
    "---",
    "",
    "# Introduction",
    ""
  ) |>
    writeLines(path_rmd)
  .cli_info("Created intro.Rmd.")
  invisible(TRUE)
}
