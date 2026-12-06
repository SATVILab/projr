# _projr.yml
# -----------------------

# set _projr.yml
.init_yml <- function(yml_path_from = NULL) {
  .init_yml_copy(.init_yml_get_path_from(yml_path_from))
  .init_yml_test_unset_push()
  invisible(TRUE)
}

.init_yml_get_path_from <- function(yml_path_from) {
  # get path
  yml_path_from <- yml_path_from %||%
    .init_yml_get_path_from_auto()
  # check path
  .init_yml_check_path_from(yml_path_from)
  yml_path_from
}

.init_yml_get_path_from_auto <- function() {
  if (nzchar(Sys.getenv("PROJR_PATH_YML"))) {
    return(Sys.getenv("PROJR_PATH_YML"))
  }
  system.file("project_structure", "_projr.yml", package = "projr")
}

.init_yml_check_path_from <- function(path) {
  if (!file.exists(path)) {
    stop(paste0("yml_path_from does not exist: ", path))
  }
  if (
    inherits(
      try(
        yaml::read_yaml(path, eval.expr = FALSE, readLines.warn = FALSE),
        silent = TRUE
      ),
      "try-error"
    )
  ) {
    stop(paste0("yml_path_from is not a valid YAML file: ", path))
  }
  invisible(TRUE)
}

.init_yml_copy <- function(path) {
  if (!is.null(.path_project_root(required = FALSE))) {
    return(invisible(FALSE))
  }
  dest <- .project_write_path(file.path(getwd(), "_projr.yml"), getwd())
  fs::file_copy(path, dest)
  invisible(TRUE)
}

.init_yml_test_unset_push <- function() {
  # HERE
  if (!.is_test()) {
    return(invisible(FALSE))
  }
  path_yml <- .yml_get_path("default")
  yml_projr <- yaml::read_yaml(
    path_yml,
    eval.expr = FALSE,
    readLines.warn = FALSE
  )
  if (!"build" %in% names(yml_projr)) {
    return(invisible(FALSE))
  }
  .yml_git_set_push(
    FALSE,
    simplify_default = TRUE,
    profile = "default"
  )
  invisible(TRUE)
}

.init_description <- function(nm_list) {
  if (!.init_description_check()) {
    return(invisible(FALSE))
  }
  descrptn <- desc::description$new("!new")
  suppressWarnings(descrptn$set("Package", nm_list[["pkg"]]))
  nm_title <- gsub("\\.$", "", nm_list[["title"]])
  suppressWarnings(descrptn$set("Title", nm_title))
  descrptn$set("Version", "0.0.0-1")
  suppressWarnings(descrptn$set(
    "Maintainer",
    paste0(
      nm_list[["first"]],
      " ",
      nm_list[["last"]],
      " <",
      nm_list[["email"]],
      ">"
    )
  ))
  descrptn$del("Authors@R")
  suppressWarnings(descrptn$add_author(
    nm_list[["first"]],
    nm_list[["last"]],
    role = c("aut", "cre"),
    email = nm_list[["email"]]
  ))

  suppressWarnings(descrptn$set(
    "BugReports",
    paste0(
      "https://github.com/",
      nm_list[["gh"]],
      "/",
      nm_list[["pkg"]],
      "/issues"
    )
  ))
  suppressWarnings(descrptn$set(
    "URL",
    paste0(
      "https://github.com/",
      nm_list[["gh"]],
      "/",
      nm_list[["pkg"]],
      "/#readme"
    )
  ))
  suppressWarnings(descrptn$set("Description", nm_list[["title"]]))
  descrptn$write(file = .path_get("DESCRIPTION"))
  desc::desc_normalize(.path_get("DESCRIPTION"))
  .init_desc_roxygen_md()
  invisible(TRUE)
}

.init_description_check <- function() {
  !.is_file_exists_description()
}

# The managed markers also identify an initialized ignore file. Seed editable
# defaults only once, before user rules so existing Git exceptions still win.
.init_ignore_starter <- function(root) {
  defaults <- list(
    .gitignore = c(
      ".vdoc.*",
      ".DS_Store",
      "Thumbs.db",
      ".Rproj.user",
      ".Rhistory",
      ".RData",
      ".Ruserdata",
      "_projr-local.yml",
      "_environment.local"
    )
  )
  if (any(file.exists(file.path(root, c("DESCRIPTION", ".Rbuildignore"))))) {
    defaults[[".Rbuildignore"]] <- c(
      "(^|/)\\.vdoc\\.",
      "(^|/)(\\.DS_Store|Thumbs\\.db)$",
      "^.*\\.Rproj$",
      "^\\.Rproj\\.user$",
      "^_projr-local\\.yml$"
    )
  }
  for (name in names(defaults)) {
    path <- file.path(root, name)
    lines <- .ignore_path_read(path)
    if (!is.na(.ignore_path_get_ind(lines, path)[["top"]])) {
      next
    }
    outer <- .ignore_path_get_startend(
      NA_integer_,
      NA_integer_,
      setdiff(defaults[[name]], lines)
    )
    .ignore_path_write(
      c(outer$start, outer$end, lines),
      path,
      refresh_directories = FALSE,
      root = root
    )
  }
  invisible(TRUE)
}

.init_ignore <- function() {
  .init_ignore_starter(.path_get())
  projr_ignore_auto()
}

.init_r <- function() {
  if (dir.exists(.path_get("R"))) {
    return(invisible(FALSE))
  }
  dir.create(.path_get("R"))
  invisible(TRUE)
}

.init_renv <- function(force, bioc, skip_init = .is_test()) {
  if (skip_init || .renv_detect()) {
    return(invisible(TRUE))
  }
  .renv_init_rscript_impl(bioc)
  try(source("renv/activate.R"), silent = TRUE)
  # activate `renv`.
  # wrapped in `try` in case something goes wrong.
  # User can just restart `R` to activate `renv`
  # if it goes wrong, so no error-handling attempted.
  invisible(TRUE)
}

.renv_init_rscript_impl <- function(bioc) {
  cmd_txt <- paste0(
    "-e \"renv::init(settings = list(snapshot.type = 'implicit'), bioconductor = ", # nolint
    bioc,
    ")\""
  )

  status <- system2(.path_rscript_get(), args = cmd_txt, stdout = FALSE)
  if (status != 0L) {
    stop(
      "renv initialization failed with exit status ",
      status,
      ".",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

.renv_detect <- function() {
  .renv_lockfile_path_get() |> file.exists()
}

.readme_get_path <- function() {
  switch(
    .readme_get_type(),
    "md" = .path_get("README.md"),
    "Rmd" = .path_get("README.Rmd")
  )
}

.readme_get_type <- function() {
  c("md", "Rmd")[.readme_detect_type() + 1]
}

.readme_detect_type <- function() {
  grepl("README\\.Rmd", list.files(.path_get())) |>
    any()
}
.readme_write <- function(readme) {
  readme |> writeLines(.project_write_path(.readme_get_path()))
}

# ============================
# convenience environment variables
# ============================

#' Preview environment variables for projr setup
#'
#' Lists optional project metadata variables missing from the user's
#' `.Renviron` (or the file named by `R_ENVIRON_USER`). In an interactive
#' session, asks before appending empty entries to that file. Fill in the
#' desired values and restart R to use them in [projr_init()].
#'
#' @return Invisibly returns `TRUE` when entries were appended and `FALSE`
#'   otherwise.
#' @export
#' @examples
#' \dontrun{
#' # Edits your user .Renviron file
#' projr_init_renviron()
#' }
projr_init_renviron <- function() {
  path <- Sys.getenv("R_ENVIRON_USER")
  if (!nzchar(path)) {
    path <- file.path(fs::path_home_r(), ".Renviron")
  }
  path <- .path_allow_resolve(path)
  existing <- if (file.exists(path)) {
    if (!utils::file_test("-f", path)) {
      stop("Expected a regular .Renviron file at ", path, call. = FALSE)
    }
    readLines(path, warn = FALSE)
  } else {
    character()
  }
  keys <- c(
    "PROJR_PATH_YML",
    "PROJR_FIRST_NAME",
    "PROJR_LAST_NAME",
    "PROJR_EMAIL",
    "PROJR_GITHUB_USER_NAME"
  )
  defined <- trimws(sub(
    "=.*$",
    "",
    existing[grepl("=", existing, fixed = TRUE)]
  ))
  missing <- setdiff(keys, defined)
  if (!length(missing)) {
    message("All projr setup entries are present in ", path, ".")
    return(invisible(FALSE))
  }

  entries <- paste0(missing, "=")
  message("Optional entries for ", path, ":\n", paste(entries, collapse = "\n"))
  if (
    !.is_interactive_and_not_test() ||
      !isTRUE(utils::askYesNo(
        paste("Append these entries to", path, "?"),
        default = FALSE
      ))
  ) {
    return(invisible(FALSE))
  }
  cat(
    if (length(existing)) "\n",
    paste(entries, collapse = "\n"),
    "\n",
    sep = "",
    file = path,
    append = TRUE
  )
  message("Fill in the desired values in ", path, " and restart R.")
  invisible(TRUE)
}

# ============================
# initialisation
# ============================

.init_license_create_impl <- function(x, nm_first, nm_last) {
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
  .init_license_write(x, paste0(nm_first, " ", nm_last))
}

# git
.init_git_init <- function(answer_git, commit = TRUE) {
  if (answer_git %in% c(2, 3)) {
    .init_git_suggest_git()
    if (answer_git == 2) {
      .yml_git_set(FALSE, "default")
    } else if (answer_git == 3) {
      projr_ignore_auto()
    }
    return(invisible(FALSE))
  }
  .init_git(TRUE, commit)
  invisible(TRUE)
}

.init_git_commit <- function(prompt = .is_interactive_and_not_test()) {
  fn_vec <- .init_git_file_get()
  if (.is_len_0(fn_vec)) {
    return(invisible(FALSE))
  }

  # Check for non-standard directories/files and get user confirmation
  if (!.init_git_commit_check_nonstandard(fn_vec, prompt)) {
    .cli_info("Commit cancelled by user.")
    return(invisible(FALSE))
  }

  .git_commit_file(fn_vec, msg = "Initial projr commit")
}

.init_git_commit_check_nonstandard <- function(
  file_vec,
  prompt = .is_interactive_and_not_test()
) {
  # Standard directories that are expected
  standard_dirs <- c(
    ".devcontainer",
    ".github",
    "man",
    "R",
    "renv",
    "tests",
    "vignettes"
  )

  # Get top-level directories from file vector
  top_level_items <- unique(dirname(file_vec[!grepl("/", file_vec)]))
  top_level_items <- top_level_items[top_level_items != "."]

  # Also get first directory component from nested paths
  nested_dirs <- unique(sub("/.*", "", file_vec[grepl("/", file_vec)]))
  all_dirs <- unique(c(top_level_items, nested_dirs))

  # Filter to actual directories
  all_dirs <- all_dirs[file.info(all_dirs, extra_cols = FALSE)$isdir %in% TRUE]

  # Find non-standard directories
  nonstandard_dirs <- setdiff(all_dirs, standard_dirs)

  # Get top-level files (not in subdirectories)
  top_level_files <- file_vec[!grepl("/", file_vec)]

  # If no non-standard items, proceed
  if (.is_len_0(nonstandard_dirs) && .is_len_0(top_level_files)) {
    return(TRUE)
  }

  # In non-interactive mode or tests, proceed without prompting
  if (!prompt) {
    return(TRUE)
  }

  # Show warning message about non-standard items
  .cli_info("The following non-standard items will be committed to Git:")

  if (!.is_len_0(nonstandard_dirs)) {
    .cli_info("Directories:")
    for (dir_name in nonstandard_dirs) {
      .cli_info("  - {dir_name}/")
    }
  }

  if (!.is_len_0(top_level_files)) {
    .cli_info("Top-level files:")
    for (file_name in top_level_files) {
      .cli_info("  - {file_name}")
    }
  }

  .cli_info("")
  .cli_info("To exclude items from Git, you can add them to .gitignore using:")

  if (!.is_len_0(nonstandard_dirs)) {
    example_dir <- nonstandard_dirs[1]
    .cli_info("  projr_ignore_add(\"{example_dir}\")")
  }

  if (!.is_len_0(top_level_files)) {
    example_file <- top_level_files[1]
    .cli_info("  projr_ignore_add(\"{example_file}\")")
  }

  .cli_info("")

  # Prompt user
  choice <- utils::menu(
    c("Yes, proceed with commit", "No, cancel commit"),
    title = "Do you want to proceed with committing these non-standard items?"
  )

  choice == 1
}

.init_git_file_get <- function() {
  fn_vec_root <- .file_ls(
    .path_get(),
    recursive = FALSE,
    full.names = TRUE
  )
  fn_vec_citation <- .init_git_file_get_citation()
  fn_vec_renv <- .init_git_file_get_renv()
  fn_vec <- c(fn_vec_root, fn_vec_citation, fn_vec_renv)
  if (.is_len_0(fn_vec)) {
    return(character(0))
  }
  .git_changed_filter(fn_vec)
}

.init_git_file_get_citation <- function() {
  # nolint
  if (dir.exists("inst")) {
    list.files("inst", pattern = "^CITATION$", full.names = TRUE)
  } else {
    character(0)
  }
}

.init_git_file_get_renv <- function() {
  if (dir.exists("renv")) {
    fn_vec_root <- .file_ls(
      "renv",
      recursive = FALSE,
      full.names = TRUE
    )
    dir_vec <- .dir_ls("renv", recursive = FALSE, full.names = FALSE)
    if (.is_len_0(dir_vec)) {
      return(fn_vec_root)
    }
    ignore_vec <- if (file.exists(.path_get("renv", ".gitignore"))) {
      readLines(.path_get("renv", ".gitignore"), warn = FALSE) |>
        (\(x) gsub("/$", "", x))()
    } else {
      character(0)
    }

    dir_vec <- dir_vec[!basename(dir_vec) %in% ignore_vec]
    if (.is_len_0(dir_vec)) {
      return(fn_vec_root)
    }
    lapply(dir_vec, .file_ls, recursive = TRUE, full.names = TRUE) |>
      unlist() |>
      c(fn_vec_root)
  } else {
    character(0)
  }
}

.init_git_suggest_git <- function() {
  if (.git_system_get() == "git") {
    return(invisible(FALSE))
  }
  .cli_info(
    "You can use `projr` without the program git\n(and setup is going fine!),\nbut RStudio (and VS Code) like it.\nIt's easy to install, instructions here:\nhttps://happygitwithr.com/install-git"
  )
}


.init_cite_citation_readme_add_rmd <- function() {
  .dep_add("cffr")
  path_readme <- .project_write_path(.path_get("README.Rmd"))
  readme_vec <- readLines(path_readme, warn = FALSE)
  writeLines(
    c(
      readme_vec,
      .init_cite_citation_readme_add_rmd_get_txt()
    ),
    path_readme
  )
}

.init_cite_citation_readme_add_rmd_get_txt <- function() {
  c(
    "",
    "## Citation",
    "```{r, warning = FALSE}",
    paste0("citation(", encodeString(.pkg_nm_get(), quote = '"'), ")"),
    "```"
  )
}

.init_cite_citation_readme_add_file <- function(path_readme) {
  .project_write_path(path_readme)
  readme_vec <- readLines(path_readme, warn = FALSE)
  writeLines(
    c(readme_vec, "", "## Citation", "", .cite_bibtex_get()),
    path_readme
  )
  invisible(TRUE)
}

.init_cite_cff <- function() {
  path_cff <- .path_get("CITATION.cff")
  if (file.exists(path_cff)) {
    return(invisible(FALSE))
  }
  .dep_install("cffr")
  projr_yml_cite_set(cff = TRUE)
  .cite_cff_set()
}

.init_cite_codemeta <- function() {
  path_codemeta <- .path_get("codemeta.json")
  if (file.exists(path_codemeta)) {
    return(invisible(FALSE))
  }
  projr_yml_cite_set(codemeta = TRUE)

  result <- tryCatch(
    .cite_codemeta_set(),
    error = function(e) {
      .cli_info("Could not create codemeta.json: {e$message}")
      FALSE
    }
  )

  invisible(result)
}
