# roxygen
# --------------------
.build_roxygenise <- function(output_run) {
  if (!.build_roxygenise_check(output_run)) {
    return(invisible(FALSE))
  }
  .cli_step("Updating roxygen documentation")
  if (.analysis_separate()) {
    return(.build_user_call(
      function(path) {
        suppressMessages(suppressWarnings(roxygen2::roxygenise(
          package.dir = path
        )))
        invisible(TRUE)
      },
      list(.path_get()),
      private = TRUE
    ))
  }
  .dep_install_only("roxygen2")
  suppressMessages(suppressWarnings(invisible(
    roxygen2::roxygenise(package.dir = .path_get())
  )))
  invisible(TRUE)
}

.build_roxygenise_check <- function(output_run) {
  if (!output_run || is.null(.build_package_name())) {
    return(invisible(FALSE))
  }
  sources <- .build_package_files("R", "[.][Rr]$")
  any(vapply(sources, .build_roxygen_check_fn, logical(1)))
}

.build_roxygen_check_fn <- function(fn) {
  if (!file.exists(fn)) {
    return(invisible(FALSE))
  }
  txt <- readLines(fn, warn = FALSE)
  if (length(txt) == 0) {
    return(invisible(FALSE))
  }
  any(grepl("^[[:space:]]*#'[[:space:]]*@", txt))
}

# citation
# --------------------
.build_cite <- function(output_run) {
  if (!output_run) {
    return(invisible(FALSE))
  }
  cite_vec <- .build_cite_get_yml()
  for (i in seq_along(cite_vec)) {
    switch(
      cite_vec[[i]],
      "cff" = .cite_cff_set(create = FALSE),
      "codemeta" = .cite_codemeta_set(create = FALSE),
      "inst-citation" = .cite_citation_set(create = FALSE)
    )
  }
  invisible(TRUE)
}

.build_cite_get_yml <- function(profile = NULL) {
  cite_vec <- .yml_cite_get(profile)

  if (isTRUE(cite_vec)) {
    return(c("cff", "codemeta", "inst-citation"))
  } else if (is.null(cite_vec) || isFALSE(cite_vec)) {
    return(character(0))
  } else if (is.list(cite_vec)) {
    return(names(cite_vec)[vapply(cite_vec, isTRUE, logical(1))])
  } else {
    .assert_chr(cite_vec)
    cite_vec
  }
}

.build_cite_cff <- function() {
  if (!file.exists(.path_get("CITATION.cff"))) {
    return(invisible(FALSE))
  }
  .build_cite_cff_update_file()
}

.build_cite_cff_update_file <- function() {
  file_vec <- readLines(.path_get("CITATION.cff"), warn = FALSE)
  version <- projr_version_get()
  # Top-level `version:` (quoted or not; `version::` kept for old files).
  file_vec <- sub("^version::?\\s*.*$", paste0("version: ", version), file_vec)
  # The first indented `version:` in the preferred-citation block, if any.
  start <- utils::head(grep("^preferred-citation:", file_vec), 1L)
  block <- if (length(start)) {
    seq_along(file_vec)[-seq_len(start)]
  } else {
    integer()
  }
  for (i in block) {
    if (!grepl("^\\s", file_vec[[i]])) {
      break
    }
    if (grepl("^\\s+version\\s*:", file_vec[[i]])) {
      file_vec[[i]] <- sub(
        "^(\\s+)version\\s*:.*$",
        paste0("\\1version: ", version),
        file_vec[[i]]
      )
      break
    }
  }
  writeLines(file_vec, .project_write_path(.path_get("CITATION.cff")))
}

.build_cite_inst_citation <- function() {
  if (!file.exists(.path_get("inst", "CITATION"))) {
    return(invisible(FALSE))
  }
  .build_cite_inst_citation_update_file()
}

.build_cite_inst_citation_update_file <- function() {
  file_vec <- readLines(.path_get("inst", "CITATION"), warn = FALSE)
  file_vec <- gsub(
    "^\\s*version\\s*=\\s*\"[^\"]*\"(,?)",
    paste0("version = ", projr_version_get(), "\\1"),
    file_vec
  )
  writeLines(file_vec, .project_write_path(.path_get("inst", "CITATION")))
  invisible(TRUE)
}

.build_cite_codemeta <- function() {
  if (!file.exists(.path_get("codemeta.json"))) {
    return(invisible(FALSE))
  }
  .build_cite_codemeta_update_file()
}

.build_cite_codemeta_update_file <- function() {
  file_vec <- readLines(.path_get("codemeta.json"), warn = FALSE)
  file_vec <- gsub(
    "^\\s*\"version\"\\s*:\\s*\"[^\"]*\"(,?)",
    paste0("\"version\": \"", projr_version_get(), "\"\\1"),
    file_vec
  )
  writeLines(file_vec, .project_write_path(.path_get("codemeta.json")))
  invisible(TRUE)
}


# readme
# --------------------
.build_readme_rmd_render <- function(output_run, stage_files = NULL) {
  if (!.build_readme_rmd_render_check(output_run)) {
    return(invisible(FALSE))
  }
  # A hook or script may have created README.Rmd after preflight.
  readme <- .build_readme_render_path(stage_files)
  .cli_step("Rendering README.Rmd")
  package <- .build_readme_rmd_render_detect_pkg_use()
  if (package && !.analysis_separate()) {
    .dep_install_only("pkgbuild")
  }
  # The installed project package must be fresh even in a shared build.
  invisible(.build_user_call(
    .build_readme_rmd_render_impl,
    list(readme, if (package) .analysis_libraries()),
    step = list(type = "rmd", path = "README.Rmd"),
    private = package
  ))
}

.build_readme_render_path <- function(stage_files) {
  .readme_render_path(c(.files_paths(.yml_files_get()), stage_files))
}

.readme_render_path <- function(inputs = NULL) {
  root <- .path_get()
  paths <- file.path(
    root,
    paste0(
      "README",
      c(".Rmd", ".md", ".knit.md", ".utf8.md", "_files", "_cache")
    )
  )
  .project_write_path(paths, root)
  outputs <- paths[-1L]
  for (dir in paths[dir.exists(paths)]) {
    links <- fs::dir_ls(dir, recurse = TRUE, all = TRUE, type = "symlink")
    if (length(links)) {
      .project_write_path(links, root)
      outputs <- c(outputs, links)
    }
  }
  .files_check_docs(outputs, "README.Rmd", inputs, resolve = TRUE)
  as.character(paths[[1L]])
}

.build_readme_rmd_render_check <- function(output_run) {
  output_run &&
    !isFALSE(.yml_build_get(NULL)[["readme"]]) &&
    file.exists(.path_get("README.Rmd"))
}

.build_readme_hook_check <- function(output_run) {
  if (
    !isFALSE(.yml_build_get(NULL)[["readme"]]) ||
      !.build_git_check(output_run) ||
      .git_system_get() != "git" ||
      !.git_repo_check_exists()
  ) {
    return(invisible(NULL))
  }

  git <- function(args) {
    result <- processx::run(
      "git",
      args,
      wd = .path_get(),
      error_on_status = FALSE
    )
    if (result$status == 0L) strsplit(result$stdout, "\n", fixed = TRUE)[[1L]]
  }
  hooks <- git(c("rev-parse", "--git-path", "hooks"))
  if (length(hooks) != 1L) {
    return(invisible(NULL))
  }
  hook <- .path_get(hooks, "pre-commit")
  if (
    !file.exists(hook) ||
      file.access(hook, 1L) != 0L ||
      !any(grepl(
        "README.md is out of date",
        readLines(hook, warn = FALSE),
        fixed = TRUE
      ))
  ) {
    return(invisible(NULL))
  }

  paths <- c("README.md", "README.Rmd", "README.qmd")
  base <- git(c("rev-parse", "--verify", "HEAD"))
  changed <- if (length(base)) {
    git(c("diff", "--name-only", "--no-renames", "HEAD", "--", paths))
  } else {
    git(c("diff", "--cached", "--name-only", "--no-renames", "--", paths))
  }
  if (.yml_git_get_add_untracked(NULL)) {
    changed <- union(
      changed,
      git(c("ls-files", "--others", "--exclude-standard", "--", paths))
    )
  }
  if (!length(changed)) {
    return(invisible(NULL))
  }

  times <- file.mtime(.path_get(paths))
  newer <- any(!is.na(times[-1L]) & (is.na(times[1L]) | times[-1L] > times[1L]))
  if (newer || length(changed) < 2L) {
    stop(
      "The Git pre-commit README hook would reject this build. ",
      "Render the README (for example, devtools::build_readme()) and include ",
      "both files in the commit, or set build.readme: true.",
      call. = FALSE
    )
  }
}

.build_readme_rmd_render_detect_pkg_use <- function() {
  package <- .build_package_name()
  if (is.null(package)) {
    return(FALSE)
  }
  package <- gsub(".", "[.]", package, fixed = TRUE)
  pattern <- paste0(
    "\\b",
    package,
    "::|\\b(library|require|requireNamespace)\\s*\\(\\s*",
    "(?:package\\s*=\\s*)?['\"]?",
    package,
    "['\"]?\\s*[,)]"
  )
  any(grepl(
    pattern,
    readLines(.path_get("README.Rmd"), warn = FALSE),
    perl = TRUE
  ))
}

.build_readme_rmd_render_impl <- function(readme, libraries = NULL) {
  if (!is.null(libraries)) {
    # R removes this private library and source archive when the child exits.
    library <- tempfile("projr-readme-")
    dir.create(library)
    .libPaths(c(library, libraries))
    Sys.setenv(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
    archive <- pkgbuild::build(
      dirname(readme),
      dest_path = tempdir(),
      vignettes = FALSE,
      quiet = TRUE
    )
    args <- c("CMD", "INSTALL", "-l", shQuote(library), shQuote(archive))
    output <- suppressWarnings(system2(
      file.path(R.home("bin"), "R"),
      args,
      stdout = TRUE,
      stderr = TRUE
    ))
    if (!is.null(attr(output, "status"))) {
      stop(
        "Could not install the project package for README.Rmd:\n",
        paste(output, collapse = "\n"),
        call. = FALSE
      )
    }
  }
  rmarkdown::render(
    readme,
    output_format = "md_document",
    envir = globalenv(),
    quiet = TRUE
  )
  invisible(TRUE)
}

# revert version upon failure
# --------------------
.build_version_set_post <- function(version_run_on_list, success) {
  if (success || is.null(version_run_on_list)) {
    return(invisible(FALSE))
  }
  projr_version_set(version_run_on_list$desc[["failure"]])
  invisible(TRUE)
}
