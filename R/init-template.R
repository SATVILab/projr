# Project files written from templates
# ====================================
#
# Licence and README files for projr_init*(). The templates in
# inst/templates/ are copied from usethis (MIT licence), so projr writes the
# same files usethis did without needing usethis installed.

# Templates
# ---------

# Render a template in inst/templates/ with `data`. This supports the subset
# of Mustache used by the templates: `{{#key}}`/`{{^key}}` ... `{{/key}}`
# sections (a tag alone on a line removes that line) and `{{{ key }}}` or
# `{{ key }}` values, inserted without escaping.
.init_template_render <- function(template, data = list()) {
  path <- system.file("templates", template, package = "projr")
  if (!nzchar(path)) {
    stop("Template '", template, "' not found.", call. = FALSE)
  }
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  out <- character()
  keep <- logical()
  ends_with_tag <- FALSE
  tag_pattern <- "^\\{\\{([#^/])\\s*([A-Za-z_]+)\\s*\\}\\}(.*)$"
  for (line in lines) {
    tag <- regmatches(line, regexec(tag_pattern, line))[[1]]
    ends_with_tag <- length(tag) > 0L && !nzchar(tag[[4]])
    if (length(tag) > 0L) {
      if (tag[[2]] == "/") {
        keep <- keep[-length(keep)]
      } else {
        value <- data[[tag[[3]]]]
        truthy <- !is.null(value) && !isFALSE(value) && length(value) > 0L
        keep <- c(keep, if (tag[[2]] == "#") truthy else !truthy)
      }
      if (!nzchar(tag[[4]])) {
        next
      }
      line <- tag[[4]]
    }
    if (all(keep)) {
      out <- c(out, line)
    }
  }
  for (key in names(data)) {
    value <- data[[key]]
    if (!is.character(value) || length(value) != 1L) {
      next
    }
    out <- gsub(
      paste0("\\{\\{\\{?\\s*", key, "\\s*\\}?\\}\\}"),
      gsub("\\", "\\\\", value, fixed = TRUE),
      out
    )
  }
  # Like whisker, which usethis uses: a tag alone on the template's last line
  # leaves the newline before it. Then split on newlines, as usethis does.
  text <- paste0(paste(out, collapse = "\n"), if (ends_with_tag) "\n")
  strsplit(text, "\n", fixed = TRUE)[[1]]
}

# Write `lines` to `file` (relative to the project) unless it already has
# them. An existing, different file is overwritten only if the user agrees.
# Returns TRUE if the file was written.
.init_template_write <- function(file, lines) {
  path <- .path_get(file)
  if (file.exists(path)) {
    if (identical(readLines(path, warn = FALSE, encoding = "UTF-8"), lines)) {
      return(invisible(FALSE))
    }
    overwrite <- .is_interactive_and_not_test() &&
      utils::menu(
        c("Yes", "No"),
        title = paste0("Overwrite pre-existing file '", file, "'?")
      ) ==
        1L
    if (!overwrite) {
      .cli_info("Leaving {file} unchanged.")
      return(invisible(FALSE))
    }
  }
  .cli_info("Writing {file}.")
  .init_template_write_lines(path, lines)
  invisible(TRUE)
}

.init_template_write_lines <- function(path, lines) {
  con <- file(path, open = "wb", encoding = "UTF-8")
  on.exit(close(con))
  writeLines(enc2utf8(lines), con, sep = .init_line_ending(), useBytes = TRUE)
  invisible(TRUE)
}

# The project's line ending: the one DESCRIPTION uses, else the platform's.
.init_line_ending <- function() {
  path_desc <- .path_get("DESCRIPTION")
  if (file.exists(path_desc)) {
    bytes <- readBin(path_desc, "raw", file.size(path_desc))
    if (length(bytes) > 0L) {
      return(if (grepl("\r\n", rawToChar(bytes), fixed = TRUE)) "\r\n" else "\n")
    }
  }
  if (.is_windows()) "\r\n" else "\n"
}

# Add files to .Rbuildignore as anchored, escaped patterns.
.init_buildignore_add <- function(files) {
  entries <- paste0("^", gsub("/$", "", gsub(".", "\\.", files, fixed = TRUE)), "$")
  path <- .path_get(".Rbuildignore")
  existing <- if (file.exists(path)) {
    readLines(path, warn = FALSE, encoding = "UTF-8")
  } else {
    character()
  }
  new <- setdiff(entries, existing)
  if (length(new) == 0L) {
    return(invisible(FALSE))
  }
  .init_template_write_lines(path, c(existing, new))
  invisible(TRUE)
}

# DESCRIPTION
# -----------

# Whether the project is an R package (a DESCRIPTION with a Package field).
.init_is_package <- function() {
  path_desc <- .path_get("DESCRIPTION")
  file.exists(path_desc) &&
    !is.na(tryCatch(
      desc::desc_get_field("Package", default = NA, file = path_desc),
      error = function(e) NA
    ))
}

# The package name for a package, else the project directory's name.
.init_project_name <- function() {
  if (.init_is_package()) {
    desc::desc_get_field("Package", file = .path_get("DESCRIPTION"))
  } else {
    basename(.path_get())
  }
}

# Set a DESCRIPTION field, unless it already has `value`.
.init_desc_field_set <- function(key, value) {
  descrptn <- desc::description$new(file = .path_get("DESCRIPTION"))
  if (all(value %in% descrptn$get_list(key, default = ""))) {
    return(invisible(FALSE))
  }
  descrptn$set_list(key, value)
  descrptn$write()
  invisible(TRUE)
}

# Use markdown in roxygen comments: set `Roxygen: list(markdown = TRUE)` and,
# if roxygen2 is installed, its version field (as usethis::use_roxygen_md()).
.init_desc_roxygen_md <- function() {
  descrptn <- desc::description$new(file = .path_get("DESCRIPTION"))
  version_fields <- c("RoxygenNote", "Config/roxygen2/version")
  if (any(descrptn$has_fields(version_fields)) || descrptn$has_fields("Roxygen")) {
    if (!descrptn$has_fields("Roxygen")) {
      descrptn$set("Roxygen", "list(markdown = TRUE)")
      descrptn$write()
    }
    return(invisible(TRUE))
  }
  descrptn$set("Roxygen", "list(markdown = TRUE)")
  if (requireNamespace("roxygen2", quietly = TRUE)) {
    version <- utils::packageVersion("roxygen2")
    field <- if (version >= "8.0.0") version_fields[[2]] else version_fields[[1]]
    descrptn$set(field, as.character(version))
  }
  descrptn$write()
  invisible(TRUE)
}

# Licences
# --------

# Write the licence `x` ("ccby", "apache", "cc0" or "proprietary") as
# usethis::use_*_license() does: LICENSE.md (LICENSE for proprietary), and
# the License field for packages.
.init_license_write <- function(x, copyright_holder = NULL) {
  x <- switch(
    x,
    "CC-BY" = "ccby",
    "Apache 2.0" = "apache",
    "CC0" = "cc0",
    "Proprietary" = "proprietary",
    x
  )
  field <- switch(
    x,
    "ccby" = "CC BY 4.0",
    "apache" = "Apache License (>= 2)",
    "cc0" = "CC0",
    "proprietary" = "file LICENSE",
    stop("Licence '", x, "' not recognised.", call. = FALSE)
  )
  if (.init_is_package()) {
    .init_desc_field_set("License", field)
  }
  if (x == "proprietary") {
    lines <- .init_template_render(
      "license-proprietary.txt",
      list(year = format(Sys.Date(), "%Y"), copyright_holder = copyright_holder)
    )
    return(.init_template_write("LICENSE", lines))
  }
  template <- switch(
    x,
    "ccby" = "license-ccby-4.md",
    "apache" = "license-apache-2.md",
    "cc0" = "license-cc0.md"
  )
  new <- .init_template_write("LICENSE.md", .init_template_render(template))
  .init_buildignore_add("LICENSE.md")
  invisible(new)
}

# README
# ------

# Write README.md, or README.Rmd if `rmd`, as usethis::use_readme_md() and
# usethis::use_readme_rmd() do. Returns TRUE if the file was written.
.init_readme_write <- function(rmd = FALSE) {
  is_pkg <- .init_is_package()
  spec <- .init_readme_github_spec()
  data <- list(Rmd = rmd, on_github = !is.null(spec), github_spec = spec)
  data[[if (is_pkg) "Package" else "Project"]] <- .init_project_name()
  lines <- .init_template_render(
    if (is_pkg) "package-README" else "project-README",
    data
  )
  file <- if (rmd) "README.Rmd" else "README.md"
  new <- .init_template_write(file, lines)
  if (!rmd) {
    return(invisible(new))
  }
  if (is_pkg) {
    .init_buildignore_add(file)
  }
  if (new && .git_repo_check_exists()) {
    .init_readme_hook()
  }
  invisible(new)
}

# A pre-commit hook that stops README.md falling behind README.Rmd.
.init_readme_hook <- function() {
  path <- .path_get(".git", "hooks", "pre-commit")
  if (!dir.exists(dirname(path))) {
    dir.create(dirname(path), recursive = TRUE)
  }
  lines <- .init_template_render("readme-rmd-pre-commit.sh")
  if (!file.exists(path) || !identical(readLines(path, warn = FALSE), lines)) {
    .init_template_write_lines(path, lines)
  }
  Sys.chmod(path, "0744")
  invisible(TRUE)
}

# owner/repo of the project's GitHub remote (upstream, else origin), if any.
.init_readme_github_spec <- function() {
  for (name in c("upstream", "origin")) {
    url <- tryCatch(.git_remote_url_get(name), error = function(e) NULL)
    if (.is_string(url) && grepl("github", url, fixed = TRUE)) {
      spec <- tryCatch(.gh_owner_repo_from_url(url), error = function(e) NULL)
      if (.is_string(spec)) {
        return(spec)
      }
    }
  }
  NULL
}
