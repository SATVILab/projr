# Package citation tools evaluate Authors@R and R citation files. Supply
# literal records; for computed fields use a temporary metadata-only project.
.with_citation_source <- function(read) {
  root <- .path_get()
  desc_path <- .project_write_path(file.path(root, "DESCRIPTION"), root)
  package <- desc::description$new(file = desc_path)
  dynamic <- package$has_fields("Authors@R") &&
    is.null(.description_authors(package))
  paths <- file.path(root, c("inst/CITATION", "CITATION"))
  paths <- paths[file.exists(paths)]
  .project_write_path(paths, root)
  literal <- vapply(
    paths,
    function(path) {
      tryCatch(
        all(vapply(
          parse(path, keep.source = FALSE),
          .metadata_literal,
          logical(1L),
          citation = TRUE
        )),
        error = function(e) FALSE
      )
    },
    logical(1L)
  )
  source <- root
  if (dynamic || any(!literal)) {
    source <- tempfile("projr-citation-")
    dir.create(source)
    on.exit(unlink(source, recursive = TRUE), add = TRUE)
    if (dynamic) {
      package$del("Authors@R")
    }
    package$write(file.path(source, "DESCRIPTION"))
    for (path in paths[literal]) {
      dest <- file.path(source, fs::path_rel(path, root))
      fs::dir_create(dirname(dest))
      fs::file_copy(path, dest)
    }
    .cli_info(
      "Using literal package metadata for citation files. Computed fields were omitted."
    )
  }
  old <- setwd(source)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  read()
}

.cite_citation_set <- function(create = TRUE) {
  path_inst_citation <- .project_write_path(.path_get("inst", "CITATION"))
  if (!file.exists(path_inst_citation) && !create) {
    return(invisible(FALSE))
  }
  .cli_info("Creating CITATION file")
  .cite_citation_inst_write(replace = TRUE)
  .cite_citation_inst_add_header()
  invisible(TRUE)
}

.cite_citation_inst_write <- function(replace = FALSE) {
  .cite_require_cffr("cff_write_citation")
  path <- .path_get("inst", "CITATION")
  if (replace) {
    .file_rm(path)
  }
  cffr::cff_write_citation(
    .with_citation_source(function() cffr::cff_create()),
    file = path
  )
}

.cite_citation_inst_add_header <- function() {
  path_citation_inst <- .project_write_path(.path_get("inst", "CITATION"))
  message <- paste0("To cite `", .pkg_nm_get(), "` in publications use:")
  header_txt <- paste0("citHeader(", encodeString(message, quote = '"'), ")")
  citation_vec_init <- readLines(path_citation_inst, warn = FALSE)
  citation_vec <- c(header_txt, citation_vec_init)
  writeLines(citation_vec, path_citation_inst)
}

.cite_codemeta_set <- function(create = TRUE) {
  path <- .project_write_path(.path_get("codemeta.json"))
  if (!file.exists(path) && !create) {
    return(invisible(FALSE))
  }
  .cli_info("Creating codemeta.json file")
  .dep_install("codemeta")
  .with_citation_source(function() {
    codemeta::write_codemeta(path = getwd(), file = path)
  })
  invisible(TRUE)
}

.cite_bibtex_get <- function() {
  .cite_require_cffr("as_bibentry")
  bibtex_txt <- utils::toBibtex(
    cffr::as_bibentry(.with_citation_source(function() cffr::cff_create()))
  ) |>
    as.character()
  c(
    "",
    "## Citation",
    "",
    paste0(
      "To cite `",
      .pkg_nm_get(),
      "` in publications use:"
    ),
    bibtex_txt
  )
}

.cite_require_cffr <- function(export) {
  .dep_install("cffr")
  if (!export %in% getNamespaceExports("cffr")) {
    stop(
      "Update cffr to 1.0.0 or later to generate package citation entries.",
      call. = FALSE
    )
  }
}

.cite_cff_set <- function(create = TRUE) {
  .dep_install("cffr")
  path <- .project_write_path(.path_get("CITATION.cff"))
  if (!file.exists(path) && !create) {
    return(invisible(FALSE))
  }
  .cli_info("Creating CITATION.cff file")
  .project_write_path(.path_get(".Rbuildignore"))
  try(.with_citation_source(function() cffr::cff_write(outfile = path)))
  invisible(TRUE)
}
