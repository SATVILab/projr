# An analysis can have a dependency-only DESCRIPTION and helpers under R/.
.build_package_name <- function() {
  path <- file.path(.path_project_root(FALSE) %||% getwd(), "DESCRIPTION")
  if (file.exists(path)) {
    package <- read.dcf(path, fields = "Package")
    if (length(package) && !is.na(package[1L]) && nzchar(package[1L])) {
      return(package[[1L]])
    }
  }
}

.build_package_files <- function(directory, pattern) {
  root <- .path_project_root(FALSE) %||% getwd()
  paths <- list.files(file.path(root, directory), pattern, full.names = TRUE)
  paths <- paths[utils::file_test("-f", paths)]
  ignore <- file.path(root, ".Rbuildignore")
  if (length(paths) && file.exists(ignore)) {
    rules <- readLines(ignore, warn = FALSE)
    relative <- c(directory, paste0(directory, "/", basename(paths)))
    for (rule in rules[nzchar(rules)]) {
      excluded <- grepl(rule, relative, perl = TRUE, ignore.case = TRUE)
      if (excluded[1L]) {
        return(character())
      }
      paths <- paths[!excluded[-1L]]
      relative <- relative[!excluded]
    }
  }
  paths
}

# Inspect only the documents the package build uses. Loading a vignette
# builder here would execute its code before we have checked its dependencies.
.build_project_dependencies <- function(output_run) {
  document <- .build_roxygenise_check(output_run)
  output <- .build_copy_check(output_run) && .build_copy_pkg_check()
  readme <- .build_readme_rmd_render_check(output_run) &&
    .build_readme_rmd_render_detect_pkg_use()
  if (!document && !output && !readme) {
    return(list(packages = character()))
  }
  if (is.null(.build_package_name())) {
    stop(
      "A package output requires a Package field in DESCRIPTION.",
      call. = FALSE
    )
  }
  path <- .path_get("DESCRIPTION")
  dependencies <- desc::desc_get_deps(path)
  packages <- c(
    if (document) "roxygen2",
    if (output || readme) "pkgbuild",
    dependencies$package[
      dependencies$type %in% c("Depends", "Imports", "LinkingTo")
    ]
  )
  external <- character()
  documents <- if (readme) .path_get("README.Rmd")
  fields <- read.dcf(path, fields = c("BuildVignettes", "VignetteBuilder"))[
    1L,
  ]
  if (output && !isFALSE(as.logical(fields[["BuildVignettes"]]))) {
    files <- .build_package_files(
      "vignettes",
      "[.]([RrSs](nw|tex|md|rst|html)|[Qq]md|md)$"
    )
    if (length(files)) {
      metadata <- lapply(files, tools::vignetteInfo)
      engines <- vapply(metadata, `[[`, character(1), "engine")
      builders <- fields[["VignetteBuilder"]]
      packages <- c(
        packages,
        if (!is.na(builders)) {
          trimws(strsplit(builders, ",", fixed = TRUE)[[1L]])
        },
        sub("::.*", "", engines[grepl("::", engines, fixed = TRUE)]),
        unlist(lapply(metadata, `[[`, "depends"), use.names = FALSE)
      )
      if (any(engines == "knitr::rmarkdown")) {
        packages <- c(packages, "rmarkdown")
        external <- "pandoc"
      }
      if (any(grepl("[.][RrSs](nw|tex)$", files))) {
        external <- c(external, "pdflatex")
      }
      documents <- c(documents, files)
    }
  }
  suggests <- dependencies$package[dependencies$type == "Suggests"]
  if (length(documents) && length(setdiff(suggests, packages))) {
    used <- renv::dependencies(
      path = documents,
      root = .path_get(),
      progress = FALSE,
      errors = "ignored"
    )$Package
    packages <- c(packages, intersect(suggests, used))
  }
  constraints <- dependencies[
    dependencies$package %in% packages & dependencies$version != "*",
  ]
  list(
    packages = setdiff(packages, "R"),
    constraints = stats::setNames(constraints$version, constraints$package),
    external = external
  )
}

.build_package_satisfies <- function(version, constraint) {
  if (is.na(version)) {
    return(FALSE)
  }
  version <- numeric_version(version)
  target <- numeric_version(sub("^[<>=!]+[[:space:]]*", "", constraint))
  switch(
    sub("[[:space:]]*[0-9].*$", "", constraint),
    ">=" = version >= target,
    "<=" = version <= target,
    ">" = version > target,
    "<" = version < target,
    "==" = version == target,
    "!=" = version != target,
    FALSE
  )
}
