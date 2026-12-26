.document_engines <- c(
  qmd = "quarto_document",
  rmd = "rmd",
  ipynb = "notebook",
  typ = "typst",
  tex = "latex",
  md = "pandoc"
)

.standalone_document_engines <- function() unname(.document_engines)

.engines_get <- function(
  scripts = NULL,
  quarto_profile = NULL,
  quarto_project = .quarto_project_present(scripts)
) {
  if (!is.null(scripts) && !length(scripts)) {
    return(list())
  }

  project <- c(
    if (quarto_project) "quarto_project",
    if (file.exists(.path_get("_bookdown.yml"))) "bookdown"
  )
  if (length(project) > 1L) {
    stop("Both Quarto and Bookdown projects are present.", call. = FALSE)
  }

  excluded <- attr(scripts, "excluded_documents", exact = TRUE)
  automatic <- is.null(scripts) || all(startsWith(scripts, "!"))
  automatic_project <- automatic && length(project) > 0L
  if (automatic) {
    patterns <- scripts
    excluded <- if (length(scripts)) .scripts_get_exc(scripts) else character()
    scripts <- if (automatic_project) {
      .scripts_get_inc_all_code()
    } else {
      .scripts_get_inc_all()
    }
    scripts <- unique(.scripts_drop(scripts[!dir.exists(scripts)], excluded))
    if (identical(project, "quarto_project")) excluded <- patterns
  }
  scripts <- scripts[
    !fs::path_abs(scripts, start = .path_get()) %in%
      .path_get(c("README.Rmd", "README.md"))
  ]

  engine_by_extension <- c(.document_engines, r = "r", py = "python")
  extensions <- tolower(tools::file_ext(scripts))
  engines <- unname(engine_by_extension[extensions])
  marker <- which(scripts == "@quarto-project")
  if (length(marker)) {
    if (length(marker) > 1L || any(extensions %in% c("qmd", "ipynb"))) {
      stop(
        "Use @quarto-project once and without explicit Quarto documents.",
        call. = FALSE
      )
    }
    engines[marker] <- "quarto_project"
  }
  if (anyNA(engines)) {
    stop(
      "Unsupported build script: ",
      scripts[is.na(engines)][[1L]],
      call. = FALSE
    )
  }
  steps <- stats::setNames(as.list(unname(scripts)), engines)
  branches <- names(scripts)
  groups <- sub(":[0-9]+$", "", branches)
  grouped <- which(nzchar(groups))
  for (group in unique(groups[grouped])) {
    members <- which(groups == group)
    .parallel_validate(
      group,
      scripts[members],
      engines[members],
      branches[members]
    )
    for (i in members) {
      attr(steps[[i]], "parallel_group") <- group
      attr(steps[[i]], "parallel_branch") <- branches[[i]]
    }
  }

  if (length(marker)) {
    steps[marker] <- list(NULL)
  } else if (automatic_project) {
    steps <- c(stats::setNames(list(NULL), project), steps)
  } else if (length(project) > 0L) {
    types <- if (project == "quarto_project") c("qmd", "ipynb") else "rmd"
    chapters <- which(extensions %in% types)
    # A selected book already renders its retained appendices and references.
    # Keep other Markdown steps with their own standalone renderers.
    markdown <- which(extensions %in% c("md", "rmd"))
    if (project == "quarto_project" && length(chapters) && length(markdown)) {
      config <- .build_quarto_project_config(quarto_profile)
      if (identical(config$project$type, "book")) {
        retained <- .quarto_retained_book_files(config$book)
        matches <- .build_path_excluded(scripts[markdown], retained)
        chapters <- sort(c(chapters, markdown[matches]))
      }
    }
    if (length(chapters) > 0L) {
      grouped_chapters <- intersect(chapters, grouped)
      if (length(grouped_chapters) > 0L) {
        renderer <- if (project == "quarto_project") "Quarto" else "Bookdown"
        stop(
          "Parallel group ",
          groups[[grouped_chapters[[1L]]]],
          " cannot include ",
          renderer,
          " project documents: ",
          paste(
            as.character(fs::path_rel(
              scripts[grouped_chapters],
              start = .path_get()
            )),
            collapse = ", "
          ),
          ".",
          call. = FALSE
        )
      }
      if (any(grouped > min(chapters) & grouped < max(chapters))) {
        stop(
          "A renderer project cannot be split across a parallel group.",
          call. = FALSE
        )
      }
      project_scripts <- as.character(fs::path_rel(
        scripts[chapters],
        start = .path_get()
      ))
      repeated <- unique(project_scripts[duplicated(project_scripts)])
      if (length(repeated)) {
        renderer <- if (project == "quarto_project") "Quarto" else "Bookdown"
        stop(
          renderer,
          " projects do not support repeated renders of individual documents: ",
          paste(repeated, collapse = ", "),
          call. = FALSE
        )
      }
      if (any(startsWith(project_scripts, "../"))) {
        stop(
          "Project documents must be inside the project directory.",
          call. = FALSE
        )
      }
      # Render the project once, where its last selected document appeared.
      last_chapter <- utils::tail(chapters, 1L)
      steps[[last_chapter]] <- project_scripts
      names(steps)[last_chapter] <- project
      steps <- steps[setdiff(seq_along(steps), utils::head(chapters, -1L))]
    }
  }
  # Quarto decides which files are renderable, including notebook scripts.
  if (length(marker) && length(excluded)) {
    attr(steps, "excluded_documents") <- excluded
  } else if (length(excluded) && any(names(steps) %in% project)) {
    types <- if (project == "bookdown") {
      c("rmd", "md")
    } else {
      .quarto_extensions
    }
    ext <- tolower(tools::file_ext(excluded))
    documents <- excluded[ext %in% types | grepl("[*?[]", ext) | !nzchar(ext)]
    if (length(documents)) attr(steps, "excluded_documents") <- documents
  }
  steps
}

.parallel_validate <- function(group, scripts, engines, branches) {
  if (any(!engines %in% c("r", "python", "rmd", "quarto_document"))) {
    stop(
      "Parallel group ",
      group,
      " accepts only R scripts, Python scripts, and standalone R Markdown or Quarto documents.",
      call. = FALSE
    )
  }
  files <- normalizePath(
    unname(scripts),
    winslash = "/",
    mustWork = TRUE
  )
  # Repetition inside one ordered branch is valid.
  owners <- unique(data.frame(file = files, branch = branches))
  if (anyDuplicated(owners$file)) {
    stop(
      "Parallel group ",
      group,
      " repeats script ",
      owners$file[[anyDuplicated(owners$file)]],
      ".",
      call. = FALSE
    )
  }
  doc_members <- which(engines %in% c("rmd", "quarto_document"))
  if (length(doc_members) > 1L) {
    doc_files <- normalizePath(
      unname(scripts[doc_members]),
      winslash = "/",
      mustWork = TRUE
    )
    doc_owners <- unique(data.frame(
      stem = tools::file_path_sans_ext(doc_files),
      branch = branches[doc_members],
      stringsAsFactors = FALSE
    ))
    if (anyDuplicated(doc_owners$stem)) {
      stop(
        "Parallel group ",
        group,
        " renders documents with colliding intermediate paths: ",
        doc_owners$stem[[anyDuplicated(doc_owners$stem)]],
        ".",
        call. = FALSE
      )
    }
  }
}
