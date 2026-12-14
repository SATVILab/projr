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
  inspect_quarto = TRUE
) {
  if (!is.null(scripts) && !length(scripts)) {
    return(list())
  }

  project_configs <- c(
    quarto_project = "_quarto.yml",
    bookdown = "_bookdown.yml"
  )
  project <- names(project_configs)[file.exists(.path_get(unname(
    project_configs
  )))]
  if (length(project) > 1L) {
    stop("Both Quarto and Bookdown projects are present.", call. = FALSE)
  }

  automatic <- is.null(scripts) || all(startsWith(scripts, "!"))
  automatic_project <- automatic && length(project) > 0L
  if (automatic) {
    excluded <- if (length(scripts)) .scripts_get_exc(scripts) else character()
    scripts <- if (automatic_project) {
      .scripts_get_inc_all_code()
    } else {
      .scripts_get_inc_all()
    }
    scripts <- unique(.scripts_drop(scripts[!dir.exists(scripts)], excluded))
  }
  scripts <- scripts[
    !fs::path_abs(scripts, start = .path_get()) %in%
      .path_get(c("README.Rmd", "README.md"))
  ]

  engine_by_extension <- c(.document_engines, r = "r", py = "python")
  extensions <- tolower(tools::file_ext(scripts))
  engines <- unname(engine_by_extension[extensions])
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

  if (automatic_project) {
    steps <- c(stats::setNames(list(NULL), project), steps)
    types <- if (project == "bookdown") {
      c("rmd", "md")
    } else {
      c("qmd", "rmd", "md", "ipynb")
    }
    documents <- excluded[tolower(tools::file_ext(excluded)) %in% types]
    if (length(documents)) {
      attr(steps, "excluded_documents") <- documents
    }
    return(steps)
  }
  if (length(project) > 0L) {
    extension <- if (project == "quarto_project") "qmd" else "rmd"
    chapters <- which(extensions == extension)
    if (project == "quarto_project" && any(extensions == "ipynb")) {
      members <- if (inspect_quarto) {
        .build_quarto_project_inspect(quarto_profile)$files$input
      } else {
        config <- .build_quarto_project_config(quarto_profile)
        .build_quarto_project_files(config)
      }
      chapters <- which(
        extensions == "qmd" |
          (extensions == "ipynb" &
            fs::path_abs(scripts, start = .path_get()) %in% members)
      )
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
