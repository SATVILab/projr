.init_project <- function(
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
  paths = NULL,
  full = FALSE
) {
  .assert_flag(interactive, required = TRUE)
  prompt <- interactive && .is_interactive_and_not_test()
  choose <- function(value, question, default, ask = full) {
    if (!is.null(value)) {
      .assert_flag(value, required = TRUE, nm = deparse(substitute(value)))
      return(value)
    }
    if (prompt && ask) {
      answer <- .init_project_answer(question, if (default) "yes" else "no")
      if (nzchar(answer)) return(tolower(answer) %in% c("y", "yes"))
    }
    default
  }
  text <- function(value, question, ask = full) {
    if (!is.null(value) || !prompt || !ask) {
      return(value)
    }
    answer <- .init_project_answer(question)
    if (nzchar(answer)) answer
  }

  root <- .path_project_root(required = FALSE)
  existing <- !is.null(root)
  if (!existing) {
    root <- getwd()
  }
  .assert_flag(projr_yml)
  if (!existing && isFALSE(projr_yml)) {
    stop(
      "A projr configuration is required. Supply a template or set projr_yml = TRUE.",
      call. = FALSE
    )
  }
  old_wd <- setwd(root)
  on.exit(setwd(old_wd), add = TRUE)
  if (!existing) {
    yml_path_from <- text(
      yml_path_from,
      "Path to a custom configuration template"
    )
  }
  template <- if (existing) {
    .yml_get_path("default")
  } else {
    .init_yml_get_path_from(yml_path_from)
  }
  config <- yaml::read_yaml(template, eval.expr = FALSE, readLines.warn = FALSE)
  metadata <- config[["metadata"]] %||% list()
  desc_path <- .init_project_file(root, file.path(root, "DESCRIPTION"))
  desc_exists <- file.exists(desc_path)
  desc <- choose(
    desc,
    "Create a package DESCRIPTION",
    FALSE,
    !desc_exists && full
  )
  if (desc_exists) {
    from_package <- .init_project_package_metadata(desc_path)
    metadata <- utils::modifyList(metadata, from_package)
  } else {
    metadata[["title"]] <- text(
      title %||% metadata[["title"]],
      "Project title (optional)",
      TRUE
    )
    metadata[["description"]] <- text(
      description %||% metadata[["description"]],
      "Project description (optional)",
      TRUE
    )
    metadata[["authors"]] <- authors %||%
      metadata[["authors"]] %||%
      .init_project_authors(prompt, full)
  }
  if (!desc_exists && full) {
    metadata$license <- text(
      metadata$license,
      "Licence to record in project metadata (optional)"
    )
    metadata$url <- text(metadata$url, "Project URL (optional)")
  }
  .yml_metadata_fields_check(metadata)

  dir <- choose(dir, "Create the configured project directories", TRUE)
  if (!is.null(paths)) {
    .yml_check_remote_mapping(paths, "paths", names(config$directories))
  }
  for (label in names(config$directories)) {
    current <- config$directories[[label]]$path
    path <- paths[[label]]
    if (
      is.null(path) && full && prompt && dir && !existing && .is_string(current)
    ) {
      answer <- .init_project_answer(
        paste("Directory path for", label),
        current
      )
      if (nzchar(answer)) path <- answer
    }
    if (!is.null(path)) {
      .assert_string(path, required = TRUE, nm = label)
      config$directories[[label]]$path <- path
      paths[[label]] <- path
    }
  }
  readme_exists <- any(file.exists(file.path(
    root,
    c("README.md", "README.Rmd", "README.qmd")
  )))
  readme <- !readme_exists && choose(readme, "Create a README", TRUE)
  readme_rmd <- readme &&
    choose(readme_rmd, "Use R Markdown for the README", TRUE)
  license <- if (
    !any(file.exists(file.path(root, c("LICENSE", "LICENSE.md"))))
  ) {
    text(license, "Licence to apply (ccby, apache, cc0, proprietary, or blank)")
  }
  lit_doc <- text(
    lit_doc,
    "Literate document setup (bookdown, project, quarto, rmd, or blank)",
    ask = full &&
      !any(file.exists(file.path(
        root,
        c("_quarto.yml", "_quarto.yaml", "_bookdown.yml")
      )))
  )
  renv <- !file.exists(file.path(root, "renv.lock")) &&
    choose(renv, "Initialize renv", FALSE)
  bioc <- renv && choose(bioc, "Include Bioconductor in renv", TRUE)
  cite <- choose(
    cite,
    "Create citation files",
    FALSE,
    ask = full && !file.exists(file.path(root, "CITATION.cff"))
  )

  git_exists <- file.exists(file.path(root, ".git"))
  git <- choose(
    git,
    "Initialize a local Git repository",
    git_exists || prompt,
    !git_exists
  )
  git_commit <- git &&
    choose(git_commit, "Commit the initial project files", FALSE, !git_exists)
  has_remote <- git_exists && .git_remote_check_exists()
  confirm_github <- is.null(github) ||
    is.null(github_public) ||
    (is.null(github_user) && is.null(github_org))
  github <- (git || git_exists) &&
    !has_remote &&
    choose(
      github,
      paste("Create or connect a GitHub repository for", basename(root)),
      FALSE,
      TRUE
    )
  if (github) {
    if (is.null(github_user) && is.null(github_org)) {
      github_org <- text(
        NULL,
        "GitHub organisation (blank uses your account)",
        TRUE
      )
    }
    github_public <- choose(
      github_public,
      "Make the GitHub repository public",
      FALSE,
      TRUE
    )
  }

  if (!prompt) {
    previous <- options(projr.prompt_install = FALSE)
    on.exit(options(previous), add = TRUE)
  }
  if (!existing) {
    .init_yml(yml_path_from)
  }
  written <- .yml_get("default")
  if (!existing && is.null(config$build$git)) {
    if (!git && !git_exists) {
      written$build$git <- FALSE
    } else if (!github && (!git_exists || !.build_has_upstream(root))) {
      written$build$git$push <- FALSE
    }
  }
  written$directories <- config$directories
  if (!desc_exists && length(metadata)) {
    written$metadata <- metadata
  }
  if (!identical(written, .yml_get("default"))) {
    .yml_set(written)
  }
  if (desc && !desc_exists) {
    .init_desc_std(TRUE)
    .init_project_package_write(metadata)
  }
  .init_ignore_starter(.path_get())
  .build_ensure_version()
  .init_dir_std(dir, paths)
  .init_r()
  if (!isFALSE(license)) {
    .init_license_std(license)
  }
  if (!isFALSE(lit_doc)) {
    .init_engine_std(lit_doc)
  }
  if (readme) {
    .init_readme_write(readme_rmd, .init_project_readme(metadata))
  }
  if (renv) {
    .init_renv(FALSE, bioc)
  }
  if (readme_rmd) {
    .init_readme_std_impl_render(generated = TRUE)
  }
  if (cite) {
    projr_init_cite()
  }
  .init_git(git, git_commit, prompt = prompt)
  if (github) {
    token <- .auth_get_github_pat_find()
    if (!.is_string(token)) {
      .cli_info(
        "Local setup is complete. Authenticate with GitHub and run projr_init_github() to create the remote."
      )
    } else {
      owner <- github_org %||% github_user
      if (is.null(owner) && prompt) {
        owner <- .init_github_token_login(token)
        github_user <- owner
      }
      if (
        !prompt ||
          !confirm_github ||
          (!is.null(owner) &&
            choose(
              NULL,
              paste(
                "Proceed with",
                paste0(owner, "/", .init_project_name()),
                if (github_public) "(public)" else "(private)"
              ),
              TRUE,
              TRUE
            ))
      ) {
        .init_github(
          github,
          github_user,
          github_org,
          github_public,
          prompt = prompt
        )
      } else if (is.null(owner)) {
        .cli_info(
          "Could not identify the GitHub account. Run projr_init_github() after checking authentication."
        )
      }
    }
  }
  if (interactive && .build_is_interactive()) {
    root_real <- as.character(fs::path_real(root))
    marker <- .build_project_approval_file(root_real)
    if (
      !is.null(marker) &&
        !utils::file_test("-f", marker) &&
        isTRUE(utils::askYesNo(
          .build_project_consent_prompt(root_real),
          default = FALSE
        ))
    ) {
      .build_project_approve(root_real)
    }
  }
  invisible(TRUE)
}

.init_project_answer <- function(question, default = "") {
  label <- if (nzchar(default)) {
    paste0(question, " [", default, "]")
  } else {
    question
  }
  trimws(readline(paste0(label, ": ")))
}

.init_project_authors <- function(prompt, full) {
  fields <- c(
    "given-name" = "FIRST_NAME",
    "family-name" = "LAST_NAME",
    email = "EMAIL"
  )
  values <- stats::setNames(
    as.list(Sys.getenv(paste0("PROJR_", fields))),
    names(fields)
  )
  questions <- c(
    "Author given name",
    "Author family name",
    "Author contact email"
  )
  if (prompt) {
    for (i in seq_along(values)) {
      if (!nzchar(values[[i]])) {
        values[[i]] <- .init_project_answer(questions[[i]])
      }
    }
  }
  authors <- list()
  repeat {
    author <- Filter(nzchar, values)
    if (length(author)) {
      if (prompt && full) {
        orcid <- .init_project_answer("Author ORCID (optional)")
        affiliation <- .init_project_answer("Author affiliation (optional)")
        role <- .init_project_answer(
          "Author roles, separated by commas (optional)"
        )
        if (nzchar(orcid)) {
          author$orcid <- orcid
        }
        if (nzchar(affiliation)) {
          author$affiliation <- affiliation
        }
        if (nzchar(role)) {
          author$role <- trimws(strsplit(role, ",", fixed = TRUE)[[1L]])
        }
      }
      authors <- c(authors, list(author))
    }
    if (
      !prompt ||
        !length(author) ||
        !tolower(.init_project_answer("Add another contributor", "no")) %in%
          c("y", "yes")
    ) {
      break
    }
    values <- stats::setNames(
      lapply(questions, .init_project_answer),
      names(fields)
    )
  }
  if (length(authors)) authors
}

.metadata_literal <- function(x, citation = FALSE) {
  if (!is.call(x)) {
    return(is.atomic(x) || identical(x, quote(expr = )))
  }
  allowed <- list(
    quote(c),
    quote(base::c),
    quote(list),
    quote(base::list),
    quote(person),
    quote(utils::person),
    quote(personList),
    quote(utils::personList)
  )
  if (citation) {
    allowed <- c(
      allowed,
      list(
        quote(bibentry),
        quote(utils::bibentry),
        quote(citEntry),
        quote(utils::citEntry),
        quote(citHeader),
        quote(utils::citHeader),
        quote(citFooter),
        quote(utils::citFooter)
      )
    )
  }
  any(vapply(allowed, identical, logical(1L), x[[1L]])) &&
    all(vapply(as.list(x)[-1L], .metadata_literal, logical(1L), citation))
}

# Authors@R is an R expression. Only interpret literal person records.
.description_authors <- function(package) {
  field <- package$get_field("Authors@R", default = "")
  tryCatch(
    {
      expr <- str2expression(field)
      if (length(expr) == 1L && .metadata_literal(expr[[1L]])) {
        authors <- eval(
          expr[[1L]],
          list(person = utils::person, personList = utils::personList),
          baseenv()
        )
        if (inherits(authors, "person")) authors
      }
    },
    error = function(e) NULL
  )
}

.init_project_package_metadata <- function(path) {
  package <- desc::description$new(file = path)
  fields <- c(title = "Title", description = "Description")
  metadata <- lapply(fields, function(field) {
    package$get_field(field, default = "")
  })
  authors <- .description_authors(package)
  if (length(authors)) {
    metadata$authors <- lapply(seq_along(authors), function(i) {
      author <- authors[i]
      given <- paste(author$given, collapse = " ")
      Filter(
        length,
        list(
          `given-name` = given[nzchar(given)],
          `family-name` = author$family,
          email = author$email,
          role = author$role
        )
      )
    })
  }
  Filter(function(x) length(x) && !identical(x, ""), metadata)
}

.init_project_package_write <- function(metadata) {
  if (!length(metadata)) {
    return(invisible(NULL))
  }
  package <- desc::description$new(file = .path_get("DESCRIPTION"))
  if (!is.null(metadata$title)) {
    package$set("Title", metadata$title)
  }
  if (!is.null(metadata$description)) {
    package$set("Description", metadata$description)
  }
  authors <- Filter(
    function(author) any(c("given-name", "family-name") %in% names(author)),
    metadata$authors
  )
  if (length(authors)) {
    if (
      !any(vapply(
        authors,
        function(author) "cre" %in% unlist(author$role),
        TRUE
      ))
    ) {
      maintainers <- which(vapply(
        authors,
        function(author) !is.null(author$email),
        TRUE
      ))
      if (length(maintainers)) {
        i <- maintainers[[1L]]
        authors[[i]]$role <- unique(c(
          unlist(authors[[i]]$role %||% "aut"),
          "cre"
        ))
      }
    }
    package$del(c("Authors@R", "Maintainer"))
    for (author in authors) {
      package$add_author(
        given = author[["given-name"]],
        family = author[["family-name"]],
        email = author$email,
        role = unlist(author$role %||% "aut")
      )
    }
  }
  package$write()
}

.init_project_readme <- function(metadata) {
  list(
    title = metadata$title %||% .init_project_name(),
    purpose = metadata$description %||% "",
    contacts = lapply(metadata$authors, function(author) {
      list(
        name = paste(
          unlist(author[c("given-name", "family-name")]),
          collapse = " "
        ),
        email = author$email
      )
    })
  )
}

.init_project_citation <- function(metadata) {
  path <- .project_write_path(.path_get("CITATION.cff"))
  if (file.exists(path)) {
    return(invisible(FALSE))
  }
  authors <- Filter(
    function(author) any(c("given-name", "family-name") %in% names(author)),
    metadata$authors
  )
  authors <- lapply(authors, function(author) {
    author[intersect(
      names(author),
      c("given-name", "family-name", "email", "orcid", "affiliation")
    )]
  })
  if (is.null(metadata$title) || !length(authors)) {
    .cli_info(
      "Add a project title and authors under metadata to create CITATION.cff."
    )
    return(invisible(FALSE))
  }
  yaml::write_yaml(
    list(
      `cff-version` = "1.2.0",
      message = "If you use this work, please cite it.",
      title = metadata$title,
      authors = authors
    ),
    path
  )
  invisible(TRUE)
}
