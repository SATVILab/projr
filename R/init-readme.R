# README for projr_init() and projr_init_prompt()
# ===============================================
#
# Laid out like setupmjr's `repo readme`: a title, "This repository ...", up
# to two contacts, and Links and Details sections. The opening sentence and
# the details are asked for in an interactive session. An R Markdown
# README has the same content under a `github_document` header; projr renders
# it to README.md, and installs no Git hooks. An existing README is never
# overwritten.

# Answers for the README. `nm_list` may hold `title`, `first`, `last` and
# `email` from projr_init_prompt(); they are offered as defaults. Outside an
# interactive session the defaults (and a placeholder purpose) are used.
.init_readme_answers <- function(nm_list = list()) {
  name <- trimws(paste(nm_list[["first"]] %||% "", nm_list[["last"]] %||% ""))
  defaults <- list(
    title = gsub("\\.$", "", nm_list[["title"]] %||% .init_project_name()),
    purpose = "",
    details = "",
    contacts = list(
      list(name = name, email = nm_list[["email"]] %||% ""),
      list(name = "", email = "")
    )
  )
  if (!.is_interactive_and_not_test()) {
    return(defaults)
  }
  ask <- function(prompt, default = "") {
    shown <- if (nzchar(default)) {
      paste0(prompt, " [", default, "]: ")
    } else {
      paste0(prompt, ": ")
    }
    answer <- trimws(.init_readme_readline(shown))
    if (nzchar(answer)) answer else default
  }
  title <- ask("Enter title", defaults$title)
  list(
    title = title,
    purpose = ask("Complete \"This repository ...\""),
    details = ask(
      "Details (methods, timeline, team, data sources, software; optional)"
    ),
    contacts = list(
      list(
        name = ask("Contact 1 name", defaults$contacts[[1]]$name),
        email = ask("Contact 1 email", defaults$contacts[[1]]$email)
      ),
      list(
        name = ask("Contact 2 name (optional)"),
        email = ask("Contact 2 email (optional)")
      )
    )
  )
}

.init_readme_readline <- function(prompt) {
  readline(prompt)
}

# The README's lines.
.init_readme_lines <- function(answers, rmd = FALSE) {
  purpose <- sub("^This repository ", "", answers$purpose %||% "")
  if (!nzchar(purpose)) {
    purpose <- "[describe what this repository contains and why]"
  }
  details <- answers$details %||% ""
  if (!nzchar(details)) {
    details <- "[Methods, timeline, team, data sources, software/tools, etc.]"
  }
  contacts <- character()
  for (contact in answers$contacts) {
    name <- contact$name %||% ""
    email <- contact$email %||% ""
    if (nzchar(name) && nzchar(email)) {
      contacts <- c(contacts, paste0("- ", name, ": ", email))
    } else if (nzchar(name) || nzchar(email)) {
      contacts <- c(contacts, paste0("- ", name, email))
    }
  }
  lines <- c(
    paste0("# ", answers$title),
    "",
    paste0("This repository ", purpose),
    if (length(contacts)) {
      c(
        "",
        "## Contact",
        "",
        "For more information, please contact:",
        "",
        contacts
      )
    },
    "",
    "## Links",
    "",
    "- [URLs to data sources (e.g. OneDrive), GitHub repositories, publications, etc.]",
    "",
    "## Details",
    "",
    details
  )
  if (rmd) {
    # Keep Markdown formatting while making metadata inert to knitr and
    # additional Pandoc YAML blocks. Normalize line endings before matching.
    lines <- gsub("\r\n?", "\n", lines)
    lines <- gsub(
      "`(?=r[[:space:]#]|`{2,}[ \\t]*\\{)",
      "&#96;",
      lines,
      perl = TRUE
    )
    lines <- gsub("~(?=~{2,}[ \\t]*\\{)", "&#126;", lines, perl = TRUE)
    lines <- gsub("(?m)^([ \\t]*)---[ \\t]*$", "\\1***", lines, perl = TRUE)
    lines <- c(
      "---",
      "output: github_document",
      "---",
      "",
      "<!-- README.md is generated from README.Rmd. Please edit that file. -->",
      "",
      lines
    )
  }
  lines
}

# Write README.md, or README.Rmd if `rmd`. Returns TRUE if it was written; an
# existing README is left alone.
.init_readme_write <- function(rmd = FALSE, answers = .init_readme_answers()) {
  file <- if (rmd) "README.Rmd" else "README.md"
  path <- .project_write_path(.path_get(file))
  if (file.exists(path)) {
    .cli_debug("{file} already exists, so not overwriting it.")
    return(invisible(FALSE))
  }
  writeLines(.init_readme_lines(answers, rmd), path)
  if (rmd && .init_is_package()) {
    .init_buildignore_add(file)
  }
  invisible(TRUE)
}
