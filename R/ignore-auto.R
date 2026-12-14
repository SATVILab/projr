#' Update `.gitignore` and `.Rbuildignore` with projr-managed ignores
#'
#' Refresh the managed section of each ignore file from the project settings.
#' Keep user rules outside that section and skip unchanged files.
#'
#' By default, projr keeps undeclared root files with data and output suffixes
#' such as `.csv`, `.pdf` and `.knit.md` out of Git. A build reports newly
#' ignored files and lists them in the detailed log. Use `ignore-git: false`
#' on a file group to keep its files visible, or set
#' `settings.git.ignore-undeclared: false` to disable these Git rules.
#'
#' @return Called primarily for its side effects (modifying
#'   `.gitignore` and/or `.Rbuildignore`). Returns `TRUE` invisibly.
#'
#' @export
#' @seealso [projr_ignore_file()], [projr_ignore_dir()]
#' @examples
#' # A minimal project in the temporary directory
#' dir <- file.path(tempdir(), "projr-example-ignore-auto")
#' dir.create(dir)
#' old_wd <- setwd(dir)
#' writeLines(
#'   c(
#'     "directories:",
#'     "  output:",
#'     "    path: _output"
#'   ),
#'   "_projr.yml"
#' )
#'
#' projr_ignore_auto()
#' readLines(".gitignore")
#' setwd(old_wd)
#' unlink(dir, recursive = TRUE)
projr_ignore_auto <- function() {
  old <- options(projr.ignore_rbuild_existing = TRUE)
  on.exit(options(old), add = TRUE)
  .ignore_auto(FALSE)
}

.ignore_rbuild_should_write <- function(path = .path_get(".Rbuildignore")) {
  file.exists(.path_get("DESCRIPTION")) ||
    (isTRUE(getOption("projr.ignore_rbuild_existing")) && file.exists(path))
}

.ignore_state <- new.env(parent = emptyenv())

.ignore_auto_documents <- function(documents) {
  configured <- .ignore_auto_configured_scripts()
  documents <- c(
    documents,
    .scripts_get_inc_all_qmd(),
    .scripts_get_inc_all_rmd(),
    .scripts_get_inc_all_notebooks(),
    .ignore_auto_scripts_documents(),
    .scripts_expand_patterns(configured, select = TRUE)
  )
  documents[
    tolower(tools::file_ext(documents)) %in% names(.document_engines)
  ]
}

.ignore_auto <- function(
  archive_local,
  documents = character(),
  announce = FALSE
) {
  previous <- setwd(.path_get())
  on.exit(setwd(previous))
  documents <- .ignore_auto_documents(documents)
  .cli_debug("Updating .gitignore and .Rbuildignore with projr-managed ignores")
  # Collect additions from the same helpers used for individual render updates.
  old <- .ignore_state$pending
  pending <- .ignore_state$pending <- new.env(parent = emptyenv())
  on.exit(.ignore_state$pending <- old, add = TRUE)
  .ignore_auto_yml()
  .ignore_project_state()
  .ignore_source_staging()
  .content_cache_ignore()
  .ignore_auto_env()
  .ignore_auto_build_tex(.ignore_document_sources(documents))
  .ignore_auto_quarto()
  .ignore_auto_devcontainer()
  .ignore_auto_github()
  .ignore_auto_vscode() # also code-workspace files
  .ignore_auto_document_outputs(documents)
  .ignore_auto_dest_local(archive_local)
  if (.ignore_rbuild_should_write()) {
    .ignore_auto_ext_rbuild()
  }
  .ignore_refresh_git(announce, pending)
  .ignore_diryml_rbuild(generated = pending$.Rbuildignore)
  invisible(TRUE)
}

# Before each commit, add only missing root rules. Keep render and archive rules
# discovered since preparation and leave the package ignores alone.
.ignore_refresh_git <- function(announce, pending = NULL) {
  paths <- .ignore_auto_ext_paths("git", new_only = is.null(pending))
  before <- character()
  if (announce && length(paths) && .git_repo_check_exists()) {
    before <- .ignore_visible(.ignore_undeclared(paths, pending$.gitignore))
  }
  .ignore_auto_ext_git(paths)
  if (!is.null(pending)) {
    .ignore_diryml_git(create = TRUE, generated = pending$.gitignore)
  }
  if (length(before)) {
    after <- .ignore_visible(before)
    if (!is.null(after)) .ignore_announce(setdiff(before, after))
  }
  invisible(TRUE)
}

.ignore_auto_configured_scripts <- function() {
  yml <- .yml_get(NULL)
  pipeline_scripts <- unlist(
    lapply(yml[["pipelines"]], function(pipeline) {
      if (!is.list(pipeline)) {
        return(character())
      }
      if ("stages" %in% names(pipeline) && is.list(pipeline[["stages"]])) {
        return(unlist(
          lapply(pipeline[["stages"]], function(stage) {
            if (is.list(stage) && !is.null(stage[["steps"]])) {
              tryCatch(
                .yml_scripts_normalize(stage[["steps"]], "stages.steps"),
                error = function(e) character()
              )
            }
          }),
          use.names = FALSE
        ))
      }
      if (!is.null(pipeline[["steps"]])) {
        tryCatch(
          .yml_scripts_normalize(pipeline[["steps"]], "pipelines.steps"),
          error = function(e) character()
        )
      }
    }),
    use.names = FALSE
  )
  configured <- trimws(c(
    .yml_scripts_get(NULL),
    .yml_dev_get_scripts(NULL),
    pipeline_scripts
  ))
  configured[nzchar(configured) & !startsWith(configured, "!")]
}

.ignore_auto_scripts_documents <- function(git_only = TRUE) {
  root <- .path_get()
  profiles <- .yml_dir_get_profiles()
  active_profiles <- projr_profile_get()
  directories <- c(profiles, list(.yml_dir_get(NULL)))
  active <- c(names(profiles) %in% active_profiles, TRUE)

  paths <- character()
  for (i in seq_along(directories)) {
    labels <- names(directories[[i]])
    labels <- labels[.yml_dir_label_class_detect_scripts(labels)]
    for (label in labels) {
      directory <- directories[[i]][[label]]
      keep <- directory[["ignore-even-if-inactive"]] %||% TRUE
      .assert_flag(keep, TRUE)
      if (!active[i] && !keep) {
        next
      }
      if (git_only && .ignore_get_setting(label, "git", directory)) {
        next
      }
      rel <- .ignore_diryml_path_get(label, directory, root)
      if (!length(rel)) {
        next
      }
      rel <- tryCatch(.template_expand(rel), error = function(e) rel)
      dir_path <- fs::path_abs(rel, start = root)
      if (!dir.exists(dir_path) || fs::link_exists(dir_path)) {
        next
      }
      found <- fs::dir_ls(
        dir_path,
        type = "file",
        regexp = "\\.(qmd|rmd|ipynb)$",
        recurse = TRUE,
        ignore.case = TRUE
      )
      found <- found[
        !grepl(
          "(^|/)(\\.quarto|\\.ipynb_checkpoints|[^/]+_(files|cache))(/|$)",
          as.character(fs::path_rel(found, start = dir_path))
        )
      ]
      paths <- c(paths, found)
    }
  }
  unique(paths)
}

# ===========================================================================
# Ignore specified directories
# ===========================================================================

# ignore _extensions directory if
# projr engine is quarto and _extensions exists
.ignore_auto_quarto <- function() {
  .ignore_auto_quarto_rbuild()
  .ignore_auto_quarto_git()
}

.ignore_auto_quarto_rbuild <- function() {
  dir_vec <- c("_extensions", "index_files", ".quarto")
  dir_vec <- dir_vec[dir.exists(.path_get(dir_vec))]
  if (.is_len_0(dir_vec)) {
    return(invisible(FALSE))
  }
  .ignore_auto_dir_rbuild(dir_vec)
}

.ignore_auto_quarto_git <- function() {
  dir_vec <- c("index_files", ".quarto")
  dir_vec <- dir_vec[dir.exists(.path_get(dir_vec))]
  if (.is_len_0(dir_vec)) {
    return(invisible(FALSE))
  }
  .ignore_auto_dir_git(dir_vec)
}

.ignore_auto_devcontainer <- function() {
  if (dir.exists(.path_get(".devcontainer"))) {
    .ignore_auto_dir_rbuild(".devcontainer")
    invisible(TRUE)
  } else {
    invisible(FALSE)
  }
}

.ignore_auto_github <- function() {
  if (dir.exists(.path_get(".github"))) {
    .ignore_auto_dir_rbuild(".github")
    invisible(TRUE)
  } else {
    invisible(FALSE)
  }
}

.ignore_auto_vscode <- function() {
  if (dir.exists(.path_get(".vscode"))) {
    .ignore_auto_dir_rbuild(".vscode")
    invisible(TRUE)
  } else {
    invisible(FALSE)
  }
  path_vec <- list.files(
    path = .path_get(),
    pattern = "\\.code\\-workspace$"
  )
  if (length(path_vec)) {
    path_vec <- setdiff(path_vec, .ignore_auto_ext_exempt("rbuild"))
  }
  .ignore_auto_file_rbuild(path_vec[!dir.exists(.path_get(path_vec))])
}

# ===========================================================================
# Ignore specified classes at root level
# ===========================================================================

# projr config files
# -------------------------------------------------------------------------
.ignore_project_state <- function() {
  python <- !is.null(.python_environment_settings())
  .ignore_auto_file_git(c(
    "/.projr/manifests/.versions.lock",
    "/.projr/build.lock",
    "/.projr/publication-recovery/",
    "/.projr/recovery/",
    "/.projr/pending-publications/",
    "/.projr/logs/**",
    "/.projr/source/**",
    "/.projr/stages/",
    "/.projr/staging/",
    "/.projr/dev/",
    "/.projr/v*/",
    "/.projr/build.unlock.lock",
    if (python) "/.venv/",
    .ignore_secret_files
  ))
  study <- .analysis_library()
  if (!is.null(study) && .path_within(study, .path_get())) {
    relative <- as.character(fs::path_rel(study, .path_get()))
    .ignore_auto_file_git(.ignore_directory_pattern(relative, "git"))
    .ignore_auto_path_add(
      .ignore_directory_pattern(relative, "rbuild"),
      .path_get(".Rbuildignore")
    )
  }
  .ignore_auto_dir_rbuild(c(".projr", if (python) ".venv"))
  .ignore_auto_file_rbuild(.ignore_secret_files)
}

.ignore_source_staging <- function() {
  .ignore_auto_file_git(".projr-source-*/")
  .ignore_auto_path_add(
    paste0("^", .source_stage_exclude, "(/|$)"),
    .path_get(".Rbuildignore")
  )
}

# Files that conventionally hold credentials. Builds commit untracked files, so
# keep these out of Git (and package builds) unless the user tracks them.
.ignore_secret_files <- c(
  ".Renviron",
  ".env",
  ".env.local",
  ".httr-oauth",
  "_environment.local"
)

.ignore_auto_yml <- function() {
  configs <- .yml_config_files()
  render_configs <- list.files(
    .path_get(),
    pattern = "^_(quarto|bookdown)\\.yml$"
  )
  .ignore_auto_file_rbuild(c(configs, render_configs))
  .ignore_auto_file_git(configs[.yml_config_file_profile(configs) == "local"])
}

.ignore_auto_env <- function() {
  path_vec <- list.files(
    path = .path_get(),
    pattern = "^_environment$|^_environment-[a-zA-Z0-9_-]+$|^_environment\\.required$|^_environment\\.local$" # nolint
  )
  .ignore_auto_file_rbuild(path_vec)
  .ignore_auto_file_git("_environment.local")
}

# content files
# -------------------------------------------------------------------------

# The README renderer writes Markdown regardless of the format in its YAML.
.ignore_auto_readme_keep <- function() {
  c("README.md", if (file.exists(.path_get("README.Rmd"))) "README.html")
}

.ignore_auto_ext_exempt <- function(type) {
  across_profiles <- type == "git" ||
    file.exists(file.path(.path_get(), "DESCRIPTION"))
  dir_paths <- .ignore_diryml_paths(type, across_profiles, ignored = FALSE)
  dir_paths <- vapply(
    dir_paths,
    function(path) tryCatch(.template_expand(path), error = function(e) path),
    character(1L),
    USE.NAMES = FALSE
  )
  unique(c(
    dir_paths,
    .ignore_files_paths(type, across_profiles, ignored = FALSE)
  ))
}

.ignore_auto_ext_paths <- function(type, new_only = FALSE) {
  if (type == "git" && !.yml_settings_git_ignore_undeclared()) {
    return(character())
  }
  data_suffixes <- c("csv", "tsv", "json", "jsonl", "rds", "RData")
  suffixes <- c(
    data_suffixes,
    outer(data_suffixes, c(".gz", ".bz2", ".xz", ".zip", ".zst"), paste0),
    "log",
    "aux",
    "out",
    "toc",
    "fls",
    "fdb_latexmk",
    "synctex.gz",
    "bbl",
    "blg",
    "pdf",
    "nav",
    "snm",
    "vsb",
    "html",
    "docx",
    "knit.md",
    "utf8.md",
    "tmp",
    "swp",
    "bak",
    "~",
    "Rhistory",
    "DS_Store",
    "pyc",
    "rmarkdown"
  )
  keep <- .ignore_auto_readme_keep()
  if (type == "rbuild") {
    suffixes <- c(
      suffixes,
      "R",
      "Rproj",
      "py",
      "sh",
      "yaml",
      "yml",
      "toml",
      "txt"
    )
  } else {
    keep <- c(keep, "manifest.csv", "codemeta.json")
  }
  pattern <- paste0(
    "[.](",
    paste(.regex_escape(suffixes), collapse = "|"),
    ")$"
  )
  paths <- setdiff(
    list.files(
      .path_get(),
      pattern = pattern,
      ignore.case = TRUE,
      all.files = type == "git"
    ),
    keep
  )
  paths <- paths[!dir.exists(.path_get(paths))]
  if (new_only && length(paths)) {
    current <- .ignore_path_get_list(.path_get(".gitignore"))$content
    paths <- paths[!.ignore_git_file_rules(paths) %in% current]
  }
  if (!length(paths)) {
    return(character())
  }
  setdiff(paths, .ignore_auto_ext_exempt(type))
}

.ignore_auto_ext_rbuild <- function() {
  paths <- .ignore_auto_ext_paths("rbuild")
  rules <- paste0("^", .regex_escape(paths), "$", recycle0 = TRUE)
  .ignore_auto_path_add(rules, .path_get(".Rbuildignore"))
}

.ignore_git_file_rules <- function(paths) {
  paste0("/", gsub("([][?*\\\\ ])", "\\\\\\1", paths), recycle0 = TRUE)
}

.ignore_auto_ext_git <- function(paths = .ignore_auto_ext_paths("git")) {
  .ignore_auto_path_add(.ignore_git_file_rules(paths), .path_get(".gitignore"))
}

.ignore_visible <- function(paths) {
  if (!length(paths)) {
    return(character())
  }
  if (.git_system_get() == "gert") {
    status <- tryCatch(gert::git_status(staged = FALSE), error = function(e) {
      NULL
    })
    if (is.null(status)) {
      return(NULL)
    }
    return(intersect(paths, status$file[status$status == "new"]))
  }
  # Limit the scan to the root, including literal non-ASCII and quoted names.
  output <- tempfile()
  on.exit(unlink(output))
  result <- processx::run(
    "git",
    c("ls-files", "-z", "--others", "--exclude-standard", "--", ":(top,glob)*"),
    stdout = output,
    error_on_status = FALSE
  )
  if (result$status != 0L) {
    return(NULL)
  }
  intersect(paths, readBin(output, "character", n = file.size(output)))
}

.ignore_announce <- function(paths) {
  n <- length(paths)
  if (!n) {
    return(invisible(NULL))
  }
  if (n <= 3L) {
    files <- if (n == 1L) {
      paths
    } else {
      paste(paste(paths[-n], collapse = ", "), "and", paths[n])
    }
    .cli_info("Keeping {files} out of Git.")
  } else {
    counts <- sort(table(toupper(tools::file_ext(paths))), decreasing = TRUE)
    summary <- paste(counts, names(counts), collapse = ", ")
    .cli_info("Keeping {n} new files out of Git ({summary}).")
    .log_build_append(paste(
      "Newly ignored files:",
      paste(paths, collapse = ", ")
    ))
  }
}

.ignore_auto_dest_local <- function(archive_local) {
  yml <- .yml_get(NULL)
  titles <- .dest_send_type_get_title("local", archive_local)
  if (!length(titles)) {
    return(invisible(FALSE))
  }
  for (title in titles) {
    .ignore_auto_dest_local_title(.yml_remote_definition("local", title, yml))
  }
  invisible(TRUE)
}

.ignore_auto_dest_local_title <- function(yml) {
  path <- .ignore_project_relative(yml[["path"]] %||% "_archive", .path_get())
  if (!length(path)) {
    return(invisible(FALSE))
  }
  ignore <- yml[["ignore"]]
  if (is.null(ignore) || identical(ignore, "git")) {
    .ignore_auto_path_add(
      .ignore_directory_pattern(path, "git"),
      .path_get(".gitignore")
    )
  }
  if (is.null(ignore) || identical(ignore, "rbuild")) {
    .ignore_auto_path_add(
      .ignore_directory_pattern(path, "rbuild"),
      .path_get(".Rbuildignore")
    )
  }
  invisible(TRUE)
}

# ===========================================================================
# Ignore tex files based on build files
# ===========================================================================

.ignore_auto_build_tex <- function(protected = character()) {
  .ignore_auto_build_tex_bookdown(protected)
  .ignore_auto_build_tex_quarto(protected)
  .ignore_auto_build_tex_rqmd(protected)
}

.ignore_auto_build_tex_bookdown <- function(protected = character()) {
  if (!.engine_get_auto() == "bookdown") {
    return(invisible(FALSE))
  }
  yml_bd <- .yml_bd_get()
  # Get the book_filename
  book_filename <- yml_bd$book_filename

  # Default to "_main" if book_filename is not specified
  if (is.null(book_filename)) {
    book_filename <- "_main"
  }
  path_tex <- paste0(book_filename, ".tex")
  if (path_tex %in% protected || !file.exists(.path_get(path_tex))) {
    return(invisible(FALSE))
  }

  paste0(book_filename, ".tex") |> .ignore_auto_file_git()
  paste0(book_filename, ".tex") |> .ignore_auto_file_rbuild()
}

.ignore_auto_build_tex_quarto <- function(protected = character()) {
  if (!.engine_get_auto() == "quarto_project") {
    return(invisible(FALSE))
  }
  if ("index.tex" %in% protected || !file.exists(.path_get("index.tex"))) {
    return(invisible(FALSE))
  }
  .ignore_auto_file_git("index.tex")
  .ignore_auto_file_rbuild("index.tex")
}

.ignore_auto_build_tex_rqmd <- function(protected = character()) {
  pattern <- "[.](qmd|Rmd|rmd)$"
  path_vec <- sub(pattern, ".tex", list.files(.path_get(), pattern))
  if (.is_len_0(path_vec)) {
    return(invisible(FALSE))
  }
  path_vec <- setdiff(path_vec[file.exists(.path_get(path_vec))], protected)
  if (.is_len_0(path_vec)) {
    return(invisible(FALSE))
  }
  .ignore_auto_file_git(path_vec)
  .ignore_auto_file_rbuild(path_vec)
}

# ========================================================================
# Ignore outputs beside document sources, including nested sources.
# ========================================================================

.ignore_auto_document_outputs <- function(scripts, preview = FALSE) {
  root <- .path_get()
  scripts <- unique(as.character(fs::path_abs(
    as.character(scripts),
    start = root
  )))
  scripts <- scripts[
    fs::path_has_parent(scripts, root) &
      file.exists(scripts) &
      tolower(tools::file_ext(scripts)) %in% names(.document_engines)
  ]
  scripts <- setdiff(scripts, file.path(root, "README.md"))
  if (length(scripts) == 0L) {
    return(invisible(FALSE))
  }

  readme <- file.path(root, "README.Rmd")
  documents <- setdiff(scripts, readme)
  outputs <- as.character(unlist(
    lapply(documents, function(script) {
      frontmatter <- tryCatch(
        .build_frontmatter_get(script),
        error = function(error) list()
      )
      engine <- unname(.document_engines[tolower(tools::file_ext(script))])
      .build_standalone_document_paths(script, engine, frontmatter)
    }),
    use.names = FALSE
  ))
  files <- outputs[!endsWith(outputs, "_files")]
  intermediates <- .document_intermediate_paths(c(scripts, files))
  source_stems <- tools::file_path_sans_ext(scripts)
  directories <- c(
    outputs[endsWith(outputs, "_files")],
    paste0(source_stems, "_files"),
    paste0(source_stems, "_cache")
  )
  if (file.exists(readme) || file.exists(file.path(root, "README.md"))) {
    # Keep the publication and linked figures even if another document shares its stem.
    files <- setdiff(files, file.path(root, "README.md"))
    directories <- setdiff(directories, file.path(root, "README_files"))
  }
  quarto <- scripts[tolower(tools::file_ext(scripts)) %in% c("qmd", "ipynb")]
  if (length(quarto) > 0L) {
    directories <- c(
      directories,
      file.path(unique(c(root, dirname(quarto))), ".quarto")
    )
  }
  notebooks <- scripts[tolower(tools::file_ext(scripts)) == "ipynb"]
  if (length(notebooks)) {
    directories <- c(
      directories,
      file.path(dirname(notebooks), ".ipynb_checkpoints")
    )
  }

  # Anchor each rule to the project and keep source and final docs paths available.
  files <- fs::path_rel(unique(c(files, intermediates)), start = root)
  files <- setdiff(files, .ignore_document_sources(scripts))
  directories <- fs::path_rel(unique(directories), start = root)
  rules <- c(
    paste0("/", files, recycle0 = TRUE),
    paste0("/", directories, "/", recycle0 = TRUE)
  )
  if (preview) {
    return(rules)
  }
  .ignore_auto_file_git(rules)
  .ignore_auto_file_rbuild(files)
  .ignore_auto_dir_rbuild(directories)
  invisible(TRUE)
}

.ignore_document_sources <- function(scripts) {
  root <- .path_get()
  sources <- fs::path_rel(fs::path_abs(scripts, start = root), start = root)
  tracked <- if (.git_repo_check_exists()) {
    previous <- setwd(root)
    on.exit(setwd(previous), add = TRUE)
    .git_get_tracked(".")
  }
  # Tracked TeX and Markdown might share a stem with a renderer's input.
  protected <- tracked[tolower(tools::file_ext(tracked)) %in% c("tex", "md")]
  unique(c(as.character(sources), protected, "README.md", "README.Rmd"))
}

.document_intermediate_paths <- function(paths) {
  stems <- unique(tools::file_path_sans_ext(paths))
  as.vector(outer(
    stems,
    .ignore_auto_document_suffixes(),
    paste0
  ))
}

.ignore_auto_document_suffixes <- function() {
  c(
    ".tex",
    ".knit.md",
    ".utf8.md",
    ".rmarkdown",
    ".quarto_ipynb",
    ".log",
    ".aux",
    ".out",
    ".toc",
    ".fls",
    ".fdb_latexmk",
    ".synctex.gz",
    ".bbl",
    ".blg",
    ".nav",
    ".snm",
    ".vrb",
    ".bcf",
    ".run.xml",
    ".xdv",
    ".dvi"
  )
}

.ignore_auto_document_intermediates <- function(directories) {
  root <- .path_get()
  directories <- fs::path_abs(directories, start = root)
  directories <- directories[
    fs::path_has_parent(directories, root) | directories == root
  ]
  suffixes <- utils::glob2rx(paste0("*", .ignore_auto_document_suffixes()))
  files <- list.files(
    directories,
    paste(suffixes, collapse = "|"),
    full.names = TRUE
  )
  files[!dir.exists(files)]
}

.ignore_auto_new_document_outputs <- function(directories, before, documents) {
  tryCatch(
    {
      files <- setdiff(.ignore_auto_document_intermediates(directories), before)
      paths <- setdiff(
        as.character(fs::path_rel(files, start = .path_get())),
        .ignore_document_sources(documents)
      )
      if (length(paths) > 0L) {
        .ignore_record_intermediates(".gitignore", paste0("/", paths))
        .ignore_record_intermediates(
          ".Rbuildignore",
          paste0("^", .regex_escape(paths), "$")
        )
      }
    },
    error = function(error) {
      .cli_debug(
        "Could not ignore render intermediates: {conditionMessage(error)}"
      )
    }
  )
}

# Record discoveries outside the regenerated block without moving manual rules.
.ignore_record_intermediates <- function(name, rules) {
  path <- .path_get(name)
  if (name == ".Rbuildignore" && !.ignore_rbuild_should_write(path)) {
    return(invisible(FALSE))
  }
  lines <- .ignore_path_read(path)
  top <- .ignore_path_get_ind(lines, path)[["top"]]
  after <- if (is.na(top)) length(lines) else top - 1L
  .ignore_path_write(
    append(lines, setdiff(rules, lines), after),
    path,
    refresh_directories = FALSE
  )
}

.ignore_auto_document_products <- function(products, documents) {
  root <- .path_get()
  paths <- fs::path_abs(products, start = root)
  paths <- paths[file.exists(paths) & fs::path_has_parent(paths, root)]
  # A renderer can write directly into a configured output directory, whose
  # ignore policy belongs to the directory declaration.
  for (label in .yml_dir_get_label_out(NULL)) {
    directory <- fs::path_abs(.yml_dir_get_path(label, NULL), start = root)
    paths <- paths[!.path_within(paths, directory)]
  }
  files <- as.character(fs::path_rel(paths[!dir.exists(paths)], start = root))
  files <- setdiff(files, .ignore_document_sources(documents))
  dirs <- setdiff(
    as.character(fs::path_rel(paths[dir.exists(paths)], start = root)),
    "README_files"
  )
  .ignore_auto_file_git(c(
    paste0("/", files, recycle0 = TRUE),
    paste0("/", dirs, "/", recycle0 = TRUE)
  ))
  .ignore_auto_file_rbuild(files)
  .ignore_auto_dir_rbuild(dirs)
}

# ===========================================================================
# Ignore specified files/directories from specified paths
# ===========================================================================

.ignore_auto_file <- function(ignore) {
  .ignore_auto_file_git(ignore)
  .ignore_auto_file_rbuild(ignore)
  invisible(TRUE)
}

.ignore_auto_file_git <- function(ignore) {
  ignore <- setdiff(ignore, "")
  if (!.is_chr(ignore)) {
    return(invisible(FALSE))
  }
  .ignore_auto_path_add(ignore, .path_get(".gitignore"))
}

.ignore_auto_dir <- function(ignore) {
  .ignore_auto_dir_git(ignore)
  .ignore_auto_dir_rbuild(ignore)
  invisible(TRUE)
}

.ignore_auto_dir_git <- function(ignore) {
  ignore <- setdiff(ignore, "")
  if (!.is_chr(ignore)) {
    return(invisible(FALSE))
  }
  ignore <- vapply(
    ignore,
    function(x) {
      if (grepl("/\\*\\*$", x)) {
        x
      } else {
        paste0(x, "/**")
      }
    },
    character(1L)
  )
  .ignore_auto_path_add(ignore, .path_get(".gitignore"))
}

.ignore_auto_file_rbuild <- function(ignore) {
  ignore <- setdiff(ignore, "")
  if (!.is_chr(ignore)) {
    return(invisible(FALSE))
  }
  ignore <- gsub("/+$", "", ignore) |>
    trimws() |>
    utils::glob2rx()
  .ignore_auto_path_add(ignore, .path_get(".Rbuildignore"))
}

.ignore_auto_dir_rbuild <- function(ignore) {
  ignore <- setdiff(ignore, "")
  if (!.is_chr(ignore)) {
    return(invisible(FALSE))
  }
  # Remove trailing slashes and trim whitespace
  ignore <- gsub("/+$", "", ignore)
  ignore <- trimws(ignore)

  # Convert the glob pattern to a regular expression pattern
  patterns <- utils::glob2rx(ignore)

  # Handle directory-specific patterns
  patterns <- gsub("\\$$", "", patterns)
  patterns <- paste0(patterns, "/")
  patterns <- lapply(seq_along(patterns), function(i) {
    c(patterns[i], utils::glob2rx(ignore[i]))
  }) |>
    unlist()

  # Add the patterns to the .Rbuildignore file
  .ignore_auto_path_add(patterns, .path_get(".Rbuildignore"))
}

# ===========================================================================
# Ignore specified lines from .gitignore/.Rbuildignore
# ===========================================================================

.ignore_auto_path_add <- function(ignore, path) {
  # ensure that certain lines are present
  # in the text file at the specified path
  # (e.g., .gitignore, .Rbuildignore)

  if (basename(path) == ".Rbuildignore" && !.ignore_rbuild_should_write(path)) {
    return(invisible(FALSE))
  }
  ignore <- setdiff(ignore, "")
  if (!.is_chr(ignore)) {
    return(invisible(FALSE))
  }

  pending <- .ignore_state$pending
  if (!is.null(pending)) {
    name <- basename(path)
    pending[[name]] <- c(pending[[name]], ignore)
    return(invisible(TRUE))
  }
  file_vec <- .ignore_auto_path_add_get_updated(path, ignore, FALSE)
  .ignore_path_write(file_vec, path, refresh_directories = FALSE)
  invisible(TRUE)
}

.ignore_auto_path_add_get_updated <- function(path, ignore, override) {
  ignore_list <- .ignore_path_get_list(path, ignore, override)
  updated_content <- .ignore_auto_path_get_updated_content(
    override,
    ignore,
    ignore_list[["content"]]
  )

  c(
    ignore_list[["start"]],
    updated_content,
    ignore_list[["end"]]
  )
}


# update the content of the specified file
.ignore_auto_path_get_updated_content <- function(override, ignore, content) {
  if (override) {
    ignore |> unique()
  } else {
    # A path can be both a configured directory and a render or archive rule.
    # Keep each contribution when refreshing just the configured directories.
    split_at <- match("", content, nomatch = 0L)
    other <- utils::tail(content, length(content) - split_at)
    c(utils::head(content, split_at), unique(c(other, ignore)))
  }
}

.ignore_undeclared <- function(paths, generated = character()) {
  # Configured groups and renderer rules have their own reasons to be ignored.
  candidates <- setdiff(paths, .ignore_files_paths("git", TRUE))
  if (!length(candidates)) {
    return(character())
  }
  candidates <- candidates[!paste0("/", candidates) %in% generated]
  intermediates <- paste(
    .regex_escape(.ignore_auto_document_suffixes()),
    collapse = "|"
  )
  candidates[!grepl(paste0("(", intermediates, ")$"), candidates)]
}
