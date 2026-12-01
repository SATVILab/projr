# taken from rstudio/renv (which
# presumably took it from elsewhere or
# Hadley Wickham's brain directly)
`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

`%@@%` <- function(x, y) {
  tryCatch(x, error = function(e) y)
}

.try_err_msg_get <- function(x, require_try_error = TRUE) {
  if (!inherits(x, "try-error")) {
    if (require_try_error) {
      stop("x must be a try-error object")
    } else {
      return(NULL)
    }
  }
  gsub("^Error in .* \\: \\n\\s*", "", x[1]) |>
    gsub(pattern = "\\n\\s*$", replacement = "")
}


par_nm_vec <- c("parameters", "parameter", "param", "params", "par", "pars")

# ------------
# dependencies
# ------------

# Set PROJR_AUTO_INSTALL=TRUE to automatically install missing packages
# without prompting, even in non-interactive sessions.

.dep_install <- function(dep) {
  # Replay uses the packages already installed in the analysis's own library.
  if (!is.null(getOption("projr.reproduce.session"))) {
    return(invisible(NULL))
  }
  for (x in dep) {
    .dep_add(x)
    if (!requireNamespace(x, quietly = TRUE)) {
      .cli_debug("Dependency {x} not available, installing")
      .dep_install_only(dep)
    }
  }
}

.dep_add <- function(dep) {
  # don't add to _dependencies
  # if renv already picks it up as a dependency
  if (!.renv_detect()) {
    return(invisible(FALSE))
  }
  if (.dep_in_renv(basename(dep))) {
    return(invisible(FALSE))
  }
  path_dep <- .path_get("_dependencies.R")
  dep_vec <- .dep_read(path_dep)
  previous <- dep_vec
  for (i in seq_along(dep)) {
    dep_pattern <- paste0(
      "library\\(",
      basename(dep[[i]]),
      "\\)",
      collapse = ""
    )
    dep_txt <- paste0("library(", basename(dep[[i]]), ")", collapse = "")
    if (!any(grepl(dep_pattern, dep_vec))) {
      dep_vec <- c(dep_vec, dep_txt)
    }
  }
  if (identical(previous, dep_vec)) {
    return(invisible(FALSE))
  }
  writeLines(dep_vec, path_dep)
  .newline_append(path_dep)
  .cli_debug("Dependency {dep} added to _dependencies.R")
  invisible(TRUE)
}

.dep_install_only <- function(dep) {
  # don't install any already available
  # (we're not trying to force the latest version)
  dep_required <- dep[
    vapply(
      basename(dep),
      function(pkg) !requireNamespace(pkg, quietly = TRUE),
      logical(1)
    )
  ]
  if (.is_len_0(dep_required)) {
    return(invisible(TRUE))
  }

  # If PROJR_AUTO_INSTALL is set, install automatically without prompting
  if (.is_env_var_true("PROJR_AUTO_INSTALL")) {
    return(.dep_install_only_auto(dep_required))
  }

  # If interactive, ask user if they want to install
  if (.is_interactive_and_not_test()) {
    return(.dep_install_only_interactive(dep_required))
  }

  # Non-interactive: throw error with installation instructions
  install_cmds <- .dep_get_install_cmds(dep_required)

  # Throw error with clear installation instructions
  stop(
    "Required package(s) not available: ",
    paste(dep_required, collapse = ", "),
    "\n",
    "Please install manually using:\n  ",
    paste(install_cmds, collapse = "\n  "),
    "\nOr use renv::install() if working in an renv project.",
    call. = FALSE
  )
}

.dep_install_only_get_pkg_list <- function(dep_required) {
  # In interactive mode, prompt user to install packages
  github_pkgs <- dep_required[
    grepl("^[[:alnum:]._-]+/[[:alnum:]._-]+$", dep_required)
  ]
  cran_pkgs <- setdiff(dep_required, github_pkgs)
  # Check if remotes is needed for GitHub installs
  need_remotes_pkg <- .is_len_pos(github_pkgs) &&
    !requireNamespace("remotes", quietly = TRUE) &&
    !"remotes" %in% cran_pkgs
  if (need_remotes_pkg) {
    dep_required <- c(dep_required, "remotes")
    cran_pkgs <- c(cran_pkgs, "remotes")
  }
  list(
    "dep" = dep_required,
    "cran" = cran_pkgs,
    "github" = github_pkgs
  )
}

.dep_install_only_auto <- function(dep_required) {
  pkg_list <- .dep_install_only_get_pkg_list(dep_required)
  install_cmds <- .dep_get_install_cmds(pkg_list[["dep"]])
  .cli_info(
    "Auto-installing packages (PROJR_AUTO_INSTALL is set): {paste(pkg_list[['dep']], collapse = ', ')}" # nolint: line_length_linter
  )
  tryCatch(
    {
      if (.renv_detect()) {
        renv::install(pkg_list[["dep"]], prompt = FALSE)
      } else {
        if (length(pkg_list[["cran"]]) > 0) {
          utils::install.packages(pkg_list[["cran"]])
        }
        if (length(pkg_list[["github"]]) > 0) {
          remotes::install_github(pkg_list[["github"]])
        }
      }
      .dep_check_installed(dep_required)
      return(invisible(TRUE))
    },
    error = function(e) {
      stop(
        "Installation failed: ",
        conditionMessage(e),
        "\n",
        "Please install manually using:\n  ",
        paste(install_cmds, collapse = "\n  "),
        call. = FALSE
      )
    }
  )
}

.dep_check_installed <- function(dep_required) {
  missing <- dep_required[
    !vapply(
      basename(dep_required),
      requireNamespace,
      logical(1),
      quietly = TRUE
    )
  ]
  if (length(missing)) {
    stop(
      "Packages still unavailable: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
  .cli_success("Installed {paste(dep_required, collapse = ', ')}")
}

.dep_install_only_interactive <- function(dep_required) {
  pkg_list <- .dep_install_only_get_pkg_list(dep_required)
  install_cmds <- .dep_get_install_cmds(pkg_list[["dep"]])

  if (length(pkg_list[["dep"]]) == 1) {
    message <- paste0(
      "\nPackage '",
      pkg_list[["dep"]],
      "' is required but not installed.\n",
      "Install it now? (y/n): "
    )
  } else {
    message <- paste0(
      "\nRequired packages are not installed: ",
      paste(pkg_list[["dep"]], collapse = ", "),
      "\nInstall them now? (y/n): "
    )
  }

  response <- readline(prompt = message)

  if (tolower(trimws(response)) %in% c("y", "yes")) {
    # User confirmed - proceed with installation
    .cli_info("Installing packages...")

    tryCatch(
      {
        if (.renv_detect()) {
          # Use renv if available
          renv::install(pkg_list[["dep"]], prompt = FALSE)
        } else {
          if (length(pkg_list[["cran"]]) > 0) {
            utils::install.packages(pkg_list[["cran"]])
          }

          if (length(pkg_list[["github"]]) > 0) {
            remotes::install_github(pkg_list[["github"]])
          }
        }
        .dep_check_installed(dep_required)
        return(invisible(TRUE))
      },
      error = function(e) {
        stop(
          "Installation failed: ",
          conditionMessage(e),
          "\n",
          "Please install manually using:\n  ",
          paste(install_cmds, collapse = "\n  "),
          call. = FALSE
        )
      }
    )
  } else {
    # User declined - provide manual instructions
    .cli_info(
      "\nTo install manually, please run:\n  {paste(install_cmds, collapse = '\n  ')}\n"
    ) # nolint: glue_linter
    stop(
      "Missing required package(s). Please install and try again.",
      call. = FALSE
    )
  }
}
.dep_get_install_cmds <- function(dep_required) {
  # Check if any are GitHub packages
  github_pkgs <- dep_required[
    grepl("^[[:alnum:]._-]+/[[:alnum:]._-]+$", dep_required)
  ]
  cran_pkgs <- setdiff(dep_required, github_pkgs)

  # Pre-allocate with maximum possible size
  cmds <- character(as.integer(length(cran_pkgs) > 0) + length(github_pkgs))
  cmd_idx <- 0

  if (length(cran_pkgs) > 0) {
    cmd_idx <- cmd_idx + 1
    if (length(cran_pkgs) == 1) {
      cmds[cmd_idx] <- paste0("install.packages(\"", cran_pkgs, "\")")
    } else {
      cmds[cmd_idx] <- paste0(
        "install.packages(c(\"",
        paste(cran_pkgs, collapse = "\", \""),
        "\"))"
      )
    }
  }

  if (length(github_pkgs) > 0) {
    # Vectorize the GitHub package command construction
    github_cmds <- paste0("remotes::install_github(\"", github_pkgs, "\")")
    cmds[(cmd_idx + 1):(cmd_idx + length(github_pkgs))] <- github_cmds
    cmd_idx <- cmd_idx + length(github_pkgs)
  }

  cmds[seq_len(cmd_idx)]
}

.dep_install_only_rscript <- function(dep) {
  do.call(
    renv::install,
    args = list(dep, prompt = FALSE)
  )
  # cmd_txt <- paste0(
  #   "-e '",
  #   "renv::install(",
  #   paste0('"', dep, '"'),
  #   ", prompt = FALSE)'"
  # )
  # system2(
  #   .path_rscript_get(),
  #   args = cmd_txt, stdout = FALSE
  # )
}

.dep_rm <- function(dep) {
  path_dep <- .path_get("_dependencies.R")
  dep_vec <- .dep_read(path_dep)
  for (i in seq_along(dep)) {
    dep_txt <- paste0("library(", basename(dep[[i]]), ")", collapse = "")
    dep_vec <- dep_vec[!grepl(dep_txt, dep_vec)]
  }
  writeLines(dep_vec, path_dep)
  .newline_append(path_dep)
  invisible(TRUE)
}

.dep_in_renv <- function(dep) {
  dep %in% names(.renv_lockfile_read()$Packages)
}

.dep_read <- function(path_dep) {
  dep_vec <- if (file.exists(path_dep)) {
    readLines(path_dep, warn = FALSE)
  } else {
    character(0)
  }
}

.renv_lockfile_read <- function() {
  path_lockfile <- .renv_lockfile_path_get()
  # renv:::renv_lockfile_read is
  # way too much to port across just quickly.
  # well, it's doable, but it's not worth it.
  # we'll just skip whatever is done there and
  # read in using the same json function as them:
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop(
      "Package 'jsonlite' is required but not installed.\n",
      "Please install it using: install.packages(\"jsonlite\")",
      call. = FALSE
    )
  }
  jsonlite::fromJSON(txt = path_lockfile)
}

.renv_lockfile_path_get <- function() {
  renv::paths$lockfile(project = as.character(.path_get()))
}

# taken from withr-with_dir
with_dir <- function(new, code) {
  old <- setwd(dir = new)
  on.exit(setwd(old), add = TRUE)
  force(code)
}

.run_output_check <- function(output_run = NULL, bump_component) {
  if (!is.null(output_run)) {
    return(output_run)
  }
  if (missing(bump_component)) {
    stop(paste0("bump_component must be specified if output_run is NULL"))
  }
  output_opt_vec <- c("patch", "minor", "major")
  .bump_component_get(bump_component) %in% output_opt_vec
}

.bump_component_get <- function(bump_component) {
  bump_component <- bump_component %||% "dev"
  if (is.logical(bump_component)) "dev" else bump_component
}

.zip_file <- function(
  fn_rel,
  path_dir_fn_rel,
  fn_rel_zip,
  path_dir_fn_rel_zip = NULL
) {
  if (length(fn_rel) == 0L) {
    return(character())
  }
  if (is.null(path_dir_fn_rel_zip)) {
    path_dir_fn_rel_zip <- file.path(tempdir(), "zip", signif(stats::rnorm(1)))
  }
  .dir_create(path_dir_fn_rel_zip)
  fn_rel_zip <- gsub("\\.zip$", "", fn_rel_zip)
  fn_rel_zip <- paste0(fn_rel_zip, ".zip")
  path_zip <- file.path(path_dir_fn_rel_zip, fn_rel_zip)
  with_dir(
    path_dir_fn_rel,
    {
      fn_rel <- .file_filter_exists(fn_rel)
      if (length(fn_rel) == 0L) {
        return(character())
      }
      status <- utils::zip(zipfile = path_zip, files = fn_rel, flags = "-r9Xq")
      if (status != 0L) {
        stop(
          "Could not create archive ",
          path_zip,
          " (zip status ",
          status,
          ").",
          call. = FALSE
        )
      }
    }
  )
  path_zip
}

.dir_count_lvl <- function(path_dir) {
  vapply(
    path_dir,
    function(x) {
      x <- gsub("^/|/$", "", x)
      if (x == ".") {
        return(0L)
      }
      strsplit(x, "/")[[1]] |> length()
    },
    integer(1)
  )
}

.newline_append <- function(path) {
  txt <- readLines(path, warn = FALSE)
  if (length(txt) == 0 || !identical(txt[[length(txt)]], "")) {
    txt <- c(txt, "")
    writeLines(txt, path)
  }
  invisible(TRUE)
}

.env_var_set <- function(nm, val) {
  do.call(
    Sys.setenv,
    args = list(val) |> stats::setNames(nm)
  )
}

.env_var_nm_get <- function(line) {
  sub("=.*", "", line) |> trimws()
}

.env_var_val_get <- function(line) {
  # must start with a character, then
  # have just characters, numbers or
  # underscores until the equals sign
  if (!grepl("^[a-zA-Z][a-zA-Z0-9_]*=", line)) {
    return("")
  }
  # remove everything before the first
  # equals sign, and the equals sign
  sub("^[a-zA-Z][a-zA-Z0-9_]*=", "", line) |>
    trimws()
}

.pkg_nm_get <- function() {
  if (file.exists(.path_get("DESCRIPTION"))) {
    fn_desc <- readLines(.path_get("DESCRIPTION"), warn = FALSE)
    line <- fn_desc[grepl("^Package:", fn_desc)][[1]]
    pkg_desc <- sub("^Package: ", "", line) |> trimws()
    if (pkg_desc == "{{ Package }}") {
      basename(.path_get())
    } else {
      pkg_desc
    }
  } else {
    basename(.path_get())
  }
}

.path_rscript_get <- function() {
  # Use the running R's Rscript: PATH may hold another R or, under
  # R CMD check --as-cran, a stub that refuses to run.
  file.path(R.home("bin"), "Rscript")
}

.dots_get <- function(...) {
  tryCatch(as.list(...), error = function(e) list())
}

.dots_get_chr <- function(...) {
  dots_list <- .dots_get(...)
  if (.is_len_pos(dots_list)) {
    dots_list <- vapply(dots_list, as.character, character(1))
  }
  dots_list
}

.dots_get_chr_vec <- function(...) {
  dots_list_chr <- .dots_get_chr(...)
  if (.is_len_pos(dots_list_chr)) {
    dots_vec_chr <- unlist(dots_list_chr)
  } else {
    dots_vec_chr <- character()
  }
  dots_vec_chr
}

#' @title Save package datasets
#' @description
#' Stage datasets for the current build. Production builds collect public datasets
#' in the project's `data/` directory and internal datasets in `R/sysdata.rda`.
#' The `data` label is built in. When using this helper, reserve `data/` and
#' its subdirectories for package datasets in the active configuration.
#' @param ... Unquoted names of existing objects to save.
#' @param internal If `FALSE`, saves each object in its own `.rda`
#'   file in the `data/` directory. These data files bypass the usual
#'   export mechanism and are available whenever the package is loaded
#'   (or via [data()] if `LazyData` is not true).
#'
#'   If `TRUE`, stores all objects in a single `R/sysdata.rda` file.
#'   Objects in this file follow the usual export rules. Note that this means
#'   they will be exported if you are using the common `exportPattern()`
#'   rule which exports all objects except for those that start with `.`.
#' @param overwrite By default, .use_data()` will not overwrite existing
#'   files. If you really want to do so, set this to `TRUE`.
#' @param compress Choose the type of compression used by [save()].
#'   Should be one of "gzip", "bzip2", or "xz".
#' @param version The serialization format version to use. The default, 2, was
#'   the default format from R 1.4.0 to 3.5.3. Version 3 became the default from
#'   R 3.6.0 and can only be read by R versions 3.5.0 and higher.
#' @inheritParams base::save
#' @param safe logical.
#' Whether to save data to a temporary directory
#' (in `.projr/v<version>/data/`)
#' or directly to the package directory.
#' Default is the temporary directory (TRUE).
#'
#' @details
#' Taken directly from the documentation for the original
#' `usethis` function, and adjusted slightly.
#'
#' @seealso The [data chapter](https://r-pkgs.org/data.html) of [R
#'   Packages](https://r-pkgs.org).
#' @export
#' @examples
#' \dontrun{
#' x <- 1:10
#' y <- 1:100
#'
#' projr_use_data(x, y) # For external use
#' projr_use_data(x, y, internal = TRUE) # For internal use
#' }
projr_use_data <- function(
  ...,
  internal = FALSE,
  overwrite = FALSE,
  compress = "bzip2",
  version = 2,
  ascii = FALSE,
  safe = TRUE
) {
  # copied across from usethis::use_data,
  # except that we adjust output directory
  # based on whether it's an output run or not
  .use_data_check_paths()
  objs <- .usethis_get_objs_from_dots(.usethis_dots(...))
  if (internal) {
    directory <- if (safe) {
      .path_resolve_root(.dir_get_cache_auto_version("R", profile = NULL))
    } else {
      .path_get("R")
    }
    .dir_create(directory)
    paths_project <- file.path(directory, "sysdata.rda")
    objs <- list(objs)
  } else {
    directory <- projr_path_get_dir("data", safe = safe, format = "absolute")
    paths_project <- as.character(fs::path(directory, objs, ext = "rda"))
    if (!safe && file.exists(.path_get("DESCRIPTION"))) {
      desc <- .usethis_proj_desc()
      if (!desc$has_fields("LazyData")) {
        desc$set(LazyData = "true")
        desc$write()
      }
    }
  }
  if (!overwrite) {
    existing <- .file_filter_exists(paths_project)
    if (length(existing)) {
      stop(
        "The following files already exist:\n",
        paste0("  ", existing, collapse = "\n"),
        call. = FALSE
      )
    }
  }
  envir <- parent.frame()
  mapply(
    save,
    list = objs,
    file = paths_project,
    MoreArgs = list(
      envir = envir,
      compress = compress,
      version = version,
      ascii = ascii
    )
  )
  invisible(paths_project)
}

# Check only when package datasets are requested. Other analyses may use data/
# or its subdirectories for their own inputs or outputs.
.use_data_check_paths <- function() {
  directories <- .yml_dir_get(NULL)
  root <- .path_get()
  data <- .path_resolve_links(file.path(root, "data"), allow_broken = TRUE)
  for (label in setdiff(names(directories), "data")) {
    path <- directories[[label]][["path"]]
    if (is.null(path)) {
      next
    }
    path <- fs::path_abs(.template_expand(path), start = root)
    if (.Platform$OS.type != "windows" && !.path_can_relativise(path, root)) {
      next
    }
    actual <- .path_resolve_links(path, allow_broken = TRUE)
    if (
      .path_can_relativise(actual, data) && fs::path_has_parent(actual, data)
    ) {
      stop(
        "projr_use_data() needs the package data/ directory. Configured label '",
        label,
        "' uses ",
        path,
        ".",
        call. = FALSE
      )
    }
  }
}

.usethis_get_objs_from_dots <- function(.dots) {
  if (length(.dots) == 0L) {
    stop("Nothing to save", call. = FALSE)
  }
  is_name <- vapply(.dots, is.symbol, logical(1))
  if (any(!is_name)) {
    stop("Can only save existing named objects.", call. = FALSE)
  }
  objs <- vapply(.dots, as.character, character(1))
  duplicated_objs <- which(stats::setNames(
    duplicated(objs),
    objs
  ))
  if (length(duplicated_objs) > 0L) {
    objs <- unique(objs)
  }
  objs
}

.usethis_dots <- function(...) {
  eval(substitute(alist(...)))
}

.usethis_proj_desc <- function(path = .path_get()) {
  desc::desc(file = path)
}

.zip_dir <- function(
  path_dir,
  path_zip,
  dir_exc = NULL,
  dir_inc = NULL,
  fn_exc = NULL
) {
  # Normalise output path so setwd() does not confuse where we write
  path_zip <- normalizePath(path_zip, winslash = "/", mustWork = FALSE)

  .file_rm(path_zip)
  .dir_create(dirname(path_zip))

  wd_orig <- getwd()
  on.exit(setwd(wd_orig), add = TRUE)

  setwd(path_dir)

  fn_vec <- .file_ls(getwd())

  if (!is.null(dir_exc)) {
    for (x in dir_exc) {
      fn_vec <- fn_vec[!grepl(paste0("^", x, "/"), fn_vec)]
    }
  }

  if (!is.null(dir_inc)) {
    # keep files that are in ANY of the included dirs
    keep <- Reduce(
      `|`,
      lapply(dir_inc, function(x) grepl(paste0("^", x, "/"), fn_vec))
    )
    fn_vec <- fn_vec[keep]
  }

  if (!is.null(fn_exc)) {
    fn_vec <- fn_vec[!fn_vec %in% fn_exc]
  }

  if (length(fn_vec) == 0L) {
    # nothing to zip
    return(invisible(character(0)))
  }

  path_zip_temp <- basename(path_zip)

  status <- utils::zip(
    zipfile = path_zip_temp,
    files = fn_vec,
    flags = "-r9Xq"
  )

  if (status != 0L) {
    stop(
      "Could not create archive ",
      path_zip,
      " (zip status ",
      status,
      ").",
      call. = FALSE
    )
  }
  if (!identical(path_zip_temp, path_zip)) {
    fs::file_move(path_zip_temp, path_zip)
  }

  invisible(path_zip)
}


# options
# -------

.opt_remote_get_structure <- function() {
  c("archive", "latest")
}

.opt_remote_get_type <- function() {
  c("local", "github", "s3", "hf")
}

.opt_dir_get_label <- function(profile) {
  names(.yml_dir_get(profile))
}

.opt_dir_get_label_send <- function(profile, type = NULL) {
  .opt_dir_get_label(profile) |>
    setdiff("project") |>
    c("package", if (identical(type, "github")) "code") |>
    unique()
}

.opt_dir_get_label_get <- function(profile) {
  .opt_dir_get_label(profile) |> setdiff(c("code", "project"))
}

.opt_cue_get <- function() {
  c("if-change", "always")
}

.opt_remote_strategy_get <- function() {
  c("upload-missing", "upload-all", "sync-purge", "sync-diff")
}

.opt_remote_conflict_get <- function() {
  c("overwrite", "skip", "error")
}

.opt_remote_inspect_get <- function() {
  c("file", "manifest", "none")
}

.opt_remote_transfer_names_get <- function() {
  c("cue", "strategy", "conflict", "inspect")
}

# Fetch settings for `remotes.<type>.<title>.get` and `build.source`, with
# the default first. `version` also accepts an x.y.z version.
.opt_remote_fetch_get <- function() {
  list(
    version = "latest",
    cue = c("if-empty", "never", "if-change", "always"),
    inspect = c("manifest", "file", "none"),
    strategy = c("sync-diff", "sync-purge", "download-all", "download-missing"),
    conflict = c("error", "local", "remote")
  )
}

.try_repeat <- function(fn, args, n_try = NULL, n_sleep = 3) {
  last_error <- NULL

  if (is.null(n_try)) {
    if (.is_env_var_true("TESTTHAT")) {
      n_try <- 10
    } else {
      n_try <- 3
    }
  }

  for (i in seq_len(n_try)) {
    result_obj <- tryCatch(
      {
        list(success = TRUE, result = do.call(fn, args))
      },
      error = function(err) {
        Sys.sleep(n_sleep)
        list(success = FALSE, result = err)
      }
    )

    if (result_obj$success) {
      return(result_obj$result)
    }

    last_error <- result_obj$result
  }

  stop("All attempts failed with the following error: ", last_error)
}

.init_readme_std_contents_rmd <- function() {
  c(
    "# README",
    "",
    "The purpose of this project is to",
    "`[briefly describe the project's goals and objectives]`",
    "",
    "## Reproducing the analysis",
    "",
    "Run the following code from the project working directory:",
    "",
    "```r",
    "if (!requireNamespace(\"projr\", quietly = TRUE)) {",
    "  if (!requireNamespace(\"remotes\", quietly = TRUE)) {",
    "    install.packages(\"remotes\")",
    "  }",
    "  remotes::install_github(\"SATVILab/projr\")",
    "}",
    "projr::projr_build_dev()",
    "```",
    "",
    "<!--",
    "Change the above instructions, e.g. specify non-default parameters or",
    "another approach entirely.",
    "-->",
    "",
    "## Directory Structure",
    "",
    "This project follows a structured directory layout to organise input",
    "materials, generated outputs, and temporary files efficiently:",
    "",
    "- **`_reference/`**: Static documents that are not generated by analyses,",
    "  such as assignment questions and reference materials.",
    "- **`_raw_data/`**: Raw, unprocessed data files.",
    "- **`docs/`**: Rendered documents produced from R Markdown (`Rmd`) or",
    "  Quarto (`qmd`) scripts.",
    "- **`_output/`**: Final analysis results, processed data, and exported",
    "  reports.",
    "- **`_tmp/`**: Temporary storage for cached outputs, intermediate",
    "  results, and shared files.",
    "",
    "## Links",
    "",
    "- `[URLs to data sources (e.g. OneDrive), GitHub repos, etc.]`",
    "",
    "## Details",
    "",
    "`[Methods, timeline, team, data sources, software/tools, etc.]`",
    "",
    "## Change Log",
    "",
    "Summary of updates is included below.",
    "For more detailed run information, including scripts run and configurations used, see [.projr/BUILDLOG.md](.projr/BUILDLOG.md).",
    "",
    "```{r, echo=FALSE, results='asis'}",
    'if (file.exists("CHANGELOG.md")) {',
    '  cat(readLines("CHANGELOG.md", warn = FALSE), sep = "\n")',
    "} else {",
    '  cat("No CHANGELOG.md found.")',
    "}",
    "```",
    ""
  )
}

.init_readme_std_contents_md <- function() {
  c(
    "# README",
    "",
    "The purpose of this project is to",
    "`[briefly describe the project's goals and objectives]`",
    "",
    "## Reproducing the analysis",
    "",
    "Run the following code from the project working directory:",
    "",
    "```r",
    "if (!requireNamespace(\"projr\", quietly = TRUE)) {",
    "  if (!requireNamespace(\"remotes\", quietly = TRUE)) {",
    "    install.packages(\"remotes\")",
    "  }",
    "  remotes::install_github(\"SATVILab/projr\")",
    "}",
    "projr::projr_build_dev()",
    "```",
    "",
    "<!--",
    "Change the above instructions, e.g. specify non-default parameters or",
    "another approach entirely.",
    "-->",
    "",
    "## Directory Structure",
    "",
    "This project follows a structured directory layout to organise input",
    "materials, generated outputs, and temporary files efficiently:",
    "",
    "- **`_reference/`**: Static documents that are not generated by analyses,",
    "  such as assignment questions and reference materials.",
    "- **`_raw_data/`**: Raw, unprocessed data files.",
    "- **`docs/`**: Rendered documents produced from R Markdown (`Rmd`) or",
    "  Quarto (`qmd`) scripts.",
    "- **`_output/`**: Final analysis results, processed data, and exported",
    "  reports.",
    "- **`_tmp/`**: Temporary storage for cached outputs, intermediate",
    "  results, and shared files.",
    "",
    "## Links",
    "",
    "- `[URLs to data sources (e.g. OneDrive), GitHub repos, etc.]`",
    "",
    "## Details",
    "",
    "`[Methods, timeline, team, data sources, software/tools, etc.]`",
    "",
    "## Change Log",
    "",
    "See [CHANGELOG.md](./CHANGELOG.md) for a summary of updates.",
    "",
    "For detailed run information, including scripts run and configurations used, see [.projr/BUILDLOG.md](.projr/BUILDLOG.md).",
    ""
  )
}

.init_desc_std_contents <- function() {
  c(
    "Package: {{ Package }}",
    "Title: {{ Title }}",
    "Version: 0.0.1",
    "Authors@R:",
    "    person(given = \"Jo\", family = \"Doe\", email = \"jodoe@dom.ain\", role = c(\"aut\", \"cre\"))",
    "Maintainer: {{ Maintainer }}",
    "Description: {{ Description }}",
    "License: {{ License }}",
    "URL: {{ URL }}",
    "BugReports: {{ BugReports }}",
    "Encoding: UTF-8"
  )
}

.init_engine_bookdown_contents_bookdown <- function(nm_list = NULL) {
  # Extract metadata with fallback to placeholders
  title <- if (!is.null(nm_list)) nm_list[["title"]] else "Project Title"
  gh_user <- if (!is.null(nm_list)) nm_list[["gh"]] else "username"
  pkg_name <- if (!is.null(nm_list)) nm_list[["pkg"]] else "repository"

  c(
    "bookdown::gitbook:",
    "  toc_depth: 6",
    "  css: style.css",
    "  config:",
    "    toc:",
    "      before: |",
    paste0("        <li><a href=\"./\">", title, "</a></li>"),
    "      after: |",
    paste0(
      "        <li><a href=\"https://github.com/",
      gh_user,
      "/",
      pkg_name,
      "\" target=\"blank\">",
      gh_user,
      "/",
      pkg_name,
      "</a></li>"
    ), # nolint
    "    download: [\"pdf\", \"epub\"]",
    "bookdown::pdf_book:",
    "  latex_engine: xelatex",
    "  citation_package: natbib",
    "  keep_tex: yes",
    "bookdown::epub_book: default"
  )
}

init_engine_bookdown_contents_output <- function(nm_list = NULL) {
  c(
    "book_filename: docs",
    "delete_merged_file: yes",
    "language:",
    "  ui:",
    "    chapter_name: 'Chapter '",
    "rmd_files:",
    "- index.Rmd",
    "output_dir: docs"
  )
}

init_engine_bookdown_contents_index <- function(nm_list = NULL) {
  # Extract metadata with fallback to placeholders
  title <- if (!is.null(nm_list)) nm_list[["pkg"]] else "Project Title"
  author <- if (!is.null(nm_list)) {
    paste0(nm_list[["first"]], " ", nm_list[["last"]])
  } else {
    "Author Name"
  }

  c(
    "---",
    paste0("title: \"", title, "\""),
    paste0("author: \"", author, "\""),
    "date: \"`r Sys.Date()`\"",
    "site: bookdown::bookdown_site",
    "documentclass: book",
    "---",
    "",
    "# Introduction",
    "",
    "```{r , include = FALSE}",
    "",
    "```"
  )
}

.init_engine_quarto_projects_content_yml <- function() {
  list(
    project = list(type = "website"),
    website = list(
      title = "[Title]",
      navbar = list(
        left = list(
          list(href = "index.qmd", text = "Home")
        )
      )
    ),
    format = list(
      html = list(
        theme = "cosmo",
        toc = TRUE
      )
    )
  )
}

# Set environment variables, unsetting those whose value is NA, and return
# the previous values (NA where unset) so they can be restored by passing
# them back. Matches .set_envvar().
.set_envvar <- function(vars) {
  nms <- names(vars)
  if (is.null(nms) || any(nms == "")) {
    stop("The 'vars' argument must take a named character vector.")
  }
  vals <- Sys.getenv(nms, NA, names = TRUE)
  unset <- is.na(vars)
  suppressWarnings(Sys.unsetenv(nms[unset]))
  if (length(vars <- vars[!unset])) {
    do.call(Sys.setenv, as.list(vars))
  }
  invisible(vals)
}

# Call `fun` with `args` in a new R process from the current working
# directory, showing its output and returning its value, as
# xfun::Rscript_call() did. The child finds its libraries as Rscript would
# (from the environment, not this session's library paths). `vanilla` is
# `Rscript --vanilla`: no site or user profile or environment file.
.rscript_call <- function(fun, args = list(), vanilla = FALSE) {
  name <- deparse(substitute(fun))[1]
  env <- callr::rcmd_safe_env()
  if (vanilla) {
    # Environment files would override variables set for the child.
    none <- file.path(tempdir(), "projr-no-renviron")
    env <- c(env, R_ENVIRON = none, R_ENVIRON_USER = none)
  }
  tryCatch(
    callr::r(
      fun,
      args,
      libpath = NULL,
      show = TRUE,
      system_profile = !vanilla,
      user_profile = !vanilla,
      env = env
    ),
    error = function(e) {
      stop(
        "Failed to run '",
        name,
        "' in a new R session: ",
        conditionMessage(e$parent %||% e),
        call. = FALSE
      )
    }
  )
}
