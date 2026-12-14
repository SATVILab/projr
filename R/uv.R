# uv: Python and Python packages without a Python setup
# =======================================================
#
# projr runs some Python helpers (for example, the Hugging Face transport)
# with `uv run --script`. Each helper declares its packages in a PEP 723
# header, so uv provides a matching Python and the packages in its own cache:
# nothing is installed into a system or user Python, and the first run
# takes seconds while later runs reuse the cached environment.
#
# projr looks for uv in this order:
#
# 1. `PROJR_UV` (a path to the uv executable);
# 2. `uv` on the PATH;
# 3. the standalone installer's location (`~/.local/bin`, or
#    `~/.cargo/bin` for older installs);
# 4. a copy projr installed into its cache directory
#    (`tools::R_user_dir("projr", "cache")/uv`).
#
# If none works, projr can download uv's release archive for this platform
# from GitHub, verify it against the published SHA-256 and keep only the
# executable in its cache directory. That needs no administrator rights and
# changes no PATH; deleting the directory undoes it. projr asks first in an
# interactive session, installs without asking when `PROJR_AUTO_INSTALL` is
# `TRUE`, and otherwise stops with instructions.
#
# uv's own cache (the helpers' packages) and the Pythons it downloads also go
# under that directory (`UV_CACHE_DIR`, `UV_PYTHON_INSTALL_DIR`), unless the
# user has set those variables, so projr writes nothing to uv's default
# locations in the home directory. `projr_cache_clear()` removes them all.

.uv_exe_name <- function() {
  if (.is_windows()) "uv.exe" else "uv"
}

.uv_managed_dir <- function() {
  file.path(tools::R_user_dir("projr", "cache"), "uv")
}

.uv_managed_path <- function() {
  file.path(.uv_managed_dir(), .uv_exe_name())
}

# Environment for projr's uv runs: uv's package cache and downloaded Pythons
# under projr's cache directory, except for variables the user has set.
.uv_env <- function() {
  dirs <- c(
    UV_CACHE_DIR = file.path(.uv_managed_dir(), "cache"),
    UV_PYTHON_INSTALL_DIR = file.path(.uv_managed_dir(), "python")
  )
  dirs[!nzchar(Sys.getenv(names(dirs)))]
}

# Before the first uv run that would fill projr's uv directories, ask in an
# interactive session (or proceed when `PROJR_AUTO_INSTALL` is `TRUE`); in a
# non-interactive session, or with the uv projr installed after asking (whose
# prompt names that directory), announce where the files go.
.uv_env_consent <- function(reason = "run projr's Python helpers", uv = NULL) {
  dirs <- .uv_env()
  if (!length(dirs) || all(dir.exists(dirs))) {
    return(invisible(dirs))
  }
  message <- paste0(
    "uv will download a Python and the packages needed to ",
    reason,
    " into ",
    .uv_managed_dir(),
    " (delete it, or run projr_cache_clear(), to remove them)."
  )
  managed <- !is.null(uv) &&
    file.exists(.uv_managed_path()) &&
    identical(
      normalizePath(uv, winslash = "/", mustWork = FALSE),
      normalizePath(.uv_managed_path(), winslash = "/", mustWork = FALSE)
    )
  if (
    is.null(.build_user_state$current) &&
      .is_interactive_and_not_test() &&
      !.is_env_var_true("PROJR_AUTO_INSTALL") &&
      !managed
  ) {
    choice <- utils::menu(
      c("Yes", "No"),
      title = paste0(message, "\nContinue?")
    )
    if (!identical(choice, 1L)) {
      stop(
        "uv was not allowed to download into ",
        .uv_managed_dir(),
        ".",
        call. = FALSE,
        class = "projr_uv_unavailable"
      )
    }
  } else {
    .cli_info("{message}")
  }
  invisible(dirs)
}

.uv_candidates <- function() {
  configured <- Sys.getenv("PROJR_UV")
  home <- path.expand("~")
  c(
    if (nzchar(configured)) configured,
    unname(Sys.which("uv")),
    file.path(home, ".local", "bin", .uv_exe_name()),
    file.path(home, ".cargo", "bin", .uv_exe_name()),
    .uv_managed_path()
  )
}

# Whether `path` runs as uv. Returns the version string or NULL.
.uv_version <- function(path) {
  if (!nzchar(path) || !file.exists(path)) {
    return(NULL)
  }
  out <- tryCatch(
    processx::run(path, "--version", error_on_status = FALSE, timeout = 30),
    error = function(e) NULL
  )
  if (is.null(out) || !identical(out$status, 0L)) {
    return(NULL)
  }
  version <- trimws(out$stdout)
  if (!grepl("^uv ", version)) {
    return(NULL)
  }
  version
}

# The first working uv, or NULL.
.uv_find <- function() {
  configured <- Sys.getenv("PROJR_UV")
  if (nzchar(configured) && is.null(.uv_version(configured))) {
    stop(
      "PROJR_UV is set to '",
      configured,
      "', which is not a working uv ",
      "executable. Fix or unset PROJR_UV.",
      call. = FALSE,
      class = "projr_uv_unavailable"
    )
  }
  for (path in unique(.uv_candidates())) {
    if (!is.null(.uv_version(path))) {
      return(normalizePath(path, winslash = "/", mustWork = TRUE))
    }
  }
  NULL
}

# A working uv, installing it into projr's cache if allowed.
# `reason` completes "uv is needed to ...".
.uv_ensure <- function(reason = "run projr's Python helpers") {
  found <- .uv_find()
  if (!is.null(found)) {
    return(found)
  }
  if (
    !is.null(.build_user_state$current) ||
      !is.null(getOption("projr.reproduce.session"))
  ) {
    stop(
      .uv_missing_message(reason),
      call. = FALSE,
      class = "projr_uv_unavailable"
    )
  }
  if (.is_env_var_true("PROJR_AUTO_INSTALL")) {
    return(.uv_install())
  }
  if (.is_interactive_and_not_test()) {
    choice <- utils::menu(
      c("Yes", "No"),
      title = paste0(
        "uv is needed to ",
        reason,
        ", and it was not found.\n",
        "Download it from GitHub (astral-sh/uv releases) into ",
        .uv_managed_dir(),
        "?\n",
        "uv keeps the Python and packages it downloads there too. ",
        "This needs no administrator rights and does not change your PATH."
      )
    )
    if (identical(choice, 1L)) {
      return(.uv_install())
    }
  }
  stop(
    .uv_missing_message(reason),
    call. = FALSE,
    class = "projr_uv_unavailable"
  )
}

.uv_missing_message <- function(reason) {
  paste0(
    "uv is needed to ",
    reason,
    ", and it was not found.\n",
    "Install it in one of these ways:\n",
    "  * from R: projr_uv_install()\n",
    "  * set PROJR_AUTO_INSTALL=TRUE to let projr install it when needed\n",
    "  * see https://docs.astral.sh/uv/getting-started/installation/\n",
    "Or set PROJR_UV to the path of an existing uv executable."
  )
}

.uv_script_args <- function(path) {
  result <- processx::run(
    path,
    c("run", "--no-config", "--help"),
    wd = tempdir(),
    error_on_status = FALSE,
    timeout = 30
  )
  if (
    result$status != 0L ||
      !grepl("(^|[[:space:]])--script([[:space:]=]|$)", result$stdout)
  ) {
    stop(
      "Update uv at '",
      path,
      "' to a version that supports uv run --script and --no-config. ",
      "Alternatively, set PROJR_PYTHON to a Python with huggingface_hub and hf_xet.",
      call. = FALSE,
      class = "projr_uv_unavailable"
    )
  }
  c("run", "--quiet", "--no-config", "--script")
}

# GitHub release asset for this platform.
.uv_asset <- function(
  sysname = Sys.info()[["sysname"]],
  machine = Sys.info()[["machine"]]
) {
  arch <- switch(
    tolower(machine),
    "x86_64" = ,
    "amd64" = ,
    "x86-64" = ,
    "x64" = "x86_64",
    "arm64" = ,
    "aarch64" = "aarch64",
    NULL
  )
  target <- switch(
    sysname,
    "Linux" = "unknown-linux-gnu",
    "Darwin" = "apple-darwin",
    "Windows" = "pc-windows-msvc",
    NULL
  )
  if (is.null(arch) || is.null(target)) {
    stop(
      "projr cannot install uv for ",
      sysname,
      " (",
      machine,
      "). ",
      "Install it yourself (https://docs.astral.sh/uv/getting-started/",
      "installation/) and set PROJR_UV if it is not on the PATH.",
      call. = FALSE,
      class = "projr_uv_unavailable"
    )
  }
  ext <- if (identical(sysname, "Windows")) ".zip" else ".tar.gz"
  paste0("uv-", arch, "-", target, ext)
}

# The uv release projr installs by default, and the SHA-256 of each of its
# archives, recorded in projr itself (checked against both the release's
# `.sha256` files and GitHub's asset digests). To move to a newer release,
# update all three together.
.uv_pinned_version <- "0.13.10"
.uv_pinned_sha256 <- c(
  "uv-x86_64-unknown-linux-gnu.tar.gz" = "bf65ac1a0af10f92c522d91ac096c7c0a39657647b155577e7836c2cbbb4526c",
  "uv-aarch64-unknown-linux-gnu.tar.gz" = "14590f644805a6234ffe071154340669e38137f38e60aa9629690119704107d2",
  "uv-x86_64-apple-darwin.tar.gz" = "153e03197588204c04fc4c81cc4bafbfa4280222a385e4ee36a87aeec0ae63b4",
  "uv-aarch64-apple-darwin.tar.gz" = "e419bf07533bdbf48795fc793601c834dd79db57a8c49ce8e25cfe3a8639958d",
  "uv-x86_64-pc-windows-msvc.zip" = "297b3881fe1adfb922becc2c1613202abb41dc83ea5ff43d472aa087ca1f8683",
  "uv-aarch64-pc-windows-msvc.zip" = "f223bcd3fa010174ffeeb885cc1d5334bb81388640c65baa5b8b42b47017337e"
)

.uv_requested_version <- function() {
  version <- Sys.getenv("PROJR_UV_VERSION")
  if (nzchar(version)) version else .uv_pinned_version
}

.uv_release_url <- function(asset, version = .uv_requested_version()) {
  if (
    !grepl("^[a-zA-Z0-9][a-zA-Z0-9._-]*$", version, perl = TRUE) ||
      grepl("[[:cntrl:]]", version)
  ) {
    stop("PROJR_UV_VERSION must be one uv release tag.", call. = FALSE)
  }
  paste0(
    "https://github.com/astral-sh/uv/releases/download/",
    version,
    "/",
    asset
  )
}

.uv_download <- function(url, dest) {
  tryCatch(
    .download_file(url, dest),
    error = function(e) {
      stop(
        "Could not download ",
        basename(dest),
        ": ",
        conditionMessage(e),
        call. = FALSE,
        class = "projr_uv_unavailable"
      )
    }
  )
  invisible(dest)
}

#' Install uv for projr
#'
#' Downloads the uv release archive for this platform from GitHub
#' (astral-sh/uv), verifies it against the SHA-256 checksum recorded in projr,
#' and
#' keeps only the `uv` executable in projr's cache directory
#' (`tools::R_user_dir("projr", "cache")`). No administrator rights are
#' needed and the `PATH` is not changed; delete that directory to remove it.
#'
#' projr uses uv to run its Python helpers, such as the one for Hugging Face
#' repositories: uv provides a suitable Python and the helper's packages,
#' kept under the same directory unless `UV_CACHE_DIR` or
#' `UV_PYTHON_INSTALL_DIR` is set, so no Python setup is needed. projr uses an existing uv first
#' (`PROJR_UV`, the `PATH`, or the standalone installer's location) and only
#' calls this when none is found, after asking (or automatically when
#' `PROJR_AUTO_INSTALL=TRUE`).
#'
#' projr installs uv 0.13.10 by default. Set `PROJR_UV_VERSION` (for example
#' `"0.13.12"`) to install another release; its archive is then checked only
#' against the checksum published beside it.
#'
#' @param overwrite Logical. Replace a uv that projr installed before.
#'   Default `FALSE`.
#'
#' @return The path to the uv executable, invisibly.
#' @export
#' @examples
#' \dontrun{
#' # Downloads uv from GitHub
#' projr_uv_install()
#' }
projr_uv_install <- function(overwrite = FALSE) {
  .assert_flag(overwrite)
  path <- .uv_managed_path()
  if (!overwrite && !is.null(.uv_version(path))) {
    .cli_info("uv is already installed at {path}")
    return(invisible(path))
  }
  invisible(.uv_install())
}

.uv_install <- function() {
  asset <- .uv_asset()
  url <- .uv_release_url(asset)
  tmp <- .dir_create_private("projr-uv-", tempdir())
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  .cli_info("Downloading {asset}")
  archive <- file.path(tmp, asset)
  .uv_download(url, archive)
  if (identical(.uv_requested_version(), .uv_pinned_version)) {
    expected <- .uv_pinned_sha256[[asset]]
  } else {
    .cli_info(
      "PROJR_UV_VERSION selects another release than projr's pinned one; checking its archive only against the checksum published with it."
    )
    checksum <- file.path(tmp, paste0(asset, ".sha256"))
    .uv_download(paste0(url, ".sha256"), checksum)
    expected <- .uv_checksum_read(checksum)
  }
  .uv_verify(archive, expected, asset)

  unpacked <- file.path(tmp, "unpacked")
  if (grepl("\\.zip$", asset)) {
    .unzip_remote(archive, unpacked)
  } else {
    utils::untar(archive, exdir = unpacked)
  }
  exe <- list.files(
    unpacked,
    pattern = paste0("^", gsub(".", "\\.", .uv_exe_name(), fixed = TRUE), "$"),
    recursive = TRUE,
    full.names = TRUE
  )
  if (length(exe) != 1L) {
    stop(
      "The uv archive ",
      asset,
      " has no single ",
      .uv_exe_name(),
      ".",
      call. = FALSE,
      class = "projr_uv_unavailable"
    )
  }

  dir <- .uv_managed_dir()
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  dest <- .uv_managed_path()
  staged <- tempfile(
    ".uv-",
    tmpdir = dir,
    fileext = if (.is_windows()) ".exe" else ""
  )
  on.exit(unlink(staged, expand = FALSE), add = TRUE)
  if (!file.copy(exe, staged)) {
    stop(
      "Could not write ",
      staged,
      call. = FALSE,
      class = "projr_uv_unavailable"
    )
  }
  Sys.chmod(staged, "755")
  version <- .uv_version(staged)
  if (is.null(version)) {
    stop(
      "The downloaded uv does not run on this system.",
      call. = FALSE,
      class = "projr_uv_unavailable"
    )
  }
  fs::file_move(staged, dest)
  .cli_success("Installed {version} at {dest}")
  dest
}

# The hash in a published `<asset>.sha256` file ("<hex>  <name>" or
# "<hex> *<name>").
.uv_checksum_read <- function(checksum) {
  tolower(strsplit(
    trimws(readLines(checksum, warn = FALSE)[1]),
    "[[:space:]]+"
  )[[1]][1])
}

# Compare the archive's SHA-256 with the expected one.
.uv_verify <- function(archive, expected, asset) {
  actual <- digest::digest(file = archive, algo = "sha256")
  if (
    !is.character(expected) ||
      length(expected) != 1L ||
      !grepl("^[0-9a-f]{64}$", expected) ||
      !identical(actual, expected)
  ) {
    stop(
      "The SHA-256 of ",
      asset,
      " does not match its expected checksum; ",
      "nothing was installed.",
      call. = FALSE,
      class = "projr_uv_unavailable"
    )
  }
  invisible(TRUE)
}
