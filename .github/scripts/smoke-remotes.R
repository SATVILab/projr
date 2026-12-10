#!/usr/bin/env Rscript
# Usage: Rscript --vanilla .github/scripts/smoke-remotes.R <s3|hf|zenodo> [tier]
# See .github/live-remotes.md for setup and cleanup.

run <- function(args) {
  tiers <- c("smoke", "standard", "comprehensive")
  if (
    !length(args) ||
      length(args) > 2L ||
      !args[[1L]] %in% c("s3", "hf", "zenodo") ||
      (length(args) == 2L && !args[[2L]] %in% tiers)
  ) {
    stop(
      "Usage: Rscript --vanilla .github/scripts/smoke-remotes.R ",
      "<s3|hf|zenodo> [smoke|standard|comprehensive]",
      call. = FALSE
    )
  }
  backend <- args[[1L]]
  tier <- if (length(args) == 2L) args[[2L]] else "smoke"
  if (backend == "zenodo" && tier != "smoke") {
    message("Zenodo Sandbox runs the smoke tier for requested tier ", tier, ".")
    tier <- "smoke"
  }
  Sys.unsetenv(c("PROJR_PROFILE", "PROJR_RUN_CONFIG"))
  Sys.setenv(PROJR_AUTO_INSTALL = "false")

  if (
    file.exists("DESCRIPTION") && requireNamespace("pkgload", quietly = TRUE)
  ) {
    pkgload::load_all(quiet = TRUE)
  } else {
    library(projr)
  }

  run_id <- paste0("smoke-", uuid::UUIDgenerate())
  destination <- paste0("smoke-", backend)
  project <- tempfile(paste0("projr-", backend, "-"))
  dir.create(project)
  old_wd <- setwd(project)
  on.exit(
    {
      setwd(old_wd)
      unlink(project, recursive = TRUE)
    },
    add = TRUE
  )

  raw_dir <- "_raw_data"
  sample_file <- file.path(raw_dir, "sample.txt")
  dir.create(raw_dir)
  writeLines(
    c(
      "directories:",
      "  raw-data:",
      "    path: _raw_data",
      "build:",
      "  scripts: []",
      "  git: false",
      "settings:",
      "  cache-content: false"
    ),
    "_projr.yml"
  )

  if (backend == "s3") {
    endpoint <- Sys.getenv("PROJR_SMOKE_S3_ENDPOINT", "http://127.0.0.1:9000")
    if (
      !grepl(
        "^https?://(127\\.0\\.0\\.1|localhost|\\[::1\\])(:[0-9]+)?/?$",
        endpoint
      )
    ) {
      stop(
        "Set PROJR_SMOKE_S3_ENDPOINT to the loopback address of a scratch S3 server.",
        call. = FALSE
      )
    }
    Sys.unsetenv(grep("^(AWS_|PROJR_AWS)", names(Sys.getenv()), value = TRUE))
    Sys.setenv(
      AWS_ACCESS_KEY_ID = "projrsmoke",
      AWS_SECRET_ACCESS_KEY = "projrsmoke-secret",
      AWS_CONFIG_FILE = file.path(project, "aws-config"),
      AWS_SHARED_CREDENTIALS_FILE = file.path(project, "aws-credentials"),
      AWS_EC2_METADATA_DISABLED = "true"
    )
    bucket <- Sys.getenv("PROJR_SMOKE_S3_BUCKET", "projr-smoke")
    message("S3 scratch prefix ", bucket, "/", run_id, " on ", endpoint)
    projr_yml_dest_add_s3(
      title = destination,
      content = "raw-data",
      bucket = bucket,
      prefix = run_id,
      endpoint = endpoint,
      region = "us-east-1",
      path_style = TRUE,
      structure = "archive"
    )
  } else if (backend == "hf") {
    repo <- Sys.getenv("PROJR_SMOKE_HF_REPO")
    if (
      !grepl("^[^/[:space:]]+/[^/[:space:]]+$", repo) ||
        !nzchar(Sys.getenv("HF_TOKEN"))
    ) {
      stop(
        "Set PROJR_SMOKE_HF_REPO to a scratch dataset repo (owner/name) and set HF_TOKEN.",
        call. = FALSE
      )
    }
    Sys.setenv(HF_ENDPOINT = "https://huggingface.co")
    message(
      "Hugging Face scratch path https://huggingface.co/datasets/",
      repo,
      "/tree/main/",
      run_id
    )
    projr_yml_dest_add_hf(
      title = destination,
      content = "raw-data",
      repo = repo,
      repo_type = "dataset",
      prefix = run_id,
      structure = "archive"
    )
  } else {
    draft <- zenodo_draft()
    config <- yaml::read_yaml("_projr.yml")
    config$remotes$zenodo <- setNames(
      list(list(draft = draft, prefix = run_id)),
      destination
    )
    config$build$dest <- setNames(list(list(content = "raw-data")), destination)
    yaml::write_yaml(config, "_projr.yml")
  }

  publish <- function(payload) {
    writeLines(payload, sample_file)
    projr_build_patch(paste(backend, tier, run_id), project = project)
    projr_version_get()
  }
  verify <- function(payload, version = NULL) {
    unlink(raw_dir, recursive = TRUE)
    stopifnot(!dir.exists(raw_dir))
    stopifnot(projr_restore(destination = destination, version = version))
    stopifnot(identical(readLines(sample_file), payload))
  }

  first <- paste(run_id, "first payload")
  version <- publish(first)
  verify(first)
  message(
    "PASS [",
    backend,
    "/smoke] published ",
    version,
    " and restored the exact payload"
  )

  if (tier != "smoke") {
    second <- paste(run_id, "second payload")
    latest <- publish(second)
    stopifnot(!identical(version, latest))
    verify(first, version)
    verify(second)
    message(
      "PASS [",
      backend,
      "/standard] restored pinned ",
      version,
      " and current ",
      latest
    )
  }

  if (tier == "comprehensive") {
    local_edit <- "local edit"
    extra_file <- file.path(raw_dir, "local.txt")
    writeLines(local_edit, sample_file)
    writeLines(local_edit, extra_file)
    err <- tryCatch(projr_restore(destination = destination), error = identity)
    if (
      !inherits(err, "error") ||
        !grepl("Use clear = TRUE", conditionMessage(err), fixed = TRUE)
    ) {
      stop(
        "Expected restore to ask for clear = TRUE when local changes exist.",
        call. = FALSE
      )
    }
    stopifnot(identical(readLines(sample_file), local_edit))
    stopifnot(identical(readLines(extra_file), local_edit))
    stopifnot(projr_restore(destination = destination, clear = TRUE))
    stopifnot(
      identical(readLines(sample_file), second),
      !file.exists(extra_file)
    )
    message(
      "PASS [",
      backend,
      "/comprehensive] guarded local edits, then restored with clear = TRUE"
    )
  }
}

zenodo_draft <- function() {
  sandbox <- "https://sandbox.zenodo.org/api"
  if (
    !identical(sub("/+$", "", Sys.getenv("PROJR_ZENODO_API", sandbox)), sandbox)
  ) {
    stop(
      "The Zenodo smoke test requires PROJR_ZENODO_API to point to Zenodo Sandbox.",
      call. = FALSE
    )
  }
  token <- Sys.getenv("ZENODO_SANDBOX_TOKEN")
  if (!nzchar(token)) {
    stop(
      "Set ZENODO_SANDBOX_TOKEN to a token from your Zenodo Sandbox account.",
      call. = FALSE
    )
  }
  Sys.setenv(PROJR_ZENODO_API = sandbox, ZENODO_TOKEN = token)

  concept <- Sys.getenv("PROJR_SMOKE_ZENODO_CONCEPT")
  if (nzchar(concept)) {
    if (!grepl("^[0-9]+$", concept)) {
      stop(
        "Set PROJR_SMOKE_ZENODO_CONCEPT to a published numeric Sandbox concept ID.",
        call. = FALSE
      )
    }
    published <- projr:::.with_zen_read(
      projr:::.zen_deposition_find(paste0("concept-", concept), create = FALSE)
    )
    if (is.null(published)) {
      stop(
        "No published record found for Zenodo Sandbox concept ",
        concept,
        ".",
        call. = FALSE
      )
    }
    message(
      "Zenodo Sandbox read fixture ",
      concept,
      " resolved to record ",
      published$id
    )
  }

  response <- projr:::.zen_call(
    "POST",
    "deposit/depositions",
    "creating a new smoke test draft",
    body_json = structure(list(), names = character())
  )
  draft <- projr:::.gh_response_json(response)
  id <- as.character(draft$id)
  if (
    !identical(response$status, 201L) ||
      !isFALSE(draft$submitted) ||
      length(id) != 1L ||
      !grepl("^[0-9]+$", id)
  ) {
    stop(
      "Zenodo Sandbox did not return a new unpublished deposition.",
      call. = FALSE
    )
  }
  message(
    "Zenodo Sandbox draft ",
    id,
    " created. Review it at https://sandbox.zenodo.org/deposit/",
    id
  )
  id
}

run(commandArgs(trailingOnly = TRUE))
