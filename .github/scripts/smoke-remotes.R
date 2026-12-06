#!/usr/bin/env Rscript
# Smoke tests for live remote backends (S3/MinIO, Hugging Face, Zenodo sandbox).
# Usage: Rscript .github/scripts/smoke-remotes.R <s3|hf|zenodo>
# See .github/live-remotes.md for required environment variables and manual steps.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L || !args[[1L]] %in% c("s3", "hf", "zenodo")) {
  stop("Usage: Rscript .github/scripts/smoke-remotes.R <s3|hf|zenodo>", call. = FALSE)
}
backend <- args[[1L]]

if (file.exists("DESCRIPTION") && requireNamespace("pkgload", quietly = TRUE)) {
  pkgload::load_all(quiet = TRUE)
} else {
  library(projr)
}

run_id <- paste0("smoke-", substr(uuid::UUIDgenerate(), 1L, 8L))
payload <- paste("projr smoke payload", run_id)
project <- tempfile(paste0("projr-", backend, "-smoke-"))
dir.create(project, recursive = TRUE)
on.exit(unlink(project, recursive = TRUE), add = TRUE)

old_wd <- setwd(project)
on.exit(setwd(old_wd), add = TRUE)

dir.create("_raw_data", showWarnings = FALSE)
writeLines(payload, file.path("_raw_data", "sample.txt"))
writeLines(
  c(
    "directories:",
    "  raw-data:",
    "    path: _raw_data",
    "  output:",
    "    path: _output",
    "build:",
    "  scripts: []",
    "  git: false"
  ),
  "_projr.yml"
)

verify_restore <- function(dest_name) {
  unlink("_raw_data", recursive = TRUE)
  stopifnot(!dir.exists("_raw_data"))
  projr_restore(destination = dest_name)
  restored <- readLines(file.path("_raw_data", "sample.txt"))
  if (!identical(restored, payload)) {
    stop(
      sprintf("Round-trip mismatch: expected %s, got %s", payload, paste(restored, collapse = "\n")),
      call. = FALSE
    )
  }
  message("PASS [", backend, "]: built, uploaded, deleted local _raw_data/, restored, and matched payload (", run_id, ").")
}

if (backend == "s3") {
  endpoint <- Sys.getenv("AWS_ENDPOINT_URL", "http://127.0.0.1:9000")
  bucket <- Sys.getenv("PROJR_SMOKE_S3_BUCKET", "projr-smoke")
  region <- Sys.getenv("AWS_REGION", "us-east-1")
  projr_yml_dest_add_s3(
    title = "smoke-s3",
    content = "raw-data",
    bucket = bucket,
    prefix = run_id,
    endpoint = endpoint,
    region = region,
    path_style = TRUE
  )
  projr_build_patch(paste("s3 smoke", run_id), project = project)
  verify_restore("smoke-s3")
} else if (backend == "hf") {
  repo <- Sys.getenv("PROJR_SMOKE_HF_REPO", "")
  token <- Sys.getenv("HF_TOKEN", "")
  if (!nzchar(repo) || !nzchar(token)) {
    stop("Set PROJR_SMOKE_HF_REPO (e.g. 'owner/projr-smoke') and HF_TOKEN.", call. = FALSE)
  }
  projr_yml_dest_add_hf(
    title = "smoke-hf",
    content = "raw-data",
    repo = repo,
    repo_type = Sys.getenv("PROJR_SMOKE_HF_TYPE", "dataset"),
    prefix = run_id
  )
  projr_build_patch(paste("hf smoke", run_id), project = project)
  verify_restore("smoke-hf")
} else if (backend == "zenodo") {
  api <- Sys.getenv("PROJR_ZENODO_API", "https://sandbox.zenodo.org/api")
  if (grepl("^https://zenodo\\.org", api) && !identical(Sys.getenv("PROJR_SMOKE_ALLOW_PROD"), "true")) {
    stop("Refusing to run smoke test against production zenodo.org; use sandbox.zenodo.org.", call. = FALSE)
  }
  Sys.setenv(PROJR_ZENODO_API = api)
  token <- Sys.getenv("ZENODO_TOKEN", "")
  concept <- Sys.getenv("PROJR_SMOKE_ZENODO_CONCEPT", "")
  if (!nzchar(token) || !nzchar(concept)) {
    stop("Set ZENODO_TOKEN and PROJR_SMOKE_ZENODO_CONCEPT (a published sandbox concept ID).", call. = FALSE)
  }
  yml <- yaml::read_yaml("_projr.yml")
  yml$remotes$zenodo <- list(
    "smoke-zenodo" = list(concept = as.integer(concept), prefix = run_id)
  )
  yml$build$dest <- list("smoke-zenodo" = list(content = "raw-data"))
  yaml::write_yaml(yml, "_projr.yml")
  projr_build_patch(paste("zenodo smoke", run_id), project = project)
  message(
    "PASS [zenodo]: uploaded draft with prefix '", run_id, "' to ", api,
    " (concept ", concept, "). Inspect/discard the draft in the Zenodo Sandbox UI."
  )
}
