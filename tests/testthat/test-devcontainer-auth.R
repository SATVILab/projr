test_that("projr_devcontainer_auth_forward adds localEnv entries without secrets", {
  root <- withr::local_tempdir()
  dc_dir <- file.path(root, ".devcontainer")
  dir.create(dc_dir, recursive = TRUE)
  dc_path <- file.path(dc_dir, "devcontainer.json")
  jsonlite::write_json(
    list(
      image = "rocker/r-ver:4.4.0",
      remoteEnv = list(EXISTING_VAR = "keep-me")
    ),
    dc_path,
    auto_unbox = TRUE,
    pretty = TRUE
  )

  out <- projr_devcontainer_auth_forward(
    tokens = c("github", "hf", "zenodo"),
    project = root
  )
  expect_identical(as.character(out), as.character(fs::path_abs(dc_path)))

  cfg <- jsonlite::read_json(dc_path)
  expect_identical(cfg$remoteEnv$EXISTING_VAR, "keep-me")
  expect_identical(cfg$remoteEnv$GH_TOKEN, "${localEnv:GH_TOKEN}")
  expect_identical(cfg$remoteEnv$GITHUB_PAT, "${localEnv:GITHUB_PAT}")
  expect_identical(cfg$remoteEnv$HF_TOKEN, "${localEnv:HF_TOKEN}")
  expect_identical(cfg$remoteEnv$HF_PAT, "${localEnv:HF_PAT}")
  expect_identical(cfg$remoteEnv$ZENODO_TOKEN, "${localEnv:ZENODO_TOKEN}")
})

test_that("projr_devcontainer_auth_forward supports suffixed and explicit env var names", {
  root <- withr::local_tempdir()
  dc_dir <- file.path(root, ".devcontainer")
  dir.create(dc_dir, recursive = TRUE)
  dc_path <- file.path(dc_dir, "devcontainer.json")
  jsonlite::write_json(
    list(image = "rocker/r-ver:4.4.0"),
    dc_path,
    auto_unbox = TRUE,
    pretty = TRUE
  )

  projr_devcontainer_auth_forward(
    tokens = c("hf", "ZENODO_TOKEN_CUSTOM"),
    suffix = "projr",
    project = root
  )
  cfg <- jsonlite::read_json(dc_path)
  expect_identical(cfg$remoteEnv$HF_TOKEN_PROJR, "${localEnv:HF_TOKEN_PROJR}")
  expect_identical(cfg$remoteEnv$HF_PAT_PROJR, "${localEnv:HF_PAT_PROJR}")
  expect_identical(
    cfg$remoteEnv$ZENODO_TOKEN_CUSTOM,
    "${localEnv:ZENODO_TOKEN_CUSTOM}"
  )

  # overwrite = FALSE preserves existing entry
  cfg$remoteEnv$ZENODO_TOKEN_CUSTOM <- "custom-val"
  jsonlite::write_json(cfg, dc_path, auto_unbox = TRUE, pretty = TRUE)
  projr_devcontainer_auth_forward(
    tokens = "ZENODO_TOKEN_CUSTOM",
    overwrite = FALSE,
    project = root
  )
  cfg2 <- jsonlite::read_json(dc_path)
  expect_identical(cfg2$remoteEnv$ZENODO_TOKEN_CUSTOM, "custom-val")

  expect_error(
    projr_devcontainer_auth_forward(tokens = "BAD-NAME!", project = root),
    "Invalid environment variable name"
  )
})
