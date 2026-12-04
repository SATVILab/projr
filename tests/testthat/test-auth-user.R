test_that("projr_auth_gh, projr_auth_hf, and projr_auth_zenodo store protected token files", {
  auth_dir <- withr::local_tempdir()
  withr::local_options(list(
    projr.auth.dir = auth_dir,
    projr.auth.use_keyring = FALSE
  ))
  withr::local_envvar(c(
    GITHUB_PAT = "",
    GH_TOKEN = "",
    GITHUB_TOKEN = "",
    HF_TOKEN = "",
    HF_PAT = "",
    ZENODO_TOKEN = ""
  ))

  res_gh <- projr_auth_gh(
    token = "ghp_test_token_123",
    store = "file",
    verify = FALSE
  )
  expect_identical(res_gh$service, "github")
  expect_identical(res_gh$env_var, "GITHUB_PAT")
  expect_identical(res_gh$store, "file")
  expect_identical(Sys.getenv("GITHUB_PAT"), "ghp_test_token_123")
  expect_true(file.exists(file.path(auth_dir, "github.token")))

  res_hf <- projr_auth_hf(token = "hf_test_token_456", store = "file")
  expect_identical(res_hf$env_var, "HF_TOKEN")
  expect_identical(Sys.getenv("HF_TOKEN"), "hf_test_token_456")
  expect_identical(Sys.getenv("HF_PAT"), "hf_test_token_456")
  expect_true(file.exists(file.path(auth_dir, "huggingface.token")))

  res_zen <- projr_auth_zenodo(token = "zen_test_token_789", store = "file")
  expect_identical(res_zen$env_var, "ZENODO_TOKEN")
  expect_identical(Sys.getenv("ZENODO_TOKEN"), "zen_test_token_789")
  expect_true(file.exists(file.path(auth_dir, "zenodo.token")))

  if (!identical(.Platform$OS.type, "windows")) {
    mode_zen <- as.character(
      file.info(file.path(auth_dir, "zenodo.token"))$mode
    )
    expect_identical(mode_zen, "600")
  }

  # Lookup works from stored files even after env vars are cleared
  withr::local_envvar(c(
    GITHUB_PAT = "",
    GH_TOKEN = "",
    GITHUB_TOKEN = "",
    HF_TOKEN = "",
    HF_PAT = "",
    ZENODO_TOKEN = ""
  ))
  expect_identical(.auth_get_zenodo_token(), "zen_test_token_789")
  expect_identical(.auth_get_hf_token(), "hf_test_token_456")
  expect_identical(.zenodo_token(), "zen_test_token_789")

  status <- projr_auth_status()
  expect_identical(status$service, c("github", "hf", "zenodo"))
  expect_true(all(status$available))
})

test_that("suffixed projr_auth_* tokens coexist with default tokens", {
  auth_dir <- withr::local_tempdir()
  withr::local_options(list(
    projr.auth.dir = auth_dir,
    projr.auth.use_keyring = FALSE
  ))
  withr::local_envvar(c(
    HF_TOKEN = "",
    HF_PAT = "",
    HF_TOKEN_PROJR = "",
    HF_PAT_PROJR = "",
    ZENODO_TOKEN_LAB = "",
    GITHUB_PAT_MYPROJ = ""
  ))

  projr_auth_hf(token = "hf_default", store = "file")
  projr_auth_hf(token = "hf_scoped", suffix = "projr", store = "file")
  projr_auth_zenodo(token = "zen_lab", suffix = "lab", store = "file")
  projr_auth_gh(
    token = "gh_myproj",
    suffix = "myproj",
    store = "file",
    verify = FALSE
  )

  expect_identical(Sys.getenv("HF_TOKEN"), "hf_default")
  expect_identical(Sys.getenv("HF_TOKEN_PROJR"), "hf_scoped")
  expect_identical(Sys.getenv("ZENODO_TOKEN_LAB"), "zen_lab")
  expect_identical(Sys.getenv("GITHUB_PAT_MYPROJ"), "gh_myproj")

  withr::local_envvar(c(
    HF_TOKEN_PROJR = "",
    HF_PAT_PROJR = "",
    ZENODO_TOKEN_LAB = "",
    GITHUB_PAT_MYPROJ = ""
  ))
  expect_identical(.auth_get_hf_token("projr"), "hf_scoped")
  expect_identical(.zenodo_token("lab"), "zen_lab")
  expect_identical(.auth_github_named_token("myproj"), "gh_myproj")

  st <- projr_auth_status(suffix = "projr")
  expect_identical(
    st$env_var,
    c("GITHUB_PAT_PROJR", "HF_TOKEN_PROJR", "ZENODO_TOKEN_PROJR")
  )
  expect_identical(st$available[st$service == "hf"], TRUE)
  expect_identical(st$source[st$service == "hf"], "file")
})

test_that("projr_auth_* rejects invalid tokens and suffixes", {
  auth_dir <- withr::local_tempdir()
  withr::local_options(list(
    projr.auth.dir = auth_dir,
    projr.auth.use_keyring = FALSE
  ))

  expect_error(
    projr_auth_zenodo(token = "has space", store = "file"),
    "whitespace"
  )
  expect_error(projr_auth_zenodo(token = "", store = "file"), "non-empty")
  expect_error(
    projr_auth_hf(token = "ok", suffix = "bad suffix!", store = "file"),
    "Invalid token suffix"
  )
})
