test_that("named GitHub token environment variables follow GITHUB_PAT_<NAME>", {
  skip_if(.is_test_select())
  expect_identical(.auth_github_token_env_name("lab-bot"), "GITHUB_PAT_LAB_BOT")
  expect_identical(
    .auth_github_token_env_name("SATVILab.ci"),
    "GITHUB_PAT_SATVILAB_CI"
  )
})

test_that("a remote's named token comes before the usual GitHub token chain", {
  skip_if(.is_test_select())
  local_mocked_bindings(
    .auth_get_github_pat_find_gitcreds = function(api_url = NULL, name = NULL) {
      if (identical(name, "stored-bot")) "tok-stored" else ""
    }
  )
  withr::local_envvar(
    GITHUB_PAT = "tok-default",
    GITHUB_PAT_ENV_BOT = "tok-env",
    GITHUB_PAT_STORED_BOT = NA
  )
  expect_identical(
    .auth_get_github_pat_find(use_gh_if_available = FALSE),
    "tok-default"
  )
  expect_identical(
    .with_github_token(
      "env-bot",
      .auth_get_github_pat_find(use_gh_if_available = FALSE)
    ),
    "tok-env"
  )
  expect_identical(
    .with_github_token(
      "stored-bot",
      .auth_get_github_pat_find(use_gh_if_available = FALSE)
    ),
    "tok-stored"
  )
  # A name with no token falls back to the usual chain.
  expect_identical(
    .with_github_token(
      "missing",
      .auth_get_github_pat_find(use_gh_if_available = FALSE)
    ),
    "tok-default"
  )
  # The scope ends with the call.
  expect_null(getOption("projr.github.token_name"))
})

test_that("named tokens are looked up as https://<name>@<host> without gitcreds' cache", {
  skip_if(.is_test_select())
  calls <- list()
  local_mocked_bindings(
    gitcreds_get = function(url, use_cache = TRUE, set_cache = TRUE) {
      calls[[length(calls) + 1L]] <<- list(url = url, cache = use_cache)
      list(password = "tok")
    },
    .package = "gitcreds"
  )
  .auth_get_github_pat_find_gitcreds(name = "lab-bot")
  .auth_get_github_pat_find_gitcreds(
    "https://ghe.example.org/api/v3",
    name = "lab-bot"
  )
  .auth_get_github_pat_find_gitcreds()
  expect_identical(calls[[1]]$url, "https://lab-bot@github.com")
  expect_false(calls[[1]]$cache)
  expect_identical(calls[[2]]$url, "https://lab-bot@ghe.example.org")
  expect_identical(calls[[3]]$url, "https://github.com")
  expect_true(calls[[3]]$cache)
})

test_that("GitHub remotes accept a token name but not a token", {
  skip_if(.is_test_select())
  withr::local_dir(withr::local_tempdir())
  writeLines("0.0.1", "VERSION")
  write <- function(token) {
    yaml::write_yaml(
      list(
        directories = list(),
        remotes = list(
          github = list(archive = list(tag = "archive", token = token))
        )
      ),
      "_projr.yml"
    )
  }
  write("lab-bot")
  expect_true(projr_yml_check())
  for (secret in c("ghp_abc", "github_pat_abc", "gho_abc")) {
    write(secret)
    expect_error(projr_yml_check(), "looks like a token")
  }
})

test_that("publishing and reading scope the remote's token name", {
  skip_if(.is_test_select())
  seen <- .with_remote_target(
    "github",
    list(repo = "o/r", token = "lab-bot"),
    getOption("projr.github.token_name")
  )
  expect_identical(seen, "lab-bot")
  expect_null(getOption("projr.github.token_name"))
  expect_identical(
    .with_github_repo("o/r", getOption("projr.github.token_name"), token = "x"),
    "x"
  )
})

test_that("projr_init_github stores a missing named token interactively", {
  skip_if(.is_test_select())
  stored <- list()
  local_mocked_bindings(
    .auth_github_named_token = function(name, api_url = NULL) "",
    .is_interactive_and_not_test = function() TRUE,
    .init_github_token_read = function(prompt) "typed-token",
    .init_github_token_login = function(token) "someone",
    .init_github_token_can_push = function(token, repo) TRUE,
    .auth_github_store_token = function(token, name = NULL, api_url = NULL) {
      stored[[name %||% "default"]] <<- token
    }
  )
  row <- .init_github_token_remote("archive", "lab-bot", "o/r") |>
    suppressMessages()
  expect_identical(stored, list("lab-bot" = "typed-token"))
  expect_true(row$writable)
  expect_identical(row$account, "someone")
})

test_that("projr_init_github only reports a missing named token when not interactive", {
  skip_if(.is_test_select())
  local_mocked_bindings(
    .auth_github_named_token = function(name, api_url = NULL) "",
    .auth_github_store_token = function(...) stop("should not store")
  )
  expect_message(
    row <- .init_github_token_remote("archive", "lab-bot", "o/r"),
    "GITHUB_PAT_LAB_BOT"
  )
  expect_false(row$writable)
})

test_that("a stored named token round-trips through git's credential store", {
  skip_if(.is_test_select())
  skip_if(.is_test_cran())
  skip_if(!nzchar(Sys.which("git")), "git is not available")
  home <- withr::local_tempdir()
  # Outside any repository, so no repository config applies either.
  withr::local_dir(home)
  # A throwaway global config with the plain-text store helper, and no system
  # config, so no real credential manager is involved.
  withr::local_envvar(
    HOME = home,
    USERPROFILE = home,
    GIT_CONFIG_GLOBAL = file.path(home, ".gitconfig"),
    GIT_CONFIG_NOSYSTEM = "1",
    GITHUB_PAT_LAB_BOT = NA
  )
  system2("git", c("config", "--global", "credential.helper", "store"))
  # setup.R mocks gitcreds_get() for the whole session; ask git directly here.
  withr::local_envvar(GIT_TERMINAL_PROMPT = "0")
  local_mocked_bindings(
    gitcreds_get = function(url, ...) {
      out <- suppressWarnings(system2(
        "git",
        c("credential", "fill"),
        input = c(paste0("url=", url), ""),
        stdout = TRUE,
        stderr = FALSE
      ))
      password <- sub("^password=", "", grep("^password=", out, value = TRUE))
      if (!length(password)) {
        stop("no credentials")
      }
      list(password = password)
    },
    .package = "gitcreds"
  )
  .auth_github_store_token("fake-token-123", name = "lab-bot")
  expect_identical(.auth_github_named_token("lab-bot"), "fake-token-123")
  expect_identical(.auth_github_named_token("other-bot"), "")
})
