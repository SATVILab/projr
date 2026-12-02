# projr_init_hf() with the helper seam mocked: `state` plays the Hub and the
# token store.
.test_init_hf_mock <- function(state, env = parent.frame()) {
  local_mocked_bindings(
    .hf_helper_check = function() invisible(TRUE),
    .hf_helper_command = function() list(command = "/cache/uv", args = "x"),
    .hf_helper_run = function(subcommand, args = list(), ...) {
      state$calls <- c(state$calls, subcommand)
      name <- args$token_name
      token <- state$stored[[name %||% ""]]
      switch(
        subcommand,
        whoami = {
          if (is.null(token)) {
            .hf_error("whoami", "LocalTokenNotFoundError", NULL, "no token")
          }
          list(name = "someone", source = paste0("stored:", name))
        },
        access = list(
          exists = args$repo %in% state$repos,
          write = isTRUE(state$write[[token %||% ""]])
        ),
        save = {
          state$stored[[name]] <- args$token
          list(token_name = name)
        },
        create = {
          state$repos <- c(state$repos, args$repo)
          state$created <- c(state$created, paste(args$repo, args$private))
          list(url = "x")
        },
        stop("unexpected ", subcommand)
      )
    },
    .env = env
  )
}

.test_init_hf_project <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  withr::local_dir(dir, .local_envir = env)
  writeLines("0.0.1", "VERSION")
  yaml::write_yaml(list(directories = list()), "_projr.yml")
}

test_that("projr_init_hf registers a remote and names its token after the namespace", {
  skip_if(.is_test_select())
  .test_init_hf_project()
  state <- new.env()
  state$stored <- list(lab = "tok-1")
  state$write <- list("tok-1" = TRUE)
  state$repos <- "lab/study"
  .test_init_hf_mock(state)

  out <- projr_init_hf(repo = "lab/study", title = "hub")
  yml <- yaml::read_yaml("_projr.yml")
  expect_identical(yml$remotes$hf$hub, list(repo = "lab/study", token = "lab"))
  expect_identical(out$writable, TRUE)
  expect_identical(out$token_source, "stored:lab")
  # Nothing is stored or created when everything already works.
  expect_false(any(c("save", "create") %in% state$calls))
  expect_false(any(grepl("tok-1", readLines("_projr.yml"))))

  # Running it again is harmless: it only checks.
  again <- projr_init_hf(title = "hub") |> suppressMessages()
  expect_identical(again$writable, TRUE)
  expect_false(any(c("save", "create") %in% state$calls))
})

test_that("projr_init_hf stops with instructions when not interactive", {
  skip_if(.is_test_select())
  .test_init_hf_project()
  state <- new.env()
  state$stored <- list()
  state$repos <- "lab/study"
  .test_init_hf_mock(state)
  expect_error(
    projr_init_hf(repo = "lab/study", token = "my-lab"),
    "HF_TOKEN_MY_LAB",
    class = "projr_hf_auth"
  )
  # A missing repository is not created without being asked.
  state$stored <- list("my-lab" = "tok-2")
  state$write <- list("tok-2" = TRUE)
  state$repos <- character()
  expect_error(projr_init_hf(), class = "projr_hf_not_found")
  expect_null(state$created)
})

test_that("projr_init_hf stores a new token and creates a private repository", {
  skip_if(.is_test_select())
  .test_init_hf_project()
  state <- new.env()
  state$stored <- list()
  state$write <- list("typed-token" = TRUE)
  state$repos <- character()
  .test_init_hf_mock(state)
  local_mocked_bindings(
    .is_interactive_and_not_test = function() TRUE,
    .hf_init_read_secret = function(prompt) "typed-token"
  )
  out <- projr_init_hf(repo = "lab/study", create = TRUE, dest = FALSE) |>
    suppressMessages()
  expect_identical(state$stored, list(lab = "typed-token"))
  expect_identical(state$created, "lab/study TRUE")
  expect_identical(out$title, "hf")
  # The token itself never reaches the configuration.
  expect_false(any(grepl("typed-token", readLines("_projr.yml"))))
})

test_that("projr_init_hf refuses a token that cannot write", {
  skip_if(.is_test_select())
  .test_init_hf_project()
  state <- new.env()
  state$stored <- list(lab = "read-only")
  state$write <- list("read-only" = FALSE)
  state$repos <- "lab/study"
  .test_init_hf_mock(state)
  expect_error(
    projr_init_hf(repo = "lab/study"),
    "cannot write",
    class = "projr_hf_auth"
  )
})

test_that("named token environment variables follow HF_TOKEN_<NAME>", {
  skip_if(.is_test_select())
  expect_identical(.hf_token_env_name("my-lab"), "HF_TOKEN_MY_LAB")
  expect_identical(.hf_token_env_name("SATVILab.bot"), "HF_TOKEN_SATVILAB_BOT")
})
