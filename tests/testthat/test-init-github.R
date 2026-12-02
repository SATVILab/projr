test_that("GitHub initialization skips disabled, missing and already linked repositories", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  project <- .test_setup_project(git = FALSE)
  usethis::with_project(project, {
    expect_false(.init_github(FALSE, NULL, NULL, FALSE))
    expect_false(.init_github(TRUE, NULL, NULL, FALSE))

    .git_init()
    gert::git_remote_add("https://github.com/test/repo.git", "origin")
    expect_false(.init_github(TRUE, NULL, NULL, FALSE))
    expect_null(.init_git_github(username = NULL, public = FALSE))
    expect_identical(gert::git_remote_list()$name, "origin")
  })
})

test_that(".init_git_github stops before creating a repository when authentication fails", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  project <- .test_setup_project()
  testthat::local_mocked_bindings(
    .git_gh_check_auth = function(...) FALSE,
    .init_github_impl = function(...) {
      testthat::fail("Attempted to create a repository")
    }
  )
  usethis::with_project(project, {
    expect_error(.init_git_github(username = NULL, public = FALSE), "^$")
  })
})

# Repository creation against a mocked GitHub API. The mocked response points
# the clone URL at a local bare repository, so the remote and push are real.
.test_github_create_mock <- function(env = parent.frame(), status = 201L) {
  bare <- tempfile("projr-bare-")
  gert::git_init(bare, bare = TRUE)
  withr::defer(unlink(bare, recursive = TRUE), envir = env)
  calls <- new.env()
  calls$requests <- list()
  testthat::local_mocked_bindings(
    .auth_get_github_pat_find = function(...) "fixture-token",
    .gh_repo_check_exists_httr = function(owner, repo, ...) FALSE,
    .gh_api_post = function(url, body, token) {
      calls$requests <- c(
        calls$requests,
        list(list(url = url, body = body, token = token))
      )
      if (status != 201L) {
        return(list(
          status = status,
          body = list(
            message = "Repository creation failed.",
            errors = list(list(message = "name already exists on this account"))
          )
        ))
      }
      list(
        status = 201L,
        body = list(
          html_url = paste0("https://github.com/fixture/", body$name),
          clone_url = bare
        )
      )
    },
    .env = env
  )
  calls$bare <- bare
  calls
}

.test_github_upstream <- function() {
  system2(
    "git",
    c("rev-parse", "--abbrev-ref", "--symbolic-full-name", "@{u}"),
    stdout = TRUE
  )
}

test_that("projr creates a user repository through the GitHub API and pushes", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  skip_if_not_installed("gert")
  project <- .test_setup_project()
  calls <- .test_github_create_mock()
  usethis::with_project(
    project,
    {
      expect_true(.init_github_impl_user("fixture-user", public = FALSE))
      expect_length(calls$requests, 1L)
      request <- calls$requests[[1]]
      expect_match(request$url, "/user/repos$")
      expect_identical(request$body$name, .init_project_name())
      expect_true(request$body$private)
      expect_identical(request$token, "fixture-token")
      expect_identical(.git_remote_url_get("origin"), calls$bare)
      branch <- .git_branch_get()
      expect_identical(.test_github_upstream(), paste0("origin/", branch))
      expect_identical(
        gert::git_commit_id(branch, repo = calls$bare),
        gert::git_commit_id("HEAD")
      )
    },
    quiet = TRUE
  )
})

test_that("projr creates an organisation repository through the GitHub API with gert", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  skip_if_not_installed("gert")
  withr::local_envvar(PROJR_GIT_USE_GERT = "TRUE")
  project <- .test_setup_project()
  calls <- .test_github_create_mock()
  usethis::with_project(
    project,
    {
      .init_github_impl_org(public = TRUE, org = "fixture-org")
      expect_length(calls$requests, 1L)
      request <- calls$requests[[1]]
      expect_match(request$url, "/orgs/fixture-org/repos$")
      expect_false(request$body$private)
      expect_identical(.git_remote_url_get("origin"), calls$bare)
      branch <- .git_branch_get()
      expect_identical(gert::git_info()$upstream, paste0("origin/", branch))
      expect_identical(
        gert::git_commit_id(branch, repo = calls$bare),
        gert::git_commit_id("HEAD")
      )
    },
    quiet = TRUE
  )
})

test_that("a GitHub API error leaves the project without a remote", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  skip_if_not_installed("gert")
  project <- .test_setup_project()
  calls <- .test_github_create_mock(status = 422L)
  usethis::with_project(
    project,
    {
      expect_false(.init_github_impl_org(public = FALSE, org = "fixture-org"))
      expect_length(calls$requests, 1L)
      expect_null(.git_remote_url_get("origin"))
      expect_error(
        .gh_repo_create_httr("x", org = "fixture-org"),
        "HTTP 422.*name already exists",
      )
    },
    quiet = TRUE
  )
})
