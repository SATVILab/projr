test_that("headless initialization uses metadata and requires explicit Git opt-in", {
  skip_if(.is_test_select())
  root <- withr::local_tempdir(
    tmpdir = if (dir.exists("/var/tmp")) "/var/tmp" else tempdir()
  )
  withr::local_dir(root)
  local_mocked_bindings(
    .init_project_answer = function(...) stop("Unexpected prompt"),
    .auth_get_github_pat_find = function(...) stop("Unexpected GitHub lookup"),
    .is_interactive_and_not_test = function() TRUE
  )
  withr::local_envvar(c(
    PROJR_FIRST_NAME = "Nandi",
    PROJR_LAST_NAME = "Mokoena",
    PROJR_EMAIL = "nandi@example.org"
  ))
  expect_true(projr_init_full(
    interactive = FALSE,
    title = "Field survey",
    description = "summarizes field measurements.",
    readme_rmd = FALSE,
    cite = TRUE,
    paths = list(`raw-data` = "measurements")
  ))
  expect_false(any(file.exists(".git", "DESCRIPTION")))
  expect_false(.yml_git_get_commit(NULL))
  expect_true(dir.exists("measurements"))
  metadata <- .yml_metadata_get("default")
  expect_identical(metadata$authors[[1]]$email, "nandi@example.org")
  expect_match(readLines("README.md")[1], "Field survey")
  expect_identical(yaml::read_yaml("CITATION.cff")$title, "Field survey")
  writeLines("Written by hand", "README.md")
  expect_true(projr_init(interactive = FALSE, readme_rmd = TRUE))
  expect_identical(readLines("README.md"), "Written by hand")
  expect_false(file.exists("README.Rmd"))
})

test_that("guided initialization only asks the questions relevant to the chosen setup", {
  skip_if(.is_test_select())
  root <- withr::local_tempdir(
    tmpdir = if (dir.exists("/var/tmp")) "/var/tmp" else tempdir()
  )
  withr::local_dir(root)
  withr::local_envvar(c(
    PROJR_FIRST_NAME = "",
    PROJR_LAST_NAME = "",
    PROJR_EMAIL = ""
  ))
  questions <- character()
  local_mocked_bindings(
    .is_interactive_and_not_test = function() TRUE,
    .init_project_answer = function(question, ...) {
      questions <<- c(questions, question)
      if (startsWith(question, "Initialize a local Git")) "no" else ""
    }
  )
  expect_true(projr_init(interactive = TRUE, title = "Survey", readme = FALSE))
  expect_false(any(grepl("Project title|renv|GitHub|citation", questions)))
  expect_true(any(grepl("Project description", questions)))
  expect_true(any(grepl("Initialize a local Git", questions)))
  questions <- character()
  expect_true(projr_init_full(interactive = TRUE, readme = FALSE, git = FALSE))
  expect_true(any(grepl("Initialize renv", questions)))
  expect_true(any(grepl("Create citation", questions)))
  expect_false(any(grepl("Bioconductor|GitHub|Use R Markdown", questions)))
})

test_that("package metadata is authoritative and initialization preserves existing files", {
  skip_if(.is_test_select())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  usethis::with_project(project, {
    config <- .yml_get("default")
    config$metadata <- list(
      title = "Analysis title",
      `version-format` = "major.minor.patch-dev"
    )
    .yml_set(config)
    contents <- c(
      "Package: testPackage",
      "Title: Package title",
      "Version: 1.0.0",
      'Authors@R: person("Pat", "Tester", email = "pat@example.org", role = c("aut", "cre"))',
      "Description: Analysis package."
    )
    writeLines(contents, "DESCRIPTION")
    unlink(c("README.md", "README.Rmd", "README.qmd"))
    writeLines("Original licence", "LICENSE.md")
    expect_true(projr_init(
      interactive = FALSE,
      readme_rmd = FALSE,
      title = "Unused title",
      license = "cc0"
    ))
    expect_identical(readLines("DESCRIPTION"), contents)
    expect_identical(readLines("LICENSE.md"), "Original licence")
    expect_identical(readLines("README.md")[[1L]], "# Package title")
    expect_identical(.yml_metadata_get("default"), config$metadata)
  })
})

test_that("explicit GitHub setup can resume once authentication is available", {
  skip_if(.is_test_select())
  skip_if(Sys.which("git") == "")
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  usethis::with_project(project, {
    token <- NULL
    created <- list()
    local_mocked_bindings(
      .auth_get_github_pat_find = function(...) token,
      .init_github_impl = function(user, org, public, prompt) {
        created <<- list(org = org, public = public)
      }
    )
    expect_true(projr_init(
      git = TRUE,
      github = TRUE,
      github_org = "team",
      readme = FALSE
    ))
    expect_true(dir.exists(".git"))
    expect_length(created, 0L)
    token <- "mock-token"
    expect_true(projr_init(
      github = TRUE,
      github_org = "team",
      readme = FALSE
    ))
    expect_identical(created, list(org = "team", public = FALSE))
    .git_remote_add("origin", "https://example.org/repo")
    created <- list()
    expect_true(projr_init(github = TRUE, readme = FALSE))
    expect_length(created, 0L)
  })
})
