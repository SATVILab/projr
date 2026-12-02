# The README projr_init() and projr_init_prompt() write: the same layout as
# setupmjr's `repo readme`.

.test_readme_answers <- function(
  purpose = "holds the analysis of the TB cohort.",
  details = "Cohort of 500 adults, 2020-2024.",
  contacts = list(
    list(name = "Jo Doe", email = "jo@example.org"),
    list(name = "", email = "")
  )
) {
  list(
    title = "Study X",
    purpose = purpose,
    details = details,
    contacts = contacts
  )
}

test_that("the README has the setupmjr layout", {
  skip_if(.is_test_select())
  expect_identical(
    .init_readme_lines(.test_readme_answers()),
    c(
      "# Study X",
      "",
      "This repository holds the analysis of the TB cohort.",
      "",
      "## Contact",
      "",
      "For more information, please contact:",
      "",
      "- Jo Doe: jo@example.org",
      "",
      "## Links",
      "",
      "- [URLs to data sources (e.g. OneDrive), GitHub repositories, publications, etc.]",
      "",
      "## Details",
      "",
      "Cohort of 500 adults, 2020-2024."
    )
  )
})

test_that("contacts may be name-only or email-only, and are dropped when blank", {
  skip_if(.is_test_select())
  lines <- .init_readme_lines(.test_readme_answers(
    contacts = list(
      list(name = "Jo Doe", email = ""),
      list(name = "", email = "team@example.org")
    )
  ))
  expect_true(all(c("- Jo Doe", "- team@example.org") %in% lines))

  lines <- .init_readme_lines(.test_readme_answers(
    contacts = list(
      list(name = "", email = ""),
      list(name = "", email = "")
    )
  ))
  expect_false("## Contact" %in% lines)
  expect_identical(lines[[4]], "")
  expect_identical(lines[[5]], "## Links")

  # Blank purpose and details get placeholders; a typed "This repository" is
  # not doubled.
  lines <- .init_readme_lines(.test_readme_answers(purpose = "", details = ""))
  expect_identical(
    lines[[3]],
    "This repository [describe what this repository contains and why]"
  )
  expect_identical(
    lines[[length(lines)]],
    "[Methods, timeline, team, data sources, software/tools, etc.]"
  )
  lines <- .init_readme_lines(.test_readme_answers(
    purpose = "This repository maps X."
  ))
  expect_identical(lines[[3]], "This repository maps X.")
})

test_that("an R Markdown README has the same content under a github_document header", {
  skip_if(.is_test_select())
  md <- .init_readme_lines(.test_readme_answers())
  rmd <- .init_readme_lines(.test_readme_answers(), rmd = TRUE)
  expect_identical(rmd[1:3], c("---", "output: github_document", "---"))
  expect_identical(utils::tail(rmd, length(md)), md)
})

test_that("README answers default to the project metadata", {
  skip_if(.is_test_select())
  answers <- .init_readme_answers(list(
    title = "My Project.",
    first = "Jo",
    last = "Doe",
    email = "jo@example.org"
  ))
  expect_identical(answers$title, "My Project")
  expect_identical(
    answers$contacts[[1]],
    list(name = "Jo Doe", email = "jo@example.org")
  )
  expect_identical(answers$contacts[[2]], list(name = "", email = ""))
})

test_that("README answers come from the prompts in an interactive session", {
  skip_if(.is_test_select())
  replies <- c(
    "",
    "collects survey data.",
    "Fieldwork in 2025.",
    "",
    "",
    "Sam Roe",
    "sam@example.org"
  )
  i <- 0L
  local_mocked_bindings(
    .is_interactive_and_not_test = function() TRUE,
    .init_readme_readline = function(prompt) {
      i <<- i + 1L
      replies[[i]]
    }
  )
  answers <- .init_readme_answers(list(
    title = "Survey",
    first = "Jo",
    last = "Doe",
    email = "jo@example.org"
  ))
  # Blank answers keep the defaults shown in brackets.
  expect_identical(answers$title, "Survey")
  expect_identical(answers$purpose, "collects survey data.")
  expect_identical(answers$details, "Fieldwork in 2025.")
  expect_identical(
    answers$contacts[[1]],
    list(name = "Jo Doe", email = "jo@example.org")
  )
  expect_identical(
    answers$contacts[[2]],
    list(name = "Sam Roe", email = "sam@example.org")
  )
})

test_that("the README is never overwritten and installs no Git hook", {
  skip_if(.is_test_select())
  dir <- withr::local_tempdir()
  withr::local_dir(dir)
  file.create("_projr.yml")
  dir.create(".git/hooks", recursive = TRUE)
  expect_true(.init_readme_write(rmd = TRUE, answers = .test_readme_answers()))
  expect_false(file.exists(".git/hooks/pre-commit"))
  writeLines("mine", "README.md")
  expect_false(.init_readme_write(
    rmd = FALSE,
    answers = .test_readme_answers()
  ))
  expect_identical(readLines("README.md"), "mine")
})
