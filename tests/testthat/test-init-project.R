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

test_that("setup uses only literal Authors@R metadata", {
  skip_if(.is_test_select())
  package <- desc::description$new("!new")
  package$set(
    "Authors@R",
    'c(utils::person("Pat", "Tester", role = c("aut", "cre")), person("Jo", "Lee"))'
  )
  expect_identical(.description_authors(package)$family, list("Tester", "Lee"))
  package$set("Authors@R", 'person(toupper("Pat"), "Tester")')
  expect_null(.description_authors(package))
})

test_that("generated R Markdown keeps Markdown and renders metadata as text", {
  skip_if(.is_test_select())
  skip_if_not_installed("knitr")
  answers <- list(
    title = "A *field* guide to `data`",
    purpose = "records `r 123 + 456` and `r\t123 + 456`.",
    details = paste(
      "Introduction",
      "---",
      "title: example",
      "---",
      "```{r}",
      "123 + 456",
      "```",
      "~~~{r}",
      "123 + 456",
      "~~~",
      sep = "\r\n"
    )
  )
  lines <- .init_readme_lines(answers, rmd = TRUE)
  expect_true("# A *field* guide to `data`" %in% lines)
  file <- file.path(withr::local_tempdir(), "README.Rmd")
  writeLines(lines, file)
  expect_equal(sum(readLines(file) == "---"), 2L)
  rendered <- knitr::knit(file, output = paste0(file, ".md"), quiet = TRUE)
  output <- paste(readLines(rendered), collapse = "\n")
  expect_false(grepl("579", output, fixed = TRUE))
  expect_match(output, "&#96;r 123 + 456", fixed = TRUE)
  expect_match(output, "&#126;~~{r}", fixed = TRUE)
})

test_that("DESCRIPTION and CFF metadata round-trip quotes and multiline fields", {
  skip_if(.is_test_select())
  root <- withr::local_tempdir(
    tmpdir = if (dir.exists("/var/tmp")) "/var/tmp" else tempdir()
  )
  withr::local_dir(root)
  name <- 'Jo "JJ"'
  metadata <- list(
    title = "Field survey",
    description = "First line.\nOther: Second line.",
    authors = list(list(
      `given-name` = name,
      `family-name` = "Tester",
      email = "j@example.org"
    ))
  )
  writeLines("{}", "_projr.yml")
  .init_desc_std(TRUE)
  .init_project_package_write(metadata)
  pkg <- desc::description$new(file = "DESCRIPTION")
  expect_false(pkg$has_fields("Other"))
  expect_match(
    pkg$get_field("Description"),
    "Other: Second line.",
    fixed = TRUE
  )
  expect_identical(.description_authors(pkg)$given, name)
  .init_project_citation(metadata)
  expect_identical(
    yaml::read_yaml("CITATION.cff", eval.expr = FALSE)$authors[[1L]][[
      "given-name"
    ]],
    name
  )
})

test_that("setup distinguishes a supplied external directory from configured paths", {
  skip_if(.is_test_select())
  root <- withr::local_tempdir(
    tmpdir = if (dir.exists("/var/tmp")) "/var/tmp" else tempdir()
  )
  external <- file.path(withr::local_tempdir(), "data")
  withr::local_dir(root)
  local_mocked_bindings(.path_write_allowed = function(path, action) {
    !identical(as.character(path), as.character(external))
  })
  expect_true(projr_init(
    interactive = FALSE,
    paths = list(`raw-data` = external),
    readme = FALSE
  ))
  expect_true(dir.exists(external))
  fs::dir_delete(external)
  expect_error(projr_init(interactive = FALSE, readme = FALSE), "not approved")
  expect_false(dir.exists(external))
})

test_that("a supplied directory reached through a link authorizes setup", {
  skip_if(.is_test_select())
  skip_on_os("windows")
  root <- withr::local_tempdir()
  target <- withr::local_tempdir()
  link <- file.path(withr::local_tempdir(), "link")
  fs::link_create(target, link)
  # Spelled as supplied, not as resolved (/private/var on macOS, #1199).
  external <- file.path(link, "data")
  withr::local_dir(root)
  local_mocked_bindings(.path_write_allowed = function(path, action) {
    !identical(as.character(path), as.character(external))
  })
  expect_true(projr_init(
    interactive = FALSE,
    paths = list(`raw-data` = external),
    readme = FALSE
  ))
  expect_true(dir.exists(file.path(target, "data")))
})
