test_that("build.readme disables the renderer and checks the usethis Git hook", {
  skip_if(.is_test_select())
  skip_if(Sys.which("git") == "")
  skip_on_os("windows")
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  usethis::with_project(project, {
    git <- function(args) processx::run("git", args, wd = project)
    git(c("init", "--quiet"))
    config <- .yml_get("default")
    config$build$git <- list(commit = TRUE, push = FALSE)
    config$build$readme <- FALSE
    .yml_set(config)
    dir.create("hooks")
    hook <- "hooks/pre-commit"
    writeLines(c("#!/bin/sh", "# README.md is out of date"), hook)
    Sys.chmod(hook, "0755")
    git(c("config", "core.hooksPath", "hooks"))
    writeLines("source", "README.Rmd")
    writeLines("rendered", "README.md")
    git(c("add", "README.Rmd", "README.md"))
    git(c(
      "-c",
      "user.name=Projr",
      "-c",
      "user.email=projr@example.org",
      "commit",
      "-qm",
      "README"
    ))
    expect_false(.build_readme_rmd_render_check(TRUE))
    Sys.setFileTime("README.Rmd", Sys.time() + 1)
    expect_no_error(.build_readme_hook_check(TRUE))
    writeLines("changed", "README.Rmd")
    expect_error(.build_readme_hook_check(TRUE), "pre-commit README hook")
    writeLines("new output", "README.md")
    Sys.setFileTime("README.md", Sys.time() + 5)
    expect_no_error(.build_readme_hook_check(TRUE))
    Sys.setFileTime("README.Rmd", Sys.time() + 10)
    expect_error(.build_readme_hook_check(TRUE), "pre-commit README hook")
    config$build$readme <- TRUE
    .yml_set(config)
    expect_true(.build_readme_rmd_render_check(TRUE))
    expect_no_error(.build_readme_hook_check(TRUE))
  })
})

test_that("production builds can skip rendering a README with unavailable dependencies", {
  skip_if(.is_test_select())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  usethis::with_project(project, {
    config <- .yml_get("default")
    config$build$git <- FALSE
    config$build$readme <- FALSE
    config$build$scripts <- list()
    .yml_set(config)
    writeLines(
      c(
        "---",
        "output: github_document",
        "---",
        "```{r}",
        "stop('bad README')",
        "```"
      ),
      "README.Rmd"
    )
    writeLines("Original README", "README.md")
    expect_no_error(projr_build_minor(project = project))
    expect_identical(readLines("README.md"), "Original README")
  })
})

test_that("README rendering guards the publication and linked figure paths", {
  skip_if(.is_test_select())
  skip_on_os("windows")
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  elsewhere <- withr::local_tempdir()
  usethis::with_project(project, {
    writeLines("Source", "README.Rmd")
    writeLines("external", file.path(elsewhere, "saved.md"))
    unlink("README.md")
    fs::link_create(file.path(elsewhere, "saved.md"), "README.md")
    expect_error(.readme_render_path(), "outside the project")
    expect_identical(readLines(file.path(elsewhere, "saved.md")), "external")
    unlink("README.md")
    fs::dir_create("README_files")
    fs::link_create(elsewhere, "README_files/figures")
    expect_error(.readme_render_path(), "outside the project")
  })
})
