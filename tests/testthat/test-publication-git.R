test_that("a collaborator's mid-build push keeps both their commit and the archive intact", {
  skip_if(.is_test_select())
  skip_if_not_installed("gert")
  skip_if(Sys.which("git") == "")
  project <- withr::local_tempdir()
  upstream <- withr::local_tempdir()
  colleague <- withr::local_tempdir()
  archive <- withr::local_tempdir()
  git <- function(...) processx::run("git", c(...))$stdout
  withr::local_envvar(c(
    PROJR_GIT_USE_GERT = "false",
    PROJR_TEST_COLLEAGUE = colleague
  ))

  usethis::with_project(
    project,
    {
      git("init", "--initial-branch=main")
      .test_setup_project_git_config()
      git("init", "--bare", "--initial-branch=main", upstream)
      yaml::write_yaml(
        list(
          directories = list(output = list(path = "_output")),
          remotes = list(local = list(shared = list(path = archive))),
          build = list(scripts = "analysis.R", dest = "shared", git = TRUE)
        ),
        "_projr.yml"
      )
      writeLines("1.0.0", "VERSION")
      writeLines(
        c(
          'writeLines("results", projr::projr_path_get("output", "result.txt"))',
          'path <- Sys.getenv("PROJR_TEST_COLLEAGUE")',
          'processx::run("git", c("-C", path, "push", "origin", "main"))'
        ),
        "analysis.R"
      )
      git("add", ".")
      git("commit", "-m", "Analysis")
      git("remote", "add", "origin", upstream)
      git("push", "-u", "origin", "main")
      git("clone", upstream, colleague)
      .test_setup_project_git_config(colleague)
      writeLines("other work", file.path(colleague, "notes.txt"))
      git("-C", colleague, "add", "notes.txt")
      git("-C", colleague, "commit", "-m", "Colleague's work")
      winner <- trimws(git("-C", colleague, "rev-parse", "HEAD"))

      error <- expect_error(
        projr_build_patch(project = project, msg = "Release"),
        class = "projr_build_push_failed"
      )
      expect_match(conditionMessage(error), winner, fixed = TRUE)
      expect_match(conditionMessage(error), "1.0.1 on main", fixed = TRUE)
      expect_identical(trimws(git("-C", upstream, "rev-parse", "main")), winner)
      expect_match(
        git("log", "-1", "--format=%s"),
        "Build v1.0.1: Release",
        fixed = TRUE
      )
      expect_identical(
        list.files(archive, all.files = TRUE, no.. = TRUE),
        character()
      )
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("publication pushes just the upstream branch through either Git backend", {
  skip_if(.is_test_select())
  skip_if_not_installed("gert")
  skip_if(Sys.which("git") == "")
  project <- withr::local_tempdir()
  upstream <- withr::local_tempdir()
  git <- function(...) processx::run("git", c(...))$stdout
  withr::local_dir(project)
  git("init", "--initial-branch=local")
  .test_setup_project_git_config()
  git("init", "--bare", "--initial-branch=published", upstream)
  git("commit", "--allow-empty", "-m", "initial")
  git("remote", "add", "team", upstream)
  git("push", "--set-upstream", "team", "local:published")
  git("config", "remote.team.push", "+HEAD:refs/heads/unrelated")
  for (backend in c("false", "true")) {
    withr::local_envvar(PROJR_GIT_USE_GERT = backend)
    git("commit", "--allow-empty", "-m", "next")
    target <- .git_publication_target()
    expect_identical(target$ref, "refs/heads/published")
    expect_false(.git_publication_accepted(target))
    expect_true(.git_publication_push(target))
    expect_true(.git_publication_accepted(target))
    expect_identical(
      trimws(git("-C", upstream, "rev-parse", "published")),
      target$commit
    )
    expect_identical(
      trimws(git("-C", upstream, "branch", "--format=%(refname)")),
      target$ref
    )
  }
})

test_that("a pushed build tracks its generated record when new files stay local", {
  skip_if(.is_test_select())
  skip_if(Sys.which("git") == "")
  skip_if_not_installed("gert")
  for (backend in c("false", "true")) {
    withr::local_envvar(PROJR_GIT_USE_GERT = backend)
    parent <- withr::local_tempdir()
    project <- file.path(parent, "checkout")
    origin <- file.path(parent, "origin")
    git <- function(...) trimws(processx::run("git", c(...))$stdout)
    git("init", "--bare", "-b", "main", origin)
    git("clone", origin, project)
    usethis::with_project(
      project,
      {
        .test_setup_project_git_config()
        writeLines(
          c(
            "directories: {raw-data: {path: inputs}}",
            "build:",
            "  git: {add-untracked: false}",
            "  scripts: []"
          ),
          "_projr.yml"
        )
        writeLines("/.projr/BUILDLOG.md", ".gitignore")
        git("add", "_projr.yml", ".gitignore")
        git("commit", "-m", "Start")
        git("push", "-u", "origin", "main")
        initial <- git("rev-parse", "HEAD")
        writeLines("1.0.0", "VERSION")
        writeLines("personal", "notes.txt")
        dir.create("inputs")
        writeLines("input", "inputs/data")
        expect_error(
          projr_build_patch(project = project, msg = "Blocked"),
          "ignore rules.*BUILDLOG[.]md"
        )
        expect_identical(git("--git-dir", origin, "rev-parse", "main"), initial)

        writeLines(
          setdiff(readLines(".gitignore"), "/.projr/BUILDLOG.md"),
          ".gitignore"
        )
        projr_build_patch(project = project, msg = "Released")
        files <- strsplit(
          git("--git-dir", origin, "ls-tree", "--name-only", "-r", "main"),
          "\n"
        )[[1]]
        expect_true(all(
          c(
            "VERSION",
            ".projr/BUILDLOG.md",
            "CHANGELOG.md",
            ".projr/manifests/raw-data/versions.csv"
          ) %in%
            files
        ))
        expect_true(any(grepl(
          "^.projr/manifests/raw-data/files-[a-f0-9]{64}.csv$",
          files
        )))
        expect_false("notes.txt" %in% files)
        version <- git("--git-dir", origin, "show", "main:VERSION")
        expect_match(
          git("--git-dir", origin, "show", "main:.projr/BUILDLOG.md"),
          version,
          fixed = TRUE
        )
      },
      force = TRUE,
      quiet = TRUE
    )
  }
})

test_that("production tags point to the package build and cannot be replaced", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  skip_if(Sys.which("git") == "")
  project <- withr::local_tempdir()
  upstream <- withr::local_tempdir()
  git <- function(...) trimws(processx::run("git", c(...))$stdout)
  withr::local_envvar(PROJR_GIT_USE_GERT = "false")

  usethis::with_project(project, {
    git("init", "--initial-branch=main")
    .test_setup_project_git_config()
    git("init", "--bare", "--initial-branch=main", upstream)
    writeLines(
      c("build:", "  git: {tag: true}", "  scripts: datasets.R", "  renv: never"),
      "_projr.yml"
    )
    writeLines(c(
      "Package: taggeddata",
      "Title: Test Package",
      "Description: Generated data for a build fixture.",
      "Version: 1.0.0",
      "Author: Test Author",
      "Maintainer: Test Author <test@example.org>",
      "License: MIT",
      "LazyData: true"
    ), "DESCRIPTION")
    writeLines(character(), "NAMESPACE")
    writeLines("1.0.0", "VERSION")
    writeLines(
      c("measurements <- 1:3", "projr::projr_use_data(measurements)"),
      "datasets.R"
    )
    git("add", ".")
    git("commit", "-m", "Analysis")
    git("remote", "add", "origin", upstream)
    git("push", "-u", "origin", "main")
    remote_git <- function(...) git("-C", upstream, ...)

    expect_true(projr_build_dev(project = project))
    expect_identical(remote_git("tag"), "")
    expect_true(projr_build_patch(project = project, msg = "Package build"))
    built <- remote_git("rev-parse", "refs/tags/v1.0.1")
    expect_identical(built, remote_git("rev-parse", "refs/heads/main"))
    expect_true(.git_publication_accepted(
      .git_publication_target(),
      tag = "v1.0.1"
    ))

    tagged <- withr::local_tempdir()
    git("clone", "--branch", "v1.0.1", upstream, tagged)
    lib <- withr::local_tempdir()
    processx::run(
      file.path(R.home("bin"), "R"),
      c("CMD", "INSTALL", "-l", lib, tagged)
    )
    installed <- new.env(parent = emptyenv())
    utils::data(
      "measurements",
      package = "taggeddata",
      lib.loc = lib,
      envir = installed
    )
    expect_identical(
      as.character(utils::packageVersion("taggeddata", lib.loc = lib)),
      "1.0.1"
    )
    expect_identical(installed$measurements, 1:3)

    remote_git("tag", "v1.0.2", built)
    expect_error(
      projr_build_patch(project = project, msg = "Tag collision"),
      "with tag v1.0.2",
      class = "projr_build_push_failed"
    )
    expect_identical(remote_git("rev-parse", "refs/tags/v1.0.2"), built)
    expect_identical(remote_git("rev-parse", "refs/heads/main"), built)
  }, force = TRUE, quiet = TRUE)
})
