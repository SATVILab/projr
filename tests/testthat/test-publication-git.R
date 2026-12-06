test_that("a production build commits and archives with gert only", {
  skip_if(.is_test_select())
  skip_if(.is_test_cran())
  skip_if_not_installed("gert")
  parent <- withr::local_tempdir()
  project <- file.path(parent, "project")
  archive <- file.path(parent, "archive")
  fs::dir_create(project)

  # Hide git. On Windows an empty PATH is unset and child R sessions cannot
  # start, so keep only R's own directory there (#1199).
  path <- if (.Platform$OS.type == "windows") R.home("bin") else ""
  withr::with_envvar(
    c(PATH = path, PROJR_GIT_USE_GERT = "TRUE"),
    {
      usethis::with_project(
        project,
        {
          yaml::write_yaml(
            list(
              directories = list(output = list(path = "_output")),
              remotes = list(local = list(store = list(path = archive))),
              build = list(
                scripts = "analysis.R",
                dest = "store",
                git = list(commit = TRUE, push = FALSE)
              )
            ),
            "_projr.yml"
          )
          expect_identical(unname(Sys.which("git")), "")
          expect_identical(.git_system_get(), "gert")
          expect_false(file.exists(".git"))
          .git_init()
          expect_true(file.exists(".git"))
          .test_setup_project_git_config()
          writeLines("1.0.0", "VERSION")
          writeLines(
            'writeLines("built", file.path("_output", "result.txt"))',
            "analysis.R"
          )
          .git_commit_all("fixture")
          projr_build_patch(project = project, msg = "Release")

          expect_identical(projr_version_get(), "1.0.1-1")
          expect_identical(readLines("_output/result.txt"), "built")
          expect_identical(
            readLines(file.path(archive, "output", "v1.0.1", "result.txt")),
            "built"
          )
          expect_identical(projr_buildlog("1.0.1")$version, "v1.0.1")
          log <- gert::git_log(max = 3L, repo = project)
          expect_match(
            paste(log$message, collapse = "\n"),
            "Build v1.0.1: Release",
            fixed = TRUE
          )
          expect_true(
            ".projr/builds/v1.0.1.json" %in% gert::git_ls(repo = project)$path
          )
        },
        force = TRUE,
        quiet = TRUE
      )
    }
  )
})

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
        ignore <- "/.projr/builds/"
        writeLines(ignore, ".gitignore")
        writeLines("## v1.0.0: Previous build", "BUILDLOG.md")
        writeLines("Previous changes", "CHANGELOG.md")
        git("add", "_projr.yml", ".gitignore", "BUILDLOG.md", "CHANGELOG.md")
        git("commit", "-m", "Start")
        git("push", "-u", "origin", "main")
        initial <- git("rev-parse", "HEAD")
        writeLines("1.0.0", "VERSION")
        writeLines("personal", "notes.txt")
        dir.create("inputs")
        writeLines("input", "inputs/data")
        expect_error(
          projr_build_patch(project = project, msg = "Blocked"),
          "ignore rules.*v1[.]0[.]1[.]json"
        )
        expect_identical(git("--git-dir", origin, "rev-parse", "main"), initial)

        writeLines(
          setdiff(readLines(".gitignore"), ignore),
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
            ".projr/builds/v1.0.1.json",
            ".projr/legacy/BUILDLOG.md",
            ".projr/legacy/CHANGELOG.md",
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
        expect_false("BUILDLOG.md" %in% files)
        version <- git("--git-dir", origin, "show", "main:VERSION")
        record <- jsonlite::fromJSON(git(
          "--git-dir",
          origin,
          "show",
          "main:.projr/builds/v1.0.1.json"
        ))
        expect_identical(record$version, .version_v_add(version))
        expect_identical(
          git("--git-dir", origin, "show", "main:.projr/legacy/BUILDLOG.md"),
          "## v1.0.0: Previous build"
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

  usethis::with_project(
    project,
    {
      git("init", "--initial-branch=main")
      .test_setup_project_git_config()
      git("init", "--bare", "--initial-branch=main", upstream)
      writeLines(
        c(
          "build:",
          "  git: {tag: true}",
          "  scripts: datasets.R",
          "  renv: never"
        ),
        "_projr.yml"
      )
      writeLines(
        c(
          "Package: taggeddata",
          "Title: Test Package",
          "Description: Generated data for a build fixture.",
          "Version: 1.0.0",
          "Author: Test Author",
          "Maintainer: Test Author <test@example.org>",
          "License: MIT",
          "LazyData: true"
        ),
        "DESCRIPTION"
      )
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
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("branch-aware and custom build.git.tag templates isolate same-version builds", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  skip_if(Sys.which("git") == "")
  upstream <- withr::local_tempdir()
  main_dir <- withr::local_tempdir()
  slash_dir <- withr::local_tempdir()
  hyphen_dir <- withr::local_tempdir()
  git <- function(...) trimws(processx::run("git", c(...))$stdout)
  remote_git <- function(...) git("-C", upstream, ...)
  withr::local_envvar(PROJR_GIT_USE_GERT = "false")

  git("init", "--bare", "--initial-branch=main", upstream)

  usethis::with_project(
    main_dir,
    {
      git("init", "--initial-branch=main")
      .test_setup_project_git_config()
      writeLines(
        c(
          "build:",
          "  git: {tag: true}",
          "  scripts: record.R",
          "  renv: never"
        ),
        "_projr.yml"
      )
      writeLines(
        c(
          "Package: branchtags",
          "Title: Test Package",
          "Description: Branch-aware tag fixture.",
          "Version: 1.0.0",
          "Author: Test Author",
          "Maintainer: Test Author <test@example.org>",
          "License: MIT"
        ),
        "DESCRIPTION"
      )
      writeLines(character(), "NAMESPACE")
      writeLines("1.0.0", "VERSION")
      writeLines(
        c(
          'writeLines(c(Sys.getenv("PROJR_BUILD_VERSION"), Sys.getenv("PROJR_BUILD_GIT_TAG")), "build-meta.txt")'
        ),
        "record.R"
      )
      git("add", ".")
      git("commit", "-m", "Initial")
      git("remote", "add", "origin", upstream)
      git("push", "-u", "origin", "main")
      base <- git("rev-parse", "HEAD")

      # Create two branches from the same 1.0.0 commit
      git("branch", "feature/foo", base)
      git("branch", "feature-foo", base)
      git("push", "origin", "feature/foo", "feature-foo")

      # Build 1.0.1 on main -> v1.0.1
      expect_true(projr_build_patch(project = main_dir, msg = "Main build"))
      main_commit <- remote_git("rev-parse", "refs/heads/main")
      expect_identical(remote_git("rev-parse", "refs/tags/v1.0.1"), main_commit)
      expect_identical(
        remote_git("cat-file", "-t", "refs/tags/v1.0.1"),
        "commit"
      )
      expect_identical(
        remote_git("show", paste0(main_commit, ":VERSION")),
        "v1.0.1"
      )
      expect_match(
        remote_git("show", paste0(main_commit, ":DESCRIPTION")),
        "Version: 1.0.1",
        fixed = TRUE
      )
      expect_identical(readLines("build-meta.txt"), c("v1.0.1", "v1.0.1"))
    },
    force = TRUE,
    quiet = TRUE
  )

  # Same-version build 1.0.1 on feature/foo -> v1.0.1-feature_2ffoo
  git("clone", "--branch", "feature/foo", upstream, slash_dir)
  usethis::with_project(
    slash_dir,
    {
      .test_setup_project_git_config()
      expect_true(projr_build_patch(project = slash_dir, msg = "Slash branch"))
      slash_commit <- remote_git("rev-parse", "refs/heads/feature/foo")
      expect_identical(
        remote_git("rev-parse", "refs/tags/v1.0.1-feature_2ffoo"),
        slash_commit
      )
      expect_identical(
        remote_git("cat-file", "-t", "refs/tags/v1.0.1-feature_2ffoo"),
        "commit"
      )
      expect_identical(
        remote_git("show", paste0(slash_commit, ":VERSION")),
        "v1.0.1"
      )
      expect_match(
        remote_git("show", paste0(slash_commit, ":DESCRIPTION")),
        "Version: 1.0.1",
        fixed = TRUE
      )
      expect_identical(
        readLines("build-meta.txt"),
        c("v1.0.1", "v1.0.1-feature_2ffoo")
      )

      # Conflicting tag on another commit blocks atomic push before changing remote
      remote_git("tag", "v1.0.2-feature_2ffoo", slash_commit)
      expect_error(
        projr_build_patch(project = slash_dir, msg = "Conflicting branch tag"),
        "with tag v1.0.2-feature_2ffoo",
        class = "projr_build_push_failed"
      )
      expect_identical(
        remote_git("rev-parse", "refs/heads/feature/foo"),
        slash_commit
      )
      expect_identical(
        remote_git("rev-parse", "refs/tags/v1.0.2-feature_2ffoo"),
        slash_commit
      )
    },
    force = TRUE,
    quiet = TRUE
  )

  # Same-version build 1.0.1 on feature-foo -> v1.0.1-feature-foo (distinct)
  git("clone", "--branch", "feature-foo", upstream, hyphen_dir)
  usethis::with_project(
    hyphen_dir,
    {
      .test_setup_project_git_config()
      expect_true(projr_build_patch(
        project = hyphen_dir,
        msg = "Hyphen branch"
      ))
      hyphen_commit <- remote_git("rev-parse", "refs/heads/feature-foo")
      expect_identical(
        remote_git("rev-parse", "refs/tags/v1.0.1-feature-foo"),
        hyphen_commit
      )
      expect_false(identical(
        remote_git("rev-parse", "refs/tags/v1.0.1-feature-foo"),
        remote_git("rev-parse", "refs/tags/v1.0.1-feature_2ffoo")
      ))

      # Custom template on feature-foo
      writeLines(
        c(
          "build:",
          '  git: {tag: "rel-@version-@branch"}',
          "  scripts: record.R",
          "  renv: never"
        ),
        "_projr.yml"
      )
      expect_true(projr_build_patch(
        project = hyphen_dir,
        msg = "Custom branch"
      ))
      expect_identical(
        remote_git("rev-parse", "refs/tags/rel-v1.0.2-feature-foo"),
        remote_git("rev-parse", "refs/heads/feature-foo")
      )
    },
    force = TRUE,
    quiet = TRUE
  )

  # Custom template adds branch suffix even on main; false/omitted pushes no tag
  usethis::with_project(
    main_dir,
    {
      writeLines(
        c(
          "build:",
          '  git: {tag: "@version-@branch"}',
          "  scripts: record.R",
          "  renv: never"
        ),
        "_projr.yml"
      )
      expect_true(projr_build_patch(
        project = main_dir,
        msg = "Main custom tag"
      ))
      expect_identical(
        remote_git("rev-parse", "refs/tags/v1.0.2-main"),
        remote_git("rev-parse", "refs/heads/main")
      )
      expect_identical(readLines("build-meta.txt"), c("v1.0.2", "v1.0.2-main"))

      tags_before <- strsplit(remote_git("tag"), "\n")[[1L]]
      writeLines(
        c(
          "build:",
          "  git: {tag: false}",
          "  scripts: record.R",
          "  renv: never"
        ),
        "_projr.yml"
      )
      expect_true(projr_build_patch(project = main_dir, msg = "Tag disabled"))
      expect_identical(strsplit(remote_git("tag"), "\n")[[1L]], tags_before)

      writeLines(
        c("build:", "  git: true", "  scripts: record.R", "  renv: never"),
        "_projr.yml"
      )
      expect_true(projr_build_patch(project = main_dir, msg = "Tag omitted"))
      expect_identical(strsplit(remote_git("tag"), "\n")[[1L]], tags_before)

      # Invalid build.git.tag templates are rejected during configuration checks
      for (bad in list(
        "",
        123L,
        "@git-tag",
        "bad tag",
        "@version..@branch",
        "-@version"
      )) {
        yaml::write_yaml(
          list(build = list(git = list(tag = bad))),
          "_projr.yml"
        )
        expect_error(projr_yml_check("default"), "build\\.git\\.tag")
      }
    },
    force = TRUE,
    quiet = TRUE
  )
})
