test_that(".git_ functions work", {
  # setup
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  # run from within project
  usethis::with_project(
    path = dir_test,
    code = {
      .git_system_setup_gert()

      # initialisation
      # ---------------------
      expect_false(.git_repo_check_exists())
      .git_init_git()
      expect_true(.git_repo_check_exists())
      .git_repo_rm()
      expect_false(.git_repo_check_exists())
      .git_init_gert()
      expect_true(.git_repo_check_exists())
      .git_repo_rm()
      expect_false(.git_repo_check_exists())
      .git_init()
      expect_true(.git_repo_check_exists())

      # config
      # ---------------------
      .test_setup_project_git_config()
      # Git and gert share this index but can read different global settings.
      gert::git_config_set("core.autocrlf", "false")
      expect_identical(.git_config_get_name_git(), "DarthVader")

      # adding and committing individual fules
      # ---------------------
      status_tbl <- gert::git_status()
      .git_commit_file_git(".Rbuildignore", msg = "Commit R build ignore")
      expect_identical(
        nrow(gert::git_status()),
        nrow(status_tbl) - 1L
      )
      .git_commit_file_gert(".gitignore", msg = "Commit Git ignore")
      expect_identical(nrow(gert::git_status()), nrow(status_tbl) - 2L)
      # getting modified files
      # ---------------------
      expect_identical(.git_modified_get_git(), character())
      expect_identical(.git_modified_get_gert(), character())
      expect_identical(.git_modified_get(), character())
      cat("abc", file = ".Rbuildignore")
      expect_identical(.git_modified_get_git(), ".Rbuildignore")
      expect_identical(.git_modified_get_gert(), ".Rbuildignore")
      expect_identical(.git_modified_get(), ".Rbuildignore")
      # getting untracked files
      # ---------------------
      status_tbl <- gert::git_status()
      new_vec <- status_tbl[["file"]][status_tbl[["status"]] == "new"] |>
        sort()
      expect_identical(.git_new_get_git() |> sort(), new_vec)
      expect_identical(.git_new_get_gert() |> sort(), new_vec)
      expect_identical(.git_new_get() |> sort(), new_vec)
      # check there's a remote
      # ---------------------
      expect_false(.git_remote_check_exists_git())
      expect_false(.git_remote_check_exists_gert())
      expect_false(.git_remote_check_exists())
      # check there's an upstream remote
      # ---------------------
      expect_false(suppressWarnings(.git_remote_check_upstream_git()))
      expect_false(suppressWarnings(.git_remote_check_upstream()))
    }
  )
})


test_that("Git and gert clone, push and fetch from a local bare upstream", {
  skip_if_not_installed("gert")
  skip_if(!.git_system_check_git())
  dir_test <- .test_setup_project(set_env_var = FALSE)
  dir_remote <- withr::local_tempdir()
  gert::git_init(dir_remote, bare = TRUE)
  repo <- "fixture/project"
  url <- paste0("https://github.com/", repo, ".git")
  config <- withr::local_tempfile()
  withr::local_envvar(c(
    GIT_CONFIG_GLOBAL = config,
    GIT_ALLOW_PROTOCOL = "file"
  ))
  expect_equal(
    system2(
      "git",
      c(
        "config",
        "--file",
        shQuote(config),
        shQuote(paste0("url.", dir_remote, ".insteadOf")),
        url
      )
    ),
    0L
  )
  # libgit2 can cache the user's config directory before the test starts.
  # Redirect the URL at its clone boundary and use the real local transport.
  clone <- gert::git_clone
  testthat::local_mocked_bindings(
    git_clone = function(url, ...) {
      expect_identical(url, "https://github.com/fixture/project.git")
      clone(dir_remote, ...)
    },
    .package = "gert"
  )

  usethis::with_project(dir_test, {
    for (backend in c("git", "gert")) {
      withr::local_envvar(c(
        PROJR_GIT_USE_GERT = as.character(backend == "gert")
      ))
      expect_false(.git_check_behind())
    }
    gert::git_remote_add(dir_remote, "origin")
    branch <- gert::git_branch()
    expect_equal(system2("git", c("push", "-u", "origin", branch)), 0L)
    expect_equal(
      system2(
        "git",
        c(
          "-C",
          shQuote(dir_remote),
          "symbolic-ref",
          "HEAD",
          paste0("refs/heads/", branch)
        )
      ),
      0L
    )

    for (backend in c("git", "gert")) {
      withr::local_envvar(c(
        PROJR_GIT_USE_GERT = as.character(backend == "gert")
      ))
      expect_identical(.git_system_get(), backend)
      expect_true(.git_remote_check_exists())
      expect_true(.git_remote_check_upstream())
      path_clone <- paste0("clone-", backend)
      .git_clone(repo, path_clone)
      expect_identical(
        gert::git_log(repo = path_clone)$commit[[1]],
        gert::git_log()$commit[[1]]
      )
      gert::git_remote_set_url(dir_remote, remote = "origin", repo = path_clone)

      writeLines(backend, "change.txt")
      .git_commit_file("change.txt", paste("Push with", backend))
      expect_true(.git_push())
      pushed <- gert::git_log()$commit[[1]]
      expect_identical(gert::git_log(repo = dir_remote)$commit[[1]], pushed)
      expect_false(.git_check_behind())
      withr::with_dir(path_clone, {
        .git_fetch()
        expect_equal(gert::git_ahead_behind()$behind, 1L)
        expect_true(.git_check_behind())
        expect_identical(
          gert::git_log(ref = paste0("origin/", branch))$commit[[1]],
          pushed
        )
      })
    }
  })
})

.test_git_identity <- function(backend) {
  skip_if_not_installed("gert")
  skip_if(backend == "git" && !.git_system_check_git())
  withr::local_envvar(PROJR_GIT_USE_GERT = as.character(backend == "gert"))
  expect_identical(.git_system_get(), backend)
  expect_identical(
    .git_system_check_gert(),
    requireNamespace("gert", quietly = TRUE)
  )
  expect_identical(.git_system_setup(), backend == "gert")
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)
  usethis::with_project(dir_test, {
    expect_false(.git_repo_is_worktree())
    expect_null(.git_branch_get())
    expect_null(.git_last_commit_get())

    .git_init()
    .test_setup_project_git_config()
    expect_false(.git_repo_is_worktree())
    expect_null(suppressWarnings(.git_last_commit_get()))
    expect_identical(.git_config_get_name(), "DarthVader")
    expect_identical(
      .git_config_get_email(),
      "number_one_fan@tellytubbies.com"
    )
    expect_false(.git_commit_file(character(), "empty"))
    expect_false(.git_commit_file(NULL, "empty"))

    writeLines("version one", "report.txt")
    .git_commit_file("report.txt", "First report")
    expect_identical(.git_branch_get(), gert::git_branch())
    commit <- .git_last_commit_get()
    expect_identical(commit$message, "First report")
    expect_true(
      nzchar(commit$sha) &&
        startsWith(gert::git_log()$commit[1], commit$sha)
    )
  })
}

.test_git_changes <- function(backend) {
  skip_if_not_installed("gert")
  skip_if(backend == "git" && !.git_system_check_git())
  withr::local_envvar(PROJR_GIT_USE_GERT = as.character(backend == "gert"))
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)
  usethis::with_project(dir_test, {
    expect_length(.git_changed_filter("tracked.txt"), 0L)
    expect_identical(.git_untracked_not_ignored_get(), character())
    .git_init()
    .test_setup_project_git_config()
    writeLines("one", "tracked.txt")
    expect_true("tracked.txt" %in% .git_untracked_not_ignored_get())
    .git_commit_file("tracked.txt", "Track one file")
    expect_false("tracked.txt" %in% .git_untracked_not_ignored_get())
    expect_length(.git_changed_filter("tracked.txt"), 0L)

    writeLines("ignored.txt", ".gitignore")
    writeLines("ignored", "ignored.txt")
    writeLines("two", "tracked.txt")
    writeLines("new", "untracked.txt")
    expect_false("ignored.txt" %in% .git_untracked_not_ignored_get())
    expect_true(".gitignore" %in% .git_untracked_not_ignored_get())
    expect_length(.git_changed_filter(character()), 0L)
    expect_setequal(
      .git_changed_filter(c("tracked.txt", "untracked.txt", "missing.txt")),
      c("tracked.txt", "untracked.txt")
    )

    .git_commit_all("Changed files only", add_untracked = FALSE)
    expect_true("untracked.txt" %in% .git_untracked_not_ignored_get())
    expect_length(.git_changed_filter("tracked.txt"), 0L)
    .git_commit_all("Include new files", add_untracked = TRUE)
    expect_identical(nrow(gert::git_status()), 0L)
  })
}

test_that("both Git backends commit tracked deletions independently of new files", {
  skip_if_not_installed("gert")
  skip_if(!.git_system_check_git())
  for (use_gert in c(FALSE, TRUE)) {
    withr::local_envvar(PROJR_GIT_USE_GERT = as.character(use_gert))
    for (add in c(FALSE, TRUE)) {
      usethis::with_project(
        withr::local_tempdir(),
        {
          gert::git_init()
          .test_setup_project_git_config()
          # Git checks the working tree even when gert staged the files.
          gert::git_config_set("core.autocrlf", "false")
          git <- function(...) processx::run("git", c(...))$stdout
          writeLines("old", "old script[1].R")
          writeLines("keep", "file1")
          writeLines("delete", "file[1]")
          writeLines("before", "current.R")
          .git_commit_all("Initial scripts")

          file.remove("old script[1].R", "file[1]")
          dir.create("old script[1].R")
          writeLines("new", "old script[1].R/new")
          writeLines("after", "current.R")
          .git_commit_all("Replace scripts", add_untracked = add)

          expected <- c("current.R", "file1", if (add) "old script[1].R/new")
          tree <- git("ls-tree", "-r", "--name-only", "HEAD")
          expect_setequal(strsplit(tree, "\n")[[1L]], expected)
          expect_identical(trimws(git("show", "HEAD:current.R")), "after")
          expect_identical(git("diff", "--cached", "--name-only"), "")
          expect_identical(git("diff", "--name-only"), "")
          expect_identical(readLines("old script[1].R/new"), "new")
        },
        force = TRUE,
        quiet = TRUE
      )
    }
  }
})

test_that("both Git backends stage a tracked script replaced by a link", {
  skip_on_os("windows")
  skip_if_not_installed("gert")
  skip_if(!.git_system_check_git())
  for (use_gert in c(FALSE, TRUE)) {
    withr::local_envvar(PROJR_GIT_USE_GERT = as.character(use_gert))
    for (add in c(FALSE, TRUE)) {
      usethis::with_project(
        withr::local_tempdir(),
        quiet = TRUE,
        force = TRUE,
        {
          gert::git_init()
          .test_setup_project_git_config()
          git <- function(...) processx::run("git", c(...))$stdout
          writeLines("old", "old.R")
          writeLines("first", "current.R")
          .git_commit_all("Initial scripts")
          file.remove("old.R")
          skip_if_not(file.symlink("current.R", "old.R"))
          writeLines("second", "current.R")
          .git_commit_all("Link", add_untracked = add)
          expect_match(git("ls-tree", "HEAD", "old.R"), "^120000 ")
          expect_match(git("ls-files", "--stage", "old.R"), "^120000 ")
          expect_identical(git("show", "HEAD:old.R"), "current.R")
          expect_identical(git("status", "--short"), "")
        }
      )
    }
  }
})

test_that("gert stages deletion of former children without following a replacement link", {
  skip_on_os("windows")
  skip_if_not_installed("gert")
  withr::local_envvar(
    PROJR_GIT_USE_GERT = "TRUE",
    PATH = withr::local_tempdir()
  )
  for (add in c(FALSE, TRUE)) {
    usethis::with_project(withr::local_tempdir(), quiet = TRUE, force = TRUE, {
      gert::git_init()
      .test_setup_project_git_config()
      dir.create("x/nested", recursive = TRUE)
      writeLines("keep", "x/nested/file.R")
      writeLines("first", "current.R")
      gert::git_add(".")
      gert::git_commit("Initial scripts")
      expect_true(file.rename("x", "folder"))
      skip_if_not(file.symlink("folder", "x"))
      writeLines("second", "current.R")
      .git_commit_all("Move and link", add_untracked = add)
      expected <- c("current.R", if (add) c("x", "folder/nested/file.R"))
      expect_setequal(gert::git_ls(ref = "HEAD")$path, expected)
      expect_setequal(gert::git_ls()$path, expected)
      expect_identical(Sys.readlink("x"), "folder")
      expect_identical(readLines("folder/nested/file.R"), "keep")
    })
  }
})

test_that("gert treats wildcards and trailing whitespace literally in deletions", {
  skip_on_os("windows")
  skip_if_not_installed("gert")
  skip_if(!.git_system_check_git())
  withr::local_envvar(PROJR_GIT_USE_GERT = "TRUE")
  for (add in c(FALSE, TRUE)) {
    usethis::with_project(withr::local_tempdir(), quiet = TRUE, force = TRUE, {
      gert::git_init()
      .test_setup_project_git_config()
      removed <- c("foo*.R", "file*", "foo?", "a?.R", "foo.R ", "bar.R\t")
      kept <- c(
        "foo[x].R",
        "foo[more].R",
        "foo1",
        "a[1].R",
        "current.R",
        "foo.R",
        "bar.R"
      )
      for (path in c(removed, kept)) {
        writeLines("first", path)
      }
      processx::run("git", c("add", "--all"))
      gert::git_commit("Initial files")
      file.remove(removed)
      writeLines("second", "current.R")
      .git_commit_all("Second", add_untracked = add)
      expect_true(all(file.exists(kept)))
      expect_setequal(gert::git_ls(ref = "HEAD")$path, kept)
      expect_setequal(gert::git_ls()$path, kept)
      expect_equal(nrow(gert::git_status()), 0L)
    })
  }
})

test_that("gert stages literal leading punctuation alongside a tilde directory", {
  skip_if_not_installed("gert")
  withr::local_envvar(PROJR_GIT_USE_GERT = "TRUE")
  for (special in c("#old.R", "!", "!foo[1].R")) {
    for (add in c(FALSE, TRUE)) {
      usethis::with_project(
        withr::local_tempdir(),
        quiet = TRUE,
        force = TRUE,
        {
          gert::git_init()
          .test_setup_project_git_config()
          dir.create("./~")
          writeLines("keep", "./~/x")
          writeLines("first", special)
          gert::git_add(".")
          gert::git_commit("Initial files")

          writeLines("second", special)
          writeLines("other", "other.R")
          .git_commit_all("Edit", add_untracked = add)
          kept <- c("~/x", if (add) "other.R")
          expect_setequal(gert::git_ls(ref = "HEAD")$path, c(kept, special))
          expect_false(special %in% gert::git_status()$file)

          file.remove(special)
          .git_commit_all("Delete", add_untracked = add)
          expect_setequal(gert::git_ls(ref = "HEAD")$path, kept)
          expect_setequal(gert::git_ls()$path, kept)
          expect_identical(readLines("./~/x"), "keep")
        }
      )
    }
  }
})

test_that("gert refuses a deletion pattern that also names a tracked file", {
  skip_if_not_installed("gert")
  withr::local_envvar(PROJR_GIT_USE_GERT = "TRUE")
  usethis::with_project(withr::local_tempdir(), quiet = TRUE, force = TRUE, {
    gert::git_init()
    .test_setup_project_git_config()
    writeLines("delete", "file[1]")
    writeLines("keep", "file[[]1]")
    gert::git_add(".")
    gert::git_commit("Initial files")
    file.remove("file[1]")
    expect_error(.git_commit_all("Delete"), "outside the selected paths")
    expect_setequal(gert::git_ls()$path, c("file[1]", "file[[]1]"))
  })
})

test_that("gert rejects case aliases before staging deletions", {
  skip_if_not_installed("gert")
  withr::local_envvar(PROJR_GIT_USE_GERT = "TRUE")
  for (paths in list(
    c("foo[1].R", "FOO[[]1].R"),
    c("old.R", "Old.R"),
    c("file", "FILE/nested/sibling")
  )) {
    usethis::with_project(withr::local_tempdir(), quiet = TRUE, force = TRUE, {
      gert::git_init()
      .test_setup_project_git_config()
      writeLines("delete", paths[1])
      skip_if(file.exists(toupper(paths[1])), "case-insensitive filesystem")
      if (dirname(paths[2]) != ".") {
        dir.create(dirname(paths[2]), recursive = TRUE)
      }
      writeLines("keep", paths[2])
      gert::git_add(".")
      gert::git_commit("Initial files")
      gert::git_config_set("core.ignorecase", "true")
      file.remove(paths[1])
      expect_error(.git_commit_all("Delete"), "outside the selected paths")
      expect_setequal(gert::git_ls()$path, paths)
    })
  }
})

test_that("gert refuses case-only renames and ambiguous type changes before staging", {
  skip_on_os("windows")
  skip_if_not_installed("gert")
  withr::local_envvar(PROJR_GIT_USE_GERT = "TRUE")
  for (rename in c(TRUE, FALSE)) {
    usethis::with_project(withr::local_tempdir(), quiet = TRUE, force = TRUE, {
      gert::git_init()
      .test_setup_project_git_config()
      writeLines("old", "old.R")
      skip_if(file.exists("OLD.R"), "case-insensitive filesystem")
      writeLines("first", "current.R")
      writeLines("remove", "removed.R")
      gert::git_add(".")
      head <- gert::git_commit("Initial files")
      gert::git_config_set("core.ignorecase", "true")
      if (rename) {
        file.rename("old.R", "OLD.R")
      } else {
        file.remove("old.R")
        skip_if_not(file.symlink("current.R", "old.R"))
        dir.create("OLD.R")
        writeLines("private", "OLD.R/private.txt")
      }
      file.remove("removed.R")
      writeLines("second", "current.R")
      before <- .pub_file_bytes(".git/index")
      for (add in c(FALSE, TRUE)) {
        expect_error(
          .git_commit_all("Second", add_untracked = add),
          "Check filename case"
        )
        expect_identical(.pub_file_bytes(".git/index"), before)
        expect_identical(gert::git_log(max = 1)$commit[[1]], head)
      }
    })
  }
})

test_that("gert checks case aliases inside new directories only when adding them", {
  skip_if_not_installed("gert")
  withr::local_envvar(PROJR_GIT_USE_GERT = "TRUE")
  usethis::with_project(withr::local_tempdir(), quiet = TRUE, force = TRUE, {
    gert::git_init()
    .test_setup_project_git_config()
    writeLines("old", "current.R")
    gert::git_add(".")
    gert::git_commit("Initial file")
    gert::git_config_set("core.ignorecase", "true")
    dir.create("new/scripts", recursive = TRUE)
    writeLines("first", "new/scripts/old.R")
    skip_if(file.exists("new/scripts/OLD.R"), "case-insensitive filesystem")
    writeLines("other", "new/scripts/OLD.R")
    writeLines("edited", "current.R")
    before <- .pub_file_bytes(".git/index")
    expect_error(.git_commit_all("Include"), "Check filename case")
    expect_identical(.pub_file_bytes(".git/index"), before)
    .git_commit_all("Exclude", add_untracked = FALSE)
    expect_identical(gert::git_ls(ref = "HEAD")$path, "current.R")
  })
})

test_that("gert refuses absent skip-worktree files with or without the Git CLI", {
  skip_if_not_installed("gert")
  skip_if(!.git_system_check_git())
  withr::local_envvar(PROJR_GIT_USE_GERT = "TRUE")
  usethis::with_project(withr::local_tempdir(), quiet = TRUE, force = TRUE, {
    gert::git_init()
    .test_setup_project_git_config()
    writeLines("keep", "excluded.R")
    writeLines("first", "current.R")
    gert::git_add(".")
    head <- gert::git_commit("Initial files")
    processx::run("git", c("update-index", "--skip-worktree", "excluded.R"))
    file.remove("excluded.R")
    writeLines("second", "current.R")
    before <- .pub_file_bytes(".git/index")
    for (path in c(Sys.getenv("PATH"), withr::local_tempdir())) {
      withr::with_envvar(c(PATH = path), {
        for (add in c(FALSE, TRUE)) {
          expect_error(.git_commit_all("Second", add), "skip-worktree")
          expect_identical(.pub_file_bytes(".git/index"), before)
          expect_identical(gert::git_log(max = 1)$commit[[1]], head)
        }
      })
    }
  })
})

test_that("gert refuses unverified deletions below inaccessible directories", {
  skip_on_os("windows")
  skip_if_not_installed("gert")
  withr::local_envvar(PROJR_GIT_USE_GERT = "TRUE")
  usethis::with_project(withr::local_tempdir(), quiet = TRUE, force = TRUE, {
    gert::git_init()
    .test_setup_project_git_config()
    dir.create("hidden/data", recursive = TRUE)
    writeLines("keep", "hidden/data/file.csv")
    writeLines("first", "current.R")
    gert::git_add(".")
    head <- gert::git_commit("Initial files")
    writeLines("second", "current.R")
    before <- .pub_file_bytes(".git/index")
    for (mode in c("0111", "0000")) {
      Sys.chmod("hidden", mode)
      tryCatch(
        {
          skip_if(
            file.access("hidden", 4L) == 0L,
            "can still list the directory"
          )
          for (add in c(FALSE, TRUE)) {
            expect_error(
              .git_commit_all("Second", add),
              "inaccessible directory"
            )
            expect_identical(.pub_file_bytes(".git/index"), before)
            expect_identical(gert::git_log(max = 1)$commit[[1]], head)
          }
        },
        finally = Sys.chmod("hidden", "0755")
      )
    }
  })
})

test_that("gert keeps an intact script when an ignored case alias hides it", {
  skip_if_not_installed("gert")
  withr::local_envvar(PROJR_GIT_USE_GERT = "TRUE")
  usethis::with_project(withr::local_tempdir(), quiet = TRUE, force = TRUE, {
    gert::git_init()
    .test_setup_project_git_config()
    dir.create("x")
    skip_if(dir.exists("X"), "case-insensitive filesystem")
    writeLines("private.csv", ".gitignore")
    writeLines("original", "x/file.R")
    writeLines("first", "current.R")
    gert::git_add(".")
    head <- gert::git_commit("Initial files")
    gert::git_config_set("core.ignorecase", "true")
    dir.create("X")
    writeLines("private", "X/private.csv")
    writeLines("second", "current.R")
    changes <- gert::git_status(staged = FALSE)
    skip_if_not(
      "x/file.R" %in% changes$file[changes$status == "deleted"],
      "gert sees the tracked file"
    )
    before <- .pub_file_bytes(".git/index")
    for (add in c(FALSE, TRUE)) {
      expect_error(.git_commit_all("Second", add), "path still exists.*x/file")
      expect_identical(.pub_file_bytes(".git/index"), before)
      expect_identical(gert::git_log(max = 1)$commit[[1]], head)
    }
    expect_identical(readLines("x/file.R"), "original")
  })
})

test_that("gert refuses a reported deletion of a dangling symlink", {
  skip_on_os("windows")
  usethis::with_project(withr::local_tempdir(), quiet = TRUE, force = TRUE, {
    skip_if_not(file.symlink("missing", "link"))
    expect_error(
      .git_check_deletions_gert("link", "link"),
      "path still exists.*link"
    )
  })
})

test_that("gert restores staging after an add fails following a removal", {
  skip_if_not_installed("gert")
  usethis::with_project(withr::local_tempdir(), quiet = TRUE, force = TRUE, {
    gert::git_init()
    .test_setup_project_git_config()
    writeLines("old", "old.R")
    writeLines("first", "item[1].R")
    gert::git_add(".")
    gert::git_commit("Initial files")
    file.remove("old.R")
    writeLines("second", "item[1].R")
    writeLines("untracked", "item[[]1].R")
    writeLines("build: {steps: [], git: {push: false}}", "_projr.yml")
    writeLines("0.0.1", "VERSION")
    withr::local_envvar(
      PATH = withr::local_tempdir(),
      PROJR_GIT_USE_GERT = "TRUE"
    )
    .build_recovery_start(getwd())
    before <- .pub_file_bytes(".git/index")
    staged <- .build_recovery_git_index("pre")
    expect_error(
      .git_commit_all("Delete", add_untracked = FALSE, on_staged = staged),
      "outside the selected paths"
    )
    expect_true(.build_recovery_restore())
    expect_identical(.pub_file_bytes(".git/index"), before)
  })
})

test_that("git reports repository identity and the latest commit", {
  .test_git_identity("git")
})

test_that("git distinguishes modified, ignored and untracked files", {
  .test_git_changes("git")
})

test_that("gert reports repository identity and the latest commit", {
  .test_git_identity("gert")
})

test_that("gert distinguishes modified, ignored and untracked files", {
  .test_git_changes("gert")
})

test_that(".git_add_file_git works", {
  skip_if(.is_test_cran())
  skip_if(!.git_system_check_git())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .git_init()
      .test_setup_project_git_config()

      # Create a file
      writeLines("test content", "test.txt")

      # Add the file using git CLI
      result <- .git_add_file_git("test.txt")

      # Check file is staged
      status <- gert::git_status()
      expect_true("test.txt" %in% status$file)
      expect_true("new" %in% status$status)
    }
  )
})

test_that("Git identities are written only to the fixture repository", {
  skip_if_not_installed("gert")
  config <- withr::local_tempfile()
  writeLines(
    c("[user]", "  name = Original User", "  email = original@example.test"),
    config
  )
  bytes <- function(path) readBin(path, "raw", file.size(path))
  original <- bytes(config)
  withr::local_envvar(c(GIT_CONFIG_GLOBAL = config))
  testthat::local_mocked_bindings(
    git_config_global_set = function(...) {
      stop("Unexpected global Git config write")
    },
    .package = "gert"
  )
  for (backend in c("git", "gert")) {
    if (backend == "git" && !.git_system_check_git()) {
      next
    }
    withr::local_envvar(c(PROJR_GIT_USE_GERT = as.character(backend == "gert")))
    project <- .test_setup_project()
    usethis::with_project(project, {
      .init_git_config_ind_set("user.name", "Fixture Author")
      .init_git_config_ind_set("user.email", "fixture@example.test")
      cfg <- gert::git_config(repo = project)
      local <- cfg[cfg$level == "local", ]
      expect_equal(local$value[local$name == "user.name"], "Fixture Author")
      expect_equal(
        local$value[local$name == "user.email"],
        "fixture@example.test"
      )
      nested <- file.path(project, "child")
      dir.create(nested)
      expect_error(.test_setup_project_git_config(nested), "temporary fixture")
    })
    expect_identical(bytes(config), original)
  }
})

test_that("Git CLI reports rejected writes and can retry without an empty commit", {
  skip_if_not_installed("gert")
  skip_if(!.git_system_check_git())
  withr::local_envvar(c(
    PROJR_GIT_USE_GERT = "FALSE",
    PROJR_OUTPUT_LEVEL = "none"
  ))
  withr::local_dir(withr::local_tempdir())
  gert::git_init()
  .test_setup_project_git_config()
  writeLines("first", "my results.txt")
  expect_error(.git_add_file_git("missing-file"), "git add failed")
  .git_commit_all("First build")
  expect_false(.git_commit_all())
  expect_false(.git_commit_file_git("my results.txt", "No new changes"))
  upstream <- withr::local_tempdir()
  gert::git_init(upstream, bare = TRUE)
  gert::git_remote_add(upstream)
  gert::git_push("origin", set_upstream = TRUE)
  first <- gert::git_info()$commit

  writeLines("second", "my results.txt")
  hook <- file.path(".git", "hooks", "pre-commit")
  writeLines(c("#!/bin/sh", "exit 1"), hook)
  Sys.chmod(hook, "0755")
  expect_error(.git_commit_all("Second build"), "git commit failed")
  expect_identical(gert::git_info()$commit, first)
  unlink(hook)
  .git_commit_all("Second build")
  reject <- file.path(upstream, "hooks", "pre-receive")
  writeLines(
    c(
      "#!/bin/sh",
      "echo 'https://fixture:sample-token@example.invalid' >&2",
      "exit 1"
    ),
    reject
  )
  Sys.chmod(reject, "0755")
  error <- expect_error(
    .git_push_git(stdout = TRUE, stderr = TRUE),
    "git push failed"
  )
  expect_match(conditionMessage(error), "https://example.invalid", fixed = TRUE)
  expect_false(grepl("sample-token", conditionMessage(error), fixed = TRUE))
  expect_identical(gert::git_log(repo = upstream)$commit[1], first)
  unlink(reject)
  expect_true(.git_push_git(stdout = TRUE, stderr = TRUE))
  expect_identical(
    gert::git_log(repo = upstream)$commit[1],
    gert::git_info()$commit
  )

  for (level in c("std", "debug")) {
    withr::local_envvar(c(PROJR_OUTPUT_LEVEL = level))
    files <- sprintf("results-%s-%d.txt", level, seq_len(32))
    file.create(files)
    .git_add_file_git(files)
    lines <- .git_commit_staged_git("Add results", stdout = TRUE, stderr = TRUE)
    expect_length(lines, 0L)
    expect_true(all(files %in% gert::git_ls()$path))
  }
})


test_that("a branch without an upstream does not fetch a configured remote", {
  skip_if(Sys.which("git") == "")
  project <- withr::local_tempdir()
  withr::local_dir(project)
  writeLines("{}", "_projr.yml")
  withr::local_envvar(PROJR_GIT_USE_GERT = "false")
  expect_equal(system2("git", c("init", "--quiet")), 0L)
  expect_equal(
    system2("git", c("remote", "add", "origin", "../unavailable")),
    0L
  )
  expect_false(.git_check_behind())
})

test_that("production builds do not commit credential files", {
  skip_if(!.git_system_check_git())
  dir_test <- .test_setup_project(set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      writeLines("GITHUB_PAT=not-a-real-token", ".Renviron")
      writeLines("TOKEN=not-a-real-token", ".env")
      projr_build_patch(msg = "Test credentials stay untracked")
      tracked <- system2("git", c("ls-files"), stdout = TRUE)
      expect_false(any(c(".Renviron", ".env") %in% tracked))
      expect_true(file.exists(".Renviron"))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("git arguments reach git literally, not through the shell", {
  skip_if(!.git_system_check_git())
  skip_on_os("windows")
  withr::local_envvar(PROJR_GIT_USE_GERT = "false")
  dir_test <- .test_setup_project(set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      file <- "a;touch INJECTED_FILE"
      writeLines("x", file)
      expect_identical(.git_changed_filter_git(file), file)
      url <- "https://example.invalid/r.git;touch INJECTED_URL"
      .git_remote_add("extra", url)
      expect_identical(.gh_git_exec(c("remote", "get-url", "extra")), url)
      .git_commit_file(file, "Message with $(touch INJECTED_MSG) and 'quotes'")
      expect_identical(
        system2("git", c("log", "-1", "--format=%s"), stdout = TRUE),
        "Message with $(touch INJECTED_MSG) and 'quotes'"
      )
      expect_false(any(file.exists(
        c("INJECTED_FILE", "INJECTED_URL", "INJECTED_MSG")
      )))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("paths become valid R string literals", {
  path <- "/tmp/it's a \"dir\"\\x"
  expect_identical(eval(parse(text = .r_string(path))[[1L]]), path)
})

test_that("Git diagnostics redact credentials and signed query strings", {
  skip_if(Sys.which("git") == "")
  withr::local_dir(withr::local_tempdir())
  processx::run("git", c("init", "--quiet"))
  url <- "https://user:fixture-password@example.invalid/data?sig=fixture-signature"
  # get-url only looks up a remote name in this local repository.
  error <- tryCatch(
    .git_run_write(c("remote", "get-url", url), stdout = TRUE, stderr = TRUE),
    error = identity
  )
  expect_s3_class(error, "error")
  expect_match(conditionMessage(error), "example.invalid/data")
  expect_false(grepl("fixture-|sig=", conditionMessage(error)))
})

test_that("selective Git commits treat filenames literally", {
  skip_if(Sys.which("git") == "")
  for (backend in c("git", "gert")) {
    if (backend == "gert" && !requireNamespace("gert", quietly = TRUE)) {
      next
    }
    repo <- withr::local_tempdir()
    withr::with_dir(repo, {
      processx::run("git", c("init", "--quiet"))
      processx::run("git", c("config", "user.name", "Test"))
      processx::run("git", c("config", "user.email", "test@example.invalid"))
      writeLines("selected", "set[1].csv")
      writeLines("separate", "set1.csv")
      if (backend == "gert") {
        gert::git_add("set1.csv")
        expect_error(
          .git_commit_file_gert("set[1].csv", "data"),
          "Unrelated files"
        )
        # Unstage with gert: Git for Windows may see gert's staged bytes as
        # differing from the file (line endings) and refuse `git rm --cached`.
        gert::git_rm("set1.csv")
        .git_commit_file_gert("set[1].csv", "data")
      } else {
        .git_commit_file_git("set[1].csv", "data")
      }
      expect_identical(
        trimws(processx::run("git", c("ls-files"))$stdout),
        "set[1].csv"
      )
    })
  }
})

test_that("gert commits a selected file named through a linked path", {
  skip_if_not_installed("gert")
  skip_on_os("windows")
  repo <- withr::local_tempdir()
  link <- file.path(withr::local_tempdir(), "link")
  fs::link_create(repo, link)
  gert::git_init(repo)
  gert::git_config_set("user.name", "Test", repo = repo)
  gert::git_config_set("user.email", "test@example.invalid", repo = repo)
  writeLines("selected", file.path(repo, "data.csv"))
  # Spelled differently from gert's repository path (#1199).
  withr::with_dir(
    repo,
    .git_commit_file_gert(file.path(link, "data.csv"), "data")
  )
  expect_identical(gert::git_ls(repo = repo)$path, "data.csv")
})

test_that("build ignores cover local credentials created after preflight", {
  skip_if(Sys.which("git") == "")
  withr::local_dir(withr::local_tempdir())
  processx::run("git", c("init", "--quiet"))
  writeLines("{}", "_projr.yml")
  writeLines("Package: fixture", "DESCRIPTION")
  .ignore_project_state()
  writeLines("TOKEN=fixture", "_environment.local")
  expect_identical(
    processx::run("git", c("check-ignore", "--", "_environment.local"))$status,
    0L
  )
  rules <- readLines(".Rbuildignore")
  expect_true(any(vapply(rules, grepl, logical(1), x = "_environment.local")))
})

test_that("production build preflight stops before scripts when Git ignores build records", {
  skip_if(Sys.which("git") == "")
  withr::local_envvar(PROJR_GIT_USE_GERT = "false")
  dir_test <- .test_setup_project(
    git = TRUE,
    github = FALSE,
    set_env_var = TRUE
  )
  usethis::with_project(
    path = dir_test,
    code = {
      writeLines(
        c(
          "directories:",
          "  docs:",
          "    path: docs",
          "  output:",
          "    path: _output",
          "build:",
          "  steps:",
          "    - run.R",
          "  git:",
          "    commit: true",
          "    push: false"
        ),
        "_projr.yml"
      )
      writeLines('writeLines("ran", "ran.txt")', "run.R")
      writeLines("docs", ".gitignore")
      version_before <- projr_version_get()

      err <- expect_error(
        projr_build_patch(msg = "Should fail in preflight"),
        "Git ignore rules block required production build record path\\(s\\):"
      )
      expect_match(
        conditionMessage(err),
        "\\.projr/manifests/docs/versions\\.csv \\(matched by \\.gitignore:1:docs\\)"
      )
      expect_false(file.exists("ran.txt"))
      expect_identical(projr_version_get(), version_before)

      # Development builds do not commit build records, so they still run.
      expect_true(projr_build_dev())
      expect_true(file.exists("ran.txt"))
      unlink("ran.txt")

      # Negating the manifest path unblocks the production build.
      writeLines(c("docs", "!/.projr/manifests/docs/"), ".gitignore")
      expect_true(projr_build_patch(msg = "Passes after negation"))
      expect_true(file.exists("ran.txt"))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("preflight handles negation rules, snapshot globs, and disabled Git commits", {
  skip_if(Sys.which("git") == "")
  withr::local_envvar(PROJR_GIT_USE_GERT = "false")
  dir_test <- .test_setup_project(
    git = TRUE,
    github = FALSE,
    set_env_var = TRUE
  )
  usethis::with_project(
    path = dir_test,
    code = {
      writeLines(
        c(
          "directories:",
          "  docs:",
          "    path: docs",
          "  output:",
          "    path: _output",
          "build:",
          "  steps: []",
          "  git:",
          "    commit: true",
          "    push: false"
        ),
        "_projr.yml"
      )
      # *.csv with !versions.csv leaves versions.csv unignored, but blocks
      # new files-<snapshot>.csv files.
      writeLines(c("*.csv", "!versions.csv"), ".gitignore")
      err <- expect_error(
        .build_git_check_build_record_ignored(TRUE, "0.0.1"),
        "files-<snapshot>\\.csv \\(matched by \\.gitignore:1:\\*\\.csv\\)"
      )
      expect_false(grepl("versions\\.csv", conditionMessage(err)))

      # Unignoring files-*.csv clears the preflight check.
      writeLines(c("*.csv", "!versions.csv", "!files-*.csv"), ".gitignore")
      expect_true(.build_git_check_build_record_ignored(TRUE, "0.0.1"))

      # Ignoring build record JSON files is caught.
      writeLines("*.json", ".gitignore")
      expect_error(
        .build_git_check_build_record_ignored(TRUE, "0.0.1"),
        "\\.projr/builds/v0\\.0\\.1\\.json \\(matched by \\.gitignore:1:\\*\\.json\\)"
      )

      # Disabling Git commits skips the check.
      writeLines(
        c(
          "directories:",
          "  docs:",
          "    path: docs",
          "build:",
          "  steps: []",
          "  git:",
          "    commit: false"
        ),
        "_projr.yml"
      )
      expect_false(.build_git_check_build_record_ignored(TRUE, "0.0.1"))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("production build preflight checks ignored build records with gert", {
  skip_if_not_installed("gert")
  dir_test <- .test_setup_project(
    git = TRUE,
    github = FALSE,
    set_env_var = TRUE
  )
  usethis::with_project(
    path = dir_test,
    code = {
      writeLines(
        c(
          "directories:",
          "  docs:",
          "    path: docs",
          "build:",
          "  steps: []",
          "  git:",
          "    commit: true",
          "    push: false"
        ),
        "_projr.yml"
      )
      writeLines("docs", ".gitignore")
      local_mocked_bindings(.git_system_get = function() "gert")
      expect_error(
        .build_git_check_build_record_ignored(TRUE, "0.0.1"),
        "\\.projr/manifests/docs/versions\\.csv"
      )
      writeLines(c("docs", "!/.projr/manifests/docs/"), ".gitignore")
      expect_true(.build_git_check_build_record_ignored(TRUE, "0.0.1"))
    },
    force = TRUE,
    quiet = TRUE
  )
})
