.test_reconcile_git <- function(root, args) {
  res <- processx::run("git", args = args, wd = root, error_on_status = FALSE)
  res
}

.test_reconcile_commit_dev_ver <- function(root) {
  paths <- c("VERSION", "DESCRIPTION")
  paths <- paths[file.exists(file.path(root, paths))]
  if (length(paths)) {
    .test_reconcile_git(root, c("add", "--", paths))
    .test_reconcile_git(root, c("commit", "-m", "Bump dev version"))
  }
}

.test_reconcile_init_repo <- function(path) {
  fs::dir_create(path)
  withr::local_dir(path)
  yml <- list(
    directories = list(
      output = list(path = "_output"),
      docs = list(path = "_docs")
    ),
    build = list(
      git = list(commit = TRUE, `add-untracked` = TRUE, push = FALSE),
      restrictions = list(
        branch = TRUE,
        not_behind_git = FALSE,
        not_behind_remote = FALSE
      ),
      scripts = list()
    )
  )
  yaml::write_yaml(yml, "_projr.yml")
  writeLines("v0.0.0-1", "VERSION")

  .test_reconcile_git(path, c("init", "-b", "main"))
  .test_reconcile_git(path, c("config", "user.name", "Test User"))
  .test_reconcile_git(path, c("config", "user.email", "test@example.com"))
  .test_reconcile_git(path, c("config", "commit.gpgsign", "false"))
  writeLines("base", file.path(path, "base.R"))
  .test_reconcile_git(path, c("add", "-A"))
  .test_reconcile_git(path, c("commit", "-m", "Initial commit"))

  fs::dir_create(file.path(path, "_output"))
  writeLines("v1", file.path(path, "_output", "out.txt"))
  projr_build_patch(msg = "Initial build", project = path)
  .test_reconcile_commit_dev_ver(path)
  invisible(path)
}

test_that("projr_reconcile validates inputs and refuses dirty trees", {
  skip_if(.is_test_select())
  skip_if(!nzchar(Sys.which("git")))

  root <- withr::local_tempdir()
  .test_reconcile_init_repo(root)

  usethis::with_project(
    root,
    {
      expect_error(
        projr_reconcile(strategy = "invalid"),
        "strategy"
      )
      expect_error(
        projr_reconcile(commit = "yes"),
        "commit"
      )
      expect_error(
        projr_reconcile(msg = 123),
        "msg"
      )
      expect_error(
        projr_reconcile(strategy = "ours"),
        "No Git merge is in progress"
      )

      # Dirty tree outside a merge is refused.
      writeLines("dirty", file.path(root, "untracked.txt"))
      expect_error(
        projr_reconcile(),
        "Working tree is not clean"
      )
      unlink(file.path(root, "untracked.txt"))

      # Clean tree outside a merge is a safe no-op.
      res <- projr_reconcile()
      expect_identical(res, character())
    },
    quiet = TRUE
  )
})

test_that("projr_reconcile merges disjoint production versions without committing by default", {
  skip_if(.is_test_select())
  skip_if(!nzchar(Sys.which("git")))

  root <- withr::local_tempdir()
  .test_reconcile_init_repo(root)

  # Cut feature branch from v0.0.1-1 and run a minor build (v0.1.0).
  .test_reconcile_git(root, c("checkout", "-b", "feature"))
  writeLines("feature code", file.path(root, "feature.R"))
  writeLines("feature output", file.path(root, "_output", "out.txt"))
  usethis::with_project(
    root,
    projr_build_minor(msg = "Feature minor build", project = root),
    quiet = TRUE
  )
  .test_reconcile_commit_dev_ver(root)

  # Back on main, run a patch build (v0.0.2).
  .test_reconcile_git(root, c("checkout", "main"))
  writeLines("main code", file.path(root, "main_work.R"))
  writeLines("main output", file.path(root, "_output", "out.txt"))
  usethis::with_project(
    root,
    projr_build_patch(msg = "Main patch build", project = root),
    quiet = TRUE
  )
  .test_reconcile_commit_dev_ver(root)

  # Merging feature into main creates bookkeeping conflicts only.
  merge_res <- .test_reconcile_git(root, c("merge", "feature"))
  expect_false(identical(merge_res$status, 0L))

  usethis::with_project(
    root,
    {
      changed <- projr_reconcile(strategy = "merge", commit = FALSE)
      expect_true("VERSION" %in% changed)
      expect_true("CHANGELOG.md" %in% changed)
      expect_true(".projr/manifests/output/versions.csv" %in% changed)

      # Never commits on its own unless asked.
      expect_true(.reconcile_in_merge(root))
      expect_identical(.reconcile_git_unmerged(root), character())

      # Higher version kept.
      expect_identical(
        trimws(readLines(file.path(root, "VERSION"), warn = FALSE)),
        "v0.1.0"
      )

      # Both build records and both source files preserved.
      expect_true(file.exists(file.path(root, ".projr/builds/v0.0.2.json")))
      expect_true(file.exists(file.path(root, ".projr/builds/v0.1.0.json")))
      expect_true(file.exists(file.path(root, "main_work.R")))
      expect_true(file.exists(file.path(root, "feature.R")))

      # versions.csv is valid and sorted with all three versions.
      idx <- .manifest_store_read_index(
        file.path(root, ".projr/manifests/output/versions.csv")
      )
      expect_identical(idx$version, c("v0.0.1", "v0.0.2", "v0.1.0"))

      expect_true(all(.reconcile_is_bookkeeping(c(
        ".projr/manifests/FORMAT",
        ".projr/manifests/.gitattributes",
        paste0(".projr/manifests/output/files-", idx$snapshot, ".csv")
      ))))

      # CHANGELOG.md regenerated in descending order.
      cl <- readLines(file.path(root, "CHANGELOG.md"), warn = FALSE)
      pos_010 <- grep("v0\\.1\\.0", cl)[1L]
      pos_002 <- grep("v0\\.0\\.2", cl)[1L]
      expect_true(pos_010 < pos_002)

      # Explicit commit works cleanly.
      projr_reconcile(strategy = "merge", commit = TRUE, msg = "Merge feature")
      expect_false(.reconcile_in_merge(root))
    },
    quiet = TRUE
  )
})

test_that("projr_reconcile refuses colliding versions in merge mode and resolves them in ours/theirs modes", {
  skip_if(.is_test_select())
  skip_if(!nzchar(Sys.which("git")))

  root <- withr::local_tempdir()
  .test_reconcile_init_repo(root)

  # Feature branch builds v0.0.2 AND v0.0.3.
  .test_reconcile_git(root, c("checkout", "-b", "feature"))
  writeLines("good stuff", file.path(root, "good_stuff.R"))
  writeLines("feature v2", file.path(root, "_output", "out.txt"))
  usethis::with_project(
    root,
    projr_build_patch(msg = "Feature v0.0.2", project = root),
    quiet = TRUE
  )
  writeLines("feature v3", file.path(root, "_output", "out.txt"))
  usethis::with_project(
    root,
    projr_build_patch(msg = "Feature v0.0.3", project = root),
    quiet = TRUE
  )
  .test_reconcile_commit_dev_ver(root)

  # Main also builds v0.0.2 (collision!).
  .test_reconcile_git(root, c("checkout", "main"))
  writeLines("main work", file.path(root, "main_only.R"))
  writeLines("main v2", file.path(root, "_output", "out.txt"))
  usethis::with_project(
    root,
    projr_build_patch(msg = "Main v0.0.2", project = root),
    quiet = TRUE
  )
  .test_reconcile_commit_dev_ver(root)

  merge_res <- .test_reconcile_git(root, c("merge", "feature"))
  expect_false(identical(merge_res$status, 0L))

  usethis::with_project(
    root,
    {
      # merge mode must refuse colliding v0.0.2 without touching files.
      unmerged_before <- .reconcile_git_unmerged(root)
      expect_error(
        projr_reconcile(strategy = "merge"),
        "v0\\.0\\.2"
      )
      expect_identical(.reconcile_git_unmerged(root), unmerged_before)

      # ours mode keeps main's bookkeeping, drops feature's orphan v0.0.3.json,
      # and keeps feature's source file good_stuff.R.
      changed <- projr_reconcile(
        strategy = "ours",
        commit = TRUE,
        msg = "Merge feature keeping main bookkeeping"
      )
      expect_true(length(changed) > 0L)
      expect_false(.reconcile_in_merge(root))
      expect_true(file.exists(file.path(root, "good_stuff.R")))
      expect_true(file.exists(file.path(root, "main_only.R")))
      expect_false(file.exists(file.path(root, ".projr/builds/v0.0.3.json")))
      expect_identical(
        trimws(readLines(file.path(root, "VERSION"), warn = FALSE)),
        "v0.0.2"
      )
      idx <- .manifest_store_read_index(
        file.path(root, ".projr/manifests/output/versions.csv")
      )
      expect_identical(idx$version, c("v0.0.1", "v0.0.2"))

      # A fresh production build on the reconciled repo succeeds cleanly.
      writeLines("combined", file.path(root, "_output", "out.txt"))
      projr_build_patch(msg = "Combined v0.0.3", project = root)
      expect_true(file.exists(file.path(root, ".projr/builds/v0.0.3.json")))
    },
    quiet = TRUE
  )
})

test_that("projr_reconcile supports theirs mode and refuses non-projr merge conflicts", {
  skip_if(.is_test_select())
  skip_if(!nzchar(Sys.which("git")))

  root <- withr::local_tempdir()
  .test_reconcile_init_repo(root)

  # Feature branch edits base.R (will conflict!) and builds v0.0.2.
  .test_reconcile_git(root, c("checkout", "-b", "feature"))
  writeLines("feature base edit", file.path(root, "base.R"))
  writeLines("feature out", file.path(root, "_output", "out.txt"))
  usethis::with_project(
    root,
    projr_build_patch(msg = "Feature v0.0.2", project = root),
    quiet = TRUE
  )
  .test_reconcile_commit_dev_ver(root)

  # Main also edits base.R and builds v0.0.2.
  .test_reconcile_git(root, c("checkout", "main"))
  writeLines("main base edit", file.path(root, "base.R"))
  writeLines("main out", file.path(root, "_output", "out.txt"))
  usethis::with_project(
    root,
    projr_build_patch(msg = "Main v0.0.2", project = root),
    quiet = TRUE
  )
  .test_reconcile_commit_dev_ver(root)

  merge_res <- .test_reconcile_git(root, c("merge", "feature"))
  expect_false(identical(merge_res$status, 0L))

  usethis::with_project(
    root,
    {
      # Must refuse because base.R is conflicted.
      expect_error(
        projr_reconcile(strategy = "theirs"),
        "base\\.R"
      )

      # Once the user resolves base.R, theirs mode succeeds.
      writeLines("resolved base edit", file.path(root, "base.R"))
      .test_reconcile_git(root, c("add", "--", "base.R"))

      changed <- projr_reconcile(strategy = "theirs", commit = FALSE)
      expect_true(length(changed) > 0L)
      expect_true(.reconcile_in_merge(root))
      expect_identical(.reconcile_git_unmerged(root), character())

      rec <- .buildlog_read_record("v0.0.2")
      expect_identical(rec$message, "Feature v0.0.2")
      expect_identical(
        readLines(file.path(root, "base.R"), warn = FALSE),
        "resolved base edit"
      )
    },
    quiet = TRUE
  )
})

test_that("reconciliation refuses unsupported conflicts before staging any files", {
  skip_if(.is_test_select())
  skip_if(!nzchar(Sys.which("git")))

  root <- withr::local_tempdir()
  .test_reconcile_init_repo(root)
  usethis::with_project(
    root,
    {
      git <- function(...) .reconcile_git(root, c(...))$stdout
      unknown <- c(
        ".projr/manifests/notes.txt",
        ".projr/manifests/output/files-draft.csv",
        ".projr/builds/notes.txt"
      )
      paths <- c("VERSION", unknown)
      commit_paths <- function(version) {
        for (path in paths) {
          writeLines(version, path)
        }
        git("add", "-f", "--", paths)
        git("commit", "-m", version)
      }
      git("checkout", "-b", "feature")
      commit_paths("v0.1.0")
      git("checkout", "main")
      commit_paths("v0.0.2")
      expect_equal(.test_reconcile_git(root, c("merge", "feature"))$status, 1L)
      expect_setequal(.reconcile_git_unmerged(root), paths)

      state <- function() {
        list(
          head = git("rev-parse", "HEAD"),
          index = git("ls-files", "--stage"),
          files = tools::md5sum(paths)
        )
      }
      # A file beside the build records must not mask the manifest conflicts.
      before <- state()
      expect_error(projr_reconcile(), ".projr/builds/notes.txt", fixed = TRUE)
      expect_identical(state(), before)
      writeLines("resolved", ".projr/builds/notes.txt")
      git("add", "--", ".projr/builds/notes.txt")

      before <- state()
      for (strategy in c("merge", "ours", "theirs")) {
        error <- expect_error(projr_reconcile(strategy, commit = TRUE))
        for (path in unknown[1:2]) {
          expect_match(conditionMessage(error), path, fixed = TRUE)
        }
        expect_identical(state(), before)
      }

      # Explicit side selection must preserve a manual resolution too.
      for (path in unknown[1:2]) {
        writeLines("resolved", path)
      }
      git("add", "-f", "--", unknown)
      projr_reconcile("theirs")
      expect_identical(readLines("VERSION"), "v0.1.0")
      for (path in unknown) {
        expect_identical(readLines(path), "resolved")
      }
      expect_length(.reconcile_git_unmerged(root), 0L)
    },
    quiet = TRUE
  )
})

test_that("an invalid merged snapshot leaves the Git merge untouched", {
  skip_if(.is_test_select())
  skip_if(!nzchar(Sys.which("git")))

  root <- withr::local_tempdir()
  .test_reconcile_init_repo(root)
  usethis::with_project(
    root,
    {
      git <- function(...) .reconcile_git(root, c(...))$stdout
      path <- ".projr/manifests/output/versions.csv"
      index <- .manifest_store_read_index(path)
      commit <- function(version, snapshot) {
        writeLines(version, "VERSION")
        writeLines(version, "base.R")
        row <- data.frame(
          label = "output",
          version = version,
          directory_version = version,
          snapshot = snapshot
        )
        .manifest_store_write_csv(rbind(index, row), path)
        git("commit", "-am", version)
      }
      git("checkout", "-b", "feature")
      commit("v0.1.0", "invalid")
      git("checkout", "main")
      commit("v0.0.2", strrep("a", 64))
      expect_equal(.test_reconcile_git(root, c("merge", "feature"))$status, 1L)
      writeLines("resolved", "base.R")
      git("add", "--", "base.R")
      expect_setequal(.reconcile_git_unmerged(root), c("VERSION", path))

      state <- function() {
        list(
          head = git("rev-parse", "HEAD"),
          index = git("ls-files", "--stage"),
          files = tools::md5sum(c("VERSION", path, "base.R"))
        )
      }
      before <- state()
      error <- expect_error(projr_reconcile(commit = TRUE))
      expect_match(conditionMessage(error), path, fixed = TRUE)
      expect_match(conditionMessage(error), "snapshot")
      expect_identical(state(), before)
    },
    quiet = TRUE
  )
})
