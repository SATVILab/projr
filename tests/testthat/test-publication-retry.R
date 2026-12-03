test_that("an accepted build retries only its pending archive with the saved bytes", {
  skip_if(.is_test_select())
  skip_if(.is_test_cran())
  skip_if(Sys.which("git") == "")
  parent <- withr::local_tempdir()
  project <- file.path(parent, "checkout")
  origin <- file.path(parent, "origin")
  first <- file.path(parent, "first")
  second <- file.path(parent, "second")
  git <- function(...) processx::run("git", c(...))
  git("init", "--quiet", "--bare", "-b", "main", origin)
  git("clone", "--quiet", origin, project)
  withr::local_envvar(c(
    GIT_AUTHOR_NAME = "projr test",
    GIT_COMMITTER_NAME = "projr test",
    GIT_AUTHOR_EMAIL = "fixture@example.org",
    GIT_COMMITTER_EMAIL = "fixture@example.org"
  ))
  usethis::with_project(
    project,
    {
      yaml::write_yaml(
        list(
          directories = list(
            output = list(path = "out"),
            `output-alt` = list(path = "alt")
          ),
          remotes = list(
            local = list(
              first = list(path = first),
              second = list(path = second),
              third = list(path = second),
              store = list(path = file.path(parent, "cas"), structure = "cas")
            )
          ),
          build = list(
            git = TRUE,
            scripts = "analysis.R",
            dest = list(
              first = list(content = "output"),
              second = list(content = "output"),
              third = list(content = "output-alt"),
              store = list(content = "output")
            )
          )
        ),
        "_projr.yml"
      )
      writeLines("1.0.0", "VERSION")
      writeLines(
        c(
          'cat("ran\\n", file = "runs", append = TRUE)',
          'writeLines("from build", projr::projr_path_get("output", "result.txt"))'
        ),
        "analysis.R"
      )
      git("add", ".")
      git("commit", "--quiet", "-m", "fixture")
      git("push", "-u", "origin", "main")
      upload <- .pub_upload
      fail <- TRUE
      local_mocked_bindings(.pub_upload = function(type, remote_pre, ...) {
        if (fail && as.character(remote_pre) == second) {
          stop("transfer interrupted")
        }
        upload(type, remote_pre, ...)
      })
      expect_error(projr_build_patch(project = project), "transfer interrupted")
      commit <- trimws(git("--git-dir", origin, "rev-parse", "main")$stdout)
      history_path <- function(path) file.path(path, "BUILD-history.csv")
      completed <- readLines(history_path(first))
      expect_false(file.exists(history_path(second)))
      writeLines("changed since build", "out/result.txt")
      fail <- FALSE
      frozen <- list.files(
        .pub_pending_root(),
        pattern = "^result[.]txt$",
        recursive = TRUE,
        full.names = TRUE
      )
      expect_length(frozen, 1L)
      writeLines("damaged copy", frozen)
      expect_error(
        projr_publish_retry(project = project),
        "saved publication files have changed"
      )
      writeLines("from build", frozen)
      # A stale attempt must leave all of the other writer's bytes in place.
      version_file <- file.path(second, "VERSION")
      version_before <- readBin(
        version_file,
        "raw",
        n = file.size(version_file)
      )
      writeLines("Project: 9.0.0", version_file)
      expect_error(projr_publish_retry(project = project), "archive changed")
      expect_identical(readLines(version_file), "Project: 9.0.0")
      writeBin(version_before, version_file)
      # Lose the local acknowledgment after the second archive has completed.
      save_receipt <- .pub_pending_save
      lose_ack <- TRUE
      local_mocked_bindings(.pub_pending_save = function(path, receipt) {
        if (lose_ack && isTRUE(receipt$destinations[[2]]$done)) {
          stop("lost acknowledgment")
        }
        save_receipt(path, receipt)
      })
      expect_error(
        projr_publish_retry(project = project),
        "lost acknowledgment"
      )
      lose_ack <- FALSE
      push_locator <- .git_publication_push_locators
      lost_push <- TRUE
      local_mocked_bindings(.git_publication_push_locators = function(
        target,
        commit
      ) {
        push_locator(target, commit)
        if (lost_push) stop("disconnect after locator push")
      })
      expect_error(
        projr_publish_retry(project = project),
        "disconnect after locator push"
      )
      locator <- trimws(git("rev-parse", "HEAD")$stdout)
      expect_false(identical(locator, commit))
      if (requireNamespace("gert", quietly = TRUE)) {
        expect_identical(
          withr::with_envvar(
            c(PATH = ""),
            .pub_pending_locator(list(commit = commit), locator, "1.0.1")
          ),
          locator
        )
      }
      git("commit", "--allow-empty", "-m", "unrelated work")
      lost_push <- FALSE
      expect_true(projr_publish_retry(project = project))
      expect_identical(
        trimws(git("--git-dir", origin, "rev-parse", "main")$stdout),
        locator
      )
      expect_identical(readLines("out/result.txt"), "changed since build")
      expect_identical(
        readLines(file.path(second, "output", "v1.0.1", "result.txt")),
        "from build"
      )
      expect_identical(readLines(history_path(first)), completed)
      a <- utils::read.csv(history_path(first))
      b <- utils::read.csv(history_path(second))
      expect_identical(a$run_id, b$run_id)
      expect_identical(b$source_commit, commit)
      expect_identical(readLines("runs"), "ran")
      expect_error(
        projr_publish_retry(project = project),
        "No pending publication"
      )
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("a publication retry leaves an uninitialized directory empty", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  expect_error(projr_publish_retry(project = project), class = "projr_error")
  expect_length(list.files(project, all.files = TRUE, no.. = TRUE), 0L)
})
