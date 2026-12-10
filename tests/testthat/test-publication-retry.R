test_that("an accepted build retries only its pending archive with the saved bytes", {
  skip_if(.is_test_select())
  .test_skip_if_long_windows_path()
  skip_if(.is_test_cran())
  skip_if(Sys.which("git") == "")
  # Resolve so the upload mock matches resolved remote paths (macOS /private).
  parent <- as.character(fs::path_real(withr::local_tempdir()))
  project <- file.path(parent, "checkout")
  origin <- file.path(parent, "origin")
  first <- file.path(parent, "first")
  second <- file.path(parent, "second")
  git <- function(...) processx::run("git", c(...))
  .test_git_init_branch("main", origin, bare = TRUE)
  git("clone", "--quiet", origin, project)
  git("-C", project, "symbolic-ref", "HEAD", "refs/heads/main")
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
      run <- dirname(dirname(dirname(frozen)))
      receipt_path <- file.path(run, "publication.json")
      original <- .pub_pending_read(run)
      if (requireNamespace("gert", quietly = TRUE)) {
        # Verify the exact committed index using gert alone, including when the
        # frozen metadata has lost the row for this version.
        verify <- function() {
          withr::with_envvar(
            c(PATH = ""),
            .pub_pending_verify_build(
              original,
              file.path(run, "files"),
              list(list(labels = "output"))
            )
          )
        }
        if (packageVersion("gert") >= "2.4.0") {
          expect_no_error(verify())
          index <- file.path(
            run,
            "files",
            "manifests",
            "output",
            "versions.csv"
          )
          index_bytes <- readBin(index, "raw", n = file.size(index))
          writeLines(readLines(index, n = 1L), index)
          expect_error(verify(), "manifest index differs")
          writeBin(index_bytes, index)
        } else {
          expect_error(verify(), "Git CLI or gert 2.4.0")
        }
      }
      # A checked-in retry record must not authorize publication from a clone.
      git("add", "-f", "--", receipt_path)
      expect_error(projr_publish_retry(project = project), "must be untracked")
      git("reset", "--quiet", "HEAD", "--", receipt_path)
      saved <- original
      saved$destinations <- saved$destinations[-2L]
      .pub_pending_save(run, saved)
      expect_error(
        projr_publish_retry(project = project),
        "destination settings"
      )
      expect_true(file.exists(receipt_path))
      .pub_pending_save(run, original)
      writeLines("damaged copy", frozen)
      expect_error(
        projr_publish_retry(project = project),
        "saved publication files have changed"
      )
      # A replacement cache fingerprint alone cannot change a manifested file.
      saved <- original
      saved$files <- .stage_directory(file.path(run, "files"))
      .pub_pending_save(run, saved)
      expect_error(
        projr_publish_retry(project = project),
        "differ from the original Git build"
      )
      expect_false(file.exists(history_path(second)))
      .pub_pending_save(run, original)
      writeLines("from build", frozen)
      # A stale attempt must leave all of the other writer's bytes in place.
      version_file <- file.path(second, "VERSION")
      expect_false(file.exists(version_file))
      writeLines("Project: 9.0.0", version_file)
      expect_error(projr_publish_retry(project = project), "archive changed")
      expect_identical(readLines(version_file), "Project: 9.0.0")
      unlink(version_file)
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
        resolve_locator <- function() {
          withr::with_envvar(
            c(PATH = ""),
            .pub_pending_locator(list(commit = commit), locator, "1.0.1")
          )
        }
        if (packageVersion("gert") >= "2.4.0") {
          expect_identical(resolve_locator(), locator)
        } else {
          expect_error(resolve_locator(), "Git CLI or gert 2.4.0")
        }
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

test_that("receipt I/O requires a regular file and cleanup uses a literal path", {
  parent <- withr::local_tempdir()
  run <- file.path(parent, "run[ab]")
  sibling <- file.path(parent, "runa")
  fs::dir_create(c(file.path(run, "publication.json"), sibling))
  expect_error(.pub_pending_save(run, list()), "receipt file")
  expect_error(.pub_pending_read(run), "receipt file")
  .pub_pending_remove(run)
  expect_false(dir.exists(run))
  expect_true(dir.exists(sibling))
})

test_that("a frozen CAS cache keeps user empty directories and omits managed build files", {
  root <- withr::local_tempdir()
  writeLines("{}", file.path(root, "_projr.yml"))
  withr::local_dir(root)
  source <- file.path(root, "cache")
  frozen <- file.path(root, "frozen")
  fs::dir_create(c(
    frozen,
    file.path(source, "empty"),
    file.path(source, "projr", "dev")
  ))
  writeLines("user file", file.path(source, "data"))
  writeLines("build file", file.path(source, "projr", "dev", "output"))
  .pub_pending_copy_cas(source, frozen, "cache")
  expect_identical(list.files(frozen), c("data", "empty"))
  expect_identical(readLines(file.path(frozen, "data")), "user file")
  expect_true(dir.exists(file.path(frozen, "empty")))
})

test_that("frozen CAS raw inputs omit source stages and keep ordinary empty directories", {
  skip_if(.is_test_select())
  root <- withr::local_tempdir()
  writeLines("{}", file.path(root, "_projr.yml"))
  withr::local_dir(root)
  backup <- file.path("inputs", "nested", ".projr-source-abandoned", "original")
  fs::dir_create(c("frozen", "inputs/nested/empty", dirname(backup)))
  writeLines("input", "inputs/data.txt")
  writeLines("backup", backup)

  .pub_pending_copy_cas("inputs", "frozen", "raw-data")

  expect_identical(readLines("frozen/data.txt"), "input")
  expect_identical(.cas_read_dirs("frozen"), c("nested", "nested/empty"))
  expect_identical(readLines(backup), "backup")
})

test_that("pending publication receipts remain readable across legacy and branch-aware tags", {
  skip_if(.is_test_select())
  root <- withr::local_tempdir()
  id <- "11111111-1111-4111-8111-111111111111"
  run <- fs::dir_create(file.path(root, id))
  hex64 <- strrep("a", 64L)
  base_receipt <- list(
    format = 1L,
    id = id,
    target = list(
      branch = "main",
      remote = "origin",
      ref = "refs/heads/main",
      tracking = "refs/remotes/origin/main",
      commit = strrep("b", 40L)
    ),
    version = "1.2.3",
    destinations = list(list(
      key = "local:archive",
      expected = hex64,
      builds = hex64,
      cas = hex64,
      place = hex64,
      done = FALSE
    ))
  )

  # Older receipt without version_tag and older receipt with v1.2.3
  for (tag in list(NULL, "v1.2.3", "v1.2.3-feature_2ffoo", "release/v1.2.3")) {
    receipt <- base_receipt
    receipt$target$version_tag <- tag
    .pub_pending_save(run, receipt)
    parsed <- .pub_pending_read(run)
    expect_identical(parsed$target$version_tag, tag)
  }

  for (bad in c("", "-v1.2.3", "v1.2.3 bad", "v1..2", "v1.2.3.lock")) {
    receipt <- base_receipt
    receipt$target$version_tag <- bad
    .pub_pending_save(run, receipt)
    expect_error(.pub_pending_read(run), "Invalid pending publication receipt")
  }
})
