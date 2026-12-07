for (point in c("local payload", "github payload", "github metadata")) {
  test_that(
    paste("retry recovers a publisher killed after writing", point),
    {
      skip_if(.is_test_select())
      skip_if(.is_test_cran())
      skip_on_os("windows")
      skip_if(Sys.which("git") == "")
      type <- sub(" .*", "", point)
      after_metadata <- endsWith(point, "metadata")
      parent <- as.character(fs::path_real(withr::local_tempdir()))
      project <- file.path(parent, "checkout")
      origin <- file.path(parent, "origin")
      archive <- file.path(parent, "archive")
      git <- function(...) processx::run("git", c(...))
      git("init", "--quiet", "--bare", "-b", "main", origin)
      git("clone", "--quiet", origin, project)
      withr::local_dir(project)
      .test_setup_project_git_config()
      if (type == "github") {
        .test_local_github_releases("share", persist = TRUE)
      }
      target <- if (type == "local") {
        list(path = archive)
      } else {
        list(tag = "share", repo = "fixture/project")
      }
      target$structure <- "latest"
      directories <- c(`raw-one` = "first", `raw-two` = "second")
      yaml::write_yaml(
        list(
          directories = lapply(as.list(directories), function(path) {
            list(path = path)
          }),
          remotes = stats::setNames(
            list(list(share = target, alias = target)),
            type
          ),
          build = list(
            git = TRUE,
            scripts = list(),
            dest = list(
              share = list(content = "raw-one"),
              alias = list(content = "raw-two")
            )
          )
        ),
        "_projr.yml"
      )
      writeLines("1.0.0", "VERSION")
      for (dir in directories) {
        dir.create(dir)
        writeLines("old", file.path(dir, "sample"))
      }
      git("add", ".")
      git("commit", "--quiet", "-m", "fixture")
      git("push", "-u", "origin", "main")
      projr_build_patch(project = project)
      check <- function(...) {
        projr_get_check(type, remote = "share", verify = TRUE, ...)
      }
      old <- check(label = names(directories))
      expect_true(old$ok)
      expect_identical(old$version, "v1.0.1")
      for (dir in directories) {
        writeLines("new", file.path(dir, "sample"))
      }

      send <- .dest_send_label
      finish <- .pub_finish
      kill_now <- FALSE
      marker <- tempfile(tmpdir = parent)
      await_kill <- function() {
        file.create(marker)
        repeat {
          Sys.sleep(0.1)
        }
      }
      local_mocked_bindings(
        .dest_send_label = function(label, ...) {
          if (kill_now && !after_metadata && label == "raw-two") {
            await_kill()
          }
          send(label, ...)
        },
        .pub_finish = function(...) {
          if (kill_now && after_metadata) {
            await_kill()
          }
          finish(...)
        }
      )
      child <- parallel::mcparallel({
        kill_now <- TRUE
        projr_build_patch(project = project)
      })
      process <- ps::ps_handle(child$pid)
      withr::defer(
        if (ps::ps_is_running(process)) ps::ps_kill(process, grace = 0L)
      )
      deadline <- Sys.time() + 60
      while (!file.exists(marker) && Sys.time() < deadline) {
        if (!is.null(parallel::mccollect(child, wait = FALSE))) {
          break
        }
        Sys.sleep(0.05)
      }
      expect_true(file.exists(marker))
      if (!file.exists(marker)) {
        stop("The publisher did not reach the interruption point.")
      }
      incomplete <- check(label = "raw-one")
      expect_false(incomplete$ok)
      expect_match(incomplete$directories$detail, "publication claim")
      plan <- .dest_send_plan("patch", FALSE, FALSE, TRUE)
      entry <- plan[[1L]]
      .with_remote_target(type, entry$target, {
        remote <- .pub_remote_pre(type, entry$target, "raw-one")
        expect_error(
          .pub_recover(type, remote),
          "Publication recovery is pending"
        )
      })
      expect_true(tools::pskill(child$pid, 9L))
      suppressWarnings(parallel::mccollect(child))

      # Checkout unlock is a separate operation. Leave the archive claim and
      # its rollback data untouched for the next build or publication retry.
      unlink(.build_lock_path(project))
      .with_remote_target(type, entry$target, {
        remote <- .pub_remote_pre(type, entry$target, "raw-one")
        if (type == "local") {
          expect_identical(
            readLines(file.path(archive, "raw-one", "sample")),
            "new"
          )
        }
        expect_identical(
          .pub_version_line(
            .remote_get_version_file(type, remote),
            "Project"
          )$version,
          if (after_metadata) "1.0.2" else "1.0.1"
        )
      })
      claim <- .pub_claim
      local_mocked_bindings(.pub_claim = function(...) {
        # Retry has recovered A before it acquires a new claim to send B.
        recovered <- check(label = names(directories))
        expect_true(recovered$ok)
        expect_identical(recovered$version, "v1.0.1")
        claim(...)
      })
      expect_true(projr_publish_retry(project = project))
      restored <- withr::local_tempdir()
      projr_get(
        type,
        remote = "share",
        label = names(directories),
        out = restored
      )
      for (label in names(directories)) {
        expect_identical(readLines(file.path(restored, label, "sample")), "new")
      }
      .with_remote_target(type, entry$target, {
        remote <- .pub_remote_pre(type, entry$target, "raw-one")
        history <- .pub_read(type, remote, withr::local_tempdir())
        expect_identical(history$builds$build_version, c("1.0.1", "1.0.2"))
        run <- history$builds$run_id[[2L]]
        dirs <- history$dirs[history$dirs$run_id == run, ]
        expect_setequal(
          dirs$directory[dirs$availability == "available"],
          names(directories)
        )
        expect_false(dir.exists(.pub_journal_path(type, remote)))
      })
    }
  )
}
