for (point in c(
  "local payload",
  "github payload",
  "github metadata",
  "s3 payload"
)) {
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
      target <- switch(
        type,
        local = list(path = archive),
        github = list(tag = "share", repo = "fixture/project"),
        s3 = {
          bucket <- .test_s3_bucket()
          c(
            bucket[setdiff(names(bucket), "scope")],
            list(prefix = .test_s3_k(bucket, "share"))
          )
        }
      )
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
      if (type == "s3") {
        writeLines("old too", file.path(directories[[1L]], "another"))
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

      if (type == "s3") {
        writeLines("new too", file.path(directories[[1L]], "another"))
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
      start_child <- function(code) {
        child <- parallel::mcparallel(force(code))
        process <- ps::ps_handle(child$pid)
        withr::defer(
          if (ps::ps_is_running(process)) ps::ps_kill(process, grace = 0L),
          envir = parent.frame()
        )
        deadline <- Sys.time() + 240
        while (!file.exists(marker) && Sys.time() < deadline) {
          if (!is.null(parallel::mccollect(child, wait = FALSE))) {
            break
          }
          Sys.sleep(0.05)
        }
        if (!file.exists(marker)) {
          stop("The publisher did not reach the interruption point.")
        }
        child
      }
      stop_child <- function(child) {
        process <- ps::ps_handle(child$pid)
        expect_true(tools::pskill(child$pid, 9L))
        suppressWarnings(parallel::mccollect(child))
        ps::ps_wait(process, timeout = 10000)
        unlink(.build_lock_path(project))
      }
      child <- start_child({
        kill_now <- TRUE
        projr_build_patch(project = project)
      })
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
      # The checkout lock is separate. Leave the archive claim and journal intact.
      stop_child(child)
      .with_remote_target(type, entry$target, {
        remote <- .pub_remote_pre(type, entry$target, "raw-one")
        if (type == "local") {
          expect_identical(
            readLines(file.path(archive, "raw-one", "sample")),
            "new"
          )
        }
        if (type == "s3") {
          object <- withr::local_tempfile()
          .s3_get(.s3_key(remote, "raw-one", "sample"), object)
          expect_identical(readLines(object), "new")
        }
        expect_identical(
          .pub_version_line(
            .remote_get_version_file(type, remote),
            "Project"
          )$version,
          if (after_metadata) "1.0.2" else "1.0.1"
        )
      })
      if (type == "local") {
        # Kill the recovery process as it puts the first verified file back.
        # The next retry must still have the original bytes and the same claim.
        claim_path <- .build_lock_path(archive)
        original_claim <- .build_lock_read(claim_path)
        copy <- fs::file_copy
        kill_rollback <- FALSE
        local_mocked_bindings(
          file_copy = function(path, new_path, ...) {
            result <- copy(path, new_path, ...)
            if (
              kill_rollback &&
                any(startsWith(as.character(new_path), paste0(archive, "/")))
            ) {
              await_kill()
            }
            result
          },
          .package = "fs"
        )
        unlink(marker)
        recovering <- start_child({
          kill_rollback <- TRUE
          projr_publish_retry(project = project)
        })
        expect_identical(.build_lock_read(claim_path), original_claim)
        stop_child(recovering)
        expect_identical(.build_lock_read(claim_path), original_claim)
        expect_false(check(label = "raw-one")$ok)
      }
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

test_that("a reader staging data before a local publication leaves existing output alone", {
  skip_if(.is_test_select())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  withr::local_dir(project)
  archive <- withr::local_tempdir()
  .yml_set(list(
    directories = list(`raw-data` = list(path = "inputs")),
    remotes = list(
      local = list(share = list(path = archive, structure = "latest"))
    ),
    build = list(
      git = FALSE,
      scripts = list(),
      dest = list(share = list(content = "raw-data"))
    )
  ))
  input <- projr_path_get("raw-data", "sample")
  writeLines("old", input)
  projr_build_patch(project = project)
  out <- withr::local_tempdir()
  get <- function() {
    projr_get("local", remote = "share", out = out, overwrite = TRUE)
  }
  get()
  dest <- file.path(out, "raw-data", "sample")
  writeLines("local edit", dest)
  writeLines("new", input)
  read_label <- .get_local_label
  release <- NULL
  withr::defer(if (!is.null(release)) release())
  mode <- "active"
  parents <- character()
  local_mocked_bindings(.get_local_label = function(
    source,
    producer,
    label,
    version,
    snap,
    dest,
    hashing,
    ...
  ) {
    parents <<- c(parents, dirname(dirname(dest)))
    found <- read_label(
      source,
      producer,
      label,
      version,
      snap,
      dest,
      hashing,
      ...
    )
    if (mode == "active") {
      release <<- .pub_claim("local", archive)
    } else if (mode == "completed") {
      projr_build_patch(project = project)
    }
    found
  })
  expect_error(get(), "publication claim")
  expect_identical(readLines(dest), "local edit")
  release()
  release <- NULL
  mode <- "completed"
  expect_error(get(), "archive changed while it was being read")
  expect_identical(readLines(dest), "local edit")
  absent <- tempfile()
  mode <- "active"
  expect_error(
    projr_get("local", remote = "share", out = absent),
    "publication claim"
  )
  expect_false(file.exists(absent))
  expect_identical(
    as.character(fs::path_real(parents)),
    as.character(fs::path_real(c(out, out, dirname(absent))))
  )
  release()
  release <- NULL
  mode <- ""
  get()
  expect_identical(readLines(dest), "new")
})
