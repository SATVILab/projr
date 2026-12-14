test_that("a build claim is exclusive and released by its owner only", {
  skip_if(.is_test_select())
  root <- withr::local_tempdir()
  path <- .build_lock_path(root)

  release <- .build_lock_acquire(root)
  expect_true(file.exists(path))
  claim <- jsonlite::fromJSON(readLines(path, warn = FALSE))
  expect_match(claim$attempt_id, "^attempt-[0-9a-f]{32}$")

  # A second claim from another process fails, whichever tool holds the first.
  withr::with_envvar(
    c(PROJR_BUILD_LOCK = NA),
    expect_error(.build_lock_acquire(root), class = "projr_build_locked")
  )
  expect_false(claim_file_create(path, "{}"))
  release()
  expect_false(file.exists(path))

  # A claim rewritten by someone else is left in place.
  release <- .build_lock_acquire(root)
  writeLines('{"attempt_id":"attempt-other"}', path)
  release()
  expect_true(file.exists(path))
})

test_that("a build inside the claiming build shares its claim", {
  skip_if(.is_test_select())
  withr::local_envvar(PROJR_BUILD_LOCK = NA)
  root <- withr::local_tempdir()
  path <- .build_lock_path(root)
  release <- .build_lock_acquire(root)
  # README rendering, hooks and scripts inherit the owner's attempt ID.
  inner <- .build_lock_acquire(root)
  inner()
  expect_true(file.exists(path))
  release()
  expect_false(file.exists(path))
  expect_identical(Sys.getenv("PROJR_BUILD_LOCK", unset = NA), NA_character_)

  # Another process holding the claim still blocks.
  fs::dir_create(dirname(path))
  writeLines('{"attempt_id":"attempt-other"}', path)
  withr::local_envvar(PROJR_BUILD_LOCK = "attempt-mine")
  expect_error(.build_lock_acquire(root), class = "projr_build_locked")
})

test_that("a stale empty listing cannot delete a newer claim", {
  skip_if(.is_test_select())
  withr::local_envvar(PROJR_BUILD_LOCK = NA)
  # Replay A's delayed cleanup after B acquires the directory. A's last
  # listing saw an empty directory even though B now holds the claim.
  cleanup <- .build_lock_remove_empty_dir
  list.files <- function(...) character()
  environment(cleanup) <- environment()

  for (claim in list(.build_lock_acquire, function(root) {
    .pub_claim("local", root)
  })) {
    root <- withr::local_tempdir()
    lock <- .build_lock_path(root)
    release <- claim(root)
    owner <- .build_lock_read(lock)
    saved <- file.path(dirname(lock), "recovery", "saved")
    fs::dir_create(dirname(saved))
    writeLines("keep", saved)

    cleanup(dirname(lock), TRUE)
    expect_identical(.build_lock_read(lock), owner)
    withr::with_envvar(
      c(PROJR_BUILD_LOCK = NA),
      expect_error(claim(root), class = "projr_build_locked")
    )
    release()
    expect_false(file.exists(lock))
    expect_identical(readLines(saved), "keep")
    claim(root)()
  }
})

test_that("a build stops before changing anything while another holds the claim", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  withr::local_dir(project)
  yaml::write_yaml(
    list(
      directories = list(output = list(path = "_output")),
      build = list(git = FALSE, scripts = list())
    ),
    "_projr.yml"
  )
  writeLines("0.0.1", "VERSION")
  .build_project_approve(project)
  fs::dir_create(".projr")
  writeLines('{"attempt_id":"attempt-other"}', ".projr/build.lock")
  before <- list.files(all.files = TRUE, recursive = TRUE, no.. = TRUE)

  expect_error(
    projr_build_patch(msg = "Blocked", project = project),
    "projr_build_unlock",
    class = "projr_build_locked"
  )
  expect_identical(projr_version_get(), "0.0.1")
  expect_setequal(
    list.files(all.files = TRUE, recursive = TRUE, no.. = TRUE),
    before
  )

  # Once the claim is gone the build runs and releases its own claim.
  unlink(".projr/build.lock")
  projr_build_patch(msg = "Allowed", project = project)
  expect_identical(projr_version_get(), "0.0.2")
  expect_false(file.exists(".projr/build.lock"))
})

test_that("Git ignores the build claim", {
  skip_if(.is_test_select())
  withr::local_dir(withr::local_tempdir())
  yaml::write_yaml(list(directories = list()), "_projr.yml")
  rules <- NULL
  local_mocked_bindings(
    .ignore_auto_file_git = function(x) rules <<- x,
    .ignore_auto_dir_rbuild = function(x) invisible(NULL)
  )
  .ignore_project_state()
  expect_true("/.projr/build.lock" %in% rules)
})

test_that("unlock previews and removes only the inspected legacy lock", {
  skip_if(.is_test_select())
  root <- as.character(fs::path_real(withr::local_tempdir()))
  writeLines("{}", file.path(root, "_projr.yml"))
  path <- .build_lock_path(root)
  recovery <- file.path(root, ".projr", "recovery", "old-snapshot")
  fs::dir_create(recovery)
  writeLines("keep", file.path(recovery, "copy"))
  pending <- file.path(root, ".projr", "pending-publications")
  fs::dir_create(pending)
  writeLines("keep pending", file.path(pending, "receipt"))
  writeLines('{"attempt_id":"legacy"}', path)

  expect_message(token <- projr_build_unlock(root), "old-snapshot")
  expect_true(file.exists(path))
  expect_false(file.exists(file.path(root, ".projr", "build.unlock.lock")))
  writeLines('{"attempt_id":"new"}', path)
  expect_error(
    projr_build_unlock(root, confirm = token),
    "changed since preview"
  )
  expect_true(file.exists(path))

  expect_message(token <- projr_build_unlock(root), "attempt new")
  expect_message(
    unlocked <- projr_build_unlock(root, confirm = token),
    "Removed the checkout build lock"
  )
  expect_true(unlocked)
  expect_false(file.exists(path))
  expect_identical(readLines(file.path(recovery, "copy")), "keep")
  expect_identical(readLines(file.path(pending, "receipt")), "keep pending")
})

test_that("unlock reports a live owner even outside its build environment", {
  skip_if(.is_test_select())
  root <- as.character(fs::path_real(withr::local_tempdir()))
  writeLines("{}", file.path(root, "_projr.yml"))
  path <- .build_lock_path(root)
  release <- .build_lock_acquire(root)
  withr::defer(release())
  withr::local_envvar(PROJR_BUILD_LOCK = NA)

  expect_message(token <- projr_build_unlock(root), "active owner")
  expect_null(token)
  token <- local({
    local_mocked_bindings(.build_lock_owner_active = function(claim) FALSE)
    suppressMessages(projr_build_unlock(root))
  })
  expect_error(projr_build_unlock(root, confirm = token), "active owner")
  expect_true(file.exists(path))
})

test_that("a JSON-rounded start time still identifies a live claim owner", {
  skip_if(.is_test_select())
  started <- 1796914925.123456
  local_mocked_bindings(
    ps_handle = function(pid, time = NULL) {
      if (is.null(time)) started else as.numeric(time)
    },
    ps_create_time = identity,
    ps_is_running = function(handle) identical(handle, started),
    .package = "ps"
  )
  claim <- list(host = Sys.info()[["nodename"]], pid = 1L)
  claim$process_started <- started
  expect_true(.build_lock_owner_active(claim))

  claim$process_started <- 1796914925.12346
  expect_true(.build_lock_owner_active(claim))

  claim$process_started <- 1796914925.12347
  expect_false(.build_lock_owner_active(claim))
})
