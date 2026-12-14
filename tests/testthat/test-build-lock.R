test_that("a build claim is exclusive and released by its owner only", {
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
  expect_false(dir.exists(dirname(path)))

  # A claim rewritten by someone else is left in place.
  release <- .build_lock_acquire(root)
  writeLines('{"attempt_id":"attempt-other"}', path)
  release()
  expect_true(file.exists(path))
})

test_that("claim release leaves a replacement directory link and its target alone", {
  withr::local_envvar(PROJR_BUILD_LOCK = NA)
  root <- withr::local_tempdir()
  state <- dirname(.build_lock_path(root))
  moved <- file.path(root, "moved")
  release <- .build_lock_acquire(root)
  expect_true(file.rename(state, moved))
  if (!suppressWarnings(file.symlink(moved, state))) {
    skip("directory links unavailable")
  }
  withr::defer(fs::link_delete(state))
  release()
  expect_true(fs::link_exists(state))
  expect_true(file.exists(file.path(moved, "build.lock")))
})

test_that("only helpers can reuse a build claim in the same session", {
  withr::local_envvar(PROJR_BUILD_LOCK = NA)
  root <- withr::local_tempdir()
  path <- .build_lock_path(root)
  release <- .build_lock_acquire(root)
  owner <- .build_lock_read(path)
  writeLines("build: {git: false, steps: []}", file.path(root, "_projr.yml"))
  dir.create(file.path(root, "reports"))
  alias <- file.path(root, "reports", "..")
  error <- expect_error(
    projr_build_patch(project = alias, pipeline = "other"),
    class = "projr_build_locked"
  )
  expect_match(
    conditionMessage(error),
    as.character(fs::path_real(root)),
    fixed = TRUE
  )
  expect_match(conditionMessage(error), "PID .*elapsed .*named pipeline")
  expect_error(
    .build_lock_acquire(root, reuse = FALSE),
    class = "projr_build_locked"
  )
  inner <- .build_lock_acquire(root)
  inner()
  expect_identical(.build_lock_read(path), owner)
  release()
  expect_false(file.exists(path))
  expect_identical(Sys.getenv("PROJR_BUILD_LOCK", unset = NA), NA_character_)

  # Another process holding the claim still blocks.
  fs::dir_create(dirname(path))
  writeLines('{"attempt_id":"attempt-other"}', path)
  withr::local_envvar(PROJR_BUILD_LOCK = "attempt-mine")
  expect_error(.build_lock_acquire(root), class = "projr_build_locked")
})

test_that("a script and parallel branches can catch a nested build refusal", {
  skip_if(.is_test_cran())
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines(
    c(
      "settings: {parallel: {enabled: true, workers: 2}}",
      "build: {git: false, steps: [], hooks: {pre: inner.R}}",
      "dev: {steps: [first.R, {parallel: [a.R, b.R]}]}"
    ),
    "_projr.yml"
  )
  writeLines("0.1.0", "VERSION")
  writeLines("file.create('inner-ran')", "inner.R")
  writeLines(
    c(
      'lock <- ".projr/build.lock"',
      'owner <- readLines(lock, warn = FALSE)',
      'error <- tryCatch(projr::projr_build_patch(project = "."), projr_build_locked = identity)',
      'stopifnot(inherits(error, "projr_build_locked"), identical(readLines(lock, warn = FALSE), owner))',
      'stopifnot(projr::projr_version_get() == "0.1.0")'
    ),
    "check.R"
  )
  writeLines(
    c(
      'stopifnot(nzchar(Sys.getenv("PROJR_BUILD_LOCK")))',
      'source("check.R")',
      'writeLines(owner, "original")'
    ),
    "first.R"
  )
  package <- getNamespaceInfo(asNamespace("projr"), "path")
  for (branch in c("a", "b")) {
    writeLines(
      c(
        'stopifnot(Sys.getenv("PROJR_PARALLEL_WORKER") == "true")',
        if (file.exists(file.path(package, "R", "build-lock.R"))) {
          sprintf(
            'pkgload::load_all(%s, quiet = TRUE, compile = FALSE)',
            deparse(package)
          )
        },
        'source("check.R")',
        sprintf('writeLines(owner, "%s")', branch)
      ),
      paste0(branch, ".R")
    )
  }
  expect_true(projr_build_dev(project = root))
  expect_identical(readLines("a"), readLines("original"))
  expect_identical(readLines("b"), readLines("original"))
  expect_false(file.exists("inner-ran"))
  expect_identical(readLines("VERSION"), "0.1.0")
  expect_false(file.exists(.build_lock_path(root)))
})

test_that("same-version worktrees have independent builds but respect an archive claim", {
  skip_if(.is_test_cran())
  skip_if(Sys.which("git") == "")
  root <- withr::local_tempdir()
  withr::local_dir(root)
  archive <- as.character(fs::path_real(withr::local_tempdir()))
  other <- withr::local_tempdir()
  yaml::write_yaml(
    list(
      directories = list(output = list(path = "out")),
      remotes = list(local = list(archive = list(path = archive))),
      build = list(git = FALSE, steps = list(), dest = "archive")
    ),
    "_projr.yml"
  )
  writeLines("0.1.0", "VERSION")
  processx::run("git", c("init", "--quiet"))
  processx::run("git", c("add", "VERSION", "_projr.yml"))
  processx::run("git", c("commit", "-m", "Initial"))
  processx::run("git", c("worktree", "add", "--detach", other))
  release <- .build_lock_acquire(root)
  withr::defer(release())
  staged <- projr_path_get("output", "result.txt")
  writeLines("original", staged)
  writeLines(
    'writeLines("other", projr::projr_path_get("output", "result.txt"))',
    file.path(other, "analysis.R")
  )
  expect_true(projr_build_dev(project = other, steps = "analysis.R"))
  expect_identical(readLines(staged), "original")
  withr::with_dir(other, {
    path <- projr_path_get("output", "result.txt", create = FALSE)
    expect_identical(readLines(path), "other")
  })
  expect_true(.build_lock_is_own(.build_lock_path(root)))
  expect_false(file.exists(.build_lock_path(other)))

  publish <- .pub_claim("local", archive)
  withr::defer(publish())
  marker <- .build_lock_path(archive)
  owner <- .build_lock_read(marker)
  error <- expect_error(
    projr_build_patch(project = other),
    class = "projr_build_locked"
  )
  expect_match(conditionMessage(error), archive, fixed = TRUE)
  expect_identical(.build_lock_read(marker), owner)
  expect_false(file.exists(.build_lock_path(other)))
})

test_that("a stale empty listing cannot delete a newer claim", {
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
  project <- withr::local_tempdir()
  withr::local_dir(project)
  yaml::write_yaml(
    list(
      directories = list(output = list(path = "_output")),
      build = list(git = FALSE, steps = list())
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

test_that("a malformed or unreadable lock still blocks without an owner", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines("{}", "_projr.yml")
  dir.create(".projr")
  writeLines('{"attempt_id":"unrelated"}', "other.json")
  writeBin(charToRaw("other.json"), ".projr/build.lock")
  expect_error(
    projr_build_dev(project = root),
    "Owner information unavailable",
    class = "projr_build_locked"
  )

  local_mocked_bindings(.build_lock_read = function(path) {
    warning("Cannot open lock")
    stop("Read failed")
  })
  expect_no_warning(expect_error(
    projr_build_dev(project = root),
    "Owner information unavailable",
    class = "projr_build_locked"
  ))
  expect_error(suppressWarnings(projr_build_unlock(root)), "Read failed")
})

test_that("Git ignores the build claim", {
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
