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

test_that("a claim removes the .projr folder it created only when empty", {
  skip_if(.is_test_select())
  root <- withr::local_tempdir()
  release <- .build_lock_acquire(root)
  expect_true(dir.exists(file.path(root, ".projr")))
  release()
  expect_false(dir.exists(file.path(root, ".projr")))

  release <- .build_lock_acquire(root)
  writeLines("keep", file.path(root, ".projr", "other"))
  release()
  expect_true(file.exists(file.path(root, ".projr", "other")))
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
  expect_identical(projr_version_get(), "0.0.2-1")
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
