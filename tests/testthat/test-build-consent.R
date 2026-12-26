test_that("first builds detect renv and Quarto roots inside a repository", {
  repo <- withr::local_tempdir()
  withr::local_dir(repo)
  dir.create(".git")
  fs::dir_create("analysis/nested")

  writeLines("{}", "analysis/renv.lock")
  expect_identical(
    .build_checkout("analysis/nested")$root,
    .test_path_real(repo)
  )

  writeLines('{"Packages": {}}', "analysis/renv.lock")
  root <- .test_path_real("analysis")
  expect_identical(.build_checkout("analysis/nested")$root, root)

  file.remove("analysis/renv.lock")
  file.create("analysis/_quarto.yml")
  expect_identical(.build_checkout("analysis/nested")$root, root)
  expect_error(projr_build_dev(project = "analysis/nested"), "project root is")
})

test_that("an unapproved unattended build cannot change an implicit checkout", {
  project <- withr::local_tempdir()
  user <- withr::local_tempdir()
  withr::local_envvar(c(R_USER_CONFIG_DIR = user, XDG_CONFIG_HOME = user))
  withr::local_options(askYesNo = function(...) stop("unexpected prompt"))
  withr::local_dir(project)

  expect_error(projr_build_patch("first build"), "pass project =")
  expect_identical(
    list.files(project, all.files = TRUE, no.. = TRUE),
    character()
  )
  fs::dir_create("_projr/config")
  writeLines("directories: {cache: {path: cache}}", "_projr/config/_projr.yml")
  dir.create("nested")
  expect_error(projr_build_dev(project = "nested"), "project root is")
  expect_true(file.exists("_projr/config/_projr.yml"))
  expect_identical(projr_yml_get()$directories$cache$path, "cache")
  expect_true(projr_build_check_packages()$available)
  expect_false(dir.exists(projr_path_get_dir("cache", create = FALSE)))
  expect_false(dir.exists(".projr"))
  expect_false(file.exists("VERSION"))
  expect_identical(list.files(user, all.files = TRUE, no.. = TRUE), character())
})

test_that("interactive approval covers one canonical checkout and can be declined", {
  project <- withr::local_tempdir()
  user <- withr::local_tempdir()
  other <- withr::local_tempdir()
  withr::local_envvar(c(R_USER_CONFIG_DIR = user, XDG_CONFIG_HOME = user))
  interactive_run <- TRUE
  local_mocked_bindings(.build_is_interactive = function() interactive_run)
  prompts <- character()
  answer <- FALSE
  withr::local_options(askYesNo = function(msg, default, ...) {
    prompts <<- c(prompts, msg)
    expect_false(default)
    answer
  })
  withr::local_dir(project)
  expect_error(projr_build_dev(project = "."), "Build cancelled")
  expect_identical(
    list.files(project, all.files = TRUE, no.. = TRUE),
    character()
  )
  expect_identical(list.files(user, all.files = TRUE, no.. = TRUE), character())
  expect_true(grepl(
    as.character(fs::path_real(project)),
    prompts[[1]],
    fixed = TRUE
  ))
  expect_true(grepl("scripts and hooks", prompts[[1]], fixed = TRUE))
  expect_true(grepl("modify or clear files", prompts[[1]], fixed = TRUE))
  expect_true(grepl("dependencies", prompts[[1]], fixed = TRUE))
  expect_true(grepl("Git commits", prompts[[1]], fixed = TRUE))
  expect_true(grepl("remotes", prompts[[1]], fixed = TRUE))
  expect_true(grepl(
    "some external paths require separate approval",
    prompts[[1]],
    fixed = TRUE
  ))

  answer <- TRUE
  expect_true(projr_build_dev(steps = character()))
  expect_true(file.exists("_projr.yml"))
  expect_length(list.files(user, recursive = TRUE), 1L)
  dir.create("nested")
  withr::with_dir("nested", {
    expect_true(projr_build_dev(steps = character()))
    expect_identical(basename(getwd()), "nested")
    interactive_run <- FALSE
    expect_true(projr_build_dev(steps = character()))
  })
  expect_length(prompts, 2L)
  file.copy("_projr.yml", other)
  withr::with_dir(
    other,
    expect_error(projr_build_dev(), "no saved build approval")
  )
  expect_identical(
    list.files(other, all.files = TRUE, no.. = TRUE),
    "_projr.yml"
  )
})

test_that("all build entry points accept an unattended project without saving permission", {
  skip_if(.is_test_cran())
  project <- withr::local_tempdir()
  caller <- withr::local_tempdir()
  user <- withr::local_tempdir()
  withr::local_envvar(c(R_USER_CONFIG_DIR = user, XDG_CONFIG_HOME = user))
  withr::local_options(askYesNo = function(...) stop("unexpected prompt"))
  withr::local_dir(caller)
  functions <- list(
    projr_build,
    projr_build_patch,
    projr_build_minor,
    projr_build_major
  )
  for (build in functions) {
    expect_true(build(msg = "Example", project = project))
    expect_identical(normalizePath(getwd()), normalizePath(caller))
  }
  writeLines("stop('configured script failed')", file.path(project, "broken.R"))
  expect_error(
    projr_build_dev(steps = "broken.R", project = project),
    "configured script failed"
  )
  expect_identical(normalizePath(getwd()), normalizePath(caller))
  expect_length(list.files(file.path(project, ".projr/builds")), 4L)
  expect_identical(list.files(user, all.files = TRUE, no.. = TRUE), character())
  expect_identical(
    list.files(caller, all.files = TRUE, no.. = TRUE),
    character()
  )
})

test_that("files inside a checkout cannot authorize its build", {
  project <- withr::local_tempdir()
  withr::local_dir(project)
  # Even an externally chosen R config location can point inside the checkout.
  withr::local_envvar(c(R_USER_CONFIG_DIR = project))
  path <- file.path(tools::R_user_dir("projr", "config"), "build-approvals")
  fs::dir_create(path)
  key <- digest::digest(
    enc2utf8(as.character(fs::path_real(project))),
    algo = "sha256",
    serialize = FALSE
  )
  file.create(file.path(path, key))
  expect_error(projr_build_dev(), "no saved build approval")
  expect_false(file.exists("_projr.yml"))
})

test_that("running from an approved legacy config directory restores the original location", {
  project <- withr::local_tempdir()
  user <- withr::local_tempdir()
  withr::local_envvar(c(R_USER_CONFIG_DIR = user))
  old <- file.path(project, "_projr", "config")
  fs::dir_create(old)
  writeLines(
    "directories: {cache: {path: cache}}",
    file.path(old, "_projr.yml")
  )
  .build_project_approve(project)
  withr::with_dir(old, {
    expect_true(projr_build_dev(steps = character()))
    expect_identical(normalizePath(getwd()), normalizePath(old))
  })
  expect_true(file.exists(file.path(project, ".projr", "config", "_projr.yml")))
})

test_that("migration preserves a caller directory reached through an alias", {
  project <- .test_path_real(withr::local_tempdir())
  old <- file.path(project, "_projr", "config")
  fs::dir_create(old)
  writeLines("build: {git: false}", file.path(old, "_projr.yml"))
  alias <- file.path(project, "caller")
  if (!suppressWarnings(file.symlink(old, alias))) {
    skip("directory links unavailable")
  }
  withr::defer(fs::link_delete(alias))
  expect_true(.project_state_upgrade(project, preserve = alias))
  expect_true(dir.exists(alias))
  expect_true(file.exists(file.path(project, ".projr", "config", "_projr.yml")))
})

test_that("interactive projr_init prompts for build approval and respects the answer", {
  user <- withr::local_tempdir()
  withr::local_envvar(c(R_USER_CONFIG_DIR = user, XDG_CONFIG_HOME = user))
  prompts <- character()
  answer <- FALSE
  withr::local_options(askYesNo = function(msg, default, ...) {
    prompts <<- c(prompts, msg)
    expect_false(default)
    answer
  })

  # Declining during interactive init still finishes init and does not save approval,
  # even in a directory with existing scripts and no _projr.yml.
  untrusted <- withr::local_tempdir()
  writeLines("stop('should not run')", file.path(untrusted, "report.R"))
  local_mocked_bindings(.build_is_interactive = function() TRUE)
  withr::with_dir(untrusted, {
    expect_true(projr_init(git = FALSE, readme = FALSE, interactive = TRUE))
    expect_true(file.exists("_projr.yml"))
  })
  expect_length(prompts, 1L)
  expect_identical(list.files(user, all.files = TRUE, no.. = TRUE), character())
  local_mocked_bindings(.build_is_interactive = function() FALSE)
  withr::with_dir(
    untrusted,
    expect_error(projr_build_dev(), "no saved build approval")
  )

  # Accepting during interactive init saves approval so the first build runs without prompting.
  fresh <- withr::local_tempdir()
  answer <- TRUE
  local_mocked_bindings(.build_is_interactive = function() TRUE)
  withr::with_dir(fresh, {
    expect_true(projr_init(git = FALSE, readme = FALSE, interactive = TRUE))
    expect_true(projr_build_dev(steps = character()))
    # Re-running init in an already-approved checkout does not prompt again.
    expect_true(projr_init(git = FALSE, readme = FALSE, interactive = TRUE))
  })
  expect_length(prompts, 2L)
  expect_length(list.files(user, recursive = TRUE), 1L)

  # interactive = FALSE does not prompt or save approval even in an interactive session.
  silent_proj <- withr::local_tempdir()
  withr::with_dir(silent_proj, {
    expect_true(projr_init(git = FALSE, readme = FALSE, interactive = FALSE))
  })
  expect_length(prompts, 2L)
  expect_length(list.files(user, recursive = TRUE), 1L)

  # Non-interactive init never prompts or writes user-level build approvals.
  batch <- withr::local_tempdir()
  local_mocked_bindings(.build_is_interactive = function() FALSE)
  withr::with_dir(batch, {
    expect_true(projr_init(git = FALSE, readme = FALSE, interactive = TRUE))
    expect_error(
      projr_build_dev(steps = character()),
      "no saved build approval"
    )
  })
  expect_length(prompts, 2L)
})

test_that("one-off checkout approval is strict and requires the actual root", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines("build: {git: false}", "_projr.yml")
  dir.create("nested")
  for (build in list(
    projr_build,
    projr_build_dev,
    projr_build_patch,
    projr_build_minor,
    projr_build_major
  )) {
    for (invalid in list(NULL, NA, 1, "yes", c(TRUE, FALSE))) {
      expect_error(build(approve = invalid), "approve")
    }
    expect_error(build(project = "nested", approve = TRUE), "project root is")
  }
  withr::with_dir(
    "nested",
    expect_error(projr_build_dev(approve = TRUE), "project root is")
  )
  expect_false(dir.exists(".projr"))
})

test_that("one-off approval runs only the selected build without saving consent", {
  skip_if(.is_test_cran())
  root <- withr::local_tempdir()
  user <- withr::local_tempdir()
  withr::local_envvar(c(R_USER_CONFIG_DIR = user, XDG_CONFIG_HOME = user))
  withr::local_options(askYesNo = function(...) stop("unexpected prompt"))
  withr::local_dir(root)
  interactive_run <- TRUE
  local_mocked_bindings(.build_is_interactive = function() interactive_run)
  expect_true(projr_build_dev(steps = character(), approve = TRUE))
  expect_error(projr_build_patch("First"), "unexpected prompt")
  interactive_run <- FALSE
  expect_error(
    projr_build_patch("First", approve = FALSE),
    "no saved build approval"
  )
  expect_true(projr_build_patch("First", approve = TRUE))
  expect_error(projr_build_dev(), "no saved build approval")
  expect_false(file.exists(.build_project_approval_file(root)))
})
