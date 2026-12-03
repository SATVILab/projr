.test_recovery_project <- function(env = parent.frame()) {
  project <- normalizePath(
    withr::local_tempdir(.local_envir = env),
    winslash = "/"
  )
  withr::local_dir(project, .local_envir = env)
  yaml::write_yaml(
    list(
      directories = list(
        output = list(path = "_output"),
        docs = list(path = "docs")
      ),
      build = list(
        git = FALSE,
        "clear-output" = "pre",
        scripts = list("analysis.R")
      )
    ),
    "_projr.yml"
  )
  writeLines("0.0.1", "VERSION")
  writeLines(
    'writeLines("new", projr::projr_path_get("output", "new.txt"))',
    "analysis.R"
  )
  fs::dir_create("_output")
  writeLines("old", file.path("_output", "old.txt"))
  .build_project_approve(project)
  project
}

test_that("a failure after outputs are copied restores them and the version", {
  skip_if(.is_test_select())
  project <- .test_recovery_project()
  # The documentation step (renv, roxygen, README) runs after outputs are
  # copied into place and before the post-build commit.
  local_mocked_bindings(.build_post_document = function(...) {
    stop("documentation failed")
  })

  expect_error(
    projr_build_patch(msg = "Fails", project = project),
    "documentation failed"
  )
  # Outputs were cleared and rewritten; both are undone.
  expect_identical(list.files("_output"), "old.txt")
  expect_identical(readLines(file.path("_output", "old.txt")), "old")
  expect_identical(projr_version_get(), "0.0.1")
  # A docs folder the build created is removed, and no snapshot is left.
  expect_false(dir.exists("docs"))
  expect_false(dir.exists(".projr/recovery"))
})

test_that("a failure after the post-build commit keeps the new state", {
  skip_if(.is_test_select())
  project <- .test_recovery_project()
  config <- yaml::read_yaml("_projr.yml")
  config$build$hooks <- list(post = "fail.R")
  yaml::write_yaml(config, "_projr.yml")
  writeLines('stop("hook failed")', "fail.R")
  expect_error(
    projr_build_patch(msg = "Fails late", project = project),
    "hook failed"
  )
  expect_identical(list.files("_output"), "new.txt")
  expect_false(dir.exists(".projr/recovery"))
})

test_that("a failing script restores the cleared outputs", {
  skip_if(.is_test_select())
  project <- .test_recovery_project()
  writeLines('stop("script failed")', "analysis.R")
  expect_error(projr_build_patch(msg = "Fails", project = project))
  expect_identical(list.files("_output"), "old.txt")
  expect_identical(projr_version_get(), "0.0.1")
  expect_false(dir.exists(".projr/recovery"))
})

test_that("a successful build leaves its new outputs and no snapshot", {
  skip_if(.is_test_select())
  project <- .test_recovery_project()
  projr_build_patch(msg = "Works", project = project)
  expect_identical(list.files("_output"), "new.txt")
  expect_identical(projr_version_get(), "0.0.2-1")
  expect_false(dir.exists(".projr/recovery"))
})

test_that("a build nested in another does not restore its snapshot", {
  skip_if(.is_test_select())
  project <- .test_recovery_project()
  withr::local_envvar(PROJR_BUILD_UUID = "outer")
  .build_recovery_start()
  withr::with_envvar(
    c(PROJR_BUILD_UUID = "inner"),
    expect_false(.build_recovery_restore())
  )
  expect_true(.build_recovery_restore())
  expect_false(dir.exists(".projr/recovery"))
})

test_that("a failed post-build commit restores managed files", {
  skip_if(.is_test_select())
  project <- .test_recovery_project()
  local_mocked_bindings(.build_post_commit_git = function(...) {
    stop("commit failed")
  })
  expect_error(
    projr_build_patch(msg = "Commit", project = project),
    "commit failed"
  )
  expect_identical(projr_version_get(), "0.0.1")
  expect_identical(list.files("_output"), "old.txt")
  expect_false(dir.exists(".projr/recovery"))
})

test_that("nested production snapshots keep each build's recovery files", {
  skip_if(.is_test_select())
  project <- .test_recovery_project()
  withr::local_envvar(PROJR_BUILD_UUID = "outer")
  .build_recovery_start(project)
  writeLines("outer changes", "_output/old.txt")
  withr::with_envvar(c(PROJR_BUILD_UUID = "inner"), {
    .build_recovery_start(project)
    writeLines("inner changes", "_output/old.txt")
    expect_true(.build_recovery_restore())
    expect_identical(readLines("_output/old.txt"), "outer changes")
  })
  expect_true(.build_recovery_restore())
  expect_identical(readLines("_output/old.txt"), "old")
  expect_false(dir.exists(".projr/recovery"))
})

test_that("recovery snapshots exclude external outputs and reject project state", {
  skip_if(.is_test_select())
  project <- .test_recovery_project()
  config <- yaml::read_yaml("_projr.yml")
  outside <- withr::local_tempdir()
  config$directories$output$path <- outside
  yaml::write_yaml(config, "_projr.yml")
  expect_false(outside %in% .build_recovery_dirs(project))
  config$directories$output$path <- ".projr"
  yaml::write_yaml(config, "_projr.yml")
  expect_error(.build_recovery_start(project), "overlaps project state")
  expect_false(dir.exists(".projr/recovery"))
})
