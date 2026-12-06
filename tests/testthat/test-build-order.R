.test_order_project <- function(env = parent.frame()) {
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
      build = list(git = FALSE, renv = "never", scripts = list("analysis.R"))
    ),
    "_projr.yml"
  )
  writeLines("0.0.1", "VERSION")
  writeLines(
    'writeLines("new", projr::projr_path_get("output", "new.txt"))',
    "analysis.R"
  )
  project
}

test_that("a missing prerequisite fails before raw inputs are fetched", {
  skip_if(.is_test_select())
  project <- .test_order_project()
  planned <- FALSE
  local_mocked_bindings(
    .build_check_packages_available = function(...) {
      stop("Missing package: example", call. = FALSE)
    },
    .source_plan = function(...) {
      planned <<- TRUE
      list()
    }
  )
  expect_error(
    projr_build_patch(msg = "Missing", project = project),
    "Missing package: example"
  )
  expect_false(planned)
  expect_identical(projr_version_get(), "0.0.1")
})

test_that("missing credentials fail before raw inputs are fetched", {
  skip_if(.is_test_select())
  project <- .test_order_project()
  planned <- FALSE
  local_mocked_bindings(
    .build_pre_remotes_prepare = function(...) {
      stop("Publishing a GitHub release requires a token", call. = FALSE)
    },
    .source_plan = function(...) {
      planned <<- TRUE
      list()
    }
  )
  expect_error(
    projr_build_patch(msg = "No token", project = project),
    "requires a token"
  )
  expect_false(planned)
})

test_that("the output package is built after help and citation files", {
  skip_if(.is_test_select())
  project <- .test_order_project()
  steps <- character()
  local_mocked_bindings(
    .build_roxygenise = function(output_run) {
      steps <<- c(steps, "roxygen")
    },
    .build_cite = function(output_run) {
      steps <<- c(steps, "cite")
    },
    .build_copy_pkg = function(output_run) {
      steps <<- c(steps, "package")
    },
    .build_manifest_post = function(...) {
      steps <<- c(steps, "manifest")
    }
  )
  expect_true(projr_build_patch(msg = "Order", project = project))
  expect_identical(steps, c("roxygen", "cite", "package", "manifest"))
})
