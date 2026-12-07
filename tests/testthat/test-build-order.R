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

test_that("post-output hooks change outputs before they are hashed", {
  skip_if(.is_test_select())
  project <- .test_order_project()
  writeLines(
    'cat("added by hook\\n", file = projr::projr_path_get("output", "new.txt"), append = TRUE)',
    "hook-output.R"
  )
  config <- yaml::read_yaml("_projr.yml")
  config$build$hooks <- list(`post-output` = "hook-output.R")
  yaml::write_yaml(config, "_projr.yml")
  expect_true(projr_build_patch(msg = "Hooked", project = project))
  expect_identical(readLines("_output/new.txt"), c("new", "added by hook"))
  recorded <- .manifest_read_project("output", "v0.0.2", "new.txt")
  expect_identical(
    recorded$hash,
    unname(.hash_file("_output/new.txt"))
  )
})

test_that("post hooks run on the completed build with the released version", {
  skip_if(.is_test_select())
  project <- .test_order_project()
  writeLines(
    c(
      'writeLines(c(projr::projr_version_get(), Sys.getenv("PROJR_BUILD_VERSION")), "seen.txt")'
    ),
    "hook-post.R"
  )
  config <- yaml::read_yaml("_projr.yml")
  config$build$hooks <- list(post = "hook-post.R")
  yaml::write_yaml(config, "_projr.yml")
  expect_true(projr_build_patch(msg = "Hooked", project = project))
  expect_identical(readLines("seen.txt"), c("0.0.2", "v0.0.2"))
})

test_that("deprecated script helpers use production hook timing for any bump", {
  skip_if(.is_test_select())
  project <- .test_order_project()
  projr_yml_remote_add_local(
    "archive",
    path = "_archive",
    content = "output",
    dest = TRUE
  )
  writeLines(
    'writeLines(projr::projr_version_get(), "pre-version.txt")',
    "legacy-pre.R"
  )
  writeLines(
    'writeLines(readLines("_archive/VERSION"), "published-version.txt")',
    "legacy-post.R"
  )
  expect_warning(
    projr_yml_script_add_pre("legacy-pre.R", "prepare"),
    "before the pre-build commit and version bump",
    class = "deprecatedWarning"
  )
  expect_warning(
    projr_yml_script_add_post("legacy-post.R", "publish", cue = "major"),
    "Post hooks run after publication",
    class = "deprecatedWarning"
  )
  projr_yml_script_rm("publish")

  expect_true(projr_build_patch(msg = "Deprecated hooks", project = project))
  expect_identical(readLines("pre-version.txt"), "0.0.1")
  expect_identical(
    readLines("published-version.txt"),
    readLines("_archive/VERSION")
  )
})

test_that("a failing post hook keeps the completed build", {
  skip_if(.is_test_select())
  project <- .test_order_project()
  writeLines('stop("notification failed")', "hook-post.R")
  config <- yaml::read_yaml("_projr.yml")
  config$build$hooks <- list(post = "hook-post.R")
  yaml::write_yaml(config, "_projr.yml")
  expect_error(
    projr_build_patch(msg = "Hooked", project = project),
    "The build completed, but a post-build hook failed: .*notification failed"
  )
  expect_identical(projr_version_get(), "0.0.2")
  expect_identical(readLines("_output/new.txt"), "new")
  expect_identical(.buildlog_last_version(), "v0.0.2")
})

test_that("clear-output post keeps files scripts write to final outputs", {
  skip_if(.is_test_select())
  project <- .test_order_project()
  config <- yaml::read_yaml("_projr.yml")
  config$build$`clear-output` <- "post"
  yaml::write_yaml(config, "_projr.yml")
  fs::dir_create(c("_output/old", "_output/kept"))
  writeLines("stale", "_output/old/stale.txt")
  writeLines("before", "_output/kept/rewritten.txt")
  writeLines(
    c(
      'writeLines("staged", projr::projr_path_get("output", "staged.txt"))',
      'writeLines("direct", file.path("_output", "direct.txt"))',
      'Sys.sleep(1.1)',
      'writeLines("after", file.path("_output", "kept", "rewritten.txt"))'
    ),
    "analysis.R"
  )
  expect_true(projr_build_patch(msg = "Post", project = project))
  expect_setequal(
    list.files("_output", recursive = TRUE),
    c("staged.txt", "direct.txt", "kept/rewritten.txt")
  )
  expect_false(dir.exists("_output/old"))
  expect_identical(readLines("_output/kept/rewritten.txt"), "after")
})
