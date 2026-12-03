.test_comp <- function() {
  root <- withr::local_tempdir(.local_envir = parent.frame())
  writeLines(
    c(
      "comp:",
      "  repos:",
      "    - owner/a A",
      "  projects:",
      "    - A",
      "    - project: B",
      "      profile: [alpha, beta]",
      "      build: patch"
    ),
    file.path(root, "_projr.yml")
  )
  writeLines(
    c("comp:", "  projects:", "    - B"),
    file.path(root, "_projr-report.yml")
  )
  fs::dir_create(file.path(root, c("A", "B")))
  root
}

test_that("comp entries are validated, normalized and replaced by profiles", {
  skip_if(.is_test_select())
  usethis::with_project(.test_comp(), quiet = TRUE, force = TRUE, {
    withr::local_envvar(PROJR_PROFILE = "")
    comp <- .comp_get()
    expect_identical(comp$repos, "owner/a A")
    expect_identical(
      comp$projects,
      list(
        list(project = "A", profile = NULL, build = "dev"),
        list(project = "B", profile = c("alpha", "beta"), build = "patch")
      )
    )
    expect_identical(
      .comp_get("report")$projects,
      list(list(project = "B", profile = NULL, build = "dev"))
    )
    expect_identical(Sys.getenv("PROJR_PROFILE"), "")
    expect_error(
      .comp_check(list(projects = list(list(project = "A", build = "x")))),
      "build"
    )
    expect_error(.comp_check(list(other = 1)), "comp")
  })
})

test_that("projr_comp_run builds in order and stops at the first failure", {
  skip_if(.is_test_select())
  root <- .test_comp()
  .build_project_approve(root)
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    withr::local_envvar(PROJR_PROFILE = "")
    calls <- list()
    local_mocked_bindings(
      .comp_build_project = function(root, build, profile, restore) {
        calls[[length(calls) + 1L]] <<- list(
          project = basename(root),
          build = build,
          profile = profile
        )
      }
    )
    projr_comp_run()
    expect_identical(
      calls,
      list(
        list(project = "A", build = "dev", profile = NULL),
        list(project = "B", build = "patch", profile = c("alpha", "beta"))
      )
    )

    local_mocked_bindings(
      .comp_build_project = function(root, build, profile, restore) {
        stop("script failed")
      }
    )
    expect_error(
      projr_comp_run(),
      "failed at A: script failed\nCompleted: none. Not started: B."
    )

    fs::dir_delete(file.path(root, "B"))
    expect_error(projr_comp_run(), "projr_comp_clone")
  })
})

test_that("a development override applies to every compendium entry for one run", {
  skip_if(.is_test_select())
  root <- .test_comp()
  .build_project_approve(root)
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    withr::local_envvar(PROJR_PROFILE = "")
    builds <- character()
    local_mocked_bindings(
      .comp_build_project = function(root, build, profile, restore) {
        expect_true(restore)
        builds <<- c(builds, build)
      }
    )
    projr_comp_run(build = "dev", restore = TRUE)
    expect_identical(builds, c("dev", "dev"))
    expect_identical(.comp_get()$projects[[2L]]$build, "patch")
  })
})

test_that("projr_comp_run needs approval and keeps to the compendium", {
  skip_if(.is_test_select())
  root <- .test_comp()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    withr::local_envvar(PROJR_PROFILE = "")
    local_mocked_bindings(
      .comp_build_project = function(...) NULL,
      .build_is_interactive = function() FALSE
    )
    expect_error(projr_comp_run(), "no saved build approval")
    .build_project_approve(root)
    expect_no_error(projr_comp_run())
    writeLines(
      c("comp:", "  projects:", "    - ../elsewhere"),
      file.path(root, "_projr.yml")
    )
    expect_error(projr_comp_run(), "inside the compendium")
  })
})
