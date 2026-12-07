test_that(".yml_script_ functions work works", {
  skip_if(.is_test_cran())
  # setup
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  # run from within project
  usethis::with_project(
    path = dir_test,
    code = {
      # test.yml_script_add
      .test_add_legacy_script(
        path = "tests/testthat/test-script.R",
        title = "test-script",
        stage = "pre"
      )
      expect_identical(
        .yml_script_get("default"),
        list(
          "test-script" = list(
            "stage" = "pre",
            "path" = "tests/testthat/test-script.R"
          )
        )
      )

      # test.yml_script_rm_path
      .yml_script_rm(title = "test-script", profile = "default")
      expect_identical(
        .yml_script_get("default"),
        NULL
      )

      # test.yml_script_rm_title
      .test_add_legacy_script(
        path = "tests/testthat/test-script.R",
        title = "test-script",
        stage = "pre",
        cue = "major"
      )
      .yml_script_rm_title(
        title = "test-script",
        profile = "default"
      )
      expect_identical(
        .yml_script_get("default"),
        NULL
      )

      # test.yml_script_rm_all
      .test_add_legacy_script(
        path = "tests/testthat/test-script.R",
        title = "test-script",
        stage = "pre",
        cue = "minor"
      )
      .yml_script_rm_all(profile = "default")
      expect_identical(
        .yml_script_get("default"),
        NULL
      )

      # test.yml_script_rm
      .test_add_legacy_script(
        path = c(
          "tests/testthat/test-script.R",
          "tests/testthat/test-script-2.R"
        ),
        title = "test-script",
        stage = "post",
        cue = "minor"
      )
      expect_identical(
        .yml_script_get("default"),
        list(
          `test-script` = list(
            stage = "post",
            path = c(
              "tests/testthat/test-script.R",
              "tests/testthat/test-script-2.R"
            ),
            cue = "minor"
          )
        )
      )

      .yml_script_rm(
        title = "test-script",
        path = "tests/testthat/test-script.R",
        profile = "default"
      )
      expect_identical(
        .yml_script_get("default"),
        list(
          "test-script" = list(
            "stage" = "post",
            "path" = "tests/testthat/test-script-2.R",
            cue = "minor"
          )
        )
      )
    }
  )
})

test_that(".yml_script_ functions work works with other profile", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  # setup
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  # run from within project
  usethis::with_project(
    path = dir_test,
    code = {
      Sys.setenv("PROJR_PROFILE" = "test")
      withr::defer(
        Sys.unsetenv("PROJR_PROFILE"),
        envir = rlang::caller_env()
      )
      file.create("_projr-test.yml")
      yaml::write_yaml(
        list(directories = list(path = "abc")),
        "_projr-test.yml"
      )
      # test.yml_script_add
      .test_add_legacy_script(
        path = "tests/testthat/test-script.R",
        title = "test-script",
        stage = "pre",
        profile = "test"
      )
      expect_identical(
        .yml_script_get("test"),
        list(
          "test-script" = list(
            "stage" = "pre",
            "path" = "tests/testthat/test-script.R"
          )
        )
      )

      # test.yml_script_rm_path
      .yml_script_rm(title = "test-script", profile = "test")
      expect_identical(
        .yml_script_get("test"),
        NULL
      )

      # test.yml_script_rm_title
      .test_add_legacy_script(
        path = "tests/testthat/test-script.R",
        title = "test-script",
        stage = "pre",
        cue = "major",
        profile = "test"
      )
      .yml_script_rm_title(
        title = "test-script",
        profile = "test"
      )
      expect_identical(
        .yml_script_get("test"),
        NULL
      )

      # test.yml_script_rm_all
      .test_add_legacy_script(
        path = "tests/testthat/test-script.R",
        title = "test-script",
        stage = "pre",
        cue = "minor",
        profile = "test"
      )

      .yml_script_rm_all(profile = "test")
      expect_identical(
        .yml_script_get("test"),
        NULL
      )

      # test.yml_script_rm
      .test_add_legacy_script(
        path = c(
          "tests/testthat/test-script.R",
          "tests/testthat/test-script-2.R"
        ),
        title = "test-script",
        stage = "post",
        cue = "minor",
        profile = "test"
      )
      expect_identical(
        .yml_script_get("test"),
        list(
          `test-script` = list(
            stage = "post",
            path = c(
              "tests/testthat/test-script.R",
              "tests/testthat/test-script-2.R"
            ),
            cue = "minor"
          )
        )
      )

      .yml_script_rm(
        title = "test-script",
        path = "tests/testthat/test-script.R",
        profile = "test"
      )
      expect_identical(
        .yml_script_get("test"),
        list(
          "test-script" = list(
            "stage" = "post",
            "path" = "tests/testthat/test-script-2.R",
            cue = "minor"
          )
        )
      )
    }
  )
})

test_that(".build_script... functions work works", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  # setup
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  # run from within project
  usethis::with_project(
    path = dir_test,
    code = {
      if (exists("x", inherits = FALSE)) {
        rm(x)
      }
      if (exists("y", inherits = FALSE)) {
        rm(y)
      }
      .test_add_legacy_script(
        "title" = "test-script",
        path = c("script1.R", "script2.R"),
        stage = "pre"
      )
      cat("x <- 1; saveRDS(x, 'x.rds')", file = "script1.R")
      cat("y <- 1; saveRDS(y, 'y.rds')", file = "script2.R")
      # Clean up any existing RDS files
      if (file.exists("x.rds")) {
        unlink("x.rds")
      }
      if (file.exists("y.rds")) {
        unlink("y.rds")
      }
      # Nothing done for "post" stage
      .build_script_run(
        stage = "post"
      )
      expect_false(file.exists("x.rds"))
      expect_false(file.exists("y.rds"))
      # Scripts run for "pre" stage
      .build_script_run(
        stage = "pre"
      )
      # Scripts should run in isolated environments, so x and y are NOT in global env
      expect_false(exists("x", inherits = FALSE))
      expect_false(exists("y", inherits = FALSE))
      # But the RDS files should be created
      expect_true(file.exists("x.rds"))
      expect_true(file.exists("y.rds"))
      # Clean up
      unlink("x.rds")
      unlink("y.rds")
    }
  )
})

test_that("deprecated script helpers write current hooks to the selected profile", {
  skip_if(.is_test_select())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  usethis::with_project(
    project,
    {
      dir.create(".projr/config", recursive = TRUE, showWarnings = FALSE)
      config <- ".projr/config/study.yml"
      writeLines("dev: {scripts: []}", config)
      writeLines('cat("existing\\n", file = "order")', "existing.R")
      writeLines('cat("pre\\n", file = "order", append = TRUE)', "pre.R")
      writeLines('cat("post\\n", file = "order", append = TRUE)', "post.R")
      writeLines('stop("production hook ran in dev")', "production.R")
      projr_yml_hooks_add_pre("existing.R", profile = "study")

      expect_warning(
        projr_yml_script_add_pre("pre.R", "prepare", profile = "study"),
        "projr_yml_hooks_add_pre",
        class = "deprecatedWarning"
      )
      expect_warning(
        projr_yml_script_add_post(
          "post.R",
          "finish",
          cue = "dev",
          profile = "study"
        ),
        "projr_yml_hooks_add_post",
        class = "deprecatedWarning"
      )
      expect_warning(
        projr_yml_script_add(
          "production.R",
          "publish",
          "pre",
          cue = "patch",
          profile = "study"
        ),
        "projr_yml_hooks_add",
        class = "deprecatedWarning"
      )

      expect_false(file.exists("_projr-study.yml"))
      yml <- yaml::read_yaml(config)
      expect_null(yml[["build"]][["script"]])
      expect_identical(
        yml$build$hooks$pre,
        c("existing.R", "pre.R", "production.R")
      )
      expect_identical(yml$build$hooks$post, "post.R")
      expect_identical(yml$dev$hooks, list(pre = "pre.R", post = "post.R"))
      expect_true(projr_yml_check("study"))
      projr_build_dev(project = project, profile = "study")
      expect_identical(readLines("order"), c("pre", "post"))
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that("projr_yml_script_rm works with title only", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      # Add scripts
      .test_add_legacy_script(
        path = c("script1.R", "script2.R"),
        title = "test-script",
        stage = "pre"
      )

      # Remove entire script by title
      projr_yml_script_rm(title = "test-script")
      expect_null(.yml_script_get("default")[["test-script"]])
    }
  )
})

test_that("projr_yml_script_rm works with title and path", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      # Add script with multiple paths
      .test_add_legacy_script(
        path = c("script1.R", "script2.R", "script3.R", "script4.R"),
        title = "test-script",
        stage = "pre"
      )

      # Remove multiple paths
      projr_yml_script_rm(
        title = "test-script",
        path = c("script2.R", "script4.R")
      )
      expect_identical(
        .yml_script_get("default")[["test-script"]][["path"]],
        c("script1.R", "script3.R")
      )

      # Remove another path
      projr_yml_script_rm(title = "test-script", path = "script1.R")
      expect_identical(
        .yml_script_get("default")[["test-script"]][["path"]],
        "script3.R"
      )

      # Remove last path should remove entire script
      projr_yml_script_rm(title = "test-script", path = "script3.R")
      expect_null(.yml_script_get("default")[["test-script"]])
    }
  )
})

test_that("projr_yml_script_rm_all works", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      # Add multiple scripts
      .test_add_legacy_script(
        path = "script1.R",
        title = "script-1",
        stage = "pre"
      )
      .test_add_legacy_script(
        path = "script2.R",
        title = "script-2",
        stage = "post"
      )
      .test_add_legacy_script(
        path = "script3.R",
        title = "script-3",
        stage = "pre"
      )

      # Verify scripts exist
      expect_length(.yml_script_get("default"), 3)

      # Remove all scripts
      projr_yml_script_rm_all()
      expect_null(.yml_script_get("default"))
    }
  )
})

test_that("projr_yml_script functions work with custom profile", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      # Create custom profile file
      file.create("_projr-custom.yml")
      yaml::write_yaml(
        list(directories = list(path = "test")),
        "_projr-custom.yml"
      )

      # Add script to custom profile
      .test_add_legacy_script(
        path = "script1.R",
        title = "custom-script",
        stage = "pre",
        profile = "custom"
      )
      expect_identical(
        .yml_script_get("custom")[["custom-script"]][["path"]],
        "script1.R"
      )

      # Remove from custom profile
      projr_yml_script_rm(title = "custom-script", profile = "custom")
      expect_null(.yml_script_get("custom")[["custom-script"]])

      # Add multiple and remove all from custom profile
      .test_add_legacy_script(
        path = "script2.R",
        title = "script-a",
        stage = "pre",
        profile = "custom"
      )
      .test_add_legacy_script(
        path = "script3.R",
        title = "script-b",
        stage = "post",
        profile = "custom"
      )
      projr_yml_script_rm_all(profile = "custom")
      expect_null(.yml_script_get("custom"))
    }
  )
})

test_that("projr_yml_script input validation works", {
  skip_if(.is_test_cran())
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      # Invalid stage
      expect_error(
        suppressWarnings(projr_yml_script_add(
          path = "script.R",
          title = "test",
          stage = "invalid"
        ))
      )

      # Invalid cue
      expect_error(
        suppressWarnings(projr_yml_script_add(
          path = "script.R",
          title = "test",
          stage = "pre",
          cue = "invalid"
        ))
      )

      # Missing required parameters
      expect_error(
        suppressWarnings(projr_yml_script_add(
          path = "script.R",
          title = "test",
          stage = NULL
        ))
      )

      expect_error(
        suppressWarnings(projr_yml_script_add(
          path = "script.R",
          title = NULL,
          stage = "pre"
        ))
      )

      expect_error(
        suppressWarnings(projr_yml_script_add(
          path = NULL,
          title = "test",
          stage = "pre"
        ))
      )
    }
  )
})
