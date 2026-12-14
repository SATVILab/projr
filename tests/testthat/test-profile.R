test_that("projr_profile_get, _set and _create work", {
  skip_if(.is_test_cran())
  dir_test <- .dir_get_tmp_random_path()
  withr::defer(unlink(dir_test, recursive = TRUE))
  .dir_create(dir_test)
  fn_vec <- list.files(testthat::test_path("./project_structure"))

  for (x in fn_vec) {
    fs::file_copy(
      file.path(testthat::test_path("./project_structure"), x),
      file.path(dir_test, x),
      overwrite = TRUE
    )
  }
  gitignore <- c(
    "# R",
    ".Rproj.user",
    ".Rhistory",
    ".RData",
    ".Ruserdata",
    "",
    "# docs",
    "docs/*"
  )
  writeLines(gitignore, file.path(dir_test, ".gitignore"))

  rbuildignore <- c("^.*\\.Rproj$", "^\\.Rproj\\.user$", "^docs$")
  writeLines(rbuildignore, file.path(dir_test, ".Rbuildignore"))
  usethis::with_project(
    path = dir_test,
    code = {
      yml_projr_init <- .yml_get_default_raw()
      # test getting input and validating
      # --------------------------------
      expect_error(.profile_create(silent = "wingbats"))
      yml_projr_init <- .yml_get_default_raw()
      Sys.unsetenv("PROJR_PROFILE")
      expect_identical(projr_profile_get(), "default")
      Sys.setenv("PROJR_PROFILE" = "abc")

      expect_identical(projr_profile_get(), "abc")
      Sys.unsetenv("PROJR_PROFILE")
      # test "protected" profiles
      expect_error(projr_profile_create("local"))
      expect_error(projr_profile_create("default"))
      expect_error(projr_profile_create())
      expect_error(projr_profile_create(profile = "!"))

      withr::with_envvar(c(R_PKG_TEST_IN_PROGRESS = NA), {
        suppressMessages(
          expect_message(
            .profile_create(
              profile = "test_a-bc",
              silent = FALSE
            ),
            "Added the following profile: test_a-bc"
          )
        )
        suppressMessages(
          expect_message(
            .profile_create(
              profile = "test_a-bc",
              silent = FALSE
            ),
            "projr profile test_a-bc already exists"
          )
        )
        expect_false(
          suppressMessages(
            .profile_create(profile = "test_a-bc")
          )
        )
      })

      # test creating profile
      # -----------------------

      # file method
      .profile_create(profile = "test-profile2")
      yml_projr <- .yml_get_default_raw()
      expect_true(file.exists("_projr-test-profile2.yml"))
      .yml_set(yml_projr_init)

      # test getting a profile
      # ---------------------

      # default
      .profile <- projr_profile_get()
      expect_identical(projr_profile_get(), "default")
      Sys.setenv("PROJR_PROFILE" = "abc")
      expect_identical(projr_profile_get(), "abc")
      # .PROFILE that exists
      .profile_create(profile = "abc")
      expect_identical(projr_profile_get(), "abc")
      Sys.unsetenv("PROJR_PROFILE")
      expect_identical(projr_profile_get(), "default")
      .yml_set(yml_projr_init)
      invisible(file.remove("_projr-abc.yml"))
      # working directory
      expect_identical(
        .profile_get(),
        "default"
      )
      # test precedence works correctly
      .profile_create("test_profile_hidden")
      # should get the projr profile back
      Sys.setenv("PROJR_PROFILE" = "test_profile_hidden")
      expect_identical(projr_profile_get(), "test_profile_hidden")

      # delecting a a projr profile
      # ------------------------
      .yml_set(yml_projr_init)

      # input validation
      expect_error(projr_profile_delete(profile = 1))
      expect_error(projr_profile_delete())
      # default profile does nothing
      expect_error(projr_profile_delete("default"))

      # deleting it anywhere
      Sys.setenv("PROJR_PROFILE" = "xyz")
      .profile_create()
      expect_true(file.exists("_projr-xyz.yml"))
      .profile_delete(projr_profile_get())
      expect_false(file.exists("_projr-xyz.yml"))
      Sys.unsetenv("PROJR_PROFILE")
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that("projr_profile_create_local works", {
  skip_if(.is_test_cran())
  dir_test <- .dir_get_tmp_random_path()
  withr::defer(unlink(dir_test, recursive = TRUE))

  .dir_create(dir_test)
  fn_vec <- list.files(testthat::test_path("./project_structure"))

  for (x in fn_vec) {
    fs::file_copy(
      file.path(testthat::test_path("./project_structure"), x),
      file.path(dir_test, x),
      overwrite = TRUE
    )
  }
  gitignore <- c(
    "# R",
    ".Rproj.user",
    ".Rhistory",
    ".RData",
    ".Ruserdata",
    "",
    "# docs",
    "docs/*"
  )
  writeLines(gitignore, file.path(dir_test, ".gitignore"))

  rbuildignore <- c("^.*\\.Rproj$", "^\\.Rproj\\.user$", "^docs$")
  writeLines(rbuildignore, file.path(dir_test, ".Rbuildignore"))
  usethis::with_project(
    path = dir_test,
    code = {
      result <- .profile_create_local()
      expect_true(file.exists("_projr-local.yml"))
      expect_true(result)
      expect_error(.profile_create_local())
      expect_null(yaml::read_yaml("_projr-local.yml"))
      rbuildignore <- readLines(.path_get(".Rbuildignore"))
      expect_true("^_projr-local\\.yml$" %in% rbuildignore)
      gitignore <- readLines(.path_get(".gitignore"))
      expect_true("_projr-local.yml" %in% gitignore)
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that("projr_profile_create returns correct value", {
  skip_if(.is_test_cran())
  dir_test <- .dir_get_tmp_random_path()
  withr::defer(unlink(dir_test, recursive = TRUE))

  .dir_create(dir_test)
  fn_vec <- list.files(testthat::test_path("./project_structure"))

  for (x in fn_vec) {
    fs::file_copy(
      file.path(testthat::test_path("./project_structure"), x),
      file.path(dir_test, x),
      overwrite = TRUE
    )
  }
  gitignore <- c(
    "# R",
    ".Rproj.user",
    ".Rhistory",
    ".RData",
    ".Ruserdata",
    "",
    "# docs",
    "docs/*"
  )
  writeLines(gitignore, file.path(dir_test, ".gitignore"))

  rbuildignore <- c("^.*\\.Rproj$", "^\\.Rproj\\.user$", "^docs$")
  writeLines(rbuildignore, file.path(dir_test, ".Rbuildignore"))

  usethis::with_project(
    path = dir_test,
    code = {
      # Test that projr_profile_create returns TRUE when creating new profile
      result <- projr_profile_create("test_new_profile")
      expect_true(result)
      expect_true(file.exists("_projr-test_new_profile.yml"))
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that("projr_profile_create_local returns correct value", {
  skip_if(.is_test_cran())
  dir_test <- .dir_get_tmp_random_path()
  withr::defer(unlink(dir_test, recursive = TRUE))

  .dir_create(dir_test)
  fn_vec <- list.files(testthat::test_path("./project_structure"))

  for (x in fn_vec) {
    fs::file_copy(
      file.path(testthat::test_path("./project_structure"), x),
      file.path(dir_test, x),
      overwrite = TRUE
    )
  }
  gitignore <- c(
    "# R",
    ".Rproj.user",
    ".Rhistory",
    ".RData",
    ".Ruserdata",
    "",
    "# docs",
    "docs/*"
  )
  writeLines(gitignore, file.path(dir_test, ".gitignore"))

  rbuildignore <- c("^.*\\.Rproj$", "^\\.Rproj\\.user$", "^docs$")
  writeLines(rbuildignore, file.path(dir_test, ".Rbuildignore"))

  usethis::with_project(
    path = dir_test,
    code = {
      # Test that projr_profile_create_local returns TRUE when creating
      result <- projr_profile_create_local()
      expect_true(result)
      expect_true(file.exists("_projr-local.yml"))
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".profile_get returns profile when set", {
  skip_if(.is_test_cran())
  withr::defer(Sys.unsetenv("PROJR_PROFILE"))

  # Test that .profile_get returns the profile when it's set
  Sys.setenv("PROJR_PROFILE" = "test_profile")
  result <- .profile_get()
  expect_identical(result, "test_profile")

  Sys.unsetenv("PROJR_PROFILE")
})

test_that("projr_profile_delete returns correct value", {
  skip_if(.is_test_cran())
  dir_test <- .dir_get_tmp_random_path()
  withr::defer(unlink(dir_test, recursive = TRUE))

  .dir_create(dir_test)
  fn_vec <- list.files(testthat::test_path("./project_structure"))

  for (x in fn_vec) {
    fs::file_copy(
      file.path(testthat::test_path("./project_structure"), x),
      file.path(dir_test, x),
      overwrite = TRUE
    )
  }
  gitignore <- c(
    "# R",
    ".Rproj.user",
    ".Rhistory",
    ".RData",
    ".Ruserdata",
    "",
    "# docs",
    "docs/*"
  )
  writeLines(gitignore, file.path(dir_test, ".gitignore"))

  rbuildignore <- c("^.*\\.Rproj$", "^\\.Rproj\\.user$", "^docs$")
  writeLines(rbuildignore, file.path(dir_test, ".Rbuildignore"))

  usethis::with_project(
    path = dir_test,
    code = {
      # Create a profile to delete
      .profile_create("test_delete_profile")
      expect_true(file.exists("_projr-test_delete_profile.yml"))

      # Test that projr_profile_delete returns TRUE when deleting
      result <- projr_profile_delete("test_delete_profile")
      expect_true(result)
      expect_false(file.exists("_projr-test_delete_profile.yml"))
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that(".profile_delete_impl handles non-existent profile", {
  skip_if(.is_test_cran())
  dir_test <- .dir_get_tmp_random_path()
  withr::defer(unlink(dir_test, recursive = TRUE))

  .dir_create(dir_test)
  fn_vec <- list.files(testthat::test_path("./project_structure"))

  for (x in fn_vec) {
    fs::file_copy(
      file.path(testthat::test_path("./project_structure"), x),
      file.path(dir_test, x),
      overwrite = TRUE
    )
  }
  gitignore <- c(
    "# R",
    ".Rproj.user",
    ".Rhistory",
    ".RData",
    ".Ruserdata",
    "",
    "# docs",
    "docs/*"
  )
  writeLines(gitignore, file.path(dir_test, ".gitignore"))

  rbuildignore <- c("^.*\\.Rproj$", "^\\.Rproj\\.user$", "^docs$")
  writeLines(rbuildignore, file.path(dir_test, ".Rbuildignore"))

  usethis::with_project(
    path = dir_test,
    code = {
      # Test that .profile_delete_impl returns FALSE for non-existent profile
      suppressMessages({
        result <- .profile_delete_impl("nonexistent_profile")
      })
      expect_false(result)
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that("projr_profile_delete_local works", {
  skip_if(.is_test_cran())
  dir_test <- .dir_get_tmp_random_path()
  withr::defer(unlink(dir_test, recursive = TRUE))

  .dir_create(dir_test)
  fn_vec <- list.files(testthat::test_path("./project_structure"))

  for (x in fn_vec) {
    fs::file_copy(
      file.path(testthat::test_path("./project_structure"), x),
      file.path(dir_test, x),
      overwrite = TRUE
    )
  }
  gitignore <- c(
    "# R",
    ".Rproj.user",
    ".Rhistory",
    ".RData",
    ".Ruserdata",
    "",
    "# docs",
    "docs/*"
  )
  writeLines(gitignore, file.path(dir_test, ".gitignore"))

  rbuildignore <- c("^.*\\.Rproj$", "^\\.Rproj\\.user$", "^docs$")
  writeLines(rbuildignore, file.path(dir_test, ".Rbuildignore"))

  usethis::with_project(
    path = dir_test,
    code = {
      # Create a local profile
      .profile_create_local()
      expect_true(file.exists("_projr-local.yml"))

      # Test that projr_profile_delete_local removes the file
      result <- projr_profile_delete_local()
      expect_true(result)
      expect_false(file.exists("_projr-local.yml"))
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that("config directories accept <profile>.yml file names", {
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      dir.create(".projr/config", recursive = TRUE, showWarnings = FALSE)
      writeLines(
        "directories: {output: {path: _out_analysis}}",
        ".projr/config/analysis.yml"
      )
      writeLines("build: {git: false}", ".projr/config/local.yml")
      expect_match(.yml_get_path("analysis"), ".projr/config/analysis.yml$")
      expect_match(.yml_get_path("local"), ".projr/config/local.yml$")
      withr::with_envvar(c(PROJR_PROFILE = "analysis"), {
        expect_identical(
          .yml_get(NULL)$directories$output$path,
          "_out_analysis"
        )
      })
      expect_false(.yml_get(NULL)$build$git)
      expect_setequal(
        .yml_config_file_profile(.yml_config_files()),
        c("default", "analysis", "local")
      )
      .ignore_auto_yml()
      expect_true(
        any(grepl("projr/config/local.yml", readLines(".gitignore")))
      )

      file.copy(
        ".projr/config/analysis.yml",
        ".projr/config/_projr-analysis.yml"
      )
      expect_error(.yml_get_path("analysis"), "Keep one")
      unlink(".projr/config/_projr-analysis.yml")

      # The base file can live in the config directory as default.yml.
      file.rename("_projr.yml", ".projr/config/default.yml")
      expect_match(.yml_get_path("default"), ".projr/config/default.yml$")
      expect_identical(
        normalizePath(.path_project_root()),
        normalizePath(dir_test)
      )
    }
  )
})

test_that("the profile key selects projr profiles with env precedence", {
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      withr::local_envvar(c(PROJR_PROFILE = NA))
      yml <- .yml_get_default_raw()
      writeLines("directories: {output: {path: _out_a}}", "_projr-a.yml")
      writeLines("directories: {output: {path: _out_b}}", "_projr-b.yml")
      expect_identical(projr_profile_get(), "default")

      # A sequence in the default file.
      yaml::write_yaml(c(yml, list(profile = c("a", "b"))), "_projr.yml")
      expect_identical(projr_profile_get(), c("a", "b"))
      expect_identical(.yml_get(NULL)$directories$output$path, "_out_a")
      expect_true(projr_yml_check())

      # The mapping form in the local file overrides the default file.
      writeLines("profile: {projr: b, quarto: [q1, q2]}", "_projr-local.yml")
      expect_identical(projr_profile_get(), "b")
      expect_identical(.profile_config("quarto")$profile, c("q1", "q2"))
      expect_match(.profile_get_source(), "_projr-local.yml")
      expect_identical(.yml_get(NULL)$directories$output$path, "_out_b")

      # The environment variable overrides both files.
      withr::with_envvar(c(PROJR_PROFILE = "default"), {
        expect_identical(projr_profile_get(), "default")
        expect_identical(.profile_get_source(), "PROJR_PROFILE")
      })

      # The build argument overrides the environment variable.
      withr::with_envvar(c(PROJR_PROFILE = "b"), {
        local_mocked_bindings(.env_set = function(...) {
          stop("profiles: ", paste(.profile_get_var(), collapse = ","))
        })
        expect_error(
          .build(bump_component = "dev", args_engine = list(), profile = "a"),
          "profiles: a"
        )
        expect_identical(projr_profile_get(), "b")
      })
    }
  )
})

test_that("invalid profile keys are rejected", {
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      withr::local_envvar(c(PROJR_PROFILE = NA))
      writeLines("profile: a", "_projr-b.yml")
      expect_error(.yml_get("b"), "default and local files")
      withr::with_envvar(c(PROJR_PROFILE = "b"), {
        expect_error(projr_yml_check(), "default and local files")
      })
      unlink("_projr-b.yml")

      writeLines("profile: 1", "_projr-local.yml")
      expect_error(projr_profile_get(), "profile.projr")
      expect_error(projr_yml_check(), "profile.projr")
      writeLines("profile: {other: a}", "_projr-local.yml")
      expect_error(projr_yml_check(), "profile")
      writeLines("profile: {renv: [a, b]}", "_projr-local.yml")
      expect_error(projr_yml_check(), "profile.renv")
      writeLines("profile: {renv: 1}", "_projr-local.yml")
      expect_error(projr_yml_check(), "profile.renv")
      writeLines("profile: {renv: ''}", "_projr-local.yml")
      expect_error(projr_yml_check(), "profile.renv")
      writeLines("profile: {renv: '../bad'}", "_projr-local.yml")
      expect_error(projr_yml_check(), "profile.renv")
      for (invalid in c(
        "[a, b]",
        "{default: a}",
        "{always: a}",
        "{projr: a}",
        "{projr: a, quarto: b}"
      )) {
        writeLines(paste("profile:", invalid), "_projr-b.yml")
        expect_error(.yml_get("b"), "default and local files")
      }
      writeLines("profile: {renv: [a, b]}", "_projr-b.yml")
      expect_error(.yml_get("b"), "profile.renv")
      unlink("_projr-b.yml")
      writeLines("profile: {projr: {other: a}}", "_projr-local.yml")
      expect_error(projr_yml_check(), "profile.projr")
      writeLines("profile: {projr: {always: 1}}", "_projr-local.yml")
      expect_error(projr_yml_check(), "profile.projr.always")
      writeLines("profile: {projr: {default: 1}}", "_projr-local.yml")
      expect_error(projr_yml_check(), "profile.projr.default")
      writeLines(
        "profile: {always: a, projr: b}",
        "_projr-local.yml"
      )
      expect_error(projr_profile_get(), "not both")
    }
  )
})

test_that("profile.always and profile.default are shorthand for profile.projr", {
  expect_identical(
    .profile_config_value(list(always = c("remotes", "directories"))),
    .profile_config_value(list(
      projr = list(always = c("remotes", "directories"))
    ))
  )
  expect_identical(
    .profile_config_value(list(
      always = "remotes",
      default = "standard",
      quarto = "print"
    )),
    list(
      projr = list(default = "standard", always = "remotes"),
      quarto = "print",
      renv = NULL
    )
  )
})

test_that("profile.projr.always merges alongside default and selected profiles", {
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)
  usethis::with_project(
    path = dir_test,
    code = {
      withr::local_envvar(c(PROJR_PROFILE = NA, PROJR_RUN_CONFIG = NA))
      dir.create(".projr/config", recursive = TRUE, showWarnings = FALSE)
      yml <- .yml_get_default_raw()
      yml$profile <- list(
        projr = list(
          always = c("remotes", "shared"),
          default = "standard"
        )
      )
      yaml::write_yaml(yml, "_projr.yml")
      writeLines(
        c(
          "remotes:",
          "  local:",
          "    archive: {path: _archive_remotes}",
          "directories:",
          "  output: {path: _out_remotes}"
        ),
        ".projr/config/remotes.yml"
      )
      writeLines(
        c(
          "directories:",
          "  output: {path: _out_shared}",
          "  cache: {path: _cache_shared}"
        ),
        ".projr/config/shared.yml"
      )
      writeLines(
        "directories: {output: {path: _out_standard}}",
        ".projr/config/standard.yml"
      )
      writeLines(
        "directories: {output: {path: _out_cluster}}",
        ".projr/config/cluster.yml"
      )

      # Without PROJR_PROFILE: default overrides always (and earlier always wins).
      expect_identical(projr_profile_get(), c("standard", "remotes", "shared"))
      merged <- projr_yml_get(check = TRUE)
      expect_identical(merged$directories$output$path, "_out_standard")
      expect_identical(merged$directories$cache$path, "_cache_shared")
      expect_identical(merged$remotes$local$archive$path, "_archive_remotes")
      expect_match(.profile_get_source(), "_projr.yml")

      # PROJR_PROFILE swaps out default, keeps always, and overrides always.
      withr::with_envvar(c(PROJR_PROFILE = "cluster"), {
        expect_identical(projr_profile_get(), c("cluster", "remotes", "shared"))
        merged_cluster <- projr_yml_get(check = TRUE)
        expect_identical(merged_cluster$directories$output$path, "_out_cluster")
        expect_identical(merged_cluster$directories$cache$path, "_cache_shared")
        expect_identical(
          merged_cluster$remotes$local$archive$path,
          "_archive_remotes"
        )
      })

      # PROJR_PROFILE = "default" swaps out default but still merges always.
      withr::with_envvar(c(PROJR_PROFILE = "default"), {
        expect_identical(projr_profile_get(), c("remotes", "shared"))
        merged_def <- projr_yml_get(check = TRUE)
        expect_identical(merged_def$directories$output$path, "_out_remotes")
        expect_identical(merged_def$directories$cache$path, "_cache_shared")
      })

      # Explicit selection repeating an always profile keeps its earlier position.
      withr::with_envvar(c(PROJR_PROFILE = "shared,cluster"), {
        expect_identical(projr_profile_get(), c("shared", "cluster", "remotes"))
        expect_identical(
          projr_yml_get()$directories$output$path,
          "_out_shared"
        )
      })

      # Build profile argument swaps out default and keeps always.
      local_mocked_bindings(.env_set = function(...) {
        stop("profiles: ", paste(.profile_get_var(), collapse = ","))
      })
      expect_error(
        .build(
          bump_component = "dev",
          args_engine = list(),
          profile = "cluster"
        ),
        "profiles: cluster,remotes,shared"
      )

      # Local shorthand overrides default while preserving _projr.yml's always.
      writeLines("profile: cluster", "_projr-local.yml")
      expect_identical(projr_profile_get(), c("cluster", "remotes", "shared"))
      expect_identical(projr_yml_get()$directories$output$path, "_out_cluster")
      expect_identical(
        projr_yml_get()$remotes$local$archive$path,
        "_archive_remotes"
      )

      # Commented examples in _projr-local.yml
      # inherit _projr.yml's always and default.
      unlink("_projr-local.yml")
      projr_profile_create_local()
      expect_identical(projr_profile_get(), c("standard", "remotes", "shared"))

      # Explicit empty sequences in _projr-local.yml override _projr.yml.
      writeLines("profile: {projr: {always: []}}", "_projr-local.yml")
      expect_identical(projr_profile_get(), "standard")
      writeLines("profile: {projr: {default: []}}", "_projr-local.yml")
      expect_identical(projr_profile_get(), c("remotes", "shared"))
      unlink("_projr-local.yml")

      # Shorthand profile.projr maps to default (swapped out by PROJR_PROFILE).
      yml$profile <- list(projr = "standard")
      yaml::write_yaml(yml, "_projr.yml")
      expect_identical(projr_profile_get(), "standard")
      withr::with_envvar(c(PROJR_PROFILE = "cluster"), {
        expect_identical(projr_profile_get(), "cluster")
      })

      # always alone (without default) reports _projr.yml as source.
      yml$profile <- list(projr = list(always = "remotes"))
      yaml::write_yaml(yml, "_projr.yml")
      expect_identical(projr_profile_get(), "remotes")
      expect_match(.profile_get_source(), "_projr.yml")

      # Always-loaded profiles cannot select further projr profiles.
      writeLines("profile: shared", ".projr/config/remotes.yml")
      expect_error(projr_yml_check(), "default and local files")
    }
  )
})

test_that("named profiles select Quarto and renv independently without recursion", {
  withr::local_envvar(c(
    PROJR_PROFILE = NA,
    PROJR_RUN_CONFIG = NA,
    RENV_PROFILE = NA,
    QUARTO_PROFILE = NA
  ))
  for (nested in c(FALSE, TRUE)) {
    root <- withr::local_tempdir()
    withr::with_dir(root, {
      if (nested) {
        fs::dir_create(".projr/config")
      }
      file <- function(name) {
        if (nested) {
          file.path(".projr/config", paste0(name, ".yml"))
        } else if (name == "default") {
          "_projr.yml"
        } else {
          paste0("_projr-", name, ".yml")
        }
      }
      writeLines(
        c(
          "profile:",
          "  projr: {default: [analysis, site], always: common}",
          "  quarto: base",
          "  renv: base",
          "build: {git: false, steps: []}"
        ),
        file("default")
      )
      writeLines("profile: {quarto: shared, renv: shared}", file("common"))
      writeLines("profile: {quarto: [draft, display]}", file("analysis"))
      writeLines("profile: {quarto: print, renv: site}", file("site"))
      expect_true(projr_yml_check())
      expect_identical(.env_profile_get_quarto(), c("draft", "display"))
      expect_identical(.profile_renv_resolve()$profile, "site")
      expect_match(.profile_renv_resolve()$source, "site.yml", fixed = TRUE)
      expect_identical(
        .build_args_quarto_profile(
          list(),
          "quarto_document"
        )$quarto_document$profile,
        c("draft", "display")
      )
      withr::with_envvar(c(PROJR_PROFILE = "analysis"), {
        expect_identical(.profile_renv_resolve()$profile, "shared")
      })
      expect_true(projr_profile_create_local())
      expect_identical(.profile_renv_resolve()$profile, "site")
      writeLines("profile: {renv: changed}", file("site"))
      expect_identical(.profile_renv_resolve()$profile, "changed")
      writeLines("profile: {quarto: local}", .yml_get_path("local"))
      expect_identical(.env_profile_get_quarto(), "local")
      expect_identical(.profile_renv_resolve()$profile, "changed")
      withr::with_envvar(
        c(RENV_PROFILE = "env", QUARTO_PROFILE = "preview, copy"),
        {
          expect_identical(.profile_renv_resolve()$profile, "env")
          expect_identical(.env_profile_get_quarto(), c("preview", "copy"))
          args <- list(quarto_document = list(profile = "argument"))
          expect_identical(
            .build_args_quarto_profile(args, "quarto_document"),
            args
          )
        }
      )
    })
  }
})

test_that("Quarto profile overrides keep rendered pages in the configured docs directory", {
  skip_if(.is_test_cran())
  skip_if_not(.build_quarto_available())
  project <- withr::local_tempdir()
  withr::local_envvar(c(
    PROJR_PROFILE = NA,
    PROJR_RUN_CONFIG = NA,
    QUARTO_PROFILE = "publication"
  ))
  usethis::with_project(
    project,
    {
      writeLines(
        c(
          "profile: research",
          "directories: {docs: {path: docs}}",
          "build: {git: false, steps: index.qmd}"
        ),
        "_projr.yml"
      )
      writeLines("profile: {quarto: draft}", "_projr-research.yml")
      writeLines("project: {type: website}", "_quarto.yml")
      writeLines("website: {title: DraftPage}", "_quarto-draft.yml")
      writeLines(
        c(
          "project: {output-dir: published}",
          "website: {title: PublishedPage}"
        ),
        "_quarto-publication.yml"
      )
      writeLines("# A page", "index.qmd")
      expect_true(projr_build_patch(project = project))
      expect_identical(
        projr_buildlog()$quarto_profiles$quarto_project,
        "publication"
      )
      expect_false(file.exists("published/index.html"))
      expect_true(any(grepl(
        "PublishedPage",
        readLines("docs/index.html", warn = FALSE),
        fixed = TRUE
      )))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("records distinguish the environment files read from the final Quarto variable", {
  project <- withr::local_tempdir()
  withr::local_envvar(c(PROJR_PROFILE = NA, QUARTO_PROFILE = NA, MARKER = NA))
  usethis::with_project(
    project,
    {
      writeLines(
        c(
          "profile: study",
          "directories: {output: {path: results}}",
          "build: {git: false, steps: []}"
        ),
        "_projr.yml"
      )
      writeLines("profile: {quarto: draft}", "_projr-study.yml")
      writeLines("MARKER=original", "_environment-draft")
      writeLines("MARKER=another", "_environment-publication")
      writeLines("QUARTO_PROFILE=publication", "_environment")
      expect_true(projr_build_patch(project = project))
      selection <- projr_buildlog()$quarto_environment
      expect_identical(selection$profiles, "draft")
      expect_identical(selection$variable, "publication")
      expect_identical(Sys.getenv("QUARTO_PROFILE"), "")
      withr::with_envvar(c(QUARTO_PROFILE = selection$variable), {
        restore <- .build_env_start(quarto = selection$profiles)
        tryCatch(
          expect_identical(Sys.getenv("MARKER"), "original"),
          finally = restore()
        )
      })
    },
    force = TRUE,
    quiet = TRUE
  )
})
