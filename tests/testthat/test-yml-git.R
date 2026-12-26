# Tests for R/yml-git.R functions
# These tests cover the yml git configuration functions

# =============================================================================
# projr_yml_git_set tests - basic usage
# =============================================================================

test_that("projr_yml_git_set works with all parameter", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Set all to TRUE
      projr_yml_git_set(all = TRUE)
      expect_true(.yml_git_get_commit("default"))
      expect_true(.yml_git_get_add_untracked("default"))
      expect_true(.yml_git_get_push("default"))

      # Set all to FALSE
      projr_yml_git_set(all = FALSE, simplify_identical = FALSE)
      expect_false(.yml_git_get_commit("default"))
      expect_false(.yml_git_get_add_untracked("default"))
      expect_false(.yml_git_get_push("default"))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("partial edits preserve omitted scalar Git options", {
  usethis::with_project(
    withr::local_tempdir(),
    {
      writeLines("build: {git: false, steps: []}", "_projr.yml")
      settings <- function() {
        c(
          .yml_git_get_commit(NULL),
          .yml_git_get_add_untracked(NULL),
          .yml_git_get_push(NULL)
        )
      }
      projr_yml_git_set(add_untracked = FALSE)
      expect_identical(settings(), c(FALSE, FALSE, FALSE))
      projr_yml_git_set(commit = TRUE)
      expect_identical(settings(), c(TRUE, FALSE, FALSE))

      projr_yml_git_set(all = FALSE)
      projr_yml_git_set(add_untracked = TRUE)
      expect_identical(settings(), c(FALSE, FALSE, FALSE))
      projr_yml_git_set(commit = TRUE)
      expect_identical(settings(), c(TRUE, TRUE, FALSE))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("projr_yml_git_set works with individual parameters", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Set commit to FALSE
      projr_yml_git_set(commit = FALSE, simplify_identical = FALSE)
      yml_git <- .yml_git_get("default")
      expect_false(yml_git[["commit"]])

      # Set add_untracked to FALSE
      projr_yml_git_set(add_untracked = FALSE, simplify_identical = FALSE)
      yml_git <- .yml_git_get("default")
      expect_false(yml_git[["add-untracked"]])

      # Set push to FALSE
      projr_yml_git_set(push = FALSE, simplify_identical = FALSE)
      yml_git <- .yml_git_get("default")
      expect_false(yml_git[["push"]])
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("projr_yml_git_set works with multiple parameters at once", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Set commit to TRUE, push to FALSE, add_untracked to TRUE
      projr_yml_git_set(
        commit = TRUE,
        push = FALSE,
        add_untracked = TRUE,
        simplify_identical = FALSE
      )
      expect_true(.yml_git_get_commit("default"))
      expect_true(.yml_git_get_add_untracked("default"))
      expect_false(.yml_git_get_push("default"))
    },
    force = TRUE,
    quiet = TRUE
  )
})

# =============================================================================
# projr_yml_git_set tests - simplify_identical behavior
# =============================================================================

test_that("projr_yml_git_set simplifies when all values are TRUE", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Set all to TRUE with simplify_identical = TRUE
      projr_yml_git_set(all = TRUE, simplify_identical = TRUE)
      yml_git <- .yml_git_get("default")

      # Should be simplified to TRUE or NULL (due to simplify_default)
      expect_true(is.null(yml_git) || isTRUE(yml_git))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("projr_yml_git_set simplifies when all values are FALSE", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Set all to FALSE with simplify_identical = TRUE
      projr_yml_git_set(
        all = FALSE,
        simplify_identical = TRUE,
        simplify_default = FALSE
      )
      yml_git <- .yml_git_get("default")

      # Should be simplified to FALSE
      expect_false(yml_git)
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("projr_yml_git_set does not simplify when simplify_identical = FALSE", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Set all to TRUE with simplify_identical = FALSE
      projr_yml_git_set(
        all = TRUE,
        simplify_identical = FALSE,
        simplify_default = FALSE
      )
      yml_git <- .yml_git_get("default")

      # Should be a list with individual values
      expect_true(is.list(yml_git))
      expect_true(yml_git[["commit"]])
      expect_true(yml_git[["add-untracked"]])
      expect_true(yml_git[["push"]])
    },
    force = TRUE,
    quiet = TRUE
  )
})

# =============================================================================
# projr_yml_git_set tests - simplify_default behavior
# =============================================================================

test_that("projr_yml_git_set removes settings when they are default (TRUE)", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Set all to TRUE with simplify_default = TRUE
      projr_yml_git_set(all = TRUE, simplify_default = TRUE)
      yml_git <- .yml_git_get("default")

      # Should be NULL (removed because it's the default)
      expect_true(is.null(yml_git))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("projr_yml_git_set keeps settings when simplify_default = FALSE", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Set all to TRUE with simplify_default = FALSE
      projr_yml_git_set(
        all = TRUE,
        simplify_default = FALSE,
        simplify_identical = TRUE
      )
      yml_git <- .yml_git_get("default")

      # Should be TRUE (not removed)
      expect_true(isTRUE(yml_git))
    },
    force = TRUE,
    quiet = TRUE
  )
})

# =============================================================================
# projr_yml_git_set tests - profile support
# =============================================================================

test_that("partial Git edits preserve inherited and overridden profile settings", {
  usethis::with_project(withr::local_tempdir(), quiet = TRUE, force = TRUE, {
    withr::local_envvar(PROJR_PROFILE = "test")
    writeLines("build: {steps: []}", "_projr.yml")
    writeLines("build: {git: true}", "_projr-test.yml")
    projr_yml_git_set(add_untracked = TRUE, profile = "test")
    expect_null(.yml_git_get("test"))

    for (add in c(FALSE, TRUE)) {
      writeLines("build: {git: false, steps: []}", "_projr.yml")
      writeLines("build: {steps: []}", "_projr-test.yml")
      projr_yml_git_set(add_untracked = add, profile = "test")
      expect_false(.yml_git_get_commit(NULL))
      expect_false(.yml_git_get_push(NULL))
      expect_false(.yml_git_get_add_untracked(NULL))

      writeLines("build: {git: true}", "_projr-test.yml")
      projr_yml_git_set(add_untracked = add, profile = "test")
      expect_true(.yml_git_get_commit(NULL))
      expect_true(.yml_git_get_push(NULL))
      expect_identical(.yml_git_get_add_untracked(NULL), add)

      writeLines("build: {git: {commit: false, push: false}}", "_projr.yml")
      writeLines("build: {git: true}", "_projr-test.yml")
      projr_yml_git_set(add_untracked = add, profile = "test")
      expect_true(.yml_git_get_commit(NULL))
      expect_true(.yml_git_get_push(NULL))
      expect_identical(.yml_git_get_add_untracked(NULL), add)
    }
  })
})

test_that("disabling untracked files keeps Git disabled under a higher mapping", {
  usethis::with_project(withr::local_tempdir(), quiet = TRUE, force = TRUE, {
    withr::local_envvar(PROJR_PROFILE = "test")
    writeLines("build: {git: {tag: true}}", "_projr-local.yml")
    for (profile in c("default", "test")) {
      writeLines("build: {steps: []}", "_projr.yml")
      writeLines("build: {steps: []}", "_projr-test.yml")
      writeLines(
        "build: {steps: [], git: {commit: false, push: false, add-untracked: true}}",
        .yml_get_path(profile)
      )
      projr_yml_git_set(add_untracked = FALSE, profile = profile)
      expect_false(.yml_git_get_commit(NULL))
      expect_false(.yml_git_get_push(NULL))
      expect_false(.yml_git_get_add_untracked(NULL))
      expect_false(.yml_git_get_tag(NULL))
    }
  })
})

test_that("inactive profiles retain disabled settings after a partial base edit", {
  usethis::with_project(withr::local_tempdir(), quiet = TRUE, force = TRUE, {
    withr::local_envvar(PROJR_PROFILE = "")
    writeLines(
      "build: {git: {commit: false, push: false, add-untracked: true}}",
      "_projr.yml"
    )
    writeLines("build: {git: {tag: true}}", "_projr-release.yml")
    projr_yml_git_set(add_untracked = FALSE)
    Sys.setenv(PROJR_PROFILE = "release")
    expect_false(.yml_git_get_commit(NULL))
    expect_false(.yml_git_get_add_untracked(NULL))
    expect_false(.yml_git_get_push(NULL))
    expect_false(.yml_git_get_tag(NULL))
  })
})

test_that("inactive prefixed and short profile names keep Git disabled", {
  withr::local_envvar(PROJR_PROFILE = "")
  check <- function(path, profile) {
    usethis::with_project(withr::local_tempdir(), quiet = TRUE, force = TRUE, {
      writeLines(
        "build: {git: {commit: false, push: false, add-untracked: true}}",
        "_projr.yml"
      )
      if (profile == "_projr-lab") {
        writeLines("build: {steps: []}", "_projr-lab.yml")
      }
      if (dirname(path) != ".") {
        dir.create(dirname(path), recursive = TRUE)
      }
      writeLines("build: {git: {tag: true}}", path)
      projr_yml_git_set(add_untracked = FALSE)
      withr::with_envvar(c(PROJR_PROFILE = profile), {
        expect_true(projr_yml_check())
        expect_false(.yml_git_get_commit(NULL))
        expect_false(.yml_git_get_push(NULL))
        expect_false(.yml_git_get_add_untracked(NULL))
        expect_false(.yml_git_get_tag(NULL))
      })
    })
  }
  check("_projr-_projr.yml", "_projr")
  for (dir in c(".projr/config", "_projr/config")) {
    check(file.path(dir, "_projr.yml"), "_projr")
    check(file.path(dir, "_projr-lab.yml"), "_projr-lab")
  }
})

test_that("Git edits preview all layers reading the same nested file", {
  withr::local_envvar(PROJR_PROFILE = "")
  check <- function(dir, alias, selection, enabled) {
    usethis::with_project(withr::local_tempdir(), quiet = TRUE, force = TRUE, {
      dir.create(dir, recursive = TRUE)
      if (alias != "_projr") {
        writeLines("build: {steps: []}", "_projr.yml")
      }
      writeLines(
        if (enabled) {
          "build: {git: {add-untracked: true}}"
        } else {
          "build: {git: {commit: false, push: false, add-untracked: true}}"
        },
        file.path(dir, paste0(alias, ".yml"))
      )
      writeLines("build: {git: {add-untracked: false}}", "_projr-release.yml")
      projr_yml_git_set(add_untracked = FALSE, profile = alias)
      withr::with_envvar(c(PROJR_PROFILE = selection), {
        expect_true(projr_yml_check())
        expect_identical(.yml_git_get_commit(NULL), enabled)
        expect_identical(.yml_git_get_push(NULL), enabled)
        expect_false(.yml_git_get_add_untracked(NULL))
      })
    })
  }
  for (dir in c(".projr/config", "_projr/config")) {
    check(dir, "_projr", "release", FALSE)
    check(dir, "_projr-local", "", TRUE)
    check(dir, "_projr-lab", "lab", TRUE)
  }
})

test_that("nested default and local profile selectors allow Git edits", {
  withr::local_envvar(PROJR_PROFILE = "")
  check <- function(selector) {
    usethis::with_project(withr::local_tempdir(), quiet = TRUE, force = TRUE, {
      dir.create(".projr/config", recursive = TRUE)
      if (selector == "_projr-local.yml") {
        writeLines("build: {steps: []}", "_projr.yml")
      }
      writeLines(
        c("profile: study", "build: {steps: []}"),
        file.path(".projr/config", selector)
      )
      writeLines("build: {steps: []}", "_projr-study.yml")
      expect_true(projr_yml_check())
      expect_true(projr_yml_git_set(push = FALSE))
      expect_identical(projr_profile_get(), "study")
      expect_false(.yml_git_get_push(NULL))
      expect_true(.yml_git_get_commit(NULL))
      expect_true(.yml_git_get_add_untracked(NULL))
      writeLines("build: {git: false}", "_projr-study.yml")
      expect_true(projr_yml_git_set(push = TRUE))
      expect_false(.yml_git_get_push(NULL))
      expect_false(.yml_git_get_commit(NULL))
    })
  }
  check("_projr.yml")
  check("_projr-local.yml")
})

test_that("a scalar edit cannot expose disabled pushes under a local mapping", {
  usethis::with_project(withr::local_tempdir(), quiet = TRUE, force = TRUE, {
    withr::local_envvar(PROJR_PROFILE = "release")
    writeLines("build: {git: {push: false}, steps: []}", "_projr.yml")
    writeLines("build: {git: true}", "_projr-release.yml")
    writeLines("build: {git: {tag: true}}", "_projr-local.yml")
    before <- .pub_file_bytes("_projr-release.yml")
    projr_yml_git_set(add_untracked = TRUE, profile = "release")
    expect_identical(.pub_file_bytes("_projr-release.yml"), before)
    expect_error(
      projr_yml_git_set(add_untracked = FALSE, profile = "release"),
      "would change inherited 'push'"
    )
    expect_identical(.pub_file_bytes("_projr-release.yml"), before)
    expect_false(.yml_git_get_push(NULL))
    expect_false(.yml_git_get_tag(NULL))
    projr_yml_git_set(add_untracked = FALSE, push = FALSE, profile = "release")
    expect_false(.yml_git_get_add_untracked(NULL))
    expect_false(.yml_git_get_push(NULL))
    expect_false(.yml_git_get_tag(NULL))
  })
})

test_that("inactive profile conflicts stop before writing any Git settings", {
  usethis::with_project(withr::local_tempdir(), quiet = TRUE, force = TRUE, {
    withr::local_envvar(PROJR_PROFILE = "")
    writeLines("build: {git: {push: false}}", "_projr.yml")
    writeLines("build: {git: true}", "_projr-release.yml")
    writeLines("build: {git: {tag: true}}", "_projr-local.yml")
    before <- .pub_file_bytes("_projr-release.yml")
    expect_error(
      projr_yml_git_set(add_untracked = FALSE, profile = "release"),
      "would change inherited 'push'"
    )
    expect_identical(.pub_file_bytes("_projr-release.yml"), before)

    file.remove("_projr-local.yml")
    writeLines("build: {git: false}", "_projr.yml")
    writeLines("build: {git: {tag: true}}", "_projr-release.yml")
    before <- .pub_file_bytes("_projr.yml")
    expect_error(
      projr_yml_git_set(add_untracked = TRUE),
      "would change inherited 'commit'"
    )
    expect_identical(.pub_file_bytes("_projr.yml"), before)
  })
})

test_that("an edit preserves disabled Git in combined inactive profiles", {
  usethis::with_project(withr::local_tempdir(), quiet = TRUE, force = TRUE, {
    withr::local_envvar(PROJR_PROFILE = "")
    writeLines("build: {steps: []}", "_projr.yml")
    writeLines("build: {steps: []}", "_projr-site-a.yml")
    writeLines("build: {git: false}", "_projr-cluster.yml")
    before <- .pub_file_bytes("_projr-site-a.yml")
    expect_error(
      projr_yml_git_set(add_untracked = FALSE, profile = "site-a"),
      "would change inherited 'commit'"
    )
    expect_identical(.pub_file_bytes("_projr-site-a.yml"), before)
    for (selection in c("site-a,cluster", "cluster,site-a")) {
      Sys.setenv(PROJR_PROFILE = selection)
      expect_false(.yml_git_get_commit(NULL))
      expect_false(.yml_git_get_push(NULL))
    }
  })
})

test_that("a higher mapping cannot expose a push through the edited profile", {
  usethis::with_project(withr::local_tempdir(), quiet = TRUE, force = TRUE, {
    withr::local_envvar(PROJR_PROFILE = "")
    writeLines("build: {steps: []}", "_projr.yml")
    writeLines("build: {git: {tag: true}}", "_projr-publish.yml")
    writeLines("build: {git: true}", "_projr-site.yml")
    writeLines("build: {git: {push: false}}", "_projr-cluster.yml")
    before <- .pub_file_bytes("_projr-site.yml")
    expect_error(
      projr_yml_git_set(add_untracked = FALSE, profile = "site"),
      "would change inherited 'push'"
    )
    expect_identical(.pub_file_bytes("_projr-site.yml"), before)
    Sys.setenv(PROJR_PROFILE = "publish,site,cluster")
    expect_false(.yml_git_get_push(NULL))
    expect_false(.yml_git_get_tag(NULL))
  })
})

test_that("a new mapping cannot expose settings behind an intervening scalar", {
  usethis::with_project(withr::local_tempdir(), quiet = TRUE, force = TRUE, {
    withr::local_envvar(PROJR_PROFILE = "")
    writeLines(
      "build: {steps: [], git: {commit: false, push: false}}",
      "_projr.yml"
    )
    writeLines("build: {steps: []}", "_projr-site.yml")
    writeLines("build: {git: false}", "_projr-cluster.yml")
    writeLines(
      "build: {git: {commit: true, push: true, tag: true}}",
      "_projr-release.yml"
    )
    before <- .pub_file_bytes("_projr-site.yml")
    expect_error(
      projr_yml_git_set(add_untracked = FALSE, profile = "site"),
      "would change inherited 'commit'"
    )
    expect_identical(.pub_file_bytes("_projr-site.yml"), before)
    Sys.setenv(PROJR_PROFILE = "site,cluster,release")
    expect_false(.yml_git_get_commit(NULL))
    expect_false(.yml_git_get_push(NULL))
    expect_false(.yml_git_get_tag(NULL))
  })
})

test_that("a local always profile cannot mask an unsafe shared Git edit", {
  usethis::with_project(withr::local_tempdir(), quiet = TRUE, force = TRUE, {
    withr::local_envvar(PROJR_PROFILE = "")
    writeLines(
      "build: {git: {commit: false, push: false, add-untracked: true}}",
      "_projr.yml"
    )
    writeLines("build: {git: {tag: true}}", "_projr-release.yml")
    writeLines(
      "build: {git: {commit: false, push: false, add-untracked: false}}",
      "_projr-desktop.yml"
    )
    writeLines("profile: {projr: {always: desktop}}", "_projr-local.yml")
    projr_yml_git_set(add_untracked = FALSE)
    expect_true(file.remove("_projr-local.yml"))
    Sys.setenv(PROJR_PROFILE = "release")
    expect_false(.yml_git_get_commit(NULL))
    expect_false(.yml_git_get_add_untracked(NULL))
    expect_false(.yml_git_get_push(NULL))
    expect_false(.yml_git_get_tag(NULL))
  })
})

test_that("explicit NULL copies only the active Git settings into the base", {
  usethis::with_project(withr::local_tempdir(), quiet = TRUE, force = TRUE, {
    withr::local_envvar(PROJR_PROFILE = "study")
    writeLines("build: {steps: []}", "_projr.yml")
    writeLines(
      "build: {steps: [study.R], git: {commit: false, push: false}}",
      "_projr-study.yml"
    )
    projr_yml_git_set(add_untracked = FALSE, profile = NULL)
    Sys.setenv(PROJR_PROFILE = "")
    expect_false(.yml_git_get_commit(NULL))
    expect_false(.yml_git_get_push(NULL))
    expect_false(.yml_git_get_add_untracked(NULL))
    expect_length(.yml_get_default()$build$steps, 0L)
  })
})

test_that("explicit NULL copies a disabled scalar even with an inactive mapping", {
  usethis::with_project(withr::local_tempdir(), quiet = TRUE, force = TRUE, {
    withr::local_envvar(PROJR_PROFILE = "study")
    writeLines("build: {steps: []}", "_projr.yml")
    writeLines("build: {git: false}", "_projr-study.yml")
    writeLines("build: {git: {tag: true}}", "_projr-release.yml")
    expect_true(projr_yml_git_set(add_untracked = FALSE, profile = NULL))
    Sys.setenv(PROJR_PROFILE = "")
    expect_false(.yml_git_get("default"))
    expect_false(.yml_git_get_commit(NULL))
    expect_false(.yml_git_get_push(NULL))
    expect_false(.yml_git_get_add_untracked(NULL))
  })
})

test_that("local Git edits protect inactive profiles and masked tags", {
  usethis::with_project(withr::local_tempdir(), quiet = TRUE, force = TRUE, {
    withr::local_envvar(PROJR_PROFILE = "")
    writeLines("build: {steps: []}", "_projr.yml")
    writeLines("build: {git: false}", "_projr-release.yml")
    expect_error(
      projr_yml_git_set(add_untracked = FALSE, profile = "local"),
      "would change inherited 'commit'"
    )
    expect_false(file.exists("_projr-local.yml"))

    writeLines("build: {git: {tag: true}}", "_projr-release.yml")
    for (add in c(TRUE, FALSE)) {
      Sys.setenv(PROJR_PROFILE = "")
      writeLines("build: {git: true}", "_projr-local.yml")
      projr_yml_git_set(add_untracked = add, profile = "local")
      Sys.setenv(PROJR_PROFILE = "release")
      expect_false(.yml_git_get_tag(NULL))
      expect_true(.yml_git_get_push(NULL))
      expect_identical(.yml_git_get_add_untracked(NULL), add)
    }
  })
})

test_that("editing a scalar profile does not enable a masked tag", {
  usethis::with_project(withr::local_tempdir(), quiet = TRUE, force = TRUE, {
    withr::local_envvar(PROJR_PROFILE = "test")
    writeLines("build: {git: {tag: true}, steps: []}", "_projr.yml")
    writeLines("build: {git: true}", "_projr-test.yml")
    projr_yml_git_set(add_untracked = FALSE, profile = "test")
    expect_true(.yml_git_get_push(NULL))
    expect_false(.yml_git_get_tag(NULL))
    writeLines("build: {git: false}", "_projr-test.yml")
    projr_yml_git_set(commit = TRUE, push = TRUE, profile = "test")
    expect_true(.yml_git_get_push(NULL))
    expect_false(.yml_git_get_tag(NULL))
  })
})

test_that("projr_yml_git_set works with different profiles", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # .test_setup_project sets git=FALSE, so reset to defaults first
      projr_yml_git_set(all = TRUE)

      # Check default profile starts with default values (NULL/TRUE)
      expect_true(.yml_git_get_commit("default"))

      # Create a test profile
      projr_profile_create("test-profile")

      # Set git options in test profile
      projr_yml_git_set(
        commit = FALSE,
        push = FALSE,
        profile = "test-profile",
        simplify_identical = FALSE
      )

      # Check it's set in the test profile
      expect_false(.yml_git_get_commit("test-profile"))
      expect_false(.yml_git_get_push("test-profile"))

      # Check default profile is still unchanged (should be default TRUE)
      expect_true(.yml_git_get_commit("default"))
    },
    force = TRUE,
    quiet = TRUE
  )
})

# =============================================================================
# projr_yml_git_set_default tests
# =============================================================================

test_that("projr_yml_git_set_default sets all options to TRUE", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Set all to FALSE first
      projr_yml_git_set(all = FALSE, simplify_identical = FALSE)
      expect_false(.yml_git_get_commit("default"))

      # Reset to default
      projr_yml_git_set_default()

      # All should be TRUE and simplified/removed
      yml_git <- .yml_git_get("default")
      expect_true(is.null(yml_git) || isTRUE(yml_git))
      expect_true(.yml_git_get_commit("default"))
      expect_true(.yml_git_get_add_untracked("default"))
      expect_true(.yml_git_get_push("default"))
    },
    force = TRUE,
    quiet = TRUE
  )
})

# =============================================================================
# Getter function tests
# =============================================================================

test_that(".yml_git_get_commit returns correct values", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # .test_setup_project sets git=FALSE, so reset first
      projr_yml_git_set(all = TRUE)

      # Default should be TRUE
      expect_true(.yml_git_get_commit("default"))

      # After setting to FALSE
      projr_yml_git_set(commit = FALSE, simplify_identical = FALSE)
      expect_false(.yml_git_get_commit("default"))

      # After setting back to TRUE
      projr_yml_git_set(commit = TRUE)
      expect_true(.yml_git_get_commit("default"))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that(".yml_git_get_add_untracked returns correct values with override", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # .test_setup_project sets git=FALSE, so reset first
      projr_yml_git_set(all = TRUE)

      # Default should be TRUE
      expect_true(.yml_git_get_add_untracked("default"))

      # Set add_untracked to TRUE explicitly
      projr_yml_git_set(add_untracked = TRUE, simplify_default = FALSE)
      expect_true(.yml_git_get_add_untracked("default"))

      # Set commit to FALSE - add_untracked should be overridden to FALSE
      projr_yml_git_set(commit = FALSE, simplify_identical = FALSE)
      expect_false(.yml_git_get_add_untracked("default"))

      # Even if add_untracked is set to TRUE, it should be FALSE when commit is FALSE
      projr_yml_git_set(
        commit = FALSE,
        add_untracked = TRUE,
        simplify_identical = FALSE
      )
      expect_false(.yml_git_get_add_untracked("default"))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that(".yml_git_get_push returns correct values with override", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Note: .test_setup_project sets push=FALSE by default
      # So we first set everything back to defaults
      projr_yml_git_set(all = TRUE)

      # Now default should be TRUE
      expect_true(.yml_git_get_push("default"))

      # Set push to FALSE (commit is still TRUE by default)
      projr_yml_git_set(push = FALSE, simplify_identical = FALSE)
      expect_false(.yml_git_get_push("default"))

      # Set commit to FALSE - push should be overridden to FALSE
      projr_yml_git_set(commit = FALSE, simplify_identical = FALSE)
      expect_false(.yml_git_get_push("default"))

      # Even if push is set to TRUE, it should be FALSE when commit is FALSE
      projr_yml_git_set(
        commit = FALSE,
        push = TRUE,
        simplify_identical = FALSE
      )
      # Push should be FALSE due to override logic
      expect_false(.yml_git_get_push("default"))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that(".yml_git_get returns correct structure", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Reset to a known state first
      projr_yml_git_set(all = TRUE)
      yml_git <- .yml_git_get("default")
      # Should be NULL (removed) or TRUE after setting all to TRUE
      expect_true(is.null(yml_git) || isTRUE(yml_git))

      # Set some specific values
      projr_yml_git_set(
        commit = FALSE,
        push = TRUE,
        simplify_identical = FALSE,
        simplify_default = FALSE
      )
      yml_git <- .yml_git_get("default")
      expect_true(is.list(yml_git))
      expect_false(yml_git[["commit"]])
      expect_true(yml_git[["push"]])

      # After setting all to FALSE and simplifying
      projr_yml_git_set(
        all = FALSE,
        simplify_identical = TRUE,
        simplify_default = FALSE
      )
      yml_git <- .yml_git_get("default")
      expect_false(yml_git)
    },
    force = TRUE,
    quiet = TRUE
  )
})

# =============================================================================
# Input validation tests
# =============================================================================

test_that("projr_yml_git_set validates inputs correctly", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Invalid all parameter (not logical)
      expect_error(
        projr_yml_git_set(all = "yes"),
        "must be.*flag"
      )

      # Invalid commit parameter (not logical)
      expect_error(
        projr_yml_git_set(commit = "yes"),
        "must be.*flag"
      )

      # Invalid add_untracked parameter (not logical)
      expect_error(
        projr_yml_git_set(add_untracked = 1),
        "must be.*flag"
      )

      # Invalid push parameter (not logical)
      expect_error(
        projr_yml_git_set(push = c(TRUE, FALSE)),
        "must be.*flag"
      )

      # Invalid simplify_identical parameter
      expect_error(
        projr_yml_git_set(commit = TRUE, simplify_identical = "yes"),
        "must be.*flag"
      )

      # Invalid simplify_default parameter
      expect_error(
        projr_yml_git_set(commit = TRUE, simplify_default = 1),
        "must be.*flag"
      )

      # Invalid profile parameter (not string)
      expect_error(
        projr_yml_git_set(commit = TRUE, profile = c("a", "b")),
        "must be.*string"
      )
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("projr_yml_git_set handles NULL parameters correctly", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Note: .test_setup_project sets push=FALSE by default
      # Reset to defaults first
      projr_yml_git_set(all = TRUE)

      # Calling with all = NULL and all individual params = NULL does nothing
      # This should not error - it just leaves settings unchanged
      expect_silent(
        projr_yml_git_set(
          all = NULL,
          commit = NULL,
          add_untracked = NULL,
          push = NULL
        )
      )

      # Verify settings are still defaults (TRUE)
      expect_true(.yml_git_get_commit("default"))
      expect_true(.yml_git_get_add_untracked("default"))
      expect_true(.yml_git_get_push("default"))
    },
    force = TRUE,
    quiet = TRUE
  )
})

# =============================================================================
# Edge cases and integration tests
# =============================================================================

test_that("projr_yml_git_set preserves other build settings", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Set some other build settings
      yml <- .yml_get("default")
      yml[["build"]][["some_other_setting"]] <- "test_value"
      .yml_set(yml, "default")

      # Modify git settings
      projr_yml_git_set(commit = FALSE, simplify_identical = FALSE)

      # Check that other build settings are preserved
      yml <- .yml_get("default")
      expect_equal(yml[["build"]][["some_other_setting"]], "test_value")
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("projr_yml_git_set works when called multiple times", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # First call
      projr_yml_git_set(commit = FALSE, simplify_identical = FALSE)
      expect_false(.yml_git_get_commit("default"))

      # Second call - different parameter
      projr_yml_git_set(push = FALSE, simplify_identical = FALSE)
      expect_false(.yml_git_get_push("default"))
      expect_false(.yml_git_get_commit("default")) # Should still be FALSE

      # Third call - overwrite
      projr_yml_git_set(commit = TRUE, simplify_identical = FALSE)
      expect_true(.yml_git_get_commit("default"))
      expect_false(.yml_git_get_push("default")) # Should still be FALSE
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("yml git settings work with mixed TRUE/FALSE values", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Set mixed values - should not simplify
      projr_yml_git_set(
        commit = TRUE,
        add_untracked = FALSE,
        push = TRUE,
        simplify_identical = TRUE,
        simplify_default = FALSE
      )

      yml_git <- .yml_git_get("default")
      expect_true(is.list(yml_git))
      expect_true(yml_git[["commit"]])
      expect_false(yml_git[["add-untracked"]])
      expect_true(yml_git[["push"]])
    },
    force = TRUE,
    quiet = TRUE
  )
})
