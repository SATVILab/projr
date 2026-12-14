# Clearing must stay inside the project and away from project state.

test_that("build clears leave directories outside the project alone", {
  skip_if(.is_test_select())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = TRUE)
  outside_output <- withr::local_tempdir()
  outside_docs <- withr::local_tempdir()
  writeLines("keep", file.path(outside_output, "precious.txt"))
  writeLines("keep", file.path(outside_docs, "precious.txt"))
  # Treat only the checkout as writable, as for a project outside tempdir().
  local_mocked_bindings(
    .path_write_default = function(target, root, ...) {
      .path_within(target, root)
    },
    .build_is_interactive = function() FALSE
  )
  usethis::with_project(
    path = dir_test,
    code = {
      yml <- yaml::read_yaml("_projr.yml")
      yml$directories$output$path <- outside_output
      yml$directories$docs$path <- outside_docs
      yaml::write_yaml(yml, "_projr.yml")
      expect_warning(
        expect_warning(
          .build_clear_pre(output_run = TRUE, clear_output = "pre"),
          "not approved"
        ),
        "not approved"
      )
      expect_warning(
        expect_warning(
          .build_clear_post_safe(output_run = TRUE, clear_output = "post"),
          "not approved"
        ),
        "not approved"
      )
      expect_true(file.exists(file.path(outside_output, "precious.txt")))
      expect_true(file.exists(file.path(outside_docs, "precious.txt")))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("clears refuse links and project state", {
  skip_if(.is_test_select())
  skip_on_os("windows")
  dir_test <- .test_setup_project(git = TRUE, set_env_var = TRUE)
  outside <- withr::local_tempdir()
  writeLines("keep", file.path(outside, "precious.txt"))
  usethis::with_project(
    path = dir_test,
    code = {
      fs::link_create(outside, "linked")
      expect_error(.dir_clear("linked"), "through the link")
      expect_true(file.exists(file.path(outside, "precious.txt")))

      expect_error(.dir_clear(".git"), "project state")
      .dir_create(".projr/manifests")
      expect_error(.dir_clear(".projr"), "project state")
      expect_error(.dir_clear(".projr/manifests"), "project state")
      .dir_create(".projr/v0.0.1/output")
      writeLines("x", ".projr/v0.0.1/output/x.txt")
      expect_no_error(.dir_clear(".projr/v0.0.1/output"))
      expect_false(file.exists(".projr/v0.0.1/output/x.txt"))
    },
    force = TRUE,
    quiet = TRUE
  )
})
