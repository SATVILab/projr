test_that("projr's errors carry classes callers can catch", {
  skip_if(.is_test_select())
  # A plain message keeps its text and call.
  f <- function() stop("Plain failure")
  e <- tryCatch(f(), error = identity)
  expect_s3_class(e, "projr_error")
  expect_identical(conditionMessage(e), "Plain failure")
  expect_identical(conditionCall(e), quote(f()))
  e <- tryCatch(stop("No call", call. = FALSE), error = identity)
  expect_null(conditionCall(e))

  # Subclasses are added in front, and condition objects are re-raised.
  e <- tryCatch(stop("Bad", class = "projr_invalid_input"), error = identity)
  expect_identical(
    class(e),
    c("projr_invalid_input", "projr_error", "error", "condition")
  )
  original <- errorCondition("Kept", class = "custom")
  e <- tryCatch(stop(original), error = identity)
  expect_s3_class(e, "custom")
  expect_s3_class(e, "projr_error")
  expect_identical(conditionMessage(e), "Kept")

  # Input checks and configuration checks have their own classes.
  expect_error(.assert_flag("yes", TRUE), class = "projr_invalid_input")
  withr::local_dir(withr::local_tempdir())
  writeLines("0.0.1", "VERSION")
  yaml::write_yaml(list(buid = list()), "_projr.yml")
  e <- tryCatch(projr_yml_check(), error = identity)
  expect_s3_class(e, "projr_config_error")
  expect_s3_class(e, "projr_error")
  expect_match(conditionMessage(e), "Unknown top-level key")
})
