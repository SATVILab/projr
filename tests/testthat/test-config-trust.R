# Configuration values cannot run code or reach other credentials.

test_that("token names are plain identifiers", {
  skip_if(.is_test_select())
  key <- "remotes.github.archive"
  expect_no_error(.yml_check_remote_token_name("lab-bot_2.0", key))
  for (name in c("x@evil.example/", "a b", "a/b", "-a", "a\nb")) {
    expect_error(.yml_check_remote_token_name(name, key), "plain name")
  }
  expect_error(
    .auth_get_github_pat_find_gitcreds(name = "x@evil.example/"),
    "Invalid token name"
  )
})

test_that("project YAML never evaluates !expr", {
  skip_if(.is_test_select())
  withr::local_options(yaml.eval.expr = TRUE)
  dir <- withr::local_tempdir()
  marker <- file.path(dir, "evaluated")
  path <- file.path(dir, "_projr.yml")
  writeLines(
    paste0("directories: !expr file.create('", marker, "')"),
    path
  )
  withr::local_dir(dir)
  try(.yml_get_default_raw(), silent = TRUE)
  expect_false(file.exists(marker))
})
