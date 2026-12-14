test_that("selected S3 profiles are checked before offering package installation", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  withr::local_envvar(AWS_SHARED_CREDENTIALS_FILE = file.path(root, "absent"))
  writeLines(
    c(
      "directories: {output: {path: results}}",
      "remotes:",
      "  s3:",
      "    store: {bucket: study, aws-profile: study}",
      "build:",
      "  git: false",
      "  scripts: []",
      "  dest: {store: {content: output}}"
    ),
    "_projr.yml"
  )
  local_mocked_bindings(.build_check_packages_available = function(...) {
    stop("checking packages")
  })
  expect_error(
    projr_build_patch(project = root),
    "AWS credentials profile 'study'"
  )
  cfg <- yaml::read_yaml("_projr.yml")
  cfg$build$dest <- list()
  yaml::write_yaml(cfg, "_projr.yml")
  expect_error(projr_build_patch(project = root), "checking packages")
})

test_that("each selected Zenodo prefix needs its own configured token", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines(
    c(
      "directories: {output: {path: results}}",
      "remotes:",
      "  zenodo:",
      "    first: {concept: 100, prefix: team-a, token: one}",
      "    second: {concept: 100, prefix: team-b, token: two}",
      "build:",
      "  git: false",
      "  scripts: []",
      "  dest: {first: {content: output}, second: {content: output}}"
    ),
    "_projr.yml"
  )
  missing <- "one"
  local_mocked_bindings(
    .auth_get_zenodo_token = function(name) {
      if (identical(name, missing)) "" else "secret"
    },
    .build_check_packages_available = function(...) stop("checking packages")
  )
  for (missing in c("one", "two")) {
    condition <- expect_error(
      projr_build_patch(project = root),
      paste0("ZENODO_TOKEN_", toupper(missing))
    )
    expect_false(grepl("secret", conditionMessage(condition)))
  }
})

test_that("a missing draft token blocks earlier downloads only when needed", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines(
    c(
      "directories: {raw-first: {path: a}, raw-second: {path: b}}",
      "remotes:",
      "  url:",
      "    first: {url: 'https://example.org/first.txt'}",
      "  zenodo:",
      "    second: {draft: 123}",
      "build:",
      "  git: false",
      "  scripts: []",
      "  source:",
      "    first: {content: raw-first, cue: always}",
      "    second: {content: raw-second, cue: if-empty}"
    ),
    "_projr.yml"
  )
  local_mocked_bindings(
    .auth_get_zenodo_token = function(...) "",
    .download_file = function(...) stop("attempted download"),
    .zenodo_record_get = function(...) stop("attempted Zenodo read")
  )
  expect_error(
    projr_build_patch(project = root),
    "Set ZENODO_TOKEN to download Zenodo draft"
  )
  expect_error(projr_source(), "Set ZENODO_TOKEN to download Zenodo draft")
  dir.create("b")
  writeLines("already present", "b/data.csv")
  expect_error(projr_build_patch(project = root), "attempted download")
  unlink("b/data.csv")
  cfg <- yaml::read_yaml("_projr.yml")
  cfg$build$source$second$cue <- "never"
  yaml::write_yaml(cfg, "_projr.yml")
  expect_error(projr_build_patch(project = root), "attempted download")
})
