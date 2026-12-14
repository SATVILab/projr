test_that("creating a local profile preserves aliases and archive selection", {
  skip_if(.is_test_select())
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines(
    c(
      "files:",
      "  raw: {paths: {survey: input.csv}}",
      "  output-public: public.csv",
      "  output-other: other.csv",
      "remotes:",
      "  local:",
      "    archive: {path: archive, structure: latest}",
      "build:",
      "  git: false",
      "  scripts: []",
      "  dest: {archive: {content: files-output-public}}"
    ),
    "_projr.yml"
  )
  writeLines("input", "input.csv")
  writeLines("private", "other.csv")
  before <- projr_yml_get(check = TRUE)
  for (value in c("first", "second")) {
    if (value == "second") {
      projr_profile_create_local()
    }
    expect_identical(projr_yml_get(check = TRUE), before)
    expect_identical(projr_path_get_files("files-raw"), c(survey = "input.csv"))
    writeLines(value, "public.csv")
    expect_true(projr_build_patch(project = root))
    expect_identical(readLines("archive/files-output-public/public.csv"), value)
    expect_false(
      "other.csv" %in% basename(list.files("archive", recursive = TRUE))
    )
  }
})

test_that("commented examples inherit changes until edited", {
  withr::local_dir(withr::local_tempdir())
  withr::local_envvar(c(PROJR_PROFILE = NA))
  writeLines(
    c("profile: site", "directories:", "  output: {path: shared}"),
    "_projr.yml"
  )
  writeLines("directories: {cache-site: {path: scratch}}", "_projr-site.yml")
  projr_profile_create_local()
  expect_identical(projr_yml_get("local"), list())
  template <- readLines("_projr-local.yml")
  expect_true(all(startsWith(template, "#")))
  expect_true(all(
    c("# profile: site", "#     path: scratch", "#   r:", "#   python:") %in%
      template
  ))
  writeLines(
    c("profile: site", "directories:", "  output: {path: changed}"),
    "_projr.yml"
  )
  expected <- projr_yml_get(check = TRUE)
  expect_identical(expected$directories$output$path, "changed")
  edit <- sub("^# (directories:|  output:|    path: shared)$", "\\1", template)
  writeLines(edit, "_projr-local.yml")
  expected$directories$output$path <- "shared"
  expect_identical(projr_yml_get(check = TRUE), expected)
  expect_error(projr_profile_create_local(), "already exists")
  expect_identical(readLines("_projr-local.yml"), edit)
})

test_that("ignore failures leave no local profile", {
  withr::local_dir(withr::local_tempdir())
  writeLines("build: {git: false}", "_projr.yml")
  local_mocked_bindings(projr_ignore_file = function(...) stop("ignore failed"))
  expect_error(projr_profile_create_local(), "ignore failed")
  expect_false(file.exists("_projr-local.yml"))
})
