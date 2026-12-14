test_that("creating a local profile preserves aliases and archive selection", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines(
    c(
      "files:",
      "  raw: {paths: {survey: input.csv}}",
      "  output-public: 'public*.csv'",
      "  output-other: other.csv",
      "remotes:",
      "  local:",
      "    archive: {path: archive, structure: latest}",
      "build:",
      "  git: false",
      "  steps: []",
      "  dest: {archive: {content: files-output-public}}"
    ),
    "_projr.yml"
  )
  writeLines("input", "input.csv")
  writeLines("private", "other.csv")
  writeLines("unchanged", "public-data.csv")
  writeLines("original", "public.csv")
  before <- projr_yml_get(check = TRUE)
  for (value in c("first", "second")) {
    if (value == "second") {
      projr_profile_create_local()
    }
    expect_identical(projr_yml_get(check = TRUE), before)
    expect_identical(projr_path_get_files("files-raw"), c(survey = "input.csv"))
    expected <- c("public-data.csv", "public.csv")
    expect_identical(projr_path_get_files("files-output-public"), expected)
    writeLines(value, "public.csv")
    expect_true(projr_build_patch(project = root))
    expect_identical(readLines("archive/files-output-public/public.csv"), value)
    expect_setequal(list.files("archive/files-output-public"), expected)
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

test_that("a tracked local profile missing from disk stays deleted", {
  skip_if_not_installed("gert")
  withr::local_dir(withr::local_tempdir())
  gert::git_init()
  writeLines("build: {git: false}", "_projr.yml")
  writeLines("profile: original", "_projr-local.yml")
  gert::git_add("_projr-local.yml", force = TRUE)
  unlink("_projr-local.yml")
  expect_error(projr_profile_create_local(), "_projr-local.yml.*tracked")
  expect_false(file.exists("_projr-local.yml"))
  expect_true("_projr-local.yml" %in% gert::git_ls()$path)
  expect_false(file.exists(".gitignore"))
})

test_that("local profile creation respects a manual Git ignore exception", {
  skip_if_not_installed("gert")
  withr::local_dir(withr::local_tempdir())
  gert::git_init()
  writeLines("build: {git: false}", "_projr.yml")
  writeLines("!*.yml", ".gitignore")
  expect_error(projr_profile_create_local(), "_projr-local.yml.*ignored")
  expect_false(file.exists("_projr-local.yml"))
  expect_true("!*.yml" %in% readLines(".gitignore"))
  writeLines(character(), ".gitignore")
  expect_true(projr_profile_create_local())
  expect_true(gert::git_ignore_path_is_ignored("_projr-local.yml"))
})

test_that("local profiles inside a repository respect its index and ignore rules", {
  skip_if_not_installed("gert")
  withr::local_dir(withr::local_tempdir())
  gert::git_init()
  dir.create("analysis")
  withr::local_dir("analysis")
  writeLines("build: {git: false}", "_projr.yml")
  writeLines("!*.yml", ".gitignore")
  expect_error(projr_profile_create_local(), "_projr-local.yml.*ignored")
  expect_false(file.exists("_projr-local.yml"))

  writeLines(character(), ".gitignore")
  expect_true(projr_profile_create_local())
  path <- "analysis/_projr-local.yml"
  expect_true(gert::git_ignore_path_is_ignored(path))
  gert::git_add(path, force = TRUE)
  unlink("_projr-local.yml")
  expect_error(projr_profile_create_local(), "_projr-local.yml.*tracked")
  expect_false(file.exists("_projr-local.yml"))
  expect_true(path %in% gert::git_ls()$path)
})

test_that("local profiles use portable file modes and preserve UTF-8", {
  withr::local_dir(withr::local_tempdir())
  withr::local_locale(c(LC_CTYPE = "C"))
  writeLines('directories: {output: {path: "data-\\u4e2d"}}', "_projr.yml")
  create <- .profile_create_local
  environment(create) <- environment()
  file <- function(description, open, ...) {
    if (grepl("x", open)) {
      stop("Invalid argument")
    }
    base::file(description, open, ...)
  }
  withr::with_options(list(encoding = "UTF-8"), {
    expect_true(create())
    expect_identical(getOption("encoding"), "UTF-8")
  })
  template <- readLines("_projr-local.yml", encoding = "UTF-8")
  expect_true("#     path: data-\u4e2d" %in% template)
})

test_that("a local profile created during template preparation survives", {
  withr::local_dir(withr::local_tempdir())
  writeLines("build: {git: false}", "_projr.yml")
  create <- .profile_create_local
  environment(create) <- environment()
  close <- function(con) {
    status <- base::close(con)
    writeLines("profile: concurrent", "_projr-local.yml")
    status
  }
  expect_error(create(), "already exists")
  expect_identical(readLines("_projr-local.yml"), "profile: concurrent")
})

test_that("a failed template write leaves the local path available for retry", {
  withr::local_dir(withr::local_tempdir())
  writeLines("build: {git: false}", "_projr.yml")
  create <- .profile_create_local
  environment(create) <- environment()
  writeLines <- function(text, con, ...) {
    base::writeLines(text[1L], con, ...)
    stop("partial write")
  }
  expect_error(create(), "partial write")
  expect_false(file.exists("_projr-local.yml"))
  writeLines <- function(text, con, ...) base::writeLines(text[1L], con, ...)
  expect_error(create(), "finish writing")
  expect_false(file.exists("_projr-local.yml"))
  expect_true(projr_profile_create_local())
})

test_that("failed close leaves no partial template", {
  withr::local_dir(withr::local_tempdir())
  writeLines("build: {git: false}", "_projr.yml")
  create <- .profile_create_local
  environment(create) <- environment()
  close <- function(con) {
    base::close(con)
    -1L
  }
  expect_error(create(), "finish writing")
  expect_false(file.exists("_projr-local.yml"))
  expect_true(projr_profile_create_local())
})

test_that("cleanup after a failed close preserves a replacement profile", {
  withr::local_dir(withr::local_tempdir())
  writeLines("build: {git: false}", "_projr.yml")
  writeLines("profile: replacement", "replacement.yml")
  create <- .profile_create_local
  environment(create) <- environment()
  close <- function(con) {
    base::close(con)
    unlink("_projr-local.yml")
    file.rename("replacement.yml", "_projr-local.yml")
    stop("failed close")
  }
  expect_error(create(), "failed close")
  expect_identical(readLines("_projr-local.yml"), "profile: replacement")
})

test_that("gert checks the project even when called from another Git repository", {
  skip_if_not_installed("gert")
  withr::local_envvar(c(PROJR_GIT_USE_GERT = "true"))
  withr::local_dir(withr::local_tempdir())
  gert::git_init()
  writeLines("build: {git: false}", "_projr.yml")
  writeLines("!*.yml", ".gitignore")
  dir.create("nested")
  withr::local_dir("nested")
  gert::git_init()
  writeLines("_projr-local.yml", ".gitignore")

  expect_error(projr_profile_create_local(), "_projr-local.yml.*ignored")
  expect_false(file.exists("../_projr-local.yml"))
  writeLines("profile: original", "../_projr-local.yml")
  gert::git_add("_projr-local.yml", repo = "..", force = TRUE)
  unlink("../_projr-local.yml")
  expect_error(projr_profile_create_local(), "_projr-local.yml.*tracked")
  expect_false(file.exists("../_projr-local.yml"))
})

test_that("the local profile cannot alias a tracked spelling on another platform", {
  skip_if_not_installed("gert")
  withr::local_dir(withr::local_tempdir())
  gert::git_init()
  writeLines("build: {git: false}", "_projr.yml")
  writeLines("profile: original", "_PROJR-local.yml")
  gert::git_add("_PROJR-local.yml", force = TRUE)
  unlink("_PROJR-local.yml")
  expect_error(projr_profile_create_local(), "_PROJR-local.yml.*tracked")
  expect_false(file.exists("_projr-local.yml"))
})
