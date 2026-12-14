test_that("format changes preserve recorded releases and restore their inputs", {
  withr::local_dir(withr::local_tempdir())
  configure <- function(format) {
    writeLines(
      c(
        "build: {git: false, r-packages: {snapshot: false}, steps: []}",
        "directories: {raw-data: {path: inputs}}",
        "remotes: {local: {archive: {path: _archive, structure: archive, content: raw-data}}}",
        paste0("settings: {version-format: ", format, "}")
      ),
      "_projr.yml"
    )
  }
  dir.create("inputs")
  writeLines("original", "inputs/x")
  configure("major.minor.patch-dev")
  writeLines("v1.2.2", "VERSION")
  projr_build_patch(project = getwd(), archive_local = TRUE)
  record <- readLines(".projr/builds/v1.2.3.json")

  # 1.2.3 would still parse, but as development build 3 of 1.2.
  configure("major.minor.dev")
  expect_error(projr_build_dev(project = getwd()), "Recorded release v1.2.3")
  expect_error(projr_build_minor(project = getwd()), "Recorded release v1.2.3")
  expect_error(projr_version_set("1.2"), "Recorded release v1.2.3")
  expect_identical(readLines("VERSION"), "v1.2.3")

  configure("major.minor.patch.9000")
  projr_build_dev(project = getwd())
  expect_identical(projr_version_get(), "1.2.3.9000")
  configure("major.minor.patch-dev")
  expect_error(
    projr_build_dev(project = getwd()),
    'projr_version_set\\("1.2.3-9000"\\)'
  )
  projr_version_set("1.2.3-9000")
  configure("major.minor.patch.1")
  expect_error(projr_version_get(), 'projr_version_set\\("1.2.3.1"\\)')
  projr_version_set("1.2.3.1")
  unlink("inputs/x")
  projr_restore(version = "v1.2.3", destination = "local:archive")
  expect_identical(readLines("inputs/x"), "original")
  expect_identical(readLines(".projr/builds/v1.2.3.json"), record)
})

test_that("a project can change stable components until its first release", {
  withr::local_dir(withr::local_tempdir())
  writeLines("settings: {version-format: major.minor-dev}", "_projr.yml")
  projr_version_set("1.2")
  writeLines("settings: {version-format: major.minor.patch-dev}", "_projr.yml")
  projr_version_set("1.2.0")
  expect_identical(projr_version_get(), "1.2.0")

  writeLines("## v1.2: Previous release", "BUILDLOG.md")
  expect_error(projr_version_set("1.2.1"), "Recorded release v1.2 ")
  unlink("BUILDLOG.md")
  writeLines(c("label,version,fn,hash", "output,v1.2,x,abc"), "manifest.csv")
  expect_error(projr_version_set("1.2.1"), "Recorded release v1.2 ")
})

test_that("profiles and mixed histories cannot reinterpret a recorded release", {
  withr::local_dir(withr::local_tempdir())
  writeLines(
    "build: {git: false, r-packages: {snapshot: false}, steps: []}",
    "_projr.yml"
  )
  writeLines("settings: {version-format: major.minor.dev}", "_projr-short.yml")
  writeLines(c("Package: example", "Version: 1.2.3"), "DESCRIPTION")
  dir.create(".projr/builds", recursive = TRUE)
  writeLines('{"version":"v1.2.3"}', ".projr/builds/v1.2.3.json")
  expect_error(
    projr_build_dev(project = getwd(), profile = "short"),
    "Recorded release v1.2.3 uses major.minor.patch"
  )
  writeLines('{"version":"v1.3"}', ".projr/builds/v1.3.json")
  expect_error(projr_version_set("1.2.4"), "different stable components")
  expect_identical(projr_buildlog("v1.3")$version, "v1.3")
  expect_identical(readLines("DESCRIPTION")[2], "Version: 1.2.3")
})

test_that("newer records cannot hide an incompatible legacy release", {
  withr::local_dir(withr::local_tempdir())
  writeLines("settings: {version-format: major.minor.dev}", "_projr.yml")
  writeLines(c("## v2.0: New", "### v1.2.3: Old"), "BUILDLOG.md")
  expect_error(projr_version_set("2.0.1"), "different stable components")
  dir.create(".projr/builds", recursive = TRUE)
  writeLines('{"version":"v2.1"}', ".projr/builds/v2.1.json")
  expect_error(projr_version_set("2.1.1"), "different stable components")
  unlink("BUILDLOG.md")
  writeLines(c("label,version,fn,hash", "output,v1.2.3,x,abc"), "manifest.csv")
  expect_error(projr_version_set("2.1.1"), "different stable components")
  expect_false(file.exists("VERSION"))
})

test_that("the repair hint identifies the profile needed for the setter", {
  withr::local_dir(withr::local_tempdir())
  withr::local_envvar(c(PROJR_PROFILE = NA_character_))
  writeLines(
    "build: {git: false, r-packages: {snapshot: false}, steps: []}",
    "_projr.yml"
  )
  writeLines(
    "settings: {version-format: major.minor.patch.9000}",
    "_projr-dot.yml"
  )
  writeLines("v1.2.3-1", "VERSION")
  expect_error(
    projr_build_dev(project = getwd(), profile = "dot"),
    'PROJR_PROFILE set to "dot".*projr_version_set\\("1.2.3.9000"\\)'
  )
  expect_identical(Sys.getenv("PROJR_PROFILE"), "")
  withr::with_envvar(c(PROJR_PROFILE = "dot"), projr_version_set("1.2.3.9000"))
  expect_identical(readLines("VERSION"), "v1.2.3.9000")
})
