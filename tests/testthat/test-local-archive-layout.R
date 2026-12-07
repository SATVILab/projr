test_that("local publishing destinations stay outside project data and stores", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    config <- list(
      directories = list(
        output = list(path = "_output"),
        `raw-data` = list(path = "inputs"),
        cache = list(path = "_tmp"),
        `cache-content` = list(path = "store", `cache-store` = TRUE)
      ),
      remotes = list(local = list(archive = list(path = "_archive"))),
      build = list(dest = list(archive = list(content = "output")))
    )
    writeLines("v0.1.0", "VERSION")
    archive_plan <- function(path, content = "output") {
      config$remotes$local$archive$path <- path
      config$build$dest$archive$content <- content
      yaml::write_yaml(config, "_projr.yml")
      .dest_send_plan("patch", FALSE, FALSE, FALSE)
    }

    expect_error(
      archive_plan("_output/archive"),
      "directories[.]output.*remotes[.]local[.]archive[.]path",
      class = "projr_config_error"
    )
    expect_error(archive_plan("_output"), class = "projr_config_error")
    expect_error(
      archive_plan("inputs/archive"),
      "directories[.]raw-data",
      class = "projr_config_error"
    )
    expect_error(
      archive_plan("store/archive"),
      "directories[.]cache-content",
      class = "projr_config_error"
    )
    expect_error(
      archive_plan("_tmp/archive", "cache"),
      "directories[.]cache",
      class = "projr_config_error"
    )
    expect_no_error(archive_plan("_tmp/archive"))
    expect_no_error(archive_plan("_archive"))
    expect_no_error(archive_plan("_output-archive"))
    expect_false(dir.exists("_output"))
    expect_false(dir.exists("_archive"))

    config$remotes <- config$build$dest <- NULL
    yaml::write_yaml(config, "_projr.yml")
    default <- .dest_send_plan("patch", FALSE, TRUE, FALSE)[["local:archive"]]
    expect_identical(default$target$id, as.character(.path_get("_archive")))
    config$directories$output$path <- "_archive"
    yaml::write_yaml(config, "_projr.yml")
    expect_error(
      .dest_send_plan("patch", FALSE, TRUE, FALSE),
      "directories[.]output",
      class = "projr_config_error"
    )
  })
})

test_that("the overlap check resolves symlinked archive parents", {
  skip_if(.is_test_select())
  skip_on_os("windows")
  project <- withr::local_tempdir()
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    writeLines(
      c(
        "directories: {output: {path: _output}}",
        "remotes: {local: {archive: {path: alias/new-archive}}}",
        "build: {dest: archive}"
      ),
      "_projr.yml"
    )
    fs::dir_create("_output")
    fs::link_create("_output", "alias")
    expect_error(
      .dest_send_plan("patch", FALSE, FALSE, FALSE),
      "directories[.]output",
      class = "projr_config_error"
    )
    expect_false(dir.exists("_output/new-archive"))
  })
})

test_that("a nested local archive stops production before hooks or version changes", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    withr::local_options(projr.supervise = FALSE)
    writeLines(
      c(
        "directories: {cache: {path: _tmp, hash: true}}",
        "remotes: {local: {archive: {path: _tmp/archive}}}",
        "build:",
        "  git: false",
        "  renv: never",
        "  dest: {archive: {content: [cache]}}",
        "  hooks: {pre: pre.R}"
      ),
      "_projr.yml"
    )
    writeLines("v0.1.0", "VERSION")
    writeLines('writeLines("ran", "hook-ran")', "pre.R")
    expect_error(
      projr_build_patch(msg = "Check archive layout", project = project),
      "directories[.]cache",
      class = "projr_config_error"
    )
    expect_identical(readLines("VERSION"), "v0.1.0")
    expect_false(file.exists("hook-ran"))
    expect_false(dir.exists("_tmp/archive"))
  })
})
