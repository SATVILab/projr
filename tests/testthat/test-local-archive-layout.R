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

test_that("every publication protects cache labels hashed or sent by the build", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    config <- list(
      directories = list(
        output = list(path = "_output"),
        cache = list(path = "_tmp")
      ),
      remotes = list(
        local = list(
          report = list(path = "_tmp/archive"),
          snapshots = list(path = "_archive")
        ),
        s3 = list(snapshots = list(bucket = "research"))
      ),
      build = list(dest = list(report = list(content = "output")))
    )
    plan <- function() {
      yaml::write_yaml(config, "_projr.yml")
      .dest_send_plan("patch", FALSE, FALSE, FALSE)
    }

    for (type in c("local", "s3")) {
      config$build$dest[[paste0(type, ":snapshots")]] <- list(content = "cache")
      expect_error(
        plan(),
        "Local archive.*directories[.]cache",
        class = "projr_config_error"
      )
      config$build$dest[[paste0(type, ":snapshots")]] <- NULL
    }
    expect_no_error(plan())
    config$directories$cache$hash <- TRUE
    expect_error(
      plan(),
      "Local archive.*directories[.]cache",
      class = "projr_config_error"
    )
  })
})

test_that("local archive payloads and metadata cannot overwrite analysis directories", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    config <- list(
      directories = list(output = list(path = "parent/output")),
      remotes = list(local = list(archive = list(path = "parent"))),
      build = list(dest = list(archive = list(content = "output")))
    )
    plan <- function() {
      yaml::write_yaml(config, "_projr.yml")
      .dest_send_plan("patch", FALSE, FALSE, FALSE)
    }

    for (layout in c("latest", "archive")) {
      config$remotes$local$archive$structure <- layout
      config$directories$output$path <- "parent/output"
      expect_error(
        plan(),
        "parent/output.*directories[.]output",
        class = "projr_config_error"
      )
      config$directories$output$path <- "parent/output/work"
      expect_error(
        plan(),
        "parent/output.*directories[.]output",
        class = "projr_config_error"
      )
      config$directories$output$path <- "parent/analysis"
      expect_no_error(plan())
    }

    config$directories$cache <- list(path = "parent/manifests/history")
    expect_error(
      plan(),
      "parent/manifests.*directories[.]cache",
      class = "projr_config_error"
    )
    config$directories$cache$path <- "parent/.projr/state"
    expect_error(plan(), "directories[.]cache", class = "projr_config_error")
    config$directories$cache <- NULL

    config$remotes$local$archive$structure <- "latest"
    config$directories$output$path <- "parent/output-empty"
    expect_error(
      plan(),
      "parent/output-empty.*directories[.]output",
      class = "projr_config_error"
    )
    config$directories$output$path <- "parent/analysis"
    config$remotes$local$archive[["path-append-label"]] <- FALSE
    expect_error(plan(), "directories[.]output", class = "projr_config_error")
    expect_false(dir.exists("parent"))
  })
})

test_that("root-level docs may share a checkout with an archive when outside publication", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    config <- list(
      directories = list(
        docs = list(path = "."),
        output = list(path = "_output")
      ),
      remotes = list(local = list(archive = list(path = "_archive"))),
      build = list(dest = list(archive = list(content = "output")))
    )
    plan <- function() {
      yaml::write_yaml(config, "_projr.yml")
      .dest_send_plan("patch", FALSE, FALSE, FALSE)
    }

    fs::dir_create("_archive")
    writeLines("earlier archive data", "_archive/CHANGELOG.md")
    expect_error(plan(), "directories[.]docs", class = "projr_config_error")
    files <- .manifest_hash_label("docs", output_run = TRUE, version = "0.1.0")
    expect_true("_archive/CHANGELOG.md" %in% files$fn)
    unlink("_archive/CHANGELOG.md")
    config$directories$docs$hash <- FALSE
    expect_no_error(plan())
    config$build$dest$archive$content <- c("output", "docs")
    expect_error(plan(), "directories[.]docs", class = "projr_config_error")
    config$build$dest$archive$content <- "output"
    config$remotes$local$archive$path <- "."
    expect_error(plan(), "directories[.]docs", class = "projr_config_error")

    config$remotes$local$archive$path <- "_archive"
    config$build$git <- FALSE
    config$build$renv <- "never"
    config$build$scripts <- list()
    yaml::write_yaml(config, "_projr.yml")
    fs::dir_create("_output")
    writeLines("result", "_output/result.txt")
    writeLines("docs at the root", "guide.md")
    withr::local_options(projr.supervise = FALSE)
    expect_true(projr_build_patch(
      msg = "Publish alongside root docs",
      project = project
    ))
    published <- file.path(
      "_archive",
      "output",
      .buildlog_last_version(),
      "result.txt"
    )
    expect_identical(readLines(published), "result")
    expect_identical(readLines("guide.md"), "docs at the root")
  })
})
