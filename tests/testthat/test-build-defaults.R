test_that("clear_output comes from the argument, the environment, then config", {
  skip_if(.is_test_select())
  withr::local_dir(withr::local_tempdir())
  writeLines("0.0.1", "VERSION")
  withr::local_envvar(PROJR_CLEAR_OUTPUT = NA)
  yaml::write_yaml(list(directories = list()), "_projr.yml")
  expect_identical(.build_get_clear_output(NULL), "never")

  yaml::write_yaml(
    list(directories = list(), build = list("clear-output" = "post")),
    "_projr.yml"
  )
  expect_true(projr_yml_check())
  expect_identical(.build_get_clear_output(NULL), "post")
  withr::with_envvar(
    c(PROJR_CLEAR_OUTPUT = "pre"),
    expect_identical(.build_get_clear_output(NULL), "pre")
  )
  withr::with_envvar(
    c(PROJR_CLEAR_OUTPUT = "pre"),
    expect_identical(.build_get_clear_output("never"), "never")
  )

  yaml::write_yaml(
    list(directories = list(), build = list("clear-output" = "always")),
    "_projr.yml"
  )
  expect_error(
    projr_yml_check(),
    "build.clear-output",
    class = "projr_config_error"
  )
})

test_that("development builds keep earlier build folders by default", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  withr::local_dir(project)
  yaml::write_yaml(
    list(
      directories = list(output = list(path = "_output")),
      build = list(git = FALSE, scripts = list())
    ),
    "_projr.yml"
  )
  writeLines("0.0.1", "VERSION")
  .build_project_approve(project)
  fs::dir_create(".projr/v0.0.0")
  projr_build_dev(project = project)
  expect_true(dir.exists(".projr/v0.0.0"))

  config <- yaml::read_yaml("_projr.yml")
  config$dev <- list("clear-old-builds" = TRUE)
  yaml::write_yaml(config, "_projr.yml")
  projr_build_dev(project = project)
  expect_false(dir.exists(".projr/v0.0.0"))

  config$dev[["clear-old-builds"]] <- "yes"
  yaml::write_yaml(config, "_projr.yml")
  expect_error(projr_yml_check(), "dev.clear-old-builds")
})

test_that("build staging cleanup preserves declared raw inputs", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  withr::local_dir(project)
  raw <- "scratch/projr/v0.0.0-1/inputs"
  fs::dir_create(raw)
  input <- file.path(raw, "data.txt")
  writeLines("local raw bytes", input)
  writeLines("writeLines('ran', 'hook-marker')", "hook.R")
  writeLines(
    "writeLines(readLines(projr::projr_path_get('raw-data', 'data.txt')), 'report.txt')",
    "report.R"
  )
  yaml::write_yaml(
    list(
      directories = list(
        cache = list(path = "scratch", projr = TRUE),
        `raw-data` = list(path = raw)
      ),
      build = list(git = FALSE),
      dev = list(
        scripts = "report.R",
        hooks = list(pre = "hook.R"),
        `clear-old-builds` = TRUE
      )
    ),
    "_projr.yml"
  )

  expect_error(
    projr_build_dev(project = project, clear_output = "never"),
    "Cannot clear build staging directory .*overlaps raw input raw-data"
  )
  expect_true(file.exists(input))
  expect_false(any(file.exists(c("hook-marker", "report.txt"))))

  writeLines("0.0.1-1", "VERSION")
  stale <- "scratch/projr/v0.0.0"
  fs::dir_create(stale)
  expect_true(projr_build_dev(project = project, clear_output = "never"))
  expect_identical(readLines(input), "local raw bytes")
  expect_identical(readLines("report.txt"), "local raw bytes")
  expect_false(dir.exists(stale))
})

test_that("post clearing protects the checkout and clears a sibling output", {
  skip_if(.is_test_select())
  base <- withr::local_tempdir()
  project <- file.path(base, "project")
  output <- file.path(base, "results")
  fs::dir_create(c(project, output))
  withr::local_dir(project)
  gert::git_init(project)
  writeLines("user notes", "notes.txt")
  writeLines("writeLines('ran', 'hook-marker')", "hook.R")
  writeLines(
    "writeLines('new result', projr::projr_path_get('output', 'new.txt', safe = FALSE))",
    "report.R"
  )
  config <- list(
    directories = list(output = list(path = ".."), docs = list(path = "docs")),
    build = list(
      git = FALSE,
      scripts = "report.R",
      hooks = list(pre = "hook.R")
    )
  )
  git_head <- readLines(".git/HEAD")

  for (path in c("..", ".git")) {
    config$directories$output$path <- path
    yaml::write_yaml(config, "_projr.yml")
    original <- readLines("_projr.yml")
    expect_error(
      projr_build_patch(project = project, clear_output = "post"),
      "Cannot clear (the entire project|a directory overlapping project state)"
    )
    expect_identical(readLines("_projr.yml"), original)
    expect_identical(readLines(".git/HEAD"), git_head)
    expect_identical(readLines("notes.txt"), "user notes")
    expect_false(any(file.exists(file.path(c(base, ".git"), "new.txt"))))
    expect_false(file.exists("hook-marker"))
  }

  config$directories$output$path <- "../results"
  yaml::write_yaml(config, "_projr.yml")
  writeLines("stale result", file.path(output, "stale.txt"))
  expect_true(projr_build_patch(project = project, clear_output = "post"))
  expect_false(file.exists(file.path(output, "stale.txt")))
  expect_identical(readLines(file.path(output, "new.txt")), "new result")
  expect_identical(readLines("hook-marker"), "ran")
  expect_identical(readLines(".git/HEAD"), git_head)
})

test_that("clearing an output cannot delete declared raw inputs", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  withr::local_dir(project)
  config <- list(
    directories = list(output = list(path = "results")),
    build = list(git = FALSE),
    dev = list(scripts = "report.R", hooks = list(pre = "hook.R"))
  )
  writeLines("writeLines('ran', 'hook-marker')", "hook.R")
  writeLines("writeLines('ran', 'script-marker')", "report.R")

  layouts <- list(
    c("results", "results"),
    c("results/raw", "results"),
    c("results", "results/out")
  )
  for (paths in layouts) {
    fs::dir_create(paths)
    input <- file.path(paths[which.max(nchar(paths))], "original.txt")
    writeLines("input bytes", input)
    config$directories$`raw-data` <- list(path = paths[[1L]])
    config$directories$output$path <- paths[[2L]]
    yaml::write_yaml(config, "_projr.yml")

    markers <- c("hook-marker", "script-marker")
    unlink(markers)
    for (mode in c("pre", "post")) {
      expect_error(
        projr_build_patch(project = project, clear_output = mode),
        "overlaps (raw input|directory) raw-data"
      )
      expect_false(any(file.exists(markers)))
      expect_identical(readLines(input), "input bytes")
    }

    for (mode in c("never", "pre", "post")) {
      unlink(markers)
      expect_error(
        projr_build_dev(project = project, clear_output = mode),
        "overlaps directory raw-data"
      )
      expect_false(any(file.exists(markers)))
      expect_identical(readLines(input), "input bytes")
    }
  }
})

test_that("output overlap follows the case rules of the filesystem", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  withr::local_dir(project)
  fs::dir_create("inputs/results")
  writeLines("raw bytes", "inputs/results/raw.txt")
  yaml::write_yaml(
    list(
      directories = list(
        output = list(path = "INPUTS/results"),
        `raw-data` = list(path = "inputs")
      ),
      build = list(git = FALSE, scripts = list())
    ),
    "_projr.yml"
  )

  if (dir.exists("INPUTS/results")) {
    expect_error(
      projr_build_patch(project = project, clear_output = "pre"),
      "overlaps raw input"
    )
  } else {
    fs::dir_create("INPUTS/results")
    writeLines("stale result", "INPUTS/results/stale.txt")
    expect_true(projr_build_patch(project = project, clear_output = "pre"))
    expect_false(file.exists("INPUTS/results/stale.txt"))
  }
  expect_identical(readLines("inputs/results/raw.txt"), "raw bytes")
})

test_that("an unreadable output subdirectory permits builds without clearing", {
  skip_if(.is_test_select())
  skip_if(Sys.info()[["sysname"]] != "Linux")
  project <- withr::local_tempdir()
  withr::local_dir(project)
  locked <- "results/locked"
  fs::dir_create(locked)
  writeLines("keep", file.path(locked, "notes.txt"))
  withr::defer(Sys.chmod(locked, "0700"))
  Sys.chmod(locked, "0000")
  skip_if(file.access(locked, 5L) == 0L, "Cannot restrict directory access")
  yaml::write_yaml(
    list(
      directories = list(output = list(path = "results")),
      build = list(git = FALSE),
      dev = list(scripts = "report.R")
    ),
    "_projr.yml"
  )
  writeLines("writeLines('ran', 'script-marker')", "report.R")

  expect_no_warning(expect_true(projr_build_dev(project = project)))
  expect_true(file.exists("script-marker"))
  Sys.chmod(locked, "0700")
  expect_identical(readLines(file.path(locked, "notes.txt")), "keep")
})

test_that("clearing preserves both local raw files and pinned direct inputs", {
  skip_if(.is_test_select())
  skip_on_os("windows")
  base <- withr::local_tempdir()
  producer <- file.path(base, "producer")
  report <- file.path(base, "report")
  fs::dir_create(c(producer, report))
  withr::with_dir(producer, {
    yaml::write_yaml(
      list(
        directories = list(
          cache = list(path = "cache", projr = TRUE),
          output = list(path = "results")
        ),
        build = list(git = FALSE),
        dev = list(scripts = "analysis.R")
      ),
      "_projr.yml"
    )
    writeLines(
      c(
        'writeLines("producer data", projr::projr_path_get("output", "value.txt"))',
        'writeLines("second file", projr::projr_path_get("output", "nested", "other.txt"))'
      ),
      "analysis.R"
    )
    expect_true(projr_build_dev(project = producer))
  })
  payload <- file.path(producer, "cache/projr/v0.0.0-1/output")
  inventory <- function() {
    tools::md5sum(fs::dir_ls(payload, recurse = TRUE, type = "file"))
  }
  before <- inventory()
  expect_length(before, 2L)

  withr::local_dir(report)
  yaml::write_yaml(
    list(
      directories = list(
        cache = list(path = "cache", projr = TRUE),
        output = list(path = "results"),
        `raw-data` = list(path = "inputs")
      ),
      remotes = list(
        project = list(upstream = list(path = "../producer", stage = "dev"))
      ),
      build = list(
        git = FALSE,
        source = list(
          upstream = list(
            mode = "direct",
            content = list(`raw-data` = "output")
          )
        )
      ),
      dev = list(scripts = "report.R", hooks = list(pre = "hook.R"))
    ),
    "_projr.yml"
  )
  fs::dir_create(c("cache", "inputs"))
  writeLines("local input", "inputs/notes.txt")
  redirect <- c(
    "stopifnot(file.rename('cache', 'original-cache'))",
    "stopifnot(file.symlink('../producer/cache', 'cache'))",
    "writeLines('ran', 'hook-marker')"
  )
  writeLines(redirect, "hook.R")
  writeLines(
    "writeLines(readLines(projr::projr_path_get('raw-data', 'value.txt')), 'script-marker')",
    "report.R"
  )

  # Even an explicit production clearing policy must not clear local raw
  # files during a dev build. The hook's redirected staging is still unsafe.
  expect_error(
    projr_build_dev(project = report, clear_output = "pre"),
    "overlaps a direct input"
  )
  expect_true(file.exists("hook-marker"))
  expect_false(file.exists("script-marker"))
  expect_identical(inventory(), before)

  unlink("cache")
  expect_true(file.rename("original-cache", "cache"))
  writeLines("writeLines('retry', 'hook-marker')", "hook.R")
  expect_true(projr_build_dev(project = report))
  expect_identical(readLines("script-marker"), "producer data")
  expect_identical(inventory(), before)
  expect_identical(readLines("inputs/notes.txt"), "local input")

  writeLines("0.0.1-1", "VERSION")
  config <- yaml::read_yaml("_projr.yml")
  config$dev$`clear-old-builds` <- TRUE
  yaml::write_yaml(config, "_projr.yml")
  writeLines(redirect, "hook.R")
  expect_error(projr_build_dev(project = report), "overlaps a direct input")
  expect_identical(inventory(), before)
})

test_that("output clearing rechecks paths after a hook or script redirects them", {
  skip_if(.is_test_select())
  skip_on_os("windows")
  for (mode in c("pre", "post")) {
    project <- withr::local_tempdir()
    withr::with_dir(project, {
      fs::dir_create(c("target/output", "inputs/output"))
      input <- "inputs/output/original.txt"
      writeLines("input bytes", input)
      file.copy(input, "target/output/original.txt", copy.date = TRUE)
      writeLines(
        c(
          "stopifnot(file.rename('target', 'old-target'))",
          "stopifnot(file.symlink('inputs', 'target'))"
        ),
        "redirect.R"
      )
      yaml::write_yaml(
        list(
          directories = list(
            output = list(path = "target/output"),
            `raw-data` = list(path = "inputs/output")
          ),
          build = c(
            list(git = FALSE),
            if (mode == "pre") {
              list(scripts = list(), hooks = list(pre = "redirect.R"))
            } else {
              list(scripts = "redirect.R")
            }
          )
        ),
        "_projr.yml"
      )

      expect_error(
        projr_build_patch(project = project, clear_output = mode),
        "Cannot clear output directory output .*overlaps raw input raw-data"
      )
      expect_identical(readLines(input), "input bytes")
    })
  }
})

test_that("post clearing keeps rewritten bytes with the same size and timestamp", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  withr::local_dir(project)
  fs::dir_create("results")
  writeLines("old result", "results/report.txt")
  writeLines("new result", "incoming.txt")
  writeLines("unchanged", "results/stale.txt")
  Sys.setFileTime(
    c("results/report.txt", "incoming.txt"),
    as.POSIXct("2024-01-01", tz = "UTC")
  )
  writeLines(
    "stopifnot(file.copy('incoming.txt', 'results/report.txt', overwrite = TRUE, copy.date = TRUE))",
    "report.R"
  )
  yaml::write_yaml(
    list(
      directories = list(output = list(path = "results")),
      build = list(git = FALSE, scripts = "report.R")
    ),
    "_projr.yml"
  )

  expect_true(projr_build_patch(project = project, clear_output = "post"))
  expect_identical(readLines("results/report.txt"), "new result")
  expect_false(file.exists("results/stale.txt"))
})

test_that("post clearing preserves redirected links without reading their targets", {
  skip_if(.is_test_select())
  skip_on_os("windows")
  project <- withr::local_tempdir()
  withr::local_dir(project)
  fs::dir_create("results")
  file.symlink("../absent-before", "results/report")
  file.symlink("../absent-before", "results/stale")
  writeLines(
    c(
      "unlink('results/report')",
      "stopifnot(file.symlink('../absent-after', 'results/report'))"
    ),
    "report.R"
  )
  yaml::write_yaml(
    list(
      directories = list(output = list(path = "results")),
      build = list(git = FALSE, scripts = "report.R")
    ),
    "_projr.yml"
  )

  # Exercise cleanup independently of production manifest hashing, which
  # requires readable output bytes.
  withr::local_envvar(PROJR_BUILD_UUID = "clear-links-test")
  .build_clear_post_record("output")
  source("report.R")
  expect_true(.build_clear_post_safe(
    output_run = TRUE,
    clear_output = "post",
    engines = list()
  ))
  expect_identical(Sys.readlink("results/report"), "../absent-after")
  expect_false(fs::link_exists("results/stale"))
})

test_that("a development build on a released version moves to its successor", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  withr::local_dir(project)
  yaml::write_yaml(
    list(
      directories = list(output = list(path = "_output")),
      build = list(git = FALSE, scripts = list())
    ),
    "_projr.yml"
  )
  writeLines("0.0.1", "VERSION")
  .build_project_approve(project)

  # A version that was never built is left alone.
  projr_build_dev(project = project)
  expect_identical(projr_version_get(), "0.0.1")

  projr_build_patch(msg = "Release", project = project)
  expect_identical(projr_version_get(), "0.0.2")
  # A dev build after a completed production build moves to the dev successor.
  projr_build_dev(project = project)
  expect_identical(projr_version_get(), "0.0.2-1")
  # Once on the development version, it is not changed again.
  projr_build_dev(project = project)
  expect_identical(projr_version_get(), "0.0.2-1")
})

test_that("version-format lives under settings, and the old location still works", {
  skip_if(.is_test_select())
  withr::local_dir(withr::local_tempdir())
  writeLines("0.0.1", "VERSION")
  yaml::write_yaml(
    list(
      directories = list(),
      metadata = list("version-format" = "major.minor-dev")
    ),
    "_projr.yml"
  )
  expect_identical(.yml_metadata_get_version_format(NULL), "major.minor-dev")
  expect_true(projr_yml_check())

  # Setting it writes settings.version-format and drops the old key.
  .yml_metadata_set_version_format("major.minor.patch-dev", NULL)
  config <- yaml::read_yaml("_projr.yml")
  expect_identical(config$settings[["version-format"]], "major.minor.patch-dev")
  expect_null(config$metadata)
  expect_true(projr_yml_check())

  config$settings[["version-format"]] <- "not-a-format"
  yaml::write_yaml(config, "_projr.yml")
  expect_error(projr_yml_check(), class = "projr_config_error")

  config$settings[["version-format"]] <- "major.minor.patch-dev"
  config$metadata <- list("version-format" = "major.minor-dev")
  yaml::write_yaml(config, "_projr.yml")
  expect_error(projr_yml_check(), "disagree")
})

test_that("dev builds never clear final outputs or docs under any production policy", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  withr::local_dir(project)
  fs::dir_create(c("results", "docs", "docs-extra"))
  writeLines("original result", "results/keep.txt")
  writeLines("original doc", "docs/keep.html")
  writeLines("original extra", "docs-extra/keep.html")
  writeLines(
    'writeLines("preview", projr::projr_path_get("output", "preview.txt"))',
    "report.R"
  )
  for (mode in c("pre", "post", "never")) {
    yaml::write_yaml(
      list(
        directories = list(
          output = list(path = "results"),
          docs = list(path = "docs"),
          `docs-extra` = list(path = "docs-extra")
        ),
        build = list(git = FALSE, `clear-output` = mode),
        dev = list(scripts = "report.R")
      ),
      "_projr.yml"
    )
    withr::with_envvar(c(PROJR_CLEAR_OUTPUT = mode), {
      for (arg in list(NULL, mode, "never")) {
        expect_true(projr_build_dev(project = project, clear_output = arg))
        expect_identical(readLines("results/keep.txt"), "original result")
        expect_identical(readLines("docs/keep.html"), "original doc")
        expect_identical(readLines("docs-extra/keep.html"), "original extra")
        expect_false(file.exists("results/preview.txt"))
        expect_identical(
          readLines(projr_path_get("output", "preview.txt")),
          "preview"
        )
      }
    })
  }
})

test_that("docs and docs-* respect clear-output pre, post, and never in production builds", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  withr::local_dir(project)
  writeLines(
    c(
      'writeLines("built", projr::projr_path_get("docs", "built.html", safe = FALSE))',
      'writeLines("extra", projr::projr_path_get("docs-extra", "extra.html", safe = FALSE))'
    ),
    "build.R"
  )
  yaml::write_yaml(
    list(
      directories = list(
        docs = list(path = "docs"),
        `docs-extra` = list(path = "docs-extra")
      ),
      build = list(git = FALSE, renv = "never", scripts = "build.R")
    ),
    "_projr.yml"
  )

  for (mode in c("pre", "post", "never")) {
    fs::dir_create(c("docs", "docs-extra"))
    writeLines("manual", "docs/manual.txt")
    writeLines("manual", "docs-extra/manual.txt")
    expect_true(projr_build_patch(
      msg = paste("Clear mode", mode),
      project = project,
      clear_output = mode
    ))
    expect_identical(file.exists("docs/manual.txt"), mode == "never")
    expect_identical(file.exists("docs-extra/manual.txt"), mode == "never")
    expect_identical(readLines("docs/built.html"), "built")
    expect_identical(readLines("docs-extra/extra.html"), "extra")
  }
})
