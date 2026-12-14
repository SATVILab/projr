test_that("development staging retention is configurable and overridable", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  withr::local_dir(project)
  config <- list(
    directories = list(output = list(path = "results")),
    build = list(git = FALSE),
    pipelines = list(
      first = list(scripts = "first.R"),
      second = list(scripts = "second.R")
    )
  )
  yaml::write_yaml(config, "_projr.yml")
  writeLines(
    'writeLines("first", projr::projr_path_get("output", "first", "result.txt"))',
    "first.R"
  )
  writeLines(
    'writeLines("second", projr::projr_path_get("output", "second", "result.txt"))',
    "second.R"
  )
  fs::dir_create("results")
  writeLines("production", "results/keep.txt")
  staged <- function(run) {
    projr_path_get("output", run, "result.txt", create = FALSE)
  }

  expect_true(projr_build_dev(project = project, pipeline = "first"))
  expect_true(file.exists(staged("first")))
  expect_true(projr_build_dev(project = project, pipeline = "second"))
  expect_false(file.exists(staged("first")))
  expect_true(file.exists(staged("second")))

  config$dev <- list(`clear-staging` = FALSE)
  yaml::write_yaml(config, "_projr.yml")
  expect_true(projr_build_dev(project = project, pipeline = "first"))
  expect_true(all(file.exists(c(staged("first"), staged("second")))))
  expect_true(projr_build_dev(
    project = project,
    pipeline = "second",
    clear_staging = "^output/first$"
  ))
  expect_false(file.exists(staged("first")))
  expect_true(file.exists(staged("second")))

  expect_true(projr_build_dev(project = project, pipeline = "first"))
  expect_true(projr_build_dev(
    project = project,
    pipeline = "second",
    clear_staging = TRUE
  ))
  expect_false(file.exists(staged("first")))
  expect_identical(readLines("results/keep.txt"), "production")
  expect_false(file.exists("results/second"))
})

test_that("staging exclusions protect nested directories and their contents", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  withr::local_dir(project)
  yaml::write_yaml(
    list(directories = list(), build = list(git = FALSE)),
    "_projr.yml"
  )
  root <- projr_path_get_cache_build_dir(create = TRUE)
  seed <- function() {
    for (path in c(
      "output/keep",
      "output/drop",
      "other",
      "docs",
      "docs-extra",
      "old"
    )) {
      fs::dir_create(file.path(root, path))
      writeLines("original", file.path(root, path, "data.txt"))
    }
    writeLines("root file", file.path(root, "root.txt"))
    writeLines("loose file", file.path(root, "output", "loose.txt"))
  }
  seed()
  .dir_clear_pre_cache_version(c("^output$", "!^output/keep$"))
  expect_true(file.exists(file.path(root, "output/keep/data.txt")))
  expect_false(dir.exists(file.path(root, "output/drop")))
  expect_false(file.exists(file.path(root, "output/loose.txt")))
  expect_true(file.exists(file.path(root, "other/data.txt")))

  seed()
  .dir_clear_pre_cache_version("!^output/keep$")
  expect_true(file.exists(file.path(root, "output/keep/data.txt")))
  expect_false(dir.exists(file.path(root, "output/drop")))
  expect_false(dir.exists(file.path(root, "other")))
  expect_false(dir.exists(file.path(root, "docs")))
  expect_false(dir.exists(file.path(root, "docs-extra")))
  expect_true(file.exists(file.path(root, "old/data.txt")))
  expect_true(file.exists(file.path(root, "root.txt")))

  seed()
  .dir_clear_pre_cache_version("!^docs$")
  expect_true(file.exists(file.path(root, "docs/data.txt")))
  expect_false(dir.exists(file.path(root, "docs-extra")))
  expect_true(file.exists(file.path(root, "old/data.txt")))

  seed()
  .dir_clear_pre_cache_version(c("^docs$", "^docs-extra$", "^old$"))
  expect_false(dir.exists(file.path(root, "docs")))
  expect_false(dir.exists(file.path(root, "docs-extra")))
  expect_true(file.exists(file.path(root, "old/data.txt")))
  .dir_clear_pre_cache_version(character())
  expect_true(file.exists(file.path(root, "other/data.txt")))
})

test_that("selective staging clearing never traverses directory links", {
  skip_if(.is_test_select())
  skip_on_os("windows")
  project <- withr::local_tempdir()
  withr::local_dir(project)
  yaml::write_yaml(list(directories = list()), "_projr.yml")
  root <- projr_path_get_cache_build_dir(create = TRUE)
  target <- file.path(project, "outside")
  fs::dir_create(c(target, file.path(root, "output")))
  writeLines("keep", file.path(target, "data.txt"))
  writeLines("remove", file.path(root, "output", "remove.txt"))
  expect_true(file.symlink(target, file.path(root, "output", "linked")))
  .dir_clear_pre_cache_version("^output$")
  expect_true(fs::link_exists(file.path(root, "output", "linked")))
  expect_identical(readLines(file.path(target, "data.txt")), "keep")
  expect_false(file.exists(file.path(root, "output", "remove.txt")))
})

test_that("staging configuration is validated and replaced by profiles", {
  skip_if(.is_test_select())
  withr::local_dir(withr::local_tempdir())
  config <- list(
    directories = list(),
    dev = list(`clear-staging` = c("^output$", "!^output/keep$"))
  )
  yaml::write_yaml(config, "_projr.yml")
  expect_true(projr_yml_check())
  expect_identical(
    .build_get_clear_staging(NULL),
    config$dev[["clear-staging"]]
  )
  expect_identical(.build_get_clear_staging(FALSE), FALSE)
  expect_identical(.build_get_clear_staging(NULL, TRUE), TRUE)
  merged <- .yml_merge(
    config,
    list(dev = list(`clear-staging` = FALSE)),
    list()
  )
  expect_identical(merged$dev[["clear-staging"]], FALSE)
  for (value in list("[", "!", 1L, c(TRUE, FALSE))) {
    config$dev[["clear-staging"]] <- value
    yaml::write_yaml(config, "_projr.yml")
    expect_error(projr_yml_check(), "dev.clear-staging")
  }
  expect_error(.build_get_clear_staging("["), "clear_staging")
})

test_that("production builds ignore the development staging policy", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  withr::local_dir(project)
  yaml::write_yaml(
    list(
      directories = list(output = list(path = "results")),
      build = list(git = FALSE, scripts = "report.R"),
      dev = list(`clear-staging` = FALSE)
    ),
    "_projr.yml"
  )
  writeLines("0.0.1", "VERSION")
  fs::dir_create(".projr/v0.0.2/output")
  writeLines("stale", ".projr/v0.0.2/output/stale.txt")
  writeLines(
    'writeLines("new", projr::projr_path_get("output", "new.txt"))',
    "report.R"
  )
  expect_true(projr_build_patch(project = project))
  expect_identical(readLines("results/new.txt"), "new")
  expect_false(file.exists("results/stale.txt"))
})

test_that("regex match errors abort staging cleanup before any deletion", {
  skip_if(.is_test_select())
  withr::local_dir(withr::local_tempdir())
  yaml::write_yaml(list(directories = list()), "_projr.yml")
  root <- projr_path_get_cache_build_dir(create = TRUE)
  # Force a PCRE match-limit warning without relying on machine speed or
  # the process's default match limit. A syntax check on "" still succeeds.
  name <- paste0(strrep("a", 40), "b")
  pattern <- "(*LIMIT_MATCH=10)(*NO_START_OPT)(*NO_AUTO_POSSESS)(a+)+$"
  expect_false(grepl(pattern, "", perl = TRUE))
  expect_warning(grepl(pattern, name, perl = TRUE), "match limit")
  for (dir in c("000-first", name, "zzz-last")) {
    fs::dir_create(file.path(root, dir))
    writeLines("keep", file.path(root, dir, "data.txt"))
  }
  before <- tools::md5sum(fs::dir_ls(root, recurse = TRUE, type = "file"))
  for (spec in c(pattern, paste0("!", pattern))) {
    expect_error(
      .dir_clear_pre_cache_version(spec),
      "Cannot match staging cleanup regular expression"
    )
    expect_identical(
      tools::md5sum(fs::dir_ls(root, recurse = TRUE, type = "file")),
      before
    )
  }
})
