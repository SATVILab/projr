test_that("a first preview needs no approval and creates no project or user files", {
  root <- withr::local_tempdir()
  user <- withr::local_tempdir()
  withr::local_envvar(c(
    R_USER_CONFIG_DIR = user,
    XDG_CONFIG_HOME = user,
    PROJR_BUILD_VERSION = "before"
  ))
  withr::local_options(askYesNo = function(...) stop("unexpected prompt"))
  old <- getwd()
  expect_output(
    result <- withVisible(projr_build_plan("dev", project = root)),
    "Create _projr.yml"
  )
  expect_false(result$visible)
  expect_identical(result$value$proposed, "v0.0.0-1")
  expect_output(p <- projr_build_plan(project = root), "v0.0.1")
  expect_false(p$git$commit)
  expect_identical(p$clear_output, "never")
  expect_identical(Sys.getenv("PROJR_BUILD_VERSION"), "before")
  expect_identical(getwd(), old)
  for (dir in c(root, user)) {
    expect_length(list.files(dir, all.files = TRUE, no.. = TRUE), 0L)
  }
})

test_that("preview and build use the active profile for the default bump", {
  withr::local_envvar(c(PROJR_PROFILE = NA_character_))
  check <- function(expected, profile = NULL, bump_component) {
    root <- withr::local_tempdir()
    withr::local_dir(root)
    writeLines(
      c(
        "build: {git: false, r-packages: {snapshot: false}, steps: []}",
        "settings: {version-format: major-dev}"
      ),
      "_projr.yml"
    )
    writeLines(
      "settings: {version-format: major.minor.patch-dev}",
      "_projr-study.yml"
    )
    if (is.null(profile)) {
      writeLines("PROJR_PROFILE=study", "_environment.local")
    }
    writeLines("4.2.5", "VERSION")
    capture.output(plan <- projr_build_plan(bump_component, profile = profile))
    expect_identical(plan$proposed, expected)
    expect_identical(Sys.getenv("PROJR_PROFILE"), "")
    expect_identical(readLines("VERSION"), "4.2.5")
    expect_true(projr_build(
      bump_component,
      msg = "test",
      profile = profile,
      project = root
    ))
    expect_identical(readLines("VERSION"), expected)
    expect_identical(Sys.getenv("PROJR_PROFILE"), "")
  }
  check("v4.2.6")
  check("v4.2.6", profile = "study")
  check("v4.3.0", bump_component = "minor")
})

test_that("profiles, output policies and publication agree with the selected build", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines(
    c(
      "settings: {version-format: major.minor-dev}",
      "directories: {output: {path: results}, docs: {path: reports}}",
      "files: {output-public: 'table*.csv'}",
      "remotes: {local: {archive: {path: releases, structure: latest}}}",
      "build:",
      "  steps: [run.R]",
      "  git: false",
      "  hooks: {pre: pre.R}",
      "  dest: {archive: {content: files-output-public, strategy: sync-purge}}"
    ),
    "_projr.yml"
  )
  writeLines(
    c(
      "profile: {quarto: journal}",
      "build: {clear-output: post, docs-collect: false}"
    ),
    "_projr-paper.yml"
  )
  writeLines("old", "table.csv")
  writeLines("file.create('ran')", "pre.R")
  writeLines("writeLines('new', 'table.csv')", "run.R")
  expect_output(p <- projr_build_plan(profile = "paper"), "sync-purge")
  expect_identical(p$proposed, "v0.1")
  expect_equal(p$profiles$quarto, "journal")
  expect_equal(p$hooks$pre, "pre.R")
  expect_identical(p$directories$output$clear, "post")
  expect_identical(p$directories$docs$clear, "never")
  expect_identical(p$files[["files-output-public"]]$present, "table.csv")
  expect_false(file.exists("releases"))
  expect_false(file.exists("ran"))
  expect_identical(readLines("table.csv"), "old")
  expect_false(file.exists("_projr-local.yml"))
  projr_profile_create_local()
  capture.output(after <- projr_build_plan(profile = "paper"))
  fields <- c("profiles", "directories", "files", "destinations")
  expect_identical(p[fields], after[fields])
  expect_output(
    dev <- projr_build_plan(
      "dev",
      profile = "paper",
      clear_staging = FALSE
    ),
    "overwrite"
  )
  expect_identical(dev$clear_output, "never")
  expect_false(dev$clear_staging)
  expect_length(dev$destinations, 0)
  expect_identical(dev$selection, "build.steps")
  expect_length(dev$hooks$pre, 0L)
  expect_true(projr_build(msg = "test plan", project = root, profile = "paper"))
  expect_identical(.version_get_v(), p$proposed)
  expect_identical(readLines("releases/files-output-public/table.csv"), "new")
})

test_that("a plan neither starts project tools nor contacts a remote", {
  withr::local_dir(withr::local_tempdir())
  writeLines(
    c(
      "settings: {python: {path: ./unsafe}, r: {session: shared}}",
      "directories: {raw-data: {path: inputs}, output: {path: results}}",
      "remotes: {local: {research: {path: offline}}}",
      "build:",
      "  git: false",
      "  source: {research: {content: raw-data}}",
      "  steps: [{pipeline: fit}]",
      "pipelines:",
      "  fit: {stages: {model: {steps: fit.py, raw: raw-data, output: output, reuse: true}}}"
    ),
    "_projr.yml"
  )
  writeLines("stop('startup')", ".Rprofile")
  writeLines("raise Exception('unplanned')", "fit.py")
  writeLines(c("#!/bin/sh", "touch unsafe-ran"), "unsafe")
  Sys.chmod("unsafe", "0700")
  local_mocked_bindings(
    .source_plan = function(...) stop("fetching"),
    .r_interpreter = function(...) stop("running R"),
    .build_quarto_project_inspect = function(...) stop("running Quarto")
  )
  expect_output(
    p <- suppressWarnings(projr_build_plan("dev")),
    "shared R session"
  )
  expect_match(p$sources[["raw-data"]]$action, "empty")
  dir.create("inputs")
  writeLines("data", "inputs/x.csv")
  expect_output(suppressWarnings(projr_build_plan("dev")), "Skip fetch")
  expect_output(
    suppressWarnings(projr_build_plan("dev", fetch = FALSE)),
    "Skip lookup"
  )
  expect_output(
    suppressWarnings(projr_build_plan("dev", force_stages = TRUE)),
    "forced"
  )
  expect_false(file.exists("unsafe-ran"))
  expect_false(dir.exists(".projr"))
  writeLines("settings: {hashing: {cores: 0}}", "_projr.yml")
  expect_error(projr_build_plan(), "cores")
})

test_that("analysis package choices and failure policy are visible without discovery", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  withr::local_envvar(c(RENV_PROFILE = NA, PROJR_AUTO_INSTALL = NA))
  local_mocked_bindings(
    .packages_renvvv_available = function() FALSE,
    .packages_snapshot_offer = function(...) "offer",
    .packages_dependencies = function(...) stop("scanned"),
    .build_renv_library_start = function(...) stop("activated")
  )
  withr::local_options(list(renv.snapshot.filter = function(...) {
    stop("filter ran")
  }))
  writeLines("build: {git: false, steps: []}", "_projr.yml")
  expect_output(p <- projr_build_plan(), "If approved, use renvvv")
  expect_identical(p$packages$snapshot$failure, "warn")
  expect_identical(p$packages$snapshot$tool, "pak")
  expect_identical(p$packages$snapshot$offer, ".projr/renv.lock")
  writeLines(
    "build: {git: false, steps: [], r-packages: {snapshot: true}}",
    "_projr.yml"
  )
  capture.output(after <- projr_build_plan())
  expect_identical(after$packages, p$packages)
  fs::dir_create("renv/profiles/paper")
  writeLines('{"Packages": {}}', "renv/profiles/paper/renv.lock")
  writeLines(
    c(
      "profile: {renv: paper}",
      "settings: {r: {packages: {must-work: {restore: true, install: true}}}}",
      "build: {git: false, steps: [], r-packages: {restore: true}}"
    ),
    "_projr.yml"
  )
  capture.output(selected <- projr_build_plan())
  expect_identical(selected$packages$restore$failure, "stop")
  expect_identical(selected$packages$snapshot$failure, "warn")
  expect_identical(
    selected$packages$snapshot$lockfile,
    "renv/profiles/paper/renv.lock"
  )
  expect_false(selected$packages$install$enabled)
  expect_false(nzchar(Sys.getenv("RENV_PROFILE")))
  expect_false(dir.exists(".projr"))
})

test_that("the preview separates new ignores, wildcard exclusions and existing matches", {
  skip_if_not(nzchar(Sys.which("git")))
  withr::local_dir(withr::local_tempdir())
  writeLines(
    c("files: {output: '*.md'}", "build: {git: false, steps: []}"),
    "_projr.yml"
  )
  .git_init()
  writeLines("existing.csv", ".gitignore")
  file.create("old.md", "README.md", "existing.csv", "new.csv")
  expect_output(p <- projr_build_plan("dev"), "Newly ignored new.csv")
  expect_identical(p$files[["files-output"]]$excluded, "README.md")
  expect_identical(p$files[["files-output"]]$paths, "old.md")
  expect_setequal(p$ignored, c("existing.csv", "new.csv"))
  expect_identical(readLines(".gitignore"), "existing.csv")
  expect_output(projr_build_plan("dev"), "Newly ignored new.csv")
})

test_that("the plan shows barriers, effective workers and unresolved recovery", {
  withr::local_dir(withr::local_tempdir())
  file.create("one.R", "two.R", "next.R")
  writeLines(
    c(
      "settings: {parallel: {enabled: true, workers: 2}}",
      "build: {git: false, steps: [{parallel: [{pipeline: first}, {pipeline: second}]}, next.R]}",
      "pipelines: {first: {steps: one.R}, second: {steps: two.R}}"
    ),
    "_projr.yml"
  )
  local_mocked_bindings(.build_recovery_inspect = function(...) {
    list(list(
      attempt = "id",
      version = "1",
      phase = "pre",
      outcome = "unknown",
      dir = "backup",
      restore = "output"
    ))
  })
  expect_output(plan <- projr_build_plan(), "stops unattended")
  expect_output(projr_build_plan("dev"), "Development warns and continues")
  expect_identical(plan$workers, 2L)
  expect_length(plan$steps, 3L)
  expect_identical(plan$steps[[1L]]$parallel_branch, "first")
  expect_identical(plan$steps[[2L]]$parallel_branch, "second")
  expect_null(plan$steps[[3L]]$parallel_group)
  expect_output(projr_build_plan(), "Following steps wait")
})

test_that("automatic Quarto previews use local project files without running inspect", {
  withr::local_dir(withr::local_tempdir())
  withr::local_envvar(c(QUARTO_PROFILE = NA))
  writeLines(
    c(
      "profile: {quarto: paper}",
      "build: {git: false, docs-collect: false}"
    ),
    "_projr.yml"
  )
  writeLines("project: {type: website}", "_quarto.yml")
  writeLines("project: {output-dir: web}", "_quarto-paper.yml")
  writeLines("# Start", "index.qmd")
  calls <- 0L
  local_mocked_bindings(.build_quarto_project_inspect = function(...) {
    calls <<- calls + 1L
    stop("Unexpected Quarto invocation")
  })
  expect_output(p <- projr_build_plan("dev"), "index.qmd")
  expect_identical(calls, 0L)
  expect_identical(p$native_outputs, "web")
  expect_length(p$ignored, 0L)
  expect_false(dir.exists("web"))
})

test_that("a plan does not pass checkout Git settings to local probes", {
  skip_if_not(nzchar(Sys.which("git")))
  withr::local_dir(withr::local_tempdir())
  processx::run("git", c("init", "--quiet"))
  processx::run("git", c("symbolic-ref", "HEAD", "refs/heads/analysis"))
  expect_identical(.git_branch_get_git(), "analysis")
  withr::local_envvar(c(GIT_TRACE = NA, PROJR_PROFILE = NA))
  writeLines("build: {steps: [], git: false}", "_projr.yml")
  writeLines("build: {restrictions: {branch: false}}", "_projr-lab.yml")
  writeLines(
    c(
      paste0("GIT_TRACE=", file.path(getwd(), "trace.log")),
      "PROJR_PROFILE=lab"
    ),
    "_environment"
  )
  writeLines("local", "notes.csv")
  writeLines("# Report", "report.Rmd")
  writeLines("generated", "report.html")
  capture.output(p <- projr_build_plan())
  expect_false(file.exists("trace.log"))
  expect_identical(Sys.getenv("PROJR_PROFILE"), "")
  expect_true(any(grepl("restricted on all branches", p$blocked)))
  expect_equal(p$ignored, "notes.csv")
  expect_false(file.exists(".gitignore"))
})

test_that("plans distinguish filtered inputs, stage cleanup and remote checks", {
  withr::local_dir(withr::local_tempdir())
  writeLines(
    c(
      "files: {raw: [a.csv, b.csv]}",
      "remotes: {local: {store: {path: upstream}, mirror: {path: downstream, structure: cas}}}",
      "build:",
      "  git: false",
      "  steps: []",
      "  source: {store: {content: {files-raw: {files: [a.csv]}}}}",
      "  dest: {mirror: {content: files-raw}}",
      "  restrictions: {not_behind_remote: [store]}",
      "dev: {clear-old-builds: true, clear-staging: false}"
    ),
    "_projr.yml"
  )
  writeLines("local", "b.csv")
  text <- capture.output(p <- projr_build_plan())
  expect_false(any(grepl("Remove files absent|files-raw is missing", text)))
  expect_equal(p$version_checks$local, "store")
  expect_identical(p$destinations[["local:mirror"]]$strategy, "cas")
  expect_identical(p$files[["files-raw"]]$paths, "a.csv")
  expect_identical(p$files[["files-raw"]]$excluded, "b.csv")
  expect_output(
    dev <- projr_build_plan("dev"),
    "remove other unprotected version folders"
  )
  expect_true(dev$clear_old_builds)
  expect_false(dev$clear_staging)
  expect_false(dir.exists("upstream"))
  expect_false(dir.exists("downstream"))
})

test_that("known missing inputs stop preparation and unavailable interpreters are visible", {
  withr::local_dir(withr::local_tempdir())
  withr::local_envvar(c(PROJR_PYTHON = NA))
  writeLines(
    c(
      "files: {raw: survey.csv}",
      "build: {steps: [], git: false}"
    ),
    "_projr.yml"
  )
  writeLines(
    "settings: {r: {path: absent/Rscript}, python: {path: absent/python, version: '>= 3'}}",
    "_projr-local.yml"
  )
  capture.output(p <- projr_build_plan())
  for (item in c("survey.csv", "Python", "settings.r.path")) {
    expect_true(any(grepl(item, p$blocked, fixed = TRUE)))
  }
  unlink("_projr-local.yml")
  local_mocked_bindings(.packages_prepare = function(...) {
    stop("reached package installation")
  })
  expect_error(projr_build_patch(project = getwd()), "survey.csv")
  expect_false(file.exists("VERSION"))
})

test_that("preview shows script groups inside a pipeline and GitHub release details", {
  withr::local_dir(withr::local_tempdir())
  writeLines(
    c(
      "directories: {output: {path: results}}",
      'remotes: {github: {archive: {repo: org/research, tag: "release-@version", prefix: files}}}',
      "settings: {parallel: {enabled: true, workers: 2}}",
      "build:",
      "  steps: [{pipeline: fit}, final.R]",
      "  git: false",
      "  dest: {archive: {content: output}}",
      "  restrictions: {not_behind_remote: false}",
      "pipelines: {fit: {steps: [{parallel: [one.R, two.R]}]}}"
    ),
    "_projr.yml"
  )
  file.create("one.R", "two.R", "final.R")
  text <- capture.output(p <- projr_build_plan())
  expect_match(
    p$destinations[["github:archive"]]$path,
    "org/research.*release-v0.0.1.*files"
  )
  expect_length(p$version_checks, 0L)
  expect_true(any(grepl("Parallel scripts .*concurrent", text)))
  expect_false(any(grepl("Check remote version", text)))
})

test_that("local Git inspection cannot start the checkout file monitor", {
  skip_if_not(nzchar(Sys.which("git")))
  skip_on_os("windows")
  withr::local_dir(withr::local_tempdir())
  withr::local_envvar(c(
    GIT_CONFIG_COUNT = "1",
    GIT_CONFIG_KEY_0 = "user.name",
    GIT_CONFIG_VALUE_0 = "Example",
    GIT_CONFIG_KEY_1 = NA,
    GIT_CONFIG_VALUE_1 = NA
  ))
  processx::run("git", c("init", "-q"))
  hook <- file.path(getwd(), ".git/hooks/fsmonitor")
  writeLines(c("#!/bin/sh", "touch ran-monitor"), hook)
  Sys.chmod(hook, "0700")
  processx::run("git", c("config", "core.fsmonitor", hook))
  writeLines("build: {steps: [], git: {push: false}}", "_projr.yml")
  writeLines("input", "survey.csv")
  capture.output(projr_build_plan("dev"), projr_build_plan())
  expect_false(file.exists("ran-monitor"))
  expect_identical(Sys.getenv("GIT_CONFIG_COUNT"), "1")
  expect_identical(Sys.getenv("GIT_CONFIG_KEY_1"), "")
  expect_identical(Sys.getenv("GIT_CONFIG_VALUE_0"), "Example")
})

test_that("the preview recognises a local credentials file without displaying values", {
  withr::local_dir(withr::local_tempdir())
  withr::local_envvar(c(AWS_SHARED_CREDENTIALS_FILE = NA))
  writeLines(
    c(
      "directories: {output: {path: results}}",
      "remotes: {s3: {store: {bucket: example, aws-profile: study}}}",
      "build: {steps: [], git: false, dest: store}"
    ),
    "_projr.yml"
  )
  writeLines(
    c(
      "[study]",
      "aws_access_key_id = sample",
      "aws_secret_access_key = private-example"
    ),
    "credentials"
  )
  writeLines(
    paste0("AWS_SHARED_CREDENTIALS_FILE=", file.path(getwd(), "credentials")),
    "_environment.local"
  )
  text <- capture.output(p <- projr_build_plan())
  expect_length(p$blocked, 0L)
  expect_false(any(grepl("private-example", c(text, capture.output(str(p))))))
  expect_identical(Sys.getenv("AWS_SHARED_CREDENTIALS_FILE"), "")
})

test_that("preview leaves tracked README comparisons to approved preparation", {
  skip_if_not(nzchar(Sys.which("git")))
  skip_on_os("windows")
  withr::local_dir(withr::local_tempdir())
  git <- function(...) processx::run("git", c(...))
  git("init", "-q")
  writeLines(
    "build: {steps: [], readme: false, git: {push: false}}",
    "_projr.yml"
  )
  writeLines(
    c("#!/bin/sh", "# README.md is out of date"),
    ".git/hooks/pre-commit"
  )
  Sys.chmod(".git/hooks/pre-commit", "0700")
  writeLines("README.md filter=marker", ".gitattributes")
  writeLines("initial", "README.md")
  git("add", "README.md")
  git("commit", "--quiet", "-m", "initial")
  git("config", "filter.marker.clean", "touch ran-filter && cat")
  writeLines("changed content", "README.md")
  expect_output(p <- projr_build_plan(), "README commit hook")
  expect_true(p$git$readme_check)
  expect_false(file.exists("ran-filter"))
})
