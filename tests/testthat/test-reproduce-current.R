test_that("current replay uses edits and local inputs without replacing working files or Git staging", {
  skip_if(.is_test_cran())
  skip_if(!nzchar(Sys.which("git")))
  root <- withr::local_tempdir()
  project <- file.path(root, "study")
  fs::dir_create(project)
  withr::local_envvar(c(R_USER_CONFIG_DIR = file.path(root, "config")))
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    git <- function(...) .git_run_write(c(...), stdout = TRUE, stderr = TRUE)
    git("init", "-q", "-b", "main")
    git("config", "user.name", "projr fixture")
    git("config", "user.email", "projr@example.org")
    config <- c(
      "directories: {output: {path: out}, docs: {path: site}, cache: {path: cache}}",
      "files: {raw: ['survey-*.csv'], output: [answer.txt]}",
      "remotes: {local: {reports: {path: history}}}",
      "build: {steps: [{pipeline: analysis}], git: false}",
      "pipelines:",
      "  analysis:",
      "    stages:",
      "      fit: {steps: fit.R, raw: {files: [raw]}, output: [cache], reuse: true}",
      "      report: {steps: calculate.R, raw: [cache], output: [output], reuse: true}"
    )
    writeLines(config, "_projr.yml")
    writeLines("v1.0.0", "VERSION")
    writeLines("old", "survey-2024.csv")
    writeLines("original", "survey-2025.csv")
    writeLines("result", "answer.txt")
    fs::dir_create(c("out", "site"))
    writeLines("result", "out/result")
    writeLines("document", "site/report")
    writeLines(
      "writeLines(readLines('survey-2025.csv'), 'cache/model')",
      "fit.R"
    )
    writeLines(
      c(
        "stopifnot(readLines('cache/model') == 'original')",
        "writeLines('result', 'answer.txt')",
        "writeLines('result', 'out/result')",
        "writeLines('document', 'site/report')"
      ),
      "calculate.R"
    )
    files <- c(
      "survey-2024.csv",
      "survey-2025.csv",
      "answer.txt",
      "out/result",
      "site/report"
    )
    record <- function(version) {
      rows <- data.frame(
        label = c("files-raw", "files-raw", "files-output", "output", "docs"),
        version = paste0("v", version),
        fn = basename(files),
        hash = unname(tools::md5sum(files))
      )
      .manifest_store_write(rows)
      .buildlog_add(
        "Analysis",
        "patch",
        list(desc = list(success = version)),
        1,
        summary = character(),
        destinations = character()
      )
      git("add", ".")
      git("commit", "-qm", paste("Run", version))
      git("rev-parse", "HEAD")
    }
    record("1.0.0")
    writeLines("v1.0.1", "VERSION")
    last <- record("1.0.1")
    writeLines("staged", "calculate.R")
    git("add", "calculate.R")
    writeLines("local", "survey-2025.csv")
    unlink("survey-2024.csv")
    writeLines("new", "survey-2026.csv")
    writeLines("keep", "answer.txt")
    writeLines("keep", "out/result")
    writeLines("keep", "site/report")
    fs::dir_create(c("cache", ".projr/staging/v1.0.1/output"))
    writeLines("keep", "cache/entry")
    writeLines("keep", ".projr/staging/v1.0.1/output/stale")
    writeLines("Never restore this in the working library", "renv.lock")
    writeLines("untracked", "helper.txt")
    writeLines(
      c(
        "stopifnot(readLines('helper.txt') == 'untracked', readLines('cache/model') == 'local')",
        "stopifnot(readLines('VERSION') == 'v1.0.1', !file.exists('out/result'))",
        "stopifnot(!file.exists('cache/entry'), !file.exists('answer.txt'))",
        "writeLines('result', 'answer.txt')",
        "writeLines('result', projr::projr_path_get('output', 'result'))",
        "writeLines('document', 'site/report')",
        "writeLines('touched by analysis', 'survey-2025.csv')"
      ),
      "calculate.R"
    )
    snapshot <- function() {
      paths <- .hash_dir_files(".", "^.git$")
      list(
        head = git("rev-parse", "HEAD"),
        index = .git_index_entries(),
        files = tools::md5sum(paths)
      )
    }
    before <- snapshot()
    expect_error(projr_reproduce(), "no saved build approval")
    .build_project_approve(project)
    expect_error(projr_reproduce(destination = "typo"), "not declared")
    stages <- function(result) {
      vapply(result$dependencies$r_analysis$steps, `[[`, "", "path")
    }
    local <- projr_reproduce()
    expect_identical(local$version, "v1.0.1")
    expect_identical(stages(local), c("fit.R", "calculate.R"))
    expect_identical(local$checkout, "current")
    expect_identical(local$code_commit, last)
    expect_identical(local$dependencies$method, "current")
    expect_false(local$exact)
    expect_false(local$inputs$exact)
    expect_identical(
      local$inputs$files$status,
      c("missing", "changed", "extra")
    )
    expect_true(local$outputs$exact)
    expect_true(local$documents$exact)
    expect_identical(snapshot(), before)
    fresh <- projr_reproduce(repo = ".")
    expect_identical(fresh$checkout, "clone")
    expect_identical(fresh$code_commit, last)
    expect_true(fresh$exact)
    expect_identical(stages(fresh), c("fit.R", "calculate.R"))
    expect_identical(snapshot(), before)
    writeLines("old", "survey-2024.csv")
    writeLines("original", "survey-2025.csv")
    writeLines(
      sub(
        "document",
        "edited",
        sub("'local'", "'original'", readLines("calculate.R"))
      ),
      "calculate.R"
    )
    writeLines(
      sub(
        "'survey-*.csv'",
        "survey-2024.csv, survey-2025.csv",
        config,
        fixed = TRUE
      ),
      "_projr.yml"
    )
    historical <- projr_reproduce(version = "1.0.0", destination = "reports")
    expect_identical(historical$version, "v1.0.0")
    expect_true(historical$inputs$exact)
    expect_true(historical$outputs$exact)
    expect_false(historical$documents$exact)
    expect_identical(historical$documents$files$status, "changed")
    writeLines(
      c("writeLines('touched', 'out/result')", "stop('analysis failed')"),
      "calculate.R"
    )
    before <- snapshot()
    expect_error(projr_reproduce(), "analysis failed")
    expect_identical(snapshot(), before)
  })
})

test_that("added inputs remain visible with matching outputs and a different code commit", {
  skip_if(.is_test_cran())
  skip_if(!nzchar(Sys.which("git")))
  root <- withr::local_tempdir()
  project <- file.path(root, "study")
  fs::dir_create(project)
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    git <- function(...) .git_run_write(c(...), stdout = TRUE, stderr = TRUE)
    git("init", "-q", "-b", "main")
    git("config", "user.name", "projr fixture")
    git("config", "user.email", "projr@example.org")
    record <- function(version, raw) {
      writeLines(
        c(
          "directories: {output: {path: out}}",
          if (raw) "files: {raw: [a.csv]}",
          "build: {steps: run.R, git: false}"
        ),
        "_projr.yml"
      )
      rows <- data.frame(
        label = c("output", if (raw) "files-raw"),
        version = paste0("v", version),
        fn = c("answer", if (raw) "a.csv"),
        hash = unname(tools::md5sum("a.csv"))
      )
      .manifest_store_write(rows)
      .buildlog_add(
        "Analysis",
        "patch",
        list(desc = list(success = version)),
        1,
        summary = character(),
        destinations = character()
      )
      git("add", ".")
      git("commit", "-qm", version)
    }
    writeLines("same", "a.csv")
    writeLines("writeLines('same', 'out/answer')", "run.R")
    record("1.0.0", FALSE)
    record("1.0.1", TRUE)
    last <- git("rev-parse", "HEAD")
    writeLines(
      c("files: {raw: [a.csv, b.csv]}", readLines("_projr.yml")[-2L]),
      "_projr.yml"
    )
    writeLines("same", "b.csv")
    writeLines("writeLines(readLines('b.csv'), 'out/answer')", "run.R")
    git("add", ".")
    git("commit", "-qm", "Use b.csv")
    changed <- git("rev-parse", "HEAD")
    for (version in c("1.0.0", "1.0.1")) {
      result <- projr_reproduce(version = version, commit = changed)
      expect_identical(result$code_commit, changed)
      expect_false(result$exact)
      expect_true(result$outputs$exact)
      expect_false(result$inputs$exact)
      expect_identical(
        with(result$inputs$files, status[path == "b.csv"]),
        "extra"
      )
    }
    expect_identical(projr_reproduce(commit = changed)$code_commit, last)
    path <- file.path(root, "copy")
    dir.create(path)
    copy <- projr_reproduce(path = path)
    expect_true(copy$exact)
    expect_identical(copy$code_commit, last)
    expect_identical(fs::path_real(copy$path), fs::path_real(path))
    expect_identical(git("rev-parse", "HEAD"), changed)
  })
})

test_that("local replay reports missing files and rejects escaping or oversized working copies", {
  root <- withr::local_tempdir()
  project <- file.path(root, "study")
  fs::dir_create(project)
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    config <- c(
      "files: {raw: [input.csv], output: [result.csv]}",
      "build: {steps: [], git: false}"
    )
    writeLines(config, "_projr.yml")
    writeLines("v1.0.0", "VERSION")
    writeLines("result", "result.csv")
    .manifest_store_write(data.frame(
      label = c("files-raw", "files-output"),
      version = "v1.0.0",
      fn = c("input.csv", "result.csv"),
      hash = unname(tools::md5sum("result.csv"))
    ))
    .buildlog_add(
      "Analysis",
      "patch",
      list(desc = list(success = "1.0.0")),
      1,
      summary = character(),
      destinations = character()
    )
    missing <- projr_reproduce(project = ".")
    expect_identical(missing$inputs$files$status, "missing")
    expect_identical(missing$outputs$files$status, "missing")
    expect_identical(readLines("result.csv"), "result")
    expect_error(
      projr_reproduce(project = ".", version = "9.0.0"),
      "No completed build"
    )
    withr::with_envvar(
      c(PROJR_MAX_DOWNLOAD_SIZE = "1"),
      expect_error(projr_reproduce(project = "."), "size limit")
    )
    fs::dir_create("keep")
    writeLines("safe", "keep/file")
    writeLines("stop('pre hook ran')", "pre.R")
    configure <- function(output) {
      writeLines(
        c(
          paste0("directories: {output: {path: '", output, "'}}"),
          "build: {steps: [], git: false, hooks: {pre: pre.R}}"
        ),
        "_projr.yml"
      )
    }
    for (path in c("../study/keep", normalizePath("keep", winslash = "/"))) {
      configure(path)
      expect_error(projr_reproduce(project = "."), "outside|not approved")
    }
    if (.Platform$OS.type != "windows") {
      fs::link_create("keep", "link")
      configure("link")
      expect_error(projr_reproduce(project = "."), "link")
      fs::link_delete("link")
    }
    writeLines("Report", "index.qmd")
    writeLines(
      "project: {type: website, output-dir: ../external}",
      "_quarto.yml"
    )
    writeLines(
      "build: {steps: index.qmd, docs-collect: false, git: false, hooks: {pre: pre.R}}",
      "_projr.yml"
    )
    expect_error(projr_reproduce(project = "."), "outside")
    expect_identical(readLines("keep/file"), "safe")
  })
})

test_that("current replay resolves a selected unmanaged Python from the original checkout", {
  skip_if(.is_test_cran())
  skip_on_os("windows")
  skip_if_not(nzchar(Sys.which("python3")))
  root <- withr::local_tempdir()
  withr::local_dir(root)
  withr::local_envvar(c(PROJR_PYTHON = NA))
  made <- processx::run(
    "python3",
    c("-m", "venv", "--without-pip", ".venv"),
    error_on_status = FALSE
  )
  skip_if(made$status != 0L, "Python venv unavailable")
  writeLines(
    c(
      "directories: {output: {path: out}}",
      "build: {steps: analysis.py, git: false, r-packages: {snapshot: false}}"
    ),
    "_projr.yml"
  )
  writeLines("settings: {python: {path: .venv/bin/python}}", "_projr-local.yml")
  writeLines(
    c(
      "import sys, os",
      "assert sys.prefix != sys.base_prefix",
      "os.makedirs('out', exist_ok=True)",
      "open('out/answer','w').write('ok')"
    ),
    "analysis.py"
  )
  expect_true(projr_build_patch(project = root))
  expect_true(projr_reproduce(project = root)$exact)
  writeLines("settings: {python: {path: nonexistent}}", "_projr-local.yml")
  writeLines("PROJR_PYTHON=.venv/bin/python", "_environment")
  expect_true(projr_reproduce(project = root)$exact)
  expect_identical(Sys.getenv("PROJR_PYTHON"), "")
})

test_that("local replay applies profile selection before choosing raw directory members", {
  withr::local_dir(withr::local_tempdir())
  withr::local_envvar(c(PROJR_PROFILE = NA))
  writeLines(
    c(
      "directories: {raw: {path: input}, output: {path: out}}",
      "build: {steps: missing.R, git: false, r-packages: {snapshot: false}}"
    ),
    "_projr.yml"
  )
  writeLines("build: {steps: run.R}", "_projr-good.yml")
  withr::local_envvar(c(RENV_CONFIG_AUTOLOADER_ENABLED = NA))
  writeLines(
    c("PROJR_PROFILE=good", "RENV_CONFIG_AUTOLOADER_ENABLED=TRUE"),
    "_environment.local"
  )
  writeLines("writeLines('ok', 'out/a')", "run.R")
  fs::dir_create("input/.projr-source-leftover")
  writeLines("ok", "input/x")
  writeLines("unused", "input/.projr-source-leftover/temp")
  expect_true(projr_build_patch(project = getwd()))
  result <- projr_reproduce(project = getwd())
  expect_true(result$inputs$exact)
  expect_true(result$outputs$exact)
  expect_false(nzchar(Sys.getenv("PROJR_PROFILE")))
  expect_false(nzchar(Sys.getenv("RENV_CONFIG_AUTOLOADER_ENABLED")))
  writeLines(
    c("build: {steps: run.R}", "settings: {r: {version: '> 200.0'}}"),
    "_projr-good.yml"
  )
  expect_error(projr_reproduce(project = getwd()), "Calling R")
})

test_that("local replay skips prior template archives before accounting for copy size", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  withr::local_envvar(c(PROJR_MAX_DOWNLOAD_SIZE = "4096"))
  writeLines(
    c(
      "directories: {output: {path: 'results/@version'}}",
      "files: {raw: [results/v0.8.7/input.csv]}",
      "remotes: {local: {archive: {path: 'archive/@version'}}}"
    ),
    "_projr.yml"
  )
  writeLines("v1.0.0-1", "VERSION")
  fs::dir_create("archive/v1.0.0")
  writeLines(strrep("x", 65536), "archive/v1.0.0/bigfile")
  writeLines("keep", "archive/research.txt")
  fs::dir_create("results/v0.8.7")
  writeLines("sample", "results/v0.8.7/input.csv")
  writeLines(strrep("x", 65536), "results/v0.8.7/bigfile")
  path <- file.path(withr::local_tempdir(), "work")
  .reproduce_stage_current(root, path, .reproduce_check_dirs())
  expect_equal(readLines(file.path(path, "results/v0.8.7/input.csv")), "sample")
  expect_false(file.exists(file.path(path, "results/v0.8.7/bigfile")))
  expect_false(dir.exists(file.path(path, "archive/v1.0.0")))
  expect_true(file.exists(file.path(path, "archive/research.txt")))
})

test_that("an offline Actions comparison retains input differences from before analysis", {
  withr::local_dir(withr::local_tempdir())
  writeLines(
    "directories: {raw: {path: input}, output: {path: out}}",
    "_projr.yml"
  )
  dir.create("input")
  dir.create("out")
  writeLines("same", "out/data")
  writeLines("extra", "input/other")
  baseline <- list(output = c(data = unname(tools::md5sum("out/data"))))
  inputs <- .reproduce_compare(baseline, raw = TRUE)
  unlink("input", recursive = TRUE)
  result <- .reproduce_comparison(baseline, inputs)
  expect_true(result$directories$exact)
  expect_identical(result$inputs$directories$extra, 1L)
  expect_false(result$exact)
})
