test_that("file groups expand each wildcard in byte order and retain literal names", {
  withr::local_dir(withr::local_tempdir())
  fs::dir_create("data/nested")
  file.create(c(
    "z.csv",
    "B.csv",
    "data/one.csv",
    "data/nested/two.csv",
    "data/three.csv"
  ))
  writeLines(
    c(
      "files:",
      "  raw: ['data/*.csv', {required: absent.csv}, '*.csv', 'data/**/*.csv', {one: data/one.csv}]",
      "  raw-single: ['data/?ne.csv']"
    ),
    "_projr.yml"
  )
  expect_true(projr_yml_check())
  expect_identical(
    projr_path_get_files("files-raw"),
    c(
      one = "data/one.csv",
      "data/three.csv",
      required = "absent.csv",
      "B.csv",
      "z.csv",
      "data/nested/two.csv"
    )
  )
  expect_error(.build_files_check_missing("raw", TRUE), "absent.csv")
  withr::local_dir("data")
  expect_identical(projr_path_get_files("files-raw-single"), "one.csv")
})

test_that("wildcards skip project, environment, script and renderer files", {
  withr::local_dir(withr::local_tempdir())
  fs::dir_create(c(
    ".hidden",
    "docs",
    "report_files",
    "nested",
    ".projr/logs",
    "renv",
    "archive"
  ))
  file.create(c(
    ".hidden/data",
    ".secret",
    "_environment",
    "_environment-test",
    "_environment.required",
    "_environment.local",
    "_projr-local.yml",
    "README.md",
    "Readme.Rmd",
    "nested/ReadMe.md",
    "analysis.R",
    "hook.py",
    "report.Rmd",
    "report.html",
    "report.knit.md",
    "report_files/plot.png",
    "docs/summary.pdf",
    ".projr/logs/data",
    "renv/data",
    "archive/data",
    "VERSION",
    "manifest.csv",
    "survey.csv",
    "nested/notes.md"
  ))
  writeLines(
    c(
      "files: {raw: '**'}",
      "directories: {docs: {path: docs}}",
      "remotes: {local: {archive: {path: archive}}}",
      "build: {steps: [analysis.R, report.Rmd], hooks: {pre: hook.py}}"
    ),
    "_projr.yml"
  )
  expect_identical(
    projr_path_get_files("files-raw"),
    c("nested/notes.md", "survey.csv")
  )
  for (path in c("../*.csv", "/data/*.csv", "link/../*.csv", "README.md")) {
    writeLines(paste0("files: {raw: '", path, "'}"), "_projr.yml")
    expect_error(projr_yml_check(), "Unsafe or reserved")
  }
  writeLines("files: {raw: {paths: {one: '*.csv'}}}", "_projr.yml")
  expect_error(projr_yml_check(), "unnamed")
  writeLines("files: {raw: '*.csv', output: 'survey*'}", "_projr.yml")
  expect_error(projr_yml_check(), "both raw and output")
})

test_that("group patterns reject matching links and never walk a linked directory", {
  skip_on_os("windows")
  withr::local_dir(withr::local_tempdir())
  other <- withr::local_tempdir()
  writeLines("precious", file.path(other, "file.csv"))
  expect_true(file.symlink(other, "data"))
  writeLines("files: {output: 'data/*.csv'}", "_projr.yml")
  expect_error(projr_yml_check(), "link")
  writeLines("files: {output: '*.csv'}", "_projr.yml")
  expect_identical(projr_path_get_files("files-output"), character())
  expect_true(file.symlink(file.path(other, "file.csv"), "file.csv"))
  expect_error(projr_yml_check(), "link")
  expect_identical(readLines(file.path(other, "file.csv")), "precious")
})

test_that("wildcards leave renderer files beside unselected documents alone", {
  withr::local_dir(withr::local_tempdir())
  fs::dir_create(c("scripts/report_files", "scripts/report_cache", "reports"))
  files <- c(
    "scripts/report.Rmd",
    "scripts/report.md",
    "scripts/report.knit.md",
    "scripts/report_files/plot.png",
    "scripts/report_cache/data.csv",
    "reports/extra.qmd",
    "reports/extra.html",
    "scripts/result.csv"
  )
  file.create(files)
  writeLines(c("---", "output: github_document", "---"), "scripts/report.Rmd")
  writeLines(
    c(
      "files: {output: '**'}",
      "directories: {scripts: {path: scripts}}",
      "pipelines: {optional: {steps: reports/extra.qmd}}"
    ),
    "_projr.yml"
  )
  expect_identical(projr_path_get_files("files-output"), "scripts/result.csv")
  expect_identical(
    .yml_files_get(candidates = files)$`files-output`$paths,
    "scripts/result.csv"
  )
})

test_that("output wildcards never clear or republish an earlier local archive", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines(
    c(
      "files: {output: '**/*.csv'}",
      "remotes: {local: {archive: {path: 'archives/@version'}}}",
      "build: {git: false, dest: archive, hooks: {post-output: finish.R}}"
    ),
    "_projr.yml"
  )
  writeLines("writeLines('initial', 'out.csv')", "finish.R")
  expect_true(projr_build_patch(project = root))
  files <- list.files("archives/v0.0.1", recursive = TRUE, full.names = TRUE)
  expect_true("archives/v0.0.1/files-output/v0.0.1/out.csv" %in% files)
  before <- tools::md5sum(files)
  writeLines("writeLines('updated', 'out.csv')", "finish.R")
  expect_true(projr_build_patch(project = root, clear_output = "pre"))
  expect_identical(tools::md5sum(files), before)
  expect_identical(projr_path_get_files("files-output"), "out.csv")
  expect_identical(
    .yml_files_get(candidates = c(files, "out.csv"))$`files-output`$paths,
    "out.csv"
  )
})

test_that("archive templates exclude directories without hiding ordinary files", {
  withr::local_dir(withr::local_tempdir())
  fs::dir_create("archive/old")
  files <- c("archive/old/out.csv", "archive/results")
  file.create(files)
  writeLines(
    c(
      "files: {output: '**'}",
      "remotes: {local: {archive: {path: 'archive/@branch'}}}"
    ),
    "_projr.yml"
  )
  expect_identical(projr_path_get_files("files-output"), "archive/results")
  expect_identical(
    .yml_files_get(candidates = files)$`files-output`$paths,
    "archive/results"
  )
})

test_that("Git exemptions apply to wildcard matches only", {
  skip_if_not(nzchar(Sys.which("git")))
  withr::local_dir(withr::local_tempdir())
  system2("git", c("init", "-q"))
  dir.create("surveys.csv")
  file.create(c("surveys.csv/data.csv", "survey-a.csv", "other.csv"))
  writeLines(
    "files: {raw: {paths: ['survey-*.csv', 'surveys.csv/*.csv'], ignore-git: false}}",
    "_projr.yml"
  )
  projr_ignore_auto()
  ignored <- system2(
    "git",
    c("check-ignore", "surveys.csv/data.csv", "survey-a.csv", "other.csv"),
    stdout = TRUE
  )
  expect_identical(ignored, "other.csv")
})

test_that("builds check wildcard matches after fetching raw and collecting outputs", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines(
    c(
      "files: {raw: 'survey-*.csv', output: 'stats-*.csv'}",
      "build: {git: false, steps: [], hooks: {pre: pre.R, post-output: finish.R}}"
    ),
    "_projr.yml"
  )
  writeLines("writeLines('ran', 'marker')", "pre.R")
  writeLines("writeLines('new', 'stats-model.csv')", "finish.R")
  expect_error(
    projr_build_patch(project = root),
    "files-raw is missing: survey-"
  )
  expect_false(file.exists("marker"))
  writeLines("raw", "survey-one.csv")
  writeLines("old", "stats-other.csv")
  expect_true(projr_build_patch(project = root))
  expect_identical(readLines("stats-model.csv"), "new")
  expect_true("/stats-model.csv" %in% readLines(".gitignore"))
  expect_identical(readLines("stats-other.csv"), "old")
  expect_identical(
    projr_manifest_file_history("stats-other.csv", label = "files-output")$fn,
    "stats-other.csv"
  )
  writeLines("# no output", "finish.R")
  expect_true(projr_build_dev(project = root, clear_output = "pre"))
  expect_identical(readLines("stats-other.csv"), "old")
  expect_error(
    projr_build_patch(project = root, clear_output = "pre"),
    "files-output is missing: stats-"
  )
  expect_identical(readLines("stats-other.csv"), "old")
  expect_identical(readLines("stats-model.csv"), "new")
  writeLines("writeLines('fresh', 'stats-today.csv')", "finish.R")
  expect_true(projr_build_patch(project = root, clear_output = "post"))
  expect_false(any(file.exists(c("stats-model.csv", "stats-other.csv"))))
  expect_identical(readLines("stats-today.csv"), "fresh")
  expect_identical(readLines("survey-one.csv"), "raw")
  writeLines(
    "writeLines('partial', 'stats-new.csv'); stop('failed')",
    "finish.R"
  )
  expect_error(
    projr_build_patch(project = root, clear_output = "pre"),
    "failed"
  )
  expect_identical(readLines("stats-today.csv"), "fresh")
  expect_identical(readLines("stats-new.csv"), "partial")
})

test_that("historical retrieval and restore ignore new matches, current comparison reports them", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines(
    c(
      "files: {raw: 'survey-*.csv', output: 'result-*.csv'}",
      "remotes: {local: {archive: {path: archive}}}",
      "build: {git: false, dest: archive, steps: []}"
    ),
    "_projr.yml"
  )
  writeLines("one", "survey-one.csv")
  writeLines("first", "result-one.csv")
  expect_true(projr_build_patch(project = root))
  writeLines("new", "survey-two.csv")
  writeLines("new", "result-two.csv")
  baseline <- list(
    `files-output` = .restore_build_snapshot(
      .manifest_project_dir(),
      NULL,
      "files-output",
      "v0.0.1"
    )$files
  )
  compared <- .reproduce_compare(baseline)$files
  expect_identical(compared$path[compared$status == "extra"], "result-two.csv")
  original <- readLines("_projr.yml")
  writeLines(sub("result-[*]", "result-one", original), "_projr.yml")
  expect_true(.reproduce_compare(baseline)$exact)
  out <- withr::local_tempdir()
  expect_true(file.rename("archive", "offline"))
  writeLines(sub("survey-[*]", "survey-two", original), "_projr.yml")
  expect_true(
    projr_get_check("local", path = root, label = "files-raw", verify = TRUE)$ok
  )
  projr_get_local(path = root, label = "files-raw", out = out)
  expect_identical(list.files(file.path(out, "files-raw")), "survey-one.csv")
  expect_true(file.rename("offline", "archive"))
  writeLines(original, "_projr.yml")
  index <- .manifest_store_index(label = "files-raw")
  snapshot <- file.path(
    .manifest_project_dir(),
    .remote_manifest_snapshots(index)
  )
  unlink(snapshot)
  unlink("survey-one.csv")
  projr_restore(clear = TRUE)
  expect_true(file.exists(snapshot))
  expect_identical(readLines("survey-one.csv"), "one")
  expect_identical(readLines("survey-two.csv"), "new")
  unlink("survey-one.csv")
  projr_source(
    "files-raw",
    version = "current",
    files = "*.csv",
    cue = "if-empty"
  )
  expect_identical(readLines("survey-one.csv"), "one")
  expect_identical(readLines("survey-two.csv"), "new")
})

test_that("only eligible wildcard matches satisfy each missing policy", {
  withr::local_dir(withr::local_tempdir())
  file.create(c(".hidden.csv", "readme.md"))
  writeLines(
    "files: {raw: {paths: ['.hidden.csv', '*.csv', '*.md']}}",
    "_projr.yml"
  )
  expect_warning(
    .build_files_check_missing("raw", FALSE),
    "[*][.]csv, [*][.]md"
  )
  writeLines("files: {raw: {paths: '*.csv', missing: ignore}}", "_projr.yml")
  expect_silent(.build_files_check_missing("raw", TRUE))
})

test_that("renderer options reserve generated files during wildcard preflight", {
  withr::local_dir(withr::local_tempdir())
  writeLines(
    c(
      "directories: {docs: {path: docs}}",
      "files: {output: '*.html'}",
      "build: {steps: report.Rmd}"
    ),
    "_projr.yml"
  )
  writeLines("# Results", "report.Rmd")
  writeLines("previous render", "custom.html")
  expect_no_error(.build_files_preflight(
    list(rmd = "report.Rmd"),
    list(),
    FALSE,
    list(rmd = list(output_file = "custom.html"))
  ))
})

test_that("patterns reserve multi-component tags and every declared R Markdown format", {
  withr::local_dir(withr::local_tempdir())
  fs::dir_create(c("archive/paper/v0.0.1/backups", "reports/report_files"))
  writeLines("0.0.2", "VERSION")
  writeLines(
    c(
      "files: {output: '**'}",
      "remotes: {local: {store: {path: 'archive/@git-tag/backups'}}}",
      "pipelines: {optional: {steps: reports/report.Rmd}}",
      "build: {git: {tag: 'paper/@version'}, steps: []}"
    ),
    "_projr.yml"
  )
  writeLines(
    c(
      "---",
      "output:",
      "  pdf_document: default",
      "  html_document: default",
      "---"
    ),
    "reports/report.Rmd"
  )
  files <- c(
    "archive/paper/v0.0.1/backups/out.csv",
    "reports/report.html",
    "reports/report_files/fig.png",
    "reports/report.pdf",
    "out.csv"
  )
  file.create(files)
  expect_identical(projr_path_get_files("files-output"), "out.csv")
  expect_identical(
    .yml_files_get(candidates = files)$`files-output`$paths,
    "out.csv"
  )
})
