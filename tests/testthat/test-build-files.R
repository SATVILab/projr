test_that("files-only builds publish, restore and fetch exact project paths", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines(
    c(
      "files:",
      "  raw-sample: data/survey.csv",
      "  output-model: data/results.csv",
      "remotes:",
      "  local:",
      "    archive: {path: archive}",
      "build:",
      "  dest: archive",
      "  git: false",
      "  r-packages: {snapshot: false}",
      "  steps: analysis.R"
    ),
    "_projr.yml"
  )
  fs::dir_create("data")
  writeLines("survey", "data/survey.csv")
  writeLines("keep", "data/notes.txt")
  writeLines(
    "writeLines(readLines('data/survey.csv'), 'data/results.csv')",
    "analysis.R"
  )
  expect_true(projr_build_patch(project = root, clear_output = "pre"))
  expect_identical(
    projr_manifest_file_history(
      "data/results.csv",
      label = "files-output-model"
    )$fn,
    "data/results.csv"
  )
  writeLines("edit", "data/results.csv")
  expect_error(projr_restore("files-output-model"), "clear = TRUE")
  expect_identical(readLines("data/results.csv"), "edit")
  projr_restore("files-output-model", clear = TRUE)
  expect_identical(readLines("data/results.csv"), "survey")

  unlink("data/survey.csv")
  projr_source("files-raw-sample", strategy = "sync-purge")
  expect_identical(readLines("data/survey.csv"), "survey")
  expect_identical(readLines("data/notes.txt"), "keep")
})

test_that("file outputs follow missing and rollback policies in both build modes", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines(
    c(
      "files:",
      "  raw: survey.csv",
      "  output: [results.csv, extra.csv]",
      "build:",
      "  git: false",
      "  r-packages: {snapshot: false}",
      "  steps: analysis.R",
      "  hooks: {pre: check.R}"
    ),
    "_projr.yml"
  )
  writeLines("writeLines('ran', 'marker')", "check.R")
  writeLines("writeLines('analysis', 'results.csv')", "analysis.R")
  expect_error(projr_build_patch(project = root), "files-raw is missing")
  expect_false(file.exists("marker"))
  warnings <- character()
  withCallingHandlers(projr_build_dev(project = root), warning = function(w) {
    warnings <<- c(warnings, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  expect_match(warnings[[1L]], "files-raw is missing")
  expect_match(warnings[[2L]], "files-output is missing")
  expect_identical(readLines("results.csv"), "analysis")

  writeLines("input", "survey.csv")
  writeLines("new", "extra.csv")
  writeLines("old", "results.csv")
  writeLines("keep", "notes.txt")
  writeLines("writeLines('replacement', 'results.csv')", "analysis.R")
  expect_error(
    projr_build_patch(project = root, clear_output = "post"),
    "files-output is missing: extra.csv"
  )
  expect_identical(readLines("results.csv"), "old")
  expect_identical(readLines("extra.csv"), "new")
  expect_identical(readLines("notes.txt"), "keep")

  unlink("extra.csv")
  writeLines(
    c(
      "writeLines('replacement', 'results.csv')",
      "writeLines('extra', 'extra.csv')",
      "stop('analysis failed')"
    ),
    "analysis.R"
  )
  expect_error(
    projr_build_patch(project = root, clear_output = "pre"),
    "analysis failed"
  )
  expect_identical(readLines("results.csv"), "old")
  expect_false(file.exists("extra.csv"))
})

test_that("virtual and physical output clearing respect virtual raw files", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines(
    c(
      "files:",
      "  raw: data/survey.csv",
      "directories:",
      "  output: {path: data}",
      "build: {git: false, steps: []}"
    ),
    "_projr.yml"
  )
  fs::dir_create("data")
  writeLines("input", "data/survey.csv")
  expect_error(
    projr_build_patch(project = root, clear_output = "pre"),
    "overlaps raw input"
  )
  expect_identical(readLines("data/survey.csv"), "input")
})

test_that("rechecking a declared file refuses a replaced parent symlink", {
  skip_on_os("windows")
  root <- withr::local_tempdir()
  outside <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines(c("files:", "  output: results/table.csv"), "_projr.yml")
  fs::dir_create("results")
  writeLines("outside file", file.path(outside, "table.csv"))
  expect_true(projr_yml_check())
  unlink("results", recursive = TRUE)
  expect_true(file.symlink(outside, "results"))
  expect_error(.build_files_clear("results/table.csv"), "through the link")
  expect_identical(readLines(file.path(outside, "table.csv")), "outside file")
})

.test_file_group_round_trip <- function(backend) {
  skip_if(.is_test_cran())
  root <- withr::local_tempdir()
  withr::local_dir(root)
  remote <- switch(
    backend,
    github = {
      .test_local_github_releases("archive")
      list(repo = "fixture/project", tag = "archive")
    },
    hf = {
      .test_hf_fake()
      list(repo = "fixture/project")
    },
    s3 = {
      target <- .test_s3_bucket()
      c(
        target[setdiff(names(target), "scope")],
        list(prefix = .test_s3_k(target, "files"))
      )
    },
    zenodo = {
      zenodo <- .test_local_zenodo()
      list(concept = 100L, prefix = "study")
    }
  )
  yaml::write_yaml(
    list(
      files = list(raw = "data/input.txt", output = "data/output.txt"),
      remotes = stats::setNames(list(list(archive = remote)), backend),
      build = list(
        dest = "archive",
        git = FALSE,
        `r-packages` = list(snapshot = FALSE),
        steps = list()
      )
    ),
    "_projr.yml"
  )
  dir.create("data")
  writeLines("input", "data/input.txt")
  writeLines("output", "data/output.txt")
  writeLines("keep", "data/unrelated.txt")
  expect_true(projr_build_patch(project = root))
  if (backend == "zenodo") {
    zenodo$record <- zenodo$draft
    zenodo$draft <- NULL
  }
  unlink(c("data/input.txt", "data/output.txt"))
  projr_restore(
    c("files-raw", "files-output"),
    destination = "archive",
    clear = TRUE
  )
  expect_identical(readLines("data/input.txt"), "input")
  expect_identical(readLines("data/output.txt"), "output")
  expect_identical(readLines("data/unrelated.txt"), "keep")
}

test_that("file groups round-trip through github", {
  .test_file_group_round_trip("github")
})

test_that("file groups round-trip through hf", {
  .test_file_group_round_trip("hf")
})

test_that("file groups round-trip through s3", {
  .test_file_group_round_trip("s3")
})

test_that("file groups round-trip through zenodo", {
  .test_file_group_round_trip("zenodo")
})

test_that("a local latest destination checks only its selected file payloads", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  config <- list(
    files = list(raw = "manifests/summary.csv", output = "result.csv"),
    remotes = list(
      local = list(
        flat = list(
          path = "flat",
          structure = "latest",
          `path-append-label` = FALSE
        ),
        archive = list(path = "archive")
      )
    ),
    build = list(
      git = FALSE,
      steps = list(),
      dest = list(
        flat = list(content = "files-raw"),
        archive = list(content = "files-output")
      )
    )
  )
  yaml::write_yaml(config, "_projr.yml")
  dir.create("manifests")
  writeLines("data", "manifests/summary.csv")
  writeLines("data", "result.csv")
  expect_error(projr_build_patch(project = root), "flat.*reserves these paths")
  expect_false(dir.exists("flat"))
  expect_false(dir.exists("archive"))

  config$build$dest <- list(
    archive = list(content = "files-raw"),
    flat = list(content = "files-output")
  )
  yaml::write_yaml(config, "_projr.yml")
  expect_true(projr_build_patch(project = root))
  expect_identical(readLines("flat/result.csv"), "data")
})

test_that("docs collection protects declared paths and rejects root docs", {
  withr::local_dir(withr::local_tempdir())
  writeLines(
    c(
      "directories: {docs: {path: '.'}}",
      "files: {raw: data/survey.csv}"
    ),
    "_projr.yml"
  )
  expect_error(projr_yml_check(), "root directory")
  fs::dir_create(c("data", ".projr/docs/data"))
  writeLines("raw", "data/survey.csv")
  writeLines("rendered", ".projr/docs/data/survey.csv")
  expect_error(
    .build_move_project_docs(".projr/docs", "."),
    "rendered output conflicts",
    ignore.case = TRUE
  )
  expect_identical(readLines("data/survey.csv"), "raw")
  unlink(".projr/docs/data", recursive = TRUE)
  writeLines("rendered", ".projr/docs/report.html")
  .build_move_project_docs(".projr/docs", "docs")
  expect_identical(readLines("docs/report.html"), "rendered")
  expect_identical(readLines("data/survey.csv"), "raw")
})

test_that("build.source installs a producer file group before hooks", {
  base <- withr::local_tempdir()
  producer <- file.path(base, "producer")
  consumer <- file.path(base, "consumer")
  fs::dir_create(c(producer, consumer))
  writeLines(
    "files: {output: data/survey.csv}",
    file.path(producer, "_projr.yml")
  )
  dir.create(file.path(producer, "data"))
  writeLines("survey", file.path(producer, "data/survey.csv"))
  writeLines("producer notes", file.path(producer, "data/notes.txt"))

  withr::local_dir(consumer)
  writeLines(
    c(
      "files: {raw: data/survey.csv}",
      "remotes:",
      "  project:",
      "    survey: {path: ../producer, stage: dev}",
      "build:",
      "  git: false",
      "  source:",
      "    survey: {content: {files-raw: files-output}}",
      "dev:",
      "  steps: []",
      "  hooks: {pre: hook.R}"
    ),
    "_projr.yml"
  )
  writeLines(
    "writeLines(readLines('data/survey.csv'), 'observed.txt')",
    "hook.R"
  )
  expect_true(projr_build_dev(project = consumer))
  expect_identical(readLines("observed.txt"), "survey")
  expect_false(file.exists("data/notes.txt"))
})

test_that("a physical output and file group can publish the same collected file", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines(
    c(
      "files: {output: results/table.csv}",
      "directories: {output: {path: results}}",
      "build: {git: false, r-packages: {snapshot: false}, steps: analysis.R}"
    ),
    "_projr.yml"
  )
  writeLines(
    "writeLines('table', projr::projr_path_get('output', 'table.csv'))",
    "analysis.R"
  )
  expect_true(projr_build_patch(project = root))
  expect_identical(readLines("results/table.csv"), "table")
  expect_identical(
    projr_manifest_file_history(
      "results/table.csv",
      label = "files-output"
    )$hash,
    projr_manifest_file_history("table.csv", label = "output")$hash
  )
})

test_that("file groups leave script-selection errors in the build log", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines(
    c("files: {raw: survey.csv}", "build: {git: false, steps: missing.R}"),
    "_projr.yml"
  )

  expect_error(projr_build_dev(project = root), "missing[.]R")
  logs <- list.files(
    ".projr/logs/dev",
    "\\.qmd$",
    recursive = TRUE,
    full.names = TRUE
  )
  expect_length(logs, 1L)
  expect_true(any(grepl("missing.R", readLines(logs), fixed = TRUE)))
})

test_that("standalone render paths are reserved for docs collection", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines(
    c(
      "files: {output: report.pdf}",
      "directories: {docs: {path: docs}}",
      "build: {git: false, steps: report.Rmd}"
    ),
    "_projr.yml"
  )
  writeLines(
    c("---", "output: pdf_document", "---", "", "Report"),
    "report.Rmd"
  )
  expect_error(
    projr_build_patch(project = root),
    "Rendered output conflicts.*report[.]pdf"
  )
  expect_false(file.exists("VERSION"))
})

test_that("rendering protects raw R Markdown intermediates before scripts run", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines(
    c(
      "directories: {docs: {path: docs}}",
      "files: {raw: report.knit.md}",
      "build: {git: false, steps: report.Rmd}"
    ),
    "_projr.yml"
  )
  writeLines(
    c("---", "output: html_document", "---", "", "Report"),
    "report.Rmd"
  )
  writeLines("original", "report.knit.md")
  expect_error(
    projr_build_dev(project = root),
    "Rendered output conflicts.*report[.]knit[.]md"
  )
  expect_identical(readLines("report.knit.md"), "original")
})

test_that("overlapping sources must agree even when only one producer changes", {
  withr::local_dir(withr::local_tempdir())
  for (producer in c("a", "b")) {
    dir.create(producer)
    writeLines("files: {output: survey.csv}", file.path(producer, "_projr.yml"))
    writeLines("original", file.path(producer, "survey.csv"))
  }
  dir.create("consumer")
  withr::local_dir("consumer")
  writeLines(
    c(
      "files: {raw-a: survey.csv, raw-b: survey.csv}",
      "remotes:",
      "  project:",
      "    first: {path: ../a, stage: dev}",
      "    second: {path: ../b, stage: dev}",
      "build:",
      "  steps: []",
      "  source:",
      "    first: {content: {files-raw-a: files-output}}",
      "    second: {content: {files-raw-b: files-output}}"
    ),
    "_projr.yml"
  )
  projr_source(cue = "if-empty")
  labels <- c("files-raw-a", "files-raw-b")
  expect_identical(readLines("survey.csv"), "original")
  expect_true(all(vapply(
    labels,
    function(label) {
      !is.null(.source_record_read(label))
    },
    logical(1)
  )))
  unlink("survey.csv")
  projr_source()
  before <- lapply(labels, .source_record_read)
  writeLines("changed", "../b/survey.csv")
  expect_error(projr_source(), "Sources disagree.*survey[.]csv")
  expect_identical(readLines("survey.csv"), "original")
  expect_identical(lapply(labels, .source_record_read), before)
})

test_that("restore checks verify file groups and report unavailable archives", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines(
    c(
      "files: {raw: survey.csv}",
      "remotes: {local: {archive: {path: archive}}}",
      "build: {git: false, dest: archive, steps: []}"
    ),
    "_projr.yml"
  )
  writeLines("original", "survey.csv")
  projr_build_patch(project = root)
  unlink("survey.csv")
  verified <- projr_restore_check(verify = TRUE)
  expect_identical(verified$directories$label, "files-raw")
  expect_true(verified$ok)
  expect_false(file.exists("survey.csv"))
  expect_true(file.rename("archive", "moved"))
  expect_false(projr_restore_check(verify = TRUE)$ok)
  expect_false(projr_restore_check("files-raw", verify = TRUE)$ok)
})

test_that("build preflight rejects unsafe directory overlaps even without files or clearing", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  fs::dir_create("analysis/results")
  writeLines("writeLines('ran', 'hook.txt')", "pre.R")
  writeLines("1 + 1", "analysis/results/run.R")
  writeLines(
    c(
      "directories:",
      "  output: {path: analysis/results}",
      "build:",
      "  git: false",
      "  r-packages: {snapshot: false}",
      "  clear-output: never",
      "  hooks: {pre: pre.R}",
      "  steps: analysis/results/run.R"
    ),
    "_projr.yml"
  )
  expect_error(
    projr_build_dev(project = root),
    "analysis/results.*analysis/results/run[.]R"
  )
  expect_false(file.exists("hook.txt"))

  # docs inside scripts* alongside output inside scripts* is allowed
  writeLines("1 + 1", "analysis/run.R")
  writeLines(
    c(
      "directories:",
      "  scripts: {path: analysis}",
      "  docs: {path: analysis/reports}",
      "  output: {path: analysis/results}",
      "build:",
      "  git: false",
      "  r-packages: {snapshot: false}",
      "  clear-output: never",
      "  steps: analysis/run.R"
    ),
    "_projr.yml"
  )
  expect_true(projr_build_dev(project = root))
})

test_that("build preflight protects declared stage input files inside docs or output", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  dir.create("docs")
  writeLines("alpha", "docs/params.txt")
  writeLines('writeLines("ran", "hook-marker")', "pre.R")
  writeLines(
    'writeLines(readLines("docs/params.txt"), projr::projr_path_get("output", "out.txt"))',
    "fit.R"
  )
  writeLines(
    c(
      "directories:",
      "  docs: {path: docs}",
      "  output: {path: results}",
      "build:",
      "  git: false",
      "  r-packages: {snapshot: false}",
      "  steps: [{pipeline: primary}]",
      "  clear-output: post",
      "  hooks: {pre: pre.R}",
      "pipelines:",
      "  primary:",
      "    stages:",
      "      fit:",
      "        steps: fit.R",
      "        raw: {files: [docs/params.txt]}",
      "        output: [output]"
    ),
    "_projr.yml"
  )

  expect_error(
    projr_build_patch(project = root),
    "docs.*params\\.txt"
  )
  expect_false(file.exists("hook-marker"))
  expect_identical(readLines("docs/params.txt"), "alpha")
})

test_that("stage parameters can be raw files but not declared outputs", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines("writeLines('ran', 'marker')", "pre.R")
  writeLines("writeLines(readLines('params.txt'), 'fit/estimate')", "run.R")
  dir.create("fit")
  input <- charToRaw("alpha\r\n")
  writeBin(input, "params.txt")
  config <- c(
    "directories: {cache-fit: {path: fit}}",
    "pipelines:",
    "  study:",
    "    stages:",
    "      estimate: {steps: run.R, raw: {files: [params.txt]}, output: [cache-fit]}",
    "build:",
    "  git: false",
    "  r-packages: {snapshot: false}",
    "  steps: [{pipeline: study}]",
    "  hooks: {pre: pre.R}"
  )
  writeLines(
    c(config, "files: {output: {paths: [params.txt], missing: ignore}}"),
    "_projr.yml"
  )
  for (policy in c("pre", "post")) {
    expect_error(
      projr_build_patch(project = root, clear_output = policy),
      "Stage input.*params[.]txt.*output"
    )
    expect_false(file.exists("marker"))
    expect_false(file.exists("VERSION"))
    expect_identical(readBin("params.txt", "raw", 100), input)
  }

  writeLines(c(config, "files: {raw: params.txt}"), "_projr.yml")
  expect_true(projr_build_patch(project = root, clear_output = "post"))
  expect_identical(readLines("fit/estimate"), "alpha")
  expect_identical(readBin("params.txt", "raw", 100), input)
})

test_that("only an active README render reserves intermediates and assets", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines("writeLines('ran', 'marker')", "pre.R")
  writeLines("# Study", "README.Rmd")
  dir.create("README_cache")
  input <- charToRaw("original\r\n")
  config <- c(
    "build:",
    "  git: false",
    "  r-packages: {snapshot: false}",
    "  steps: []",
    "  hooks: {pre: pre.R}"
  )
  for (path in c("README_cache/model.rds", "README.knit.md")) {
    writeBin(input, path)
    lines <- c(config, paste("files: {raw:", path, "}"))
    writeLines(lines, "_projr.yml")
    expect_error(
      projr_build_patch(project = root),
      paste0("README.Rmd.*", path)
    )
    expect_false(file.exists("marker"))
    expect_false(file.exists("VERSION"))
    expect_identical(readBin(path, "raw", 100), input)
  }

  expect_true(projr_build_dev(project = root))
  writeLines(append(lines, "  readme: false", after = 1), "_projr.yml")
  expect_true(projr_build_patch(project = root))
  expect_identical(readBin("README.knit.md", "raw", 100), input)
})

test_that("a README created by a pre-hook cannot overwrite a raw file", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines("writeLines('# Study', 'README.Rmd')", "pre.R")
  input <- charToRaw("original\r\n")
  writeBin(input, "README.knit.md")
  writeLines(
    c(
      "files: {raw: README.knit.md}",
      "build:",
      "  git: false",
      "  r-packages: {snapshot: false}",
      "  steps: []",
      "  hooks: {pre: pre.R}"
    ),
    "_projr.yml"
  )

  expect_error(projr_build_patch(project = root), "README.Rmd.*README.knit.md")
  expect_identical(readLines("README.Rmd"), "# Study")
  expect_identical(readBin("README.knit.md", "raw", 100), input)
  expect_false(file.exists("VERSION"))
})

test_that("README preflight resolves stage input aliases before hooks", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  if (!suppressWarnings(file.symlink(root, "alias"))) {
    skip("symlinks unavailable")
  }
  withr::defer(fs::link_delete("alias"))
  writeLines("# Study", "README.Rmd")
  writeLines("original", "README.knit.md")
  writeLines("writeLines('ran', 'marker')", "pre.R")
  writeLines("# Estimate", "run.R")
  writeLines(
    c(
      "pipelines:",
      "  study:",
      "    stages:",
      "      estimate:",
      "        steps: run.R",
      "        raw: {files: [alias/README.knit.md]}",
      "build:",
      "  git: false",
      "  r-packages: {snapshot: false}",
      "  steps: [{pipeline: study}]",
      "  hooks: {pre: pre.R}"
    ),
    "_projr.yml"
  )

  expect_error(
    projr_build_patch(project = root),
    "README.Rmd.*alias/README.knit.md"
  )
  expect_false(file.exists("marker"))
  expect_identical(readLines("README.knit.md"), "original")
})

test_that("stage globs follow files supplied by hooks and earlier stages", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines("original", "params-a.txt")
  writeLines("writeLines('created', 'params-b.txt')", "pre.R")
  writeLines("writeLines('ran', 'producer')", "prepare.R")
  writeLines("writeLines('ran', 'consumer')", "run.R")
  config <- c(
    "pipelines:",
    "  study:",
    "    stages:",
    "      prepare: {steps: prepare.R}",
    "      estimate:",
    "        steps: run.R",
    "        raw: {files: ['params*.txt']}",
    "build:",
    "  git: false",
    "  r-packages: {snapshot: false}",
    "  steps: [{pipeline: study}]"
  )
  output <- "files: {output: {paths: [params-b.txt], missing: ignore}}"
  writeLines(c(config, "  hooks: {pre: pre.R}", output), "_projr.yml")
  for (policy in c("pre", "post")) {
    expect_error(
      projr_build_patch(project = root, clear_output = policy),
      "Stage input.*params-b.txt.*output"
    )
    expect_false(file.exists("producer"))
    expect_false(file.exists("consumer"))
    expect_identical(readLines("params-a.txt"), "original")
  }

  # A replay always clears individual outputs after the same pre-hooks.
  unlink("params-b.txt")
  expect_error(.reproduce_render("v0.0.1"), "Stage input.*params-b.txt.*output")
  expect_identical(readLines("params-b.txt"), "created")
  expect_false(file.exists("producer"))
  unlink("params-b.txt")

  writeLines(c(config, output), "_projr.yml")
  writeLines("writeLines('created', 'params-b.txt')", "prepare.R")
  expect_error(
    projr_build_patch(project = root, clear_output = "post"),
    "Stage input.*params-b.txt.*output"
  )
  expect_false(file.exists("consumer"))

  writeLines(sub("params[*].txt", "*.knit.md", config), "_projr.yml")
  writeLines("seed", "report.knit.md")
  writeLines("# Study", "README.Rmd")
  writeLines("writeLines('created', 'README.knit.md')", "prepare.R")
  expect_error(projr_build_patch(project = root), "README.Rmd.*README.knit.md")
  expect_true(file.exists("consumer"))
  expect_identical(readLines("README.knit.md"), "created")
})

test_that("README preflight protects raw files behind nested companion links", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  dir.create("raw")
  dir.create("README_files")
  # Windows needs to recognise the target as a directory at link creation.
  if (
    !suppressWarnings(file.symlink(fs::path_abs("raw"), "README_files/figures"))
  ) {
    skip("symlinks unavailable")
  }
  withr::defer(fs::link_delete("README_files/figures"))
  writeLines("# Study", "README.Rmd")
  writeLines("original", "raw/plot-1.png")
  expect_identical(readLines("README_files/figures/plot-1.png"), "original")
  writeLines("writeLines('ran', 'marker')", "pre.R")
  writeLines(
    c(
      "files: {raw: raw/plot-1.png}",
      "build: {git: false, r-packages: {snapshot: false}, steps: [], hooks: {pre: pre.R}}"
    ),
    "_projr.yml"
  )

  expect_error(projr_build_patch(project = root), "README.Rmd.*raw/plot-1.png")
  expect_false(file.exists("marker"))
  expect_identical(readLines("raw/plot-1.png"), "original")
})

test_that("Quarto preflight ignores unselected markdown files inside docs", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  dir.create("docs")
  writeLines("# Home", "index.qmd")
  writeLines("# Stale", "docs/old.md")
  writeLines(
    c(
      "project:",
      "  type: website",
      "  render:",
      "    - index.qmd"
    ),
    "_quarto.yml"
  )
  writeLines(
    c(
      "directories:",
      "  docs: {path: docs}",
      "  output: {path: results}"
    ),
    "_projr.yml"
  )

  expect_true(is.null(.build_docs_check(list(quarto_project = NULL))))
  sources <- .build_document_sources(list(quarto_project = NULL))
  expect_true(any(basename(sources) == "index.qmd"))
  expect_false(any(basename(sources) == "old.md"))
})

test_that("Bookdown preflight protects rmd_subdir sources inside docs", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  dir.create("chapters")
  writeLines("# Book", "index.Rmd")
  writeLines("# Part", "chapters/part.Rmd")
  writeLines("rmd_subdir: true", "_bookdown.yml")
  writeLines(
    c(
      "directories:",
      "  docs: {path: chapters}",
      "  output: {path: results}",
      "build:",
      "  git: false",
      "  r-packages: {snapshot: false}",
      "  clear-output: pre"
    ),
    "_projr.yml"
  )

  expect_error(
    .build_docs_check(list(bookdown = NULL)),
    "chapters.*part\\.Rmd"
  )
  expect_error(
    projr_build_patch(project = root),
    "chapters.*part\\.Rmd"
  )
  expect_identical(readLines("chapters/part.Rmd"), "# Part")
})

test_that("project preflight ignores documents excluded by script selection", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  dir.create("chapters")
  writeLines("# Book", "index.Rmd")
  writeLines("# Old", "chapters/old.Rmd")
  writeLines("rmd_subdir: [chapters]", "_bookdown.yml")
  writeLines(
    c(
      "directories:",
      "  docs: {path: chapters}",
      "  output: {path: results}",
      "build:",
      "  steps:",
      '    - "!chapters/old.Rmd"'
    ),
    "_projr.yml"
  )

  engines <- .engines_get(.scripts_get(NULL, "patch", NULL))
  expect_true(is.null(.build_docs_check(engines)))
  sources <- .build_document_sources(engines)
  expect_true(any(basename(sources) == "index.Rmd"))
  expect_false(any(basename(sources) == "old.Rmd"))
})

test_that("symlinked document exclusions match consistently across preflight, Bookdown and Quarto", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  dir.create("chapters")
  if (!suppressWarnings(file.symlink(fs::path_abs("chapters"), "alias"))) {
    skip("symlinks unavailable")
  }
  withr::defer(fs::link_delete("alias"))
  writeLines("# Book", "index.Rmd")
  writeLines("# Old", "chapters/old.Rmd")
  writeLines("rmd_subdir: [chapters]", "_bookdown.yml")
  writeLines(
    c(
      "directories:",
      "  docs: {path: chapters}",
      "  output: {path: results}",
      "build:",
      "  steps:",
      '    - "!alias/old.Rmd"'
    ),
    "_projr.yml"
  )

  engines <- .engines_get(.scripts_get(NULL, "patch", NULL))
  expect_true(is.null(.build_docs_check(engines)))
  expect_false(any(basename(.build_document_sources(engines)) == "old.Rmd"))

  restore <- .build_engines_backup_project(engines)
  withr::defer(restore())
  .build_engines_override_project(engines, restore)
  bd <- .yml_bd_get()
  expect_identical(unlist(bd$rmd_files, use.names = FALSE), "index.Rmd")
  expect_false(isTRUE(bd$rmd_subdir))

  # Quarto chapter filtering also matches symlinked exclusions canonically
  filtered <- .build_quarto_filter_chapters(
    list("index.qmd", "chapters/old.Rmd"),
    "alias/old.Rmd"
  )
  expect_identical(unlist(filtered, use.names = FALSE), "index.qmd")
})
