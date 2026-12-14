# Both entry points use the same pipeline. The run counter observes expensive
# work without sleeping, so a skipped fit is distinguishable from a fast rerun.
.test_stage_build_project <- function(report, label, env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  withr::local_dir(root, .local_envir = env)
  writeLines(
    c(
      "directories:",
      "  raw-data: {path: raw}",
      "  cache-fit: {path: fit}",
      "  output: {path: out}",
      "  docs: {path: docs}",
      "remotes: {local: {store: {path: archive}}}",
      "pipelines:",
      "  primary:",
      "    stages:",
      "      fit: {steps: fit.R, raw: [raw-data], output: [cache-fit], reuse: true}",
      paste0(
        "      report: {steps: ",
        report,
        ", raw: [cache-fit], output: [",
        label,
        "], reuse: true}"
      ),
      "build:",
      "  git: false",
      "  r-packages: {snapshot: false}",
      "  steps: [{pipeline: primary}]",
      "  dest: {store: {content: [output]}}"
    ),
    "_projr.yml"
  )
  writeLines("0.1.0", "VERSION")
  writeLines('{"R":{"Version":"4.1.0"},"Packages":{}}', "renv.lock")
  dir.create("raw")
  writeLines("analysis result", "raw/input.txt")
  writeLines(
    c(
      'cat("fit\\n", file = "fit-runs", append = TRUE)',
      'dir.create("fit", showWarnings = FALSE)',
      'writeLines(readLines("raw/input.txt"), "fit/model.txt")'
    ),
    "fit.R"
  )
  root
}

test_that("dev stages never clear final output files", {
  root <- .test_stage_build_project("report.R", "output")
  writeLines(
    c(
      'cat("report\\n", file = "report-runs", append = TRUE)',
      'result <- readLines("fit/model.txt")',
      'if (result == "analysis result") {',
      '  writeLines(result, projr::projr_path_get("output", "report.txt", staged = FALSE))',
      '}'
    ),
    "report.R"
  )
  expect_true(projr_build_dev(project = root))
  expect_identical(readLines("out/report.txt"), "analysis result")

  writeLines("no report", "raw/input.txt")
  expect_true(projr_build_dev(project = root))
  expect_identical(readLines("out/report.txt"), "analysis result")

  expect_true(projr_build_dev(
    project = root,
    clear_output = "pre",
    force_stages = "primary:report"
  ))
  expect_identical(readLines("out/report.txt"), "analysis result")
  expect_identical(readLines("report-runs"), rep("report", 3L))
  expect_identical(readLines("fit/model.txt"), "no report")
})

test_that("a report-only Quarto edit in a development build reuses the fitted model", {
  skip_if(.is_test_cran())
  skip_if_not_installed("quarto")
  skip_if_not(quarto::quarto_available())
  root <- .test_stage_build_project("report.qmd", "docs")
  report <- function(text) {
    writeLines(
      c(
        "---",
        paste("title:", text),
        "format: html",
        "---",
        "",
        "```{r}",
        "#| echo: false",
        'cat(readLines("fit/model.txt"))',
        "```"
      ),
      "report.qmd"
    )
  }
  report("Initial report")
  expect_true(projr_build_dev(project = root))
  report("Updated report")
  expect_true(projr_build_dev(project = root))
  expect_identical(readLines("fit-runs"), "fit")
  html <- readLines(
    projr_path_get("docs", "report.html", create = FALSE),
    warn = FALSE
  )
  expect_true(any(grepl("Updated report", html, fixed = TRUE)))
  expect_true(any(grepl("analysis result", html, fixed = TRUE)))
  expect_true(projr_build_dev(project = root, force_stages = "primary:fit"))
  expect_identical(readLines("fit-runs"), c("fit", "fit"))
})

test_that("production stages roll back, publish verified results, and run afresh on replay", {
  root <- .test_stage_build_project("report.R", "output")
  report <- function(title) {
    writeLines(
      sprintf(
        'writeLines(paste(%s, readLines("fit/model.txt")), "out/report.txt")',
        deparse(title)
      ),
      "report.R"
    )
  }
  report("First")
  expect_true(projr_build_patch(msg = "first", project = root))
  report("Second")
  expect_true(projr_build_patch(msg = "second", project = root))
  expect_identical(readLines("fit-runs"), "fit")
  expect_identical(readLines("out/report.txt"), "Second analysis result")
  history <- projr_manifest_file_last_change("report.txt", label = "output")
  expect_identical(
    unname(history$hash),
    unname(.hash_file("out/report.txt"))
  )
  fetched <- projr_get_local(
    remote = "store",
    label = "output",
    out = tempfile()
  )
  expect_identical(
    readLines(file.path(fetched[["output"]], "report.txt")),
    "Second analysis result"
  )
  expect_identical(
    projr_buildlog()$pipeline$stages[["primary:fit"]]$action,
    "skip"
  )

  saved <- list.files(".projr/stages", full.names = TRUE)
  expect_length(saved, 1)
  saved_hash <- tools::md5sum(saved)
  old_version <- readLines("VERSION")
  writeLines("changed input", "raw/input.txt")
  cat('stop("report failed")\n', file = "report.R", append = TRUE)
  expect_error(
    projr_build_patch(msg = "failed", project = root),
    "report failed"
  )
  expect_identical(tools::md5sum(saved), saved_hash)
  expect_identical(readLines("VERSION"), old_version)
  expect_identical(readLines("out/report.txt"), "Second analysis result")

  report("Third")
  expect_true(projr_build_patch(msg = "retry", project = root))
  expect_identical(readLines("fit-runs"), rep("fit", 3))
  expect_identical(readLines("out/report.txt"), "Third changed input")
  unlink("fit/model.txt")
  expect_true(projr_build_patch(msg = "restore fit", project = root))
  expect_identical(readLines("fit-runs"), rep("fit", 4))
  before_replay <- tools::md5sum(saved)
  expect_true(.reproduce_render("v0.1.4"))
  expect_identical(readLines("fit-runs"), rep("fit", 5))
  expect_identical(tools::md5sum(saved), before_replay)
})

test_that("projr_reproduce replays the recorded profile's stages in a fresh checkout", {
  skip_if(!nzchar(Sys.which("git")))
  producer <- .test_stage_build_project("report.R", "output")
  base <- withr::local_tempdir()
  config <- yaml::read_yaml("_projr.yml")
  config$directories$docs <- NULL
  config$remotes$local$store$path <- file.path(base, "archive")
  config$build$dest$store$content <- c("raw-data", "output")
  production <- list(pipelines = list("primary*" = config$pipelines$primary))
  yaml::write_yaml(production, "_projr-production.yml")
  config$pipelines <- list(other = list(steps = "wrong.R"))
  config$build$steps <- list(list(pipeline = "other"))
  yaml::write_yaml(config, "_projr.yml")
  writeLines("stop('Ran the default profile')", "wrong.R")
  writeLines(
    c(
      'file.copy("fit/model.txt", "out/report.txt", overwrite = TRUE)',
      'Sys.setenv(PROJR_PIPELINE = "other")'
    ),
    "report.R"
  )
  # All scripts use base R, so this fixture can replay offline in the session library.
  unlink("renv.lock")
  expect_true(projr_build_patch(
    project = producer,
    profile = "production",
    pipeline = "primary*",
    msg = "Record stages"
  ))
  published <- projr_get_local(
    remote = "store",
    label = "output",
    out = file.path(base, "published")
  )
  published <- file.path(published[["output"]], "report.txt")

  git <- function(...) {
    .git_run_write(
      c("-C", producer, ...),
      stdout = TRUE,
      stderr = TRUE
    )
  }
  git("init", "-q", "-b", "analysis")
  git("config", "user.name", "projr fixture")
  git("config", "user.email", "projr@example.org")
  # Only commit the code and build records. Raw bytes must come from the archive.
  git(
    "add",
    "-f",
    "VERSION",
    "_projr.yml",
    "_projr-production.yml",
    "fit.R",
    "report.R",
    "wrong.R",
    ".projr/builds",
    ".projr/manifests"
  )
  git("commit", "-qm", "Completed staged production build")
  built <- git("rev-parse", "HEAD")
  cat(
    'writeLines("used selected code", "replayed.txt")\n',
    file = "fit.R",
    append = TRUE
  )
  production$pipelines[["primary-new"]] <- list(steps = "wrong.R")
  yaml::write_yaml(production, "_projr-production.yml")
  git("commit", "-qam", "Observe the fitted stage in a newer code checkout")
  selected <- git("rev-parse", "HEAD")
  withr::local_envvar(c(
    PROJR_PIPELINE = "caller-pipeline",
    PROJR_PROFILE = "caller-profile"
  ))
  replay <- projr_reproduce(
    producer,
    version = "0.1.1",
    commit = selected,
    destination = "store",
    path = file.path(base, "replayed")
  )
  expect_true(replay$exact)
  expect_identical(replay$build_commit, built)
  expect_identical(replay$code_commit, selected)
  expect_identical(replay$files$status, "identical")
  expect_identical(
    readLines(file.path(replay$path, "replayed.txt")),
    "used selected code"
  )
  expect_identical(
    readLines(file.path(replay$path, "raw/input.txt")),
    "analysis result"
  )
  expect_identical(readLines(file.path(replay$path, "fit-runs")), "fit")
  expect_identical(
    unname(tools::md5sum(file.path(replay$path, "out/report.txt"))),
    unname(tools::md5sum(published))
  )

  expect_identical(Sys.getenv("PROJR_PIPELINE"), "caller-pipeline")
  expect_identical(Sys.getenv("PROJR_PROFILE"), "caller-profile")

  config$build$steps <- "flat.R"
  yaml::write_yaml(config, "_projr.yml")
  writeLines('writeLines(readLines("raw/input.txt"), "out/flat.txt")', "flat.R")
  expect_true(projr_build_patch(
    project = producer,
    profile = "production",
    clear_output = "pre",
    msg = "Run inline scripts only"
  ))
  git(
    "add",
    "-f",
    "_projr.yml",
    "flat.R",
    "VERSION",
    ".projr/builds",
    ".projr/manifests"
  )
  git("commit", "-qm", "Complete a build with pipelines disabled")
  flat <- projr_reproduce(
    producer,
    version = "0.1.2",
    destination = "store",
    path = file.path(base, "flat")
  )
  expect_true(flat$exact)
  expect_identical(flat$files$path, "flat.txt")
  expect_false(file.exists(file.path(flat$path, "fit-runs")))
  expect_identical(Sys.getenv("PROJR_PIPELINE"), "caller-pipeline")
  expect_identical(Sys.getenv("PROJR_PROFILE"), "caller-profile")
})

test_that("stage preflight checks overlaps at the proposed production and dev versions", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines("0.0.1", "VERSION")
  writeLines("file.create('ran-script')", "fit.R")
  writeLines("file.create('ran-hook')", "_pre.R")
  configure <- function(input, output) {
    yaml::write_yaml(
      list(
        directories = list(
          `raw-data` = list(path = input),
          output = list(path = output)
        ),
        pipelines = list(
          p = list(
            stages = list(
              fit = list(
                steps = "fit.R",
                raw = "raw-data",
                output = "output"
              )
            )
          )
        ),
        build = list(
          steps = list(list(pipeline = "p")),
          `r-packages` = list(snapshot = FALSE),
          git = FALSE,
          hooks = list(pre = "_pre.R")
        ),
        dev = list(hooks = list(pre = "_pre.R"))
      ),
      "_projr.yml"
    )
  }
  configure("fit-v0.0.2", "fit-@version")
  expect_error(
    projr_build_patch(project = root),
    "Overlapping stage directory paths"
  )
  configure(".projr/staging/v0.0.2/output", "results")
  expect_error(
    projr_build_patch(project = root),
    "Overlapping stage directory paths"
  )
  expect_error(.reproduce_render("v0.0.2"), "Overlapping stage directory paths")
  fs::dir_create(".projr")
  writeLines("### v0.0.1: completed", ".projr/BUILDLOG.md")
  configure("fit-v0.0.1-1", "fit-@version")
  expect_error(
    projr_build_dev(project = root),
    "Overlapping stage directory paths"
  )
  expect_identical(readLines("VERSION"), "0.0.1")
  expect_false(any(file.exists(c("ran-hook", "ran-script"))))
})

test_that("stage file globs follow membership changes made by a build hook", {
  project <- withr::local_tempdir()
  withr::local_dir(project)
  writeLines(
    c(
      "directories: {cache-fit: {path: fit}}",
      "pipelines:",
      "  p:",
      "    stages:",
      "      fit:",
      "        steps: fit.R",
      "        raw: {files: 'helpers/*.R'}",
      "        output: cache-fit",
      "        reuse: true",
      "dev: {steps: [{pipeline: p}], hooks: {pre: _prepare.R}}",
      "build: {git: false, r-packages: {snapshot: false}}"
    ),
    "_projr.yml"
  )
  writeLines('{"R":{"Version":"4.1.0"},"Packages":{}}', "renv.lock")
  writeLines(
    c(
      'if (file.exists("add-helper")) file.create("helpers/extra.R")',
      'if (file.exists("drop-helper")) unlink("helpers/extra.R")'
    ),
    "_prepare.R"
  )
  writeLines(
    c(
      'dir.create("fit", showWarnings = FALSE)',
      'writeLines(list.files("helpers"), "fit/members")'
    ),
    "fit.R"
  )
  dir.create("helpers")
  file.create("helpers/base.R")
  expect_true(projr_build_dev(project = project))
  expect_identical(readLines("fit/members"), "base.R")
  file.create("add-helper")
  expect_true(projr_build_dev(project = project))
  expect_identical(readLines("fit/members"), c("base.R", "extra.R"))
  unlink("add-helper")
  file.create("drop-helper")
  expect_true(projr_build_dev(project = project))
  expect_identical(readLines("fit/members"), "base.R")
})
