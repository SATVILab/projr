test_that("current replay uses edits and local inputs without replacing working files or Git staging", {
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
      "build: {steps: calculate.R, git: false}"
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
      c(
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
    first <- record("1.0.0")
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
        "stopifnot(readLines('helper.txt') == 'untracked', readLines('survey-2025.csv') == 'local')",
        "stopifnot(readLines('VERSION') == 'v1.0.1', !file.exists('out/result'))",
        "stopifnot(!file.exists('cache/entry'), !file.exists('answer.txt'))",
        "writeLines('result', 'answer.txt')",
        "writeLines('result', projr::projr_path_get('output', 'result'))",
        "writeLines('edited', 'site/report')",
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
    local <- projr_reproduce(version = "1.0.0", destination = "reports")
    expect_identical(local$version, "v1.0.0")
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
    expect_false(local$documents$exact)
    expect_identical(local$documents$files$status, "changed")
    expect_identical(snapshot(), before)
    fresh <- projr_reproduce(repo = ".")
    expect_identical(fresh$checkout, "clone")
    expect_identical(fresh$code_commit, last)
    expect_true(fresh$exact)
    expect_identical(snapshot(), before)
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
