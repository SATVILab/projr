test_that("only complete file suffixes generate root ignore rules", {
  skip_if_not(nzchar(Sys.which("git")))
  project <- withr::local_tempdir()
  usethis::with_project(
    project,
    {
      expect_equal(system2("git", c("init", "--quiet")), 0L)
      writeLines("Package: study\nVersion: 0.0.1", "DESCRIPTION")
      writeLines(
        c(
          "directories:",
          "  raw: {path: surveys.csv, ignore: false}",
          "files:",
          "  raw-data: {paths: [surveys.csv.old/input.csv, public.csv], ignore: false}"
        ),
        "_projr.yml"
      )
      dir.create("surveys.csv")
      dir.create("surveys.csv.old")
      scripts <- c(
        "parse.csv.R",
        "parse.csv.gz.R",
        "parse.csv.zip.R",
        "study.pdf.qmd",
        "archive.json.R",
        "analysis.logbook.R",
        "notes.Rmd.R"
      )
      inputs <- c(
        "surveys.csv/input.csv",
        "surveys.csv.old/input.csv",
        "public.csv"
      )
      visible <- c(
        scripts,
        inputs,
        "analysis.Rproj",
        "report.knit.md.old",
        "study.csv.old",
        "analysis.R.old"
      )
      automatic <- c(
        "data.csv",
        "result.knit.md",
        "private.csv.gz",
        "patient.jsonl",
        "survey.csv.zst",
        "input.csv.zip",
        "data.csv.ZIP",
        "study.jsonl.ZST",
        "survey.CSV",
        "patients.tsv.xz",
        "input.json.bz2",
        "model.rds.gz",
        "survey.RData.xz"
      )
      ignored <- c(automatic, "private")
      file.create(c(visible, ignored))
      writeLines(
        c(
          "private",
          "# Start of projr section",
          "/private.csv.gz",
          "/patient.jsonl",
          "/survey.csv.zst",
          "/input.csv.zip",
          "/data.csv.ZIP",
          "/study.jsonl.ZST",
          "/parse.csv.R",
          "/study.csv.old",
          "/surveys.csv.old",
          "# End of projr section"
        ),
        ".gitignore"
      )
      writeLines(
        c(
          "# Start of projr section",
          "^private\\.csv\\.gz$",
          "^study\\.csv\\.old$",
          "# End of projr section"
        ),
        ".Rbuildignore"
      )
      check <- function(paths) {
        processx::run(
          "git",
          c("check-ignore", "--", paths),
          error_on_status = FALSE
        )
      }
      for (i in 1:2) {
        projr_ignore_auto()
        expect_identical(check(visible)$status, 1L)
        expect_setequal(strsplit(check(ignored)$stdout, "\n")[[1L]], ignored)
      }
      rules <- readLines(".Rbuildignore")
      rbuild <- function(path) {
        any(vapply(rules[nzchar(rules)], grepl, logical(1), x = path))
      }
      expect_true(all(vapply(
        c(automatic, scripts[1], "analysis.Rproj"),
        rbuild,
        logical(1)
      )))
      expect_false(any(vapply(
        c(
          inputs,
          "study.pdf.qmd",
          "study.csv.old",
          "analysis.R.old",
          "surveys.csv.old"
        ),
        rbuild,
        logical(1)
      )))
      writeLines("settings: {git: {ignore-undeclared: false}}", "_projr.yml")
      projr_ignore_auto()
      expect_identical(check(c(visible, automatic))$status, 1L)
      expect_identical(check("private")$status, 0L)
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("builds report only newly ignored undeclared files", {
  skip_if(.is_test_cran())
  skip_if_not(nzchar(Sys.which("git")))
  withr::local_envvar(c(
    PROJR_OUTPUT_LEVEL = "std",
    PROJR_LOG_DETAILED = "true"
  ))
  project <- withr::local_tempdir()
  usethis::with_project(
    project,
    {
      expect_equal(system2("git", c("init", "--quiet")), 0L)
      writeLines("original", "tracked.csv")
      processx::run("git", c("add", "tracked.csv"))
      processx::run("git", c("commit", "-qm", "Track input"))
      writeLines("changed", "tracked.csv")
      writeLines(
        c(
          "files:",
          "  raw: {paths: [declared.csv]}",
          "build: {git: false, r-packages: {snapshot: false}}"
        ),
        "_projr.yml"
      )
      writeLines(
        c(
          "manual.csv",
          "# Start of projr section",
          "# End of projr section",
          "!keep.csv"
        ),
        ".gitignore"
      )
      file.create(c(
        "manual.csv",
        "declared.csv",
        "keep.csv",
        "data.csv",
        "results.pdf",
        "report.qmd",
        "report.html",
        "report.knit.md",
        "other.knit.md"
      ))
      check_build <- function(expected = character()) {
        output <- capture_messages(projr_build_dev(
          project = project,
          steps = character()
        ))
        actual <- grep("Keeping .*out of Git", output, value = TRUE)
        expect_identical(
          trimws(sub("^.*Keeping ", "Keeping ", actual)),
          expected
        )
      }
      check_build("Keeping data.csv and results.pdf out of Git.")
      expect_identical(
        processx::run("git", c("diff", "--name-only"))$stdout,
        "tracked.csv\n"
      )
      check_build()
      rules <- readLines(".gitignore")
      index <- which(rules %in% c("/data.csv", "/results.pdf"))
      rules[index] <- rev(rules[index])
      writeLines(rules, ".gitignore")
      file.create("new.csv")
      check_build("Keeping new.csv out of Git.")
      more <- c("a.csv", "b.csv", "c.csv", "d.pdf", "e.pdf", "f.json")
      file.create(more)
      check_build("Keeping 6 new files out of Git (3 CSV, 2 PDF, 1 JSON).")
      logs <- list.files(
        ".projr/logs/dev",
        "\\.qmd$",
        recursive = TRUE,
        full.names = TRUE
      )
      lines <- unlist(lapply(logs, readLines))
      expect_true(any(grepl(paste(more, collapse = ", "), lines, fixed = TRUE)))
      writeLines("settings: {git: {ignore-undeclared: false}}", "_projr.yml")
      file.create("visible.csv")
      check_build()
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("an automatic refresh replaces each changed ignore file once", {
  project <- withr::local_tempdir()
  usethis::with_project(
    project,
    {
      paths <- c(".gitignore", ".Rbuildignore")
      prefix <- charToRaw(
        "\ufeff# manual rules  \r\nprivate\r\n# Start of projr section\r\n"
      )
      suffix <- charToRaw("# End of projr section\r\n# manual tail")
      for (path in paths) {
        writeBin(c(prefix, suffix), path)
      }
      writeLines("Package: study\nVersion: 0.0.1", "DESCRIPTION")
      writeLines("directories: {output: {path: results}}", "_projr.yml")

      move <- fs::file_move
      writes <- character()
      local_mocked_bindings(
        file_move = function(path, new_path) {
          writes <<- c(writes, basename(new_path))
          move(path, new_path)
        },
        .package = "fs"
      )
      bytes <- function() {
        lapply(paths, function(path) readBin(path, "raw", file.size(path)))
      }
      projr_ignore_auto()
      expect_identical(writes, paths)
      original <- bytes()
      for (path in paths) {
        Sys.setFileTime(path, Sys.time() - 60)
      }
      modified <- file.mtime(paths)

      writes <- character()
      projr_ignore_auto()
      expect_identical(writes, character())
      expect_identical(bytes(), original)
      expect_identical(file.mtime(paths), modified)

      file.create(c("data.csv", "table.pdf", "notes.txt"))
      writeLines("directories: {output: {path: updated}}", "_projr.yml")
      projr_ignore_auto()
      expect_identical(writes, paths)
      for (value in bytes()) {
        expect_identical(head(value, length(prefix)), prefix)
        expect_identical(tail(value, length(suffix)), suffix)
        expect_false(grepl("(?<!\\r)\\n", rawToChar(value), perl = TRUE))
      }
      writes <- character()
      writeLines(
        "directories: {output: {path: updated}}\nsettings: {git: {ignore-undeclared: false}}",
        "_projr.yml"
      )
      projr_ignore_auto()
      expect_identical(writes, ".gitignore")
      writes <- character()
      file.create("other.csv")
      projr_ignore_auto()
      expect_identical(writes, ".Rbuildignore")
      writes <- character()
      unlink(c("DESCRIPTION", ".Rbuildignore"))
      projr_ignore_auto()
      expect_identical(writes, character())
      expect_false(file.exists(".Rbuildignore"))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("a filename cannot supply a second rule exposing private files", {
  skip_on_os("windows")
  project <- withr::local_tempdir()
  usethis::with_project(
    project,
    {
      writeLines("build: {git: false}", "_projr.yml")
      writeLines("private.csv", ".gitignore")
      file.create("private.csv", "zz\n!private.csv")
      expect_error(projr_ignore_auto(), "newline")
      expect_identical(readLines(".gitignore"), "private.csv")
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("both build commits keep newly generated root data out of Git", {
  skip_if(.is_test_cran())
  skip_if_not(nzchar(Sys.which("git")))
  withr::local_envvar(c(PROJR_OUTPUT_LEVEL = "std"))
  project <- withr::local_tempdir()
  usethis::with_project(
    project,
    {
      git <- function(...) {
        strsplit(processx::run("git", c(...))$stdout, "\r?\n")[[1L]]
      }
      git("init", "--quiet")
      writeLines("original", "tracked.csv")
      git("add", "tracked.csv")
      git("commit", "-qm", "Track input")
      writeLines(
        c(
          "files:",
          "  output: {paths: ['public-*.csv'], ignore-git: false}",
          "build:",
          "  git: {push: false}",
          "  r-packages: {snapshot: false}",
          "  steps: [analyse.R]",
          "  hooks: {pre: pre.R, post-output: finish.R}"
        ),
        "_projr.yml"
      )
      writeLines(
        c(
          "manual.csv",
          "# Start of projr section",
          "# End of projr section",
          "!keep.csv"
        ),
        ".gitignore"
      )
      writeLines("input", "initial.csv")
      writeLines("writeLines('pre', '.hook.csv')", "pre.R")
      writeLines(
        c(
          "writeLines('changed', 'tracked.csv')",
          "file.create('generated.csv', 'generated.pdf', 'extension.csv.R')",
          "file.create('manual.csv', 'keep.csv', 'report.knit.md')"
        ),
        "analyse.R"
      )
      writeLines("file.create('public-data.csv', 'last.csv')", "finish.R")
      build <- function() {
        output <- capture_messages(projr_build_patch(project = project))
        messages <- grep("Keeping .*out of Git", output, value = TRUE)
        trimws(sub("^.*Keeping ", "Keeping ", messages))
      }
      expect_identical(
        build(),
        c(
          "Keeping initial.csv out of Git.",
          "Keeping .hook.csv out of Git.",
          "Keeping generated.csv, generated.pdf and last.csv out of Git."
        )
      )
      private <- c(
        "initial.csv",
        ".hook.csv",
        "generated.csv",
        "generated.pdf",
        "manual.csv",
        "report.knit.md",
        "last.csv"
      )
      expect_true(all(file.exists(private)))
      expect_setequal(git("check-ignore", "--", private), private)
      expect_length(
        intersect(private, git("ls-tree", "--name-only", "HEAD^")),
        0L
      )
      visible <- c(
        "extension.csv.R",
        "keep.csv",
        "tracked.csv",
        "public-data.csv"
      )
      for (paths in list(
        git("ls-files"),
        git("ls-tree", "--name-only", "HEAD")
      )) {
        expect_length(intersect(private, paths), 0L)
        expect_true(all(visible %in% paths))
      }
      expect_identical(git("show", "HEAD:tracked.csv"), "changed")
      expect_length(build(), 0L)

      cat(
        "settings: {git: {ignore-undeclared: false}}\n",
        file = "_projr.yml",
        append = TRUE
      )
      writeLines("file.create('opt-out.csv')", "pre.R")
      expect_length(build(), 0L)
      expect_true("opt-out.csv" %in% git("ls-tree", "--name-only", "HEAD^"))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("a linked .gitignore cannot silently expose generated data", {
  skip_if(.is_test_cran())
  skip_if_not(nzchar(Sys.which("git")))
  project <- withr::local_tempdir()
  withr::local_dir(project)
  git <- function(...) processx::run("git", c(...))$stdout
  git("init", "--quiet")
  writeLines("manual.csv", "shared-ignore")
  skip_if_not(suppressWarnings(file.symlink("shared-ignore", ".gitignore")))
  writeLines(
    c(
      "build:",
      "  git: {push: false}",
      "  steps: []",
      "  hooks: {pre: pre.R}",
      "  r-packages: {snapshot: false}"
    ),
    "_projr.yml"
  )
  writeLines("writeLines('data', 'private.csv')", "pre.R")
  git("add", "_projr.yml", "pre.R", "shared-ignore")
  git("commit", "-qm", "Initial")
  initial <- git("rev-parse", "HEAD")
  expect_error(
    projr_build_patch(project = project),
    "symbolic link at .gitignore"
  )
  expect_false(file.exists("private.csv"))
  expect_true(fs::link_exists(".gitignore"))
  expect_identical(readLines("shared-ignore"), "manual.csv")

  fs::link_delete(".gitignore")
  writeLines(
    c(
      "unlink('.gitignore')",
      "stopifnot(file.symlink('shared-ignore', '.gitignore'))",
      "writeLines('data', 'private.csv')"
    ),
    "pre.R"
  )
  expect_error(
    projr_build_patch(project = project),
    "symbolic link at .gitignore"
  )
  fs::link_delete(".gitignore")
  expect_true(file.exists("private.csv"))
  expect_identical(git("rev-parse", "HEAD"), initial)
  expect_identical(git("ls-files", "--", "private.csv"), "")
  expect_identical(readLines("shared-ignore"), "manual.csv")
})

test_that("Git ignore updates reject bare CR and preserve the original bytes", {
  skip_if_not(nzchar(Sys.which("git")))
  project <- withr::local_tempdir()
  usethis::with_project(project, force = TRUE, quiet = TRUE, {
    processx::run("git", c("init", "--quiet"))
    writeLines("directories: {output: {path: _output}}", "_projr.yml")
    file.create("result.csv")
    path <- ".gitignore"
    bytes <- function() readBin(path, "raw", file.size(path))
    for (text in c(
      "# local\rscratch/\r",
      "# local\r\nscratch/\rkeep/\n",
      "# local\nlast\r"
    )) {
      original <- charToRaw(text)
      writeBin(original, path)
      expect_error(projr_ignore_auto(), "bare CR.*LF or CRLF")
      expect_identical(bytes(), original)
    }
    for (eol in c("\n", "\r\n")) {
      writeBin(charToRaw(paste0("# local", eol, "scratch/", eol)), path)
      projr_ignore_auto()
      result <- processx::run(
        "git",
        c("check-ignore", "-v", "--", "result.csv")
      )
      expect_match(result$stdout, ".gitignore:", fixed = TRUE)
      original <- bytes()
      projr_ignore_auto()
      expect_identical(bytes(), original)
    }
  })
})
