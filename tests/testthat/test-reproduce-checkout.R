test_that("a fresh clone selects a recorded build and its code on the requested branch", {
  skip_if(!nzchar(Sys.which("git")))
  sandbox <- withr::local_tempdir()
  producer <- file.path(sandbox, "producer")
  upstream <- file.path(sandbox, "upstream.git")
  git <- function(...) {
    .git_run_write(c(...), stdout = TRUE, stderr = TRUE)
  }
  git("init", "--quiet", "-b", "analysis", producer)
  config <- withr::local_tempfile()
  withr::local_envvar(c(
    GIT_AUTHOR_NAME = "projr test",
    GIT_COMMITTER_NAME = "projr test",
    GIT_AUTHOR_EMAIL = "fixture@example.org",
    GIT_COMMITTER_EMAIL = "fixture@example.org",
    GIT_ALLOW_PROTOCOL = "file",
    GIT_CONFIG_GLOBAL = config
  ))
  usethis::with_project(
    producer,
    {
      save <- function(subject) {
        git("add", "-A")
        git("commit", "--quiet", "-m", subject)
        git("rev-parse", "HEAD")
      }
      legacy <- function(version, path) {
        writeLines(
          c(
            "# BUILDLOG",
            paste0("## v", version, ": Analysis"),
            if (file.exists(path)) readLines(path)[-1L]
          ),
          path
        )
      }
      record <- function(version, message = "Analysis") {
        jsonlite::write_json(
          list(version = version, message = message),
          paste0(".projr/builds/", version, ".json"),
          auto_unbox = TRUE
        )
      }
      writeLines("build: {git: false}", "_projr.yml")
      writeLines("print(1)", "analysis.R")
      writeLines("v0.0.1", "VERSION")
      before <- save("Snapshot pre-build")
      # Old projects kept this log at the root.
      legacy("0.0.1", "BUILDLOG.md")
      first <- save("Build v0.0.1: analysis")
      writeLines("print(2)", "analysis.R")
      writeLines("v0.0.2", "VERSION")
      before_second <- save("Snapshot pre-build")
      dir.create(".projr")
      expect_true(file.rename("BUILDLOG.md", ".projr/BUILDLOG.md"))
      legacy("0.0.2", ".projr/BUILDLOG.md")
      second <- save("Build v0.0.2: analysis")
      writeLines("print(3)", "analysis.R")
      tip <- save("Edit analysis after publishing")
      git("checkout", "-q", "-b", "feature/extra", first)
      writeLines("print('extra')", "analysis.R")
      other <- save("Edit feature code")
      git("checkout", "-q", "-b", "side", tip)
      writeLines("release notes", "notes.txt")
      save("Add release notes")
      git("checkout", "-q", "-b", "integration", tip)
      git("merge", "--no-ff", "--no-commit", "side")
      dir.create(".projr/legacy")
      expect_true(file.rename(
        ".projr/BUILDLOG.md",
        ".projr/legacy/BUILDLOG.md"
      ))
      dir.create(".projr/builds")
      writeLines("v0.9.0", "VERSION")
      record("v0.9.0")
      merged <- save("Record build in the merge")
      writeLines("v0.10.0", "VERSION")
      record("v0.10.0")
      newest <- save("Record build v0.10.0")
      git("checkout", "-q", "-b", "competing", merged)
      writeLines("v0.10.0", "VERSION")
      writeLines("print('competing code')", "analysis.R")
      record("v0.10.0", "Competing analysis")
      save("Record a competing v0.10.0")
      git("merge", "--quiet", "--no-ff", "-X", "theirs", "integration")
      git("checkout", "-q", "-b", "removed")
      unlink(c(".projr/builds/v0.9.0.json", ".projr/builds/v0.10.0.json"))
      save("Remove both a unique and a disputed record")
      git("checkout", "-q", "-b", "repeated")
      record("v0.9.0")
      save("Restore identical record")
      unlink(".projr/builds/v0.9.0.json")
      save("Remove identical record again")
      git("checkout", "-q", "analysis")
      git("clone", "--quiet", "--bare", "--", producer, upstream)
      git(
        "config",
        "--file",
        config,
        paste0("url.", upstream, ".insteadOf"),
        "https://github.com/fixture/analysis.git"
      )

      reproduce <- function(
        ...,
        repo = upstream,
        path = tempfile(tmpdir = sandbox)
      ) {
        .reproduce_checkout(repo, ..., path = path)
      }
      empty <- file.path(sandbox, "fresh checkout")
      dir.create(empty)
      latest <- reproduce(path = empty)
      expect_identical(latest$version, "v0.0.2")
      expect_identical(latest$branch, "analysis")
      expect_identical(latest$build_commit, second)
      expect_identical(latest$code_commit, second)
      expect_identical(git("-C", empty, "rev-parse", "HEAD"), second)
      expect_identical(readLines(file.path(empty, "analysis.R")), "print(2)")
      expect_identical(reproduce(version = "0.0.1")$build_commit, first)
      expect_identical(
        reproduce(commit = substr(before_second, 1, 10))$code_commit,
        first
      )
      expect_identical(reproduce(commit = second)$build_commit, second)

      mixed <- reproduce(commit = tip, version = "v0.0.1")
      expect_identical(mixed$build_commit, first)
      expect_identical(mixed$code_commit, tip)
      expect_identical(
        readLines(file.path(mixed$path, "analysis.R")),
        "print(3)"
      )
      expect_identical(
        reproduce(commit = first, version = "0.0.2")$build_commit,
        second
      )
      expect_identical(
        reproduce(repo = "fixture/analysis@feature/extra")$build_commit,
        first
      )
      latest <- reproduce(branch = "integration")
      expect_identical(latest$version, "v0.10.0")
      expect_identical(latest$build_commit, newest)
      resolved <- reproduce(branch = "competing", version = "0.10.0")
      expect_identical(resolved$build_commit, newest)
      expect_identical(resolved$code_commit, newest)
      expect_identical(
        readLines(file.path(resolved$path, "analysis.R")),
        "print(3)"
      )
      expect_error(
        reproduce(branch = "removed", version = "0.10.0"),
        "Ambiguous.*v0.10.0"
      )
      for (branch in c("removed", "repeated")) {
        expect_identical(
          reproduce(branch = branch, version = "0.9.0")$build_commit,
          merged
        )
      }
      expect_identical(
        reproduce(branch = "integration", version = "0.9.0")$build_commit,
        merged
      )
      expect_identical(
        reproduce(branch = "integration", commit = merged)$build_commit,
        merged
      )
      expect_identical(
        reproduce(branch = "integration", version = "0.0.2")$build_commit,
        second
      )
      expect_error(reproduce(commit = before), "No completed build")
      expect_error(reproduce(version = "0.1.0"), "No completed build")
      expect_error(reproduce(commit = other), "outside branch")
      expect_error(reproduce(commit = "deadbeef"), "failed")
      expect_error(
        reproduce(repo = "fixture/analysis@feature/extra", branch = "analysis"),
        "disagree"
      )
      expect_error(reproduce(path = producer), "new or empty")
      withr::with_envvar(
        c(GIT_DIR = file.path(producer, ".git"), GIT_WORK_TREE = producer),
        {
          copy <- local({
            previous <- .reproduce_git_environment()
            on.exit(.set_envvar(previous))
            expect_identical(Sys.getenv("GIT_ALLOW_PROTOCOL"), "file")
            expect_identical(Sys.getenv("GIT_CONFIG_GLOBAL"), config)
            reproduce(version = "0.0.1")
          })
          expect_identical(copy$code_commit, first)
          expect_identical(Sys.getenv("GIT_DIR"), file.path(producer, ".git"))
          expect_identical(Sys.getenv("GIT_WORK_TREE"), producer)
        }
      )
      expect_identical(git("rev-parse", "HEAD"), tip)
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that("a build logged at the next pre-build uses its own earlier code", {
  skip_if(!nzchar(Sys.which("git")))
  root <- withr::local_tempdir()
  source <- file.path(root, "source")
  git <- function(...) {
    .git_run_write(c(...), stdout = TRUE, stderr = TRUE)
  }
  git("init", "--quiet", "-b", "main", source)
  withr::local_envvar(c(
    GIT_AUTHOR_NAME = "projr test",
    GIT_COMMITTER_NAME = "projr test",
    GIT_AUTHOR_EMAIL = "fixture@example.org",
    GIT_COMMITTER_EMAIL = "fixture@example.org"
  ))
  usethis::with_project(
    source,
    {
      writeLines("build: {git: false}", "_projr.yml")
      writeLines("v1.0.0", "VERSION")
      writeLines("first", "input.R")
      git("add", "-A")
      git("commit", "-qm", "Snapshot pre-build")
      code <- git("rev-parse", "HEAD")
      writeLines("next", "input.R")
      writeLines("v1.1.0", "VERSION")
      dir.create(".projr")
      writeLines(
        c("# BUILDLOG", "## v1.0.0: First analysis"),
        ".projr/BUILDLOG.md"
      )
      git("add", "-A")
      git("commit", "-qm", "Snapshot pre-build")
      baseline <- git("rev-parse", "HEAD")
      checkout <- .reproduce_checkout(".", path = file.path(root, "copy"))
      expect_identical(checkout$version, "v1.0.0")
      expect_identical(checkout$build_commit, baseline)
      expect_identical(checkout$code_commit, code)
      expect_identical(readLines(file.path(checkout$path, "input.R")), "first")

      # This older build appears with no corresponding pre-build code snapshot.
      writeLines(
        c(
          "# BUILDLOG",
          "## v1.2.0: Imported analysis",
          "## v1.0.0: First analysis"
        ),
        ".projr/BUILDLOG.md"
      )
      git("add", "-A")
      git("commit", "-qm", "Snapshot pre-build")
      expect_error(
        .reproduce_checkout(".", path = file.path(root, "missing")),
        "Supply commit and version"
      )
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that("legacy builds ignore fenced examples and retain the real entry", {
  skip_if(!nzchar(Sys.which("git")))
  project <- .test_setup_project(git = TRUE)
  usethis::with_project(project, {
    run <- function(...) .git_run_write(c(...), stdout = TRUE, stderr = TRUE)
    path <- "BUILDLOG.md"
    real <- "#### v1.2.3: Completed"
    example <- c("  ````markdown", real, "```", "## v9.9.9: Example", "`````")
    writeLines(example, path)
    run("add", path)
    run("commit", "-qm", "Quote an example")
    writeLines(
      c(
        example,
        real,
        "~~~md",
        "## v9.9.8: Example",
        "~~~~",
        "- `projr` profile: research",
        "## v1.0.0: Earlier",
        "```",
        "## v9.9.7: Unclosed"
      ),
      path
    )
    run("commit", "-qm", "Record build", "--", path)
    expect_identical(.buildlog_legacy_versions(path), c("v1.2.3", "v1.0.0"))
    expect_identical(
      .get_build_record(readLines(path), "v1.2.3")$profile,
      "research"
    )
    expect_null(.reproduce_legacy_build(run, "HEAD", "v9.9.9"))
    reads <- 0L
    count_reads <- function(command, ...) {
      if (command == "show") {
        reads <<- reads + 1L
      }
      run(command, ...)
    }
    expect_null(.reproduce_legacy_build(count_reads, "HEAD", "v99.0.0"))
    expect_identical(reads, 1L)
    expect_identical(
      .reproduce_legacy_build(run, "HEAD", NULL),
      list(version = "v1.2.3", commit = run("rev-parse", "HEAD"))
    )
    expect_identical(
      .reproduce_legacy_build(run, "HEAD", "v1.0.0")$version,
      "v1.0.0"
    )

    # Only the fences change when an example becomes a real build.
    lines <- readLines(path)
    writeLines(lines[!lines %in% c("~~~md", "~~~~")], path)
    run("commit", "-qm", "Remove fences", "--", path)
    unfenced <- run("rev-parse", "HEAD")
    writeLines(lines, path)
    run("commit", "-qm", "Restore fences", "--", path)
    expect_identical(
      .reproduce_legacy_build(run, "HEAD", "v9.9.8")$commit,
      unfenced
    )
  })
})

test_that("a deleted legacy build can have been exposed by a list edit alone", {
  skip_if(!nzchar(Sys.which("git")))
  project <- .test_setup_project(git = TRUE)
  usethis::with_project(project, {
    run <- function(...) .git_run_write(c(...), stdout = TRUE, stderr = TRUE)
    save <- function(lines) {
      writeLines(lines, "BUILDLOG.md")
      run("add", "BUILDLOG.md")
      run("commit", "-qm", "Update log")
      run("rev-parse", "HEAD")
    }
    select <- function() .reproduce_legacy_build(run, "HEAD", "v1.0.0")
    lines <- c("", "  ```md", "## v1.0.0: Build", "")
    save(c("Example", lines))
    expect_null(select())
    build <- save(c("- Example", lines))
    expect_identical(select()$commit, build)
    save("## v2.0.0: New")
    expect_identical(select()$commit, build)
  })
})
