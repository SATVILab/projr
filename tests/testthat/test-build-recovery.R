.test_recovery_project <- function(env = parent.frame()) {
  project <- normalizePath(
    withr::local_tempdir(.local_envir = env),
    winslash = "/"
  )
  withr::local_dir(project, .local_envir = env)
  yaml::write_yaml(
    list(
      directories = list(
        output = list(path = "_output"),
        docs = list(path = "docs")
      ),
      build = list(
        git = FALSE,
        "clear-output" = "pre",
        steps = list("analysis.R")
      )
    ),
    "_projr.yml"
  )
  writeLines("0.0.1", "VERSION")
  writeLines(
    'writeLines("new", projr::projr_path_get("output", "new.txt"))',
    "analysis.R"
  )
  fs::dir_create("_output")
  writeLines("old", file.path("_output", "old.txt"))
  .build_project_approve(project)
  project
}

test_that("a failure after outputs are copied restores them and the version", {
  project <- .test_recovery_project()
  # The documentation step (renv, roxygen, README) runs after outputs are
  # copied into place and before the post-build commit.
  local_mocked_bindings(.build_post_document = function(...) {
    stop("documentation failed")
  })

  expect_error(
    projr_build_patch(msg = "Fails", project = project),
    "documentation failed"
  )
  # Outputs were cleared and rewritten; both are undone.
  expect_identical(list.files("_output"), "old.txt")
  expect_identical(readLines(file.path("_output", "old.txt")), "old")
  expect_identical(projr_version_get(), "0.0.1")
  # A docs folder the build created is removed, and no snapshot is left.
  expect_false(dir.exists("docs"))
  expect_false(dir.exists(".projr/recovery"))
})

.test_rollback_fetched_inputs <- function(layout) {
  project <- .test_recovery_project()
  producer <- withr::local_tempdir()
  dev <- file.path(producer, ".projr/staging", "v0.0.0-1", "output")
  fs::dir_create(dev)
  yaml::write_yaml(
    list(directories = list(output = list(path = "results"))),
    file.path(producer, "_projr.yml")
  )
  writeLines("old input", file.path(dev, "raw.txt"))

  existing <- layout == "existing output"
  raw <- "_raw"
  sibling <- "_output/nested/report.txt"
  if (!existing) {
    unlink("_output", recursive = TRUE)
  }
  if (existing) {
    fs::dir_create(dirname(sibling))
    writeLines("old report", sibling)
  }
  config <- yaml::read_yaml("_projr.yml")
  config$directories$`raw-data` <- list(path = raw)
  config$remotes <- list(
    project = list(
      research = list(
        path = producer,
        stage = "dev"
      )
    )
  )
  config$build$source <- list(
    research = list(
      cue = "if-change",
      content = list(`raw-data` = "output")
    )
  )
  config$build$`clear-output` <- "never"
  config$build$hooks <- list(`post-output` = "fail.R")
  yaml::write_yaml(config, "_projr.yml")
  writeLines(
    c(
      sprintf(
        'dir.create("%s", recursive = TRUE, showWarnings = FALSE)',
        dirname(sibling)
      ),
      sprintf('writeLines("failed report", "%s")', sibling),
      'stopifnot(!"raw.txt" %in% basename(list.files(".projr/recovery", recursive = TRUE)))',
      'stop("failed after fetching inputs")'
    ),
    "fail.R"
  )
  if (existing) {
    expect_true(projr_source())
    expect_identical(readLines(file.path(raw, "raw.txt")), "old input")
  }

  writeLines("new input", file.path(dev, "raw.txt"))
  expect_error(
    projr_build_patch(msg = "Fails", project = project),
    "failed after fetching inputs"
  )
  expect_identical(projr_version_get(), "0.0.1")
  if (existing) {
    expect_identical(readLines(sibling), "old report")
  } else {
    expect_false(file.exists(sibling))
  }
  expect_identical(readLines(file.path(raw, "raw.txt")), "new input")
  expect_identical(
    .source_record_read("raw-data")$files,
    .source_dir_snapshot(raw)$files
  )
  expect_false(dir.exists(".projr/recovery"))

  config$build$hooks <- NULL
  yaml::write_yaml(config, "_projr.yml")
  expect_true(projr_build_patch(msg = "Retry", project = project))
  expect_identical(projr_version_get(), "0.0.2")
  expect_identical(readLines(file.path(raw, "raw.txt")), "new input")
  expect_identical(readLines("_output/new.txt"), "new")
}

test_that("rollback preserves fetched raw inputs with existing output", {
  .test_rollback_fetched_inputs("existing output")
})

test_that("rollback preserves fetched raw inputs with new output", {
  .test_rollback_fetched_inputs("new output")
})

test_that("rollback keeps fetch records for both versioned raw paths", {
  project <- .test_recovery_project()
  producer <- withr::local_tempdir()
  dev <- file.path(producer, ".projr/staging", "v0.0.0-1", "output")
  fs::dir_create(dev)
  yaml::write_yaml(
    list(directories = list(output = list(path = "results"))),
    file.path(producer, "_projr.yml")
  )
  input <- file.path(dev, "raw.txt")
  writeLines("old input", input)

  config <- yaml::read_yaml("_projr.yml")
  old <- "_raw/v0.0.1/raw.txt"
  pending <- "_raw/v0.0.2/raw.txt"
  config$directories$`raw-data` <- list(path = dirname(old))
  config$remotes <- list(
    project = list(research = list(path = producer, stage = "dev"))
  )
  config$build$source <- list(
    research = list(cue = "if-change", content = list(`raw-data` = "output"))
  )
  config$build$`clear-output` <- "never"
  config$build$hooks <- list(`post-output` = "fail.R")
  yaml::write_yaml(config, "_projr.yml")
  writeLines('stop("failed after fetching versioned inputs")', "fail.R")
  expect_true(projr_source())
  expect_identical(readLines(old), "old input")
  legacy <- .source_record_read("raw-data")
  legacy_path <- .source_record_path("raw-data")
  legacy_bytes <- .pub_file_bytes(legacy_path)
  config$directories$`raw-data`$path <- "_raw/@version"
  yaml::write_yaml(config, "_projr.yml")

  writeLines("failed build input", input)
  expect_error(
    projr_build_patch(msg = "Fails", project = project),
    "failed after fetching versioned inputs"
  )
  expect_identical(projr_version_get(), "0.0.1")
  expect_identical(readLines(old), "old input")
  expect_identical(readLines(pending), "failed build input")
  expect_identical(.source_record_read("raw-data"), legacy)
  expect_identical(.pub_file_bytes(legacy_path), legacy_bytes)

  writeLines("new input", input)
  expect_true(projr_source())
  expect_identical(readLines(old), "new input")
  config$build$hooks <- NULL
  yaml::write_yaml(config, "_projr.yml")
  expect_true(projr_build_patch(msg = "Retry", project = project))
  expect_identical(projr_version_get(), "0.0.2")
  expect_identical(readLines(pending), "new input")
})

test_that("a post hook failure keeps the completed build with commits disabled", {
  project <- .test_recovery_project()
  config <- yaml::read_yaml("_projr.yml")
  config$build$hooks <- list(post = "fail.R")
  yaml::write_yaml(config, "_projr.yml")
  writeLines('stop("hook failed")', "fail.R")
  expect_error(
    projr_build_patch(msg = "Fails late", project = project),
    "hook failed"
  )
  expect_identical(list.files("_output"), "new.txt")
  expect_false(dir.exists(".projr/recovery"))
})

test_that("a publication failure keeps the build with commits disabled", {
  project <- .test_recovery_project()
  local_mocked_bindings(.build_post_send_dest = function(...) {
    stop("publication failed")
  })
  expect_error(projr_build_patch(project = project), "publication failed")
  expect_identical(projr_version_get(), "0.0.2")
  expect_identical(.buildlog_last_version(), "v0.0.2")
  expect_identical(list.files("_output"), "new.txt")
  expect_false(dir.exists(".projr/recovery"))
})

test_that("a failing script restores the cleared outputs", {
  project <- .test_recovery_project()
  writeLines('stop("script failed")', "analysis.R")
  expect_error(projr_build_patch(msg = "Fails", project = project))
  expect_identical(list.files("_output"), "old.txt")
  expect_identical(projr_version_get(), "0.0.1")
  expect_false(dir.exists(".projr/recovery"))
})

test_that("a successful build leaves its new outputs and no snapshot", {
  project <- .test_recovery_project()
  projr_build_patch(msg = "Works", project = project)
  expect_identical(list.files("_output"), "new.txt")
  expect_identical(projr_version_get(), "0.0.2")
  expect_false(dir.exists(".projr/recovery"))
})

test_that("a build nested in another does not restore its snapshot", {
  project <- .test_recovery_project()
  withr::local_envvar(PROJR_BUILD_UUID = "outer")
  .build_recovery_start()
  withr::with_envvar(
    c(PROJR_BUILD_UUID = "inner"),
    expect_false(.build_recovery_restore())
  )
  expect_true(.build_recovery_restore())
  expect_false(dir.exists(".projr/recovery"))
})

test_that("a failed post-build commit restores managed files", {
  project <- .test_recovery_project()
  log <- charToRaw("# BUILDLOG\r\n\r\n## v0.0.1: Old build")
  changes <- charToRaw("Earlier notes\r\n")
  writeBin(log, "BUILDLOG.md")
  writeBin(changes, "CHANGELOG.md")
  local_mocked_bindings(.build_post_commit_git = function(...) {
    expect_true(file.exists(".projr/builds/v0.0.2.json"))
    expect_identical(.pub_file_bytes(".projr/legacy/BUILDLOG.md"), log)
    expect_identical(.pub_file_bytes(".projr/legacy/CHANGELOG.md"), changes)
    stop("commit failed")
  })
  expect_error(
    projr_build_patch(msg = "Commit", project = project),
    "commit failed"
  )
  expect_identical(projr_version_get(), "0.0.1")
  expect_identical(list.files("_output"), "old.txt")
  expect_identical(.pub_file_bytes("BUILDLOG.md"), log)
  expect_identical(.pub_file_bytes("CHANGELOG.md"), changes)
  expect_false(dir.exists(".projr/builds"))
  expect_false(dir.exists(".projr/legacy"))
  expect_false(dir.exists(".projr/recovery"))
})

test_that("production archives the old history before README rendering", {
  project <- .test_recovery_project()
  fs::dir_create(".projr")
  log <- c("# BUILDLOG", "", "## v0.0.1: Old build")
  writeLines(log, ".projr/BUILDLOG.md")
  writeLines("Earlier notes", "CHANGELOG.md")
  expect_true(projr_build_dev(project = project))
  expect_identical(readLines(".projr/BUILDLOG.md"), log)
  expect_identical(readLines("CHANGELOG.md"), "Earlier notes")
  expect_false(dir.exists(".projr/legacy"))
  expect_false(dir.exists(".projr/builds"))

  local_mocked_bindings(.build_readme_rmd_render = function(...) {
    version <- .version_get_v()
    expect_identical(projr_buildlog()$version, version)
    expect_true(version %in% .manifest_store_index()$version)
    expect_match(paste(readLines("CHANGELOG.md"), collapse = "\n"), version)
    expect_true(any(grepl(
      ".projr/legacy/CHANGELOG.md",
      readLines("CHANGELOG.md"),
      fixed = TRUE
    )))
  })
  expect_true(projr_build_patch("A new build", project = project))
  expect_identical(readLines(".projr/legacy/BUILDLOG.md"), log)
  expect_false(file.exists(".projr/BUILDLOG.md"))
  record <- .pub_file_bytes(".projr/builds/v0.0.2.json")
  expect_true(projr_build_patch("Another build", project = project))
  expect_identical(readLines(".projr/legacy/CHANGELOG.md"), "Earlier notes")
  expect_identical(.pub_file_bytes(".projr/builds/v0.0.2.json"), record)
})

.test_rejected_build_commit <- function(add_untracked) {
  skip_if(Sys.which("git") == "")
  withr::local_envvar(PROJR_GIT_USE_GERT = "false")
  project <- .test_recovery_project()
  git <- function(...) trimws(processx::run("git", c(...))$stdout)
  git("init")
  git("config", "--local", "user.name", "projr test")
  git("config", "--local", "user.email", "projr@example.org")
  git("config", "--local", "core.hooksPath", ".git/hooks")
  config <- yaml::read_yaml("_projr.yml")
  config$directories$output$`ignore-git` <- FALSE
  config$build$git <- list(
    commit = TRUE,
    push = FALSE,
    `add-untracked` = add_untracked
  )
  yaml::write_yaml(config, "_projr.yml")
  writeLines("## v0.0.1: Old build", "BUILDLOG.md")
  writeLines("Earlier notes", "CHANGELOG.md")
  writeLines("original", "notes.txt")
  writeLines("original", "_output/report.txt")
  cat(
    'writeLines("staged by the analysis", "notes.txt")\n',
    'processx::run("git", c("add", "notes.txt"))\n',
    'writeLines("unstaged", "notes.txt")\n',
    'writeLines("updated", projr::projr_path_get("output", "report.txt"))\n',
    file = "analysis.R",
    append = TRUE
  )
  git(
    "add",
    "_projr.yml",
    "analysis.R",
    "VERSION",
    "BUILDLOG.md",
    "CHANGELOG.md",
    "notes.txt",
    "_output"
  )
  git("commit", "-m", "Initial")
  writeLines("pre-build edit", "_output/report.txt")
  hook <- file.path(".git", "hooks", "pre-commit")
  writeLines(
    c(
      "#!/bin/sh",
      'if test -n "$(git diff --cached --name-only -- .projr/builds)"; then',
      "  git diff --cached --name-status -- _output > .git/rejected",
      "  echo later > later.txt",
      "  git add later.txt",
      "  exit 1",
      "fi"
    ),
    hook
  )
  Sys.chmod(hook, "0755")
  indexed_history <- function() {
    git(
      "ls-files",
      "--stage",
      "--",
      "BUILDLOG.md",
      "CHANGELOG.md",
      ".projr/builds",
      ".projr/legacy"
    )
  }
  before <- indexed_history()
  expect_error(
    projr_build_patch("Rejected", project = project),
    "git commit failed"
  )
  expect_identical(indexed_history(), before)
  expect_identical(git("log", "-1", "--format=%s"), "Snapshot pre-build")
  expect_setequal(
    readLines(".git/rejected"),
    c(
      "M\t_output/report.txt",
      "D\t_output/old.txt",
      if (add_untracked) "A\t_output/new.txt"
    )
  )
  expect_identical(
    git("diff", "--cached", "--name-only"),
    "later.txt\nnotes.txt"
  )
  expect_identical(git("show", ":notes.txt"), "staged by the analysis")
  expect_identical(readLines("notes.txt"), "unstaged")
  expect_identical(readLines("VERSION"), "0.0.1")
  expect_identical(readLines("_output/report.txt"), "pre-build edit")
  expect_identical(readLines("_output/old.txt"), "old")
  expect_false(file.exists("_output/new.txt"))
  expect_false(dir.exists(".projr/recovery"))
  expect_identical(readLines("BUILDLOG.md"), "## v0.0.1: Old build")
  expect_identical(readLines("CHANGELOG.md"), "Earlier notes")
  expect_false(dir.exists(".projr/builds"))
  expect_false(dir.exists(".projr/legacy"))
}

test_that("a rejected Git commit restores staging separately from the working tree", {
  .test_rejected_build_commit(TRUE)
})

test_that("a rejected tracked-only commit preserves partially staged edits", {
  .test_rejected_build_commit(FALSE)
})

test_that("an index edited after staging blocks only the changed entry", {
  skip_if(Sys.which("git") == "")
  project <- .test_recovery_project()
  git <- function(...) trimws(processx::run("git", c(...))$stdout)
  git("init")
  git("add", "VERSION")
  .build_recovery_start(project, version = "0.0.2")
  staged <- .build_recovery_git_index("post")
  writeLines("0.0.2", "VERSION")
  writeLines("failed build", "notes.txt")
  git("add", "VERSION", "notes.txt")
  staged()
  writeLines("edited later", "notes.txt")
  git("add", "notes.txt")
  expect_message(
    expect_false(.build_recovery_restore()),
    "Git staging.*notes.txt"
  )
  expect_identical(git("show", ":VERSION"), "0.0.1")
  expect_identical(readLines("VERSION"), "0.0.1")
  expect_identical(git("show", ":notes.txt"), "edited later")
  expect_length(
    list.files(".projr/recovery", "post-index.rds", recursive = TRUE),
    1L
  )
})

test_that("intent to add stops staging before it can turn into an empty file", {
  skip_if(Sys.which("git") == "")
  project <- .test_recovery_project()
  git <- function(...) processx::run("git", c(...))$stdout
  git("init")
  config <- yaml::read_yaml("_projr.yml")
  config$build$git <- list(commit = TRUE, push = FALSE)
  config$build$hooks <- list(pre = "pre.R")
  yaml::write_yaml(config, "_projr.yml")
  writeLines('writeLines("ran", "marker")', "pre.R")
  writeLines("draft", "draft.txt")
  git("add", "-N", "draft.txt")
  expect_error(projr_build_patch(project = project), "intent to add.*draft.txt")
  expect_false(file.exists("marker"))
  before <- git("status", "--porcelain")
  .build_recovery_start(project)
  expect_error(.build_recovery_git_index("pre"), "intent to add.*draft.txt")
  expect_true(.build_recovery_restore())
  expect_identical(git("diff", "--cached", "--name-only"), "")
  expect_identical(git("status", "--porcelain"), before)

  git("add", "draft.txt")
  git(
    "-c",
    "user.name=projr test",
    "-c",
    "user.email=projr@example.org",
    "commit",
    "-m",
    "Track draft"
  )
  git("rm", "--cached", "draft.txt")
  git("add", "-N", "draft.txt")
  expect_error(.git_index_check_intent(), "draft.txt")
})

test_that("restoring staging never displaces a later file or its parent", {
  skip_if(Sys.which("git") == "")
  project <- .test_recovery_project()
  git <- function(...) trimws(processx::run("git", c(...))$stdout)
  git("init")
  dir.create("a")
  writeLines("before", "a/file")
  writeLines("before", "b")
  git("add", "a", "b", "VERSION")
  .build_recovery_start(project)
  staged <- .build_recovery_git_index("post")
  unlink(c("a", "b"), recursive = TRUE)
  writeLines("0.0.2", "VERSION")
  git("add", "--update")
  file.create("empty")
  git("add", "empty")
  staged()
  git("rm", "--cached", "empty")
  git("add", "-N", "empty")
  dir.create("b")
  writeLines("later", "b/file")
  writeLines("later", "a")
  git("add", "a", "b")
  expect_message(
    expect_false(.build_recovery_restore()),
    "Git staging.*a/file.*b"
  )
  expect_identical(git("show", ":a"), "later")
  expect_identical(git("show", ":b/file"), "later")
  expect_identical(.git_index_intent(), "empty")
  expect_identical(git("show", ":VERSION"), "0.0.1")
  expect_true(dir.exists(".projr/recovery"))
})

test_that("gert without Git restores an unchanged index and protects later staging", {
  skip_if_not_installed("gert")
  project <- .test_recovery_project()
  withr::local_envvar(c(
    PATH = withr::local_tempdir(),
    PROJR_GIT_USE_GERT = "TRUE"
  ))
  gert::git_init()
  gert::git_add("VERSION")
  index <- ".git/index"
  before <- .pub_file_bytes(index)
  .build_recovery_start(project)
  staged <- .build_recovery_git_index("post")
  writeLines("0.0.2", "VERSION")
  gert::git_add("VERSION")
  staged()
  expect_false(identical(.pub_file_bytes(index), before))
  expect_true(.build_recovery_restore())
  expect_identical(.pub_file_bytes(index), before)

  .build_recovery_start(project)
  staged <- .build_recovery_git_index("post")
  writeLines("0.0.2", "VERSION")
  gert::git_add("VERSION")
  staged()
  writeLines("edit", "notes.txt")
  gert::git_add("notes.txt")
  later <- .pub_file_bytes(index)
  expect_message(expect_false(.build_recovery_restore()), "Inspect Git staging")
  expect_identical(.pub_file_bytes(index), later)
  expect_false(file.exists(".git/index.lock"))
  expect_identical(readLines("VERSION"), "0.0.1")
  expect_true(dir.exists(".projr/recovery"))
})

test_that("a replacement metadata link blocks only its own rollback", {
  skip_on_os("windows")
  project <- .test_recovery_project()
  writeLines("before", "CITATION.cff")
  writeLines("untouched", "sentinel")
  local_mocked_bindings(.build_post_commit_git = function(...) {
    unlink("CITATION.cff")
    fs::link_create("sentinel", "CITATION.cff")
    writeLines("failed", "codemeta.json")
    stop("commit failed")
  })

  expect_message(
    expect_error(projr_build_patch(project = project), "commit failed"),
    "CITATION.cff.*link"
  )
  expect_true(fs::link_exists("CITATION.cff"))
  expect_identical(readLines("sentinel"), "untouched")
  expect_false(file.exists("codemeta.json"))
  expect_identical(projr_version_get(), "0.0.1")
  expect_identical(list.files("_output"), "old.txt")
  expect_length(
    list.files(".projr/recovery", pattern = "state.rds", recursive = TRUE),
    1L
  )
})

test_that("rollback removes new files and empty directories but preserves unexpected contents", {
  project <- .test_recovery_project()
  .build_recovery_start(project, version = "0.0.2")
  writeLines("new", "CITATION.cff")
  dir.create("codemeta.json")
  expect_true(.build_recovery_restore())
  expect_false(file.exists("CITATION.cff"))
  expect_false(file.exists("codemeta.json"))
  expect_false(dir.exists(".projr/recovery"))

  .build_recovery_start(project, version = "0.0.2")
  dir.create("CITATION.cff")
  writeLines("unexpected", "CITATION.cff/keep.txt")
  writeLines("new", "codemeta.json")
  expect_message(
    expect_false(.build_recovery_restore()),
    "CITATION.cff.*directory"
  )
  expect_identical(readLines("CITATION.cff/keep.txt"), "unexpected")
  expect_false(file.exists("codemeta.json"))
  expect_true(dir.exists(".projr/recovery"))
})

test_that("a damaged backup leaves its destination untouched", {
  project <- .test_recovery_project()
  config <- yaml::read_yaml("_projr.yml")
  config$files <- list(output = "single.txt")
  yaml::write_yaml(config, "_projr.yml")
  writeLines("original", "single.txt")
  .build_recovery_start(project, version = "0.0.2")
  state <- readRDS(list.files(
    ".projr/recovery",
    "state.rds",
    full.names = TRUE,
    recursive = TRUE
  ))
  backup <- Filter(function(x) basename(x$path) == "_output", state$dirs)[[1L]]
  unlink(file.path(backup$copy, "old.txt"))
  writeLines("corrupt", state$output_files[["single.txt"]])
  writeLines("current", "single.txt")
  writeLines("current", "_output/old.txt")
  writeLines("0.0.2", "VERSION")
  expect_message(
    expect_false(.build_recovery_restore()),
    "_output.*backup.*single.txt.*backup"
  )
  expect_identical(readLines("single.txt"), "current")
  expect_identical(readLines("_output/old.txt"), "current")
  expect_identical(readLines("VERSION"), "0.0.1")
  expect_true(dir.exists(".projr/recovery"))
})

test_that("original output links are restored as links without following them", {
  skip_on_os("windows")
  project <- .test_recovery_project()
  fs::link_create("old.txt", "_output/link")
  fs::link_create("absent", "_output/dangling")
  expect_true(file.symlink("old.txt/", "_output/trailing"))
  .build_recovery_start(project)
  unlink("_output", recursive = TRUE)
  expect_true(.build_recovery_restore())
  expect_identical(readLines("_output/old.txt"), "old")
  expect_identical(Sys.readlink("_output/link"), "old.txt")
  expect_identical(Sys.readlink("_output/dangling"), "absent")
  expect_identical(Sys.readlink("_output/trailing"), "old.txt/")
  expect_false(file.exists("_output/trailing"))
  expect_false(dir.exists(".projr/recovery"))
})

test_that("a failed copy keeps its backup and allows other files to recover", {
  project <- .test_recovery_project()
  .build_recovery_start(project, version = "0.0.2")
  writeLines("0.0.2", "VERSION")
  writeLines("failed build", "_output/old.txt")
  local_mocked_bindings(.build_recovery_copy_dir = function(from, to, ...) {
    fs::dir_create(to)
    writeLines("short copy", file.path(to, "old.txt"))
  })
  expect_message(
    expect_false(.build_recovery_restore()),
    "_output.*differs from the backup"
  )
  expect_identical(projr_version_get(), "0.0.1")
  backup <- list.files(
    ".projr/recovery",
    "old.txt",
    full.names = TRUE,
    recursive = TRUE
  )
  expect_identical(readLines(backup), "old")
})

test_that("nested production snapshots keep each build's recovery files", {
  project <- .test_recovery_project()
  withr::local_envvar(PROJR_BUILD_UUID = "outer")
  .build_recovery_start(project)
  writeLines("outer changes", "_output/old.txt")
  withr::with_envvar(c(PROJR_BUILD_UUID = "inner"), {
    .build_recovery_start(project)
    writeLines("inner changes", "_output/old.txt")
    expect_true(.build_recovery_restore())
    expect_identical(readLines("_output/old.txt"), "outer changes")
  })
  expect_true(.build_recovery_restore())
  expect_identical(readLines("_output/old.txt"), "old")
  expect_false(dir.exists(".projr/recovery"))
})

test_that("recovery snapshots exclude external outputs and reject project state", {
  project <- .test_recovery_project()
  config <- yaml::read_yaml("_projr.yml")
  outside <- withr::local_tempdir()
  config$directories$output$path <- outside
  yaml::write_yaml(config, "_projr.yml")
  expect_false(outside %in% .build_recovery_dirs(project))
  config$directories$output$path <- ".projr"
  yaml::write_yaml(config, "_projr.yml")
  expect_error(.build_recovery_start(project), "overlaps project state")
  expect_false(dir.exists(".projr/recovery"))
})

test_that("a late failure restores manifests, citations, renv.lock and help", {
  project <- .test_recovery_project()
  # Keep renv out: the lockfile is only a file the build must restore.
  .yml_build_set_nm(list(snapshot = FALSE), "r-packages", "default")
  # A completed build gives real directory histories to protect.
  expect_true(projr_build_patch(msg = "First", project = project))
  manifests <- list.files(".projr/manifests", recursive = TRUE)
  manifest_bytes <- lapply(
    file.path(".projr/manifests", manifests),
    .pub_file_bytes
  )
  version <- projr_version_get()
  fs::dir_create(c("man", "inst"))
  writeLines("old help", file.path("man", "old.Rd"))
  writeLines("cff: before", "CITATION.cff")
  writeLines("citation before", file.path("inst", "CITATION"))
  writeLines("{}", "renv.lock")
  writeLines("old plan", ".projr/pkg.lock")
  writeLines("export(old)", "NAMESPACE")
  tracked <- c(
    "man/old.Rd",
    "CITATION.cff",
    "inst/CITATION",
    "renv.lock",
    ".projr/pkg.lock",
    "NAMESPACE"
  )
  before <- lapply(stats::setNames(tracked, tracked), .pub_file_bytes)
  version_next <- NULL
  # Everything the metadata step writes is in place when README fails.
  local_mocked_bindings(.build_readme_rmd_render = function(...) {
    writeLines("cff: after", "CITATION.cff")
    writeLines("{\"changed\": true}", "renv.lock")
    writeLines("new plan", ".projr/pkg.lock")
    writeLines("new pins", ".projr/renv.lock")
    writeLines("new help", file.path("man", "new.Rd"))
    writeLines("codemeta", "codemeta.json")
    version_next <<- .version_get()
    expect_true(
      .version_get_v() %in% .manifest_store_index()$version
    )
    stop("README failed")
  })
  expect_error(
    projr_build_patch(msg = "Fails late", project = project),
    "README failed"
  )
  expect_identical(
    lapply(stats::setNames(tracked, tracked), .pub_file_bytes),
    before
  )
  expect_false(file.exists(".projr/renv.lock"))
  expect_identical(list.files("man"), "old.Rd")
  expect_false(file.exists("codemeta.json"))
  expect_identical(list.files(".projr/manifests", recursive = TRUE), manifests)
  expect_identical(
    lapply(file.path(".projr/manifests", manifests), .pub_file_bytes),
    manifest_bytes
  )
  expect_identical(projr_version_get(), version)
  expect_false(file.exists(paste0(".projr/builds/v", version_next, ".json")))
})

test_that("a failed build leaves no pre-build commit claiming its version", {
  skip_if(Sys.which("git") == "")
  withr::local_envvar(PROJR_GIT_USE_GERT = "false")
  project <- .test_recovery_project()
  git <- function(...) trimws(processx::run("git", c(...))$stdout)
  git("init")
  git("config", "--local", "user.name", "projr test")
  git("config", "--local", "user.email", "projr@example.org")
  config <- yaml::read_yaml("_projr.yml")
  config$build$git <- list(commit = TRUE, push = FALSE)
  yaml::write_yaml(config, "_projr.yml")
  projr_version_set("0.0.1-1")
  writeLines('stop("analysis failed")', "analysis.R")
  git("add", "-A")
  git("commit", "-m", "Initial")
  writeLines("edited", "notes.txt")
  expect_error(
    projr_build_patch(msg = "Fails", project = project),
    "analysis failed"
  )
  # The snapshot records the checkout as it was, at the development version.
  expect_identical(git("log", "-1", "--format=%s"), "Snapshot pre-build")
  expect_identical(git("show", "HEAD:VERSION"), "v0.0.1-1")
  expect_identical(git("show", "HEAD:notes.txt"), "edited")
  expect_identical(projr_version_get(), "0.0.1-1")
  expect_identical(git("status", "--porcelain", "--untracked-files=no"), "")
})

test_that("a killed build leaves its checkout recovery snapshot available", {
  skip_if(.is_test_cran())
  skip_if(Sys.which("git") == "")
  project <- .test_recovery_project()
  processx::run("git", c("init", "--quiet"))
  processx::run("git", c("add", "--", "VERSION"))
  marker <- file.path(project, "ready")
  child <- callr::r_bg(
    function(package, project, marker) {
      if (file.exists(file.path(package, "R", "build-lock.R"))) {
        pkgload::load_all(package, quiet = TRUE, compile = FALSE)
      } else {
        library("projr", lib.loc = dirname(package))
      }
      setwd(project)
      release <- projr:::.build_lock_acquire()
      on.exit(release(), add = TRUE)
      Sys.setenv(PROJR_BUILD_UUID = "killed-build")
      projr:::.build_recovery_start(version = "0.0.2")
      writeLines("0.0.2", "VERSION")
      unlink("_output/old.txt")
      file.create(marker)
      repeat {
        Sys.sleep(0.1)
      }
    },
    args = list(
      getNamespaceInfo(asNamespace("projr"), "path"),
      project,
      marker
    ),
    supervise = TRUE
  )
  withr::defer(if (child$is_alive()) child$kill())
  deadline <- Sys.time() + 30
  while (!file.exists(marker) && child$is_alive() && Sys.time() < deadline) {
    Sys.sleep(0.05)
  }
  if (!file.exists(marker)) {
    stop("Child did not reach the pause: ", child$read_error())
  }
  expect_true(child$kill())
  child$wait(5000)
  expect_false(child$is_alive())

  state_path <- fs::dir_ls(
    ".projr/recovery",
    recurse = TRUE,
    glob = "*/state.rds"
  )
  expect_length(state_path, 1)
  state <- readRDS(state_path)
  claim <- .build_lock_parse(.build_lock_read(.build_lock_path(project)))
  expect_identical(state$attempt_id, claim$attempt_id)
  expect_identical(state$run_id, "killed-build")
  expect_match(
    rawToChar(state$files[[file.path(project, "VERSION")]]),
    "^0\\.0\\.1[\r\n]+$"
  )
  expect_true(any(endsWith(state$index_entries, "\tVERSION")))
  output <- Filter(function(x) basename(x$path) == "_output", state$dirs)[[1L]]
  expect_identical(readLines(file.path(output$copy, "old.txt")), "old")
  expect_identical(readLines("VERSION"), "0.0.2")

  expect_message(
    token <- projr_build_unlock(project),
    "snapshot metadata saved"
  )
  expect_message(projr_build_unlock(project, confirm = token), "Removed")
  expect_true(file.exists(state_path))
  expect_false(file.exists(.build_lock_path(project)))
})

test_that("an output cannot replace a separately managed file during recovery", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines("writeLines('ran', 'started')", "analysis.R")
  for (path in c("inst", "CITATION.cff")) {
    yaml::write_yaml(
      list(
        directories = list(output = list(path = path)),
        build = list(git = FALSE, steps = "analysis.R")
      ),
      "_projr.yml"
    )
    expect_error(
      projr_build_patch(project = root),
      "overlaps managed project state"
    )
    expect_false(file.exists("started"))
    expect_false(file.exists(path))
  }
})

test_that("rollback restores private directory and file modes without touching link targets", {
  skip_on_os("windows")
  project <- .test_recovery_project()
  old <- Sys.umask("022")
  withr::defer(Sys.umask(old))
  config <- yaml::read_yaml("_projr.yml")
  config$files <- list(output = "report")
  yaml::write_yaml(config, "_projr.yml")
  dir.create("_output/private")
  writeLines("private", "_output/private/data")
  writeLines("report", "report")
  writeLines("sentinel", "target")
  paths <- c(
    "_output",
    "_output/private",
    "_output/private/data",
    "report",
    "VERSION",
    "target"
  )
  modes <- as.octmode(c("0700", "0700", "0600", "0660", "0600", "0640"))
  Sys.chmod(paths, modes, use_umask = FALSE)
  expect_true(file.symlink("../../target", "_output/private/link"))
  .build_recovery_start(project, "0.0.2")
  unlink("_output", recursive = TRUE)
  unlink(c("report", "VERSION"))
  expect_true(.build_recovery_restore())
  expect_identical(file.mode(paths), modes)
  expect_identical(readLines("_output/private/data"), "private")
  expect_identical(Sys.readlink("_output/private/link"), "../../target")
})

test_that("changed backup permissions block a restore even with identical bytes", {
  skip_on_os("windows")
  project <- .test_recovery_project()
  config <- yaml::read_yaml("_projr.yml")
  config$files <- list(output = "report")
  yaml::write_yaml(config, "_projr.yml")
  writeLines("private", "report")
  Sys.chmod(c("_output/old.txt", "report"), "0600")
  ordinary <- .stage_directory("_output")
  .build_recovery_start(project, "0.0.2")
  state <- readRDS(list.files(
    ".projr/recovery",
    "state.rds",
    full.names = TRUE,
    recursive = TRUE
  ))
  output <- Filter(function(x) basename(x$path) == "_output", state$dirs)[[1L]]
  Sys.chmod(
    c(file.path(output$copy, "old.txt"), state$output_files[["report"]]),
    "0755"
  )
  expect_identical(.stage_directory(output$copy), ordinary)
  writeLines("current", "_output/old.txt")
  writeLines("current", "report")
  expect_message(
    expect_false(.build_recovery_restore()),
    "_output.*backup.*report.*backup"
  )
  expect_identical(readLines("_output/old.txt"), "current")
  expect_identical(readLines("report"), "current")
  expect_true(dir.exists(".projr/recovery"))
})

test_that("discard removes read-only backup trees without chmod on linked files", {
  skip_on_os("windows")
  project <- .test_recovery_project()
  dir.create("_output/shipped")
  writeLines("payload", "_output/shipped/data")
  writeLines("private", "target")
  Sys.chmod("target", "0400")
  expect_true(file.symlink(
    file.path(project, "target"),
    "_output/shipped/link"
  ))
  Sys.chmod("_output/shipped", "0555", use_umask = FALSE)
  withr::defer(Sys.chmod("_output/shipped", "0700"))
  .build_recovery_start(project, "0.0.2")
  .build_recovery_discard()
  expect_false(dir.exists(".projr/recovery"))
  expect_identical(file.mode("target"), as.octmode("0400"))
  expect_identical(file.mode("_output/shipped"), as.octmode("0555"))
})

test_that("rollback preserves a literal tilde in a link target", {
  skip_on_os("windows")
  project <- .test_recovery_project()
  processx::run("ln", c("-s", "~/absent", "_output/tilde"))
  .build_recovery_start(project, "0.0.2")
  unlink("_output", recursive = TRUE)
  expect_true(.build_recovery_restore())
  expect_identical(Sys.readlink("_output/tilde"), "~/absent")
})
