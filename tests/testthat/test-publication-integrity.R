.publication_project <- function(archive, hash = TRUE, steps = list()) {
  yaml::write_yaml(
    list(
      directories = list(`raw-data` = list(path = "inputs", hash = hash)),
      remotes = list(
        local = list(store = list(path = archive, structure = "latest"))
      ),
      build = list(
        git = FALSE,
        `r-packages` = list(snapshot = FALSE),
        steps = steps,
        dest = list(store = list(content = "raw-data"))
      )
    ),
    "_projr.yml"
  )
}

test_that("ordinary archives require a current manifest and accept a recorded empty directory", {
  skip_if(.is_test_cran())
  project <- withr::local_tempdir()
  archive <- withr::local_tempdir()
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    .publication_project(archive)
    dir.create("inputs")
    writeLines("original", "inputs/x.csv")
    expect_true(projr_build_patch("Original", project = project))
    version <- projr_version_get()
    before <- .stage_directory(archive)
    .publication_project(archive, hash = FALSE, steps = "run.R")
    writeLines("file.create('ran')", "run.R")
    expect_error(projr_build_plan("patch"), "raw-data[.]hash")
    expect_error(
      projr_build_patch("Disabled", project = project),
      "raw-data[.]hash"
    )
    expect_false(file.exists("ran"))
    expect_identical(projr_version_get(), version)
    expect_identical(.stage_directory(archive), before)
    expect_identical(readLines("inputs/x.csv"), "original")

    .publication_project(archive, steps = "run.R")
    writeLines('unlink(projr::projr_path_get_staging("manifest.csv"))', "run.R")
    expect_error(
      projr_build_patch("Lost manifest", project = project),
      "manifest.*raw-data"
    )
    expect_identical(.stage_directory(archive), before)
    expect_identical(readLines("inputs/x.csv"), "original")

    for (name in c("y.csv", "x.csv")) {
      if (name == "x.csv") {
        unlink("inputs/x.csv")
      }
      writeLines(sprintf("writeLines('added', 'inputs/%s')", name), "run.R")
      expect_error(
        projr_build_patch("Added input", project = project),
        "File list changed.*raw-data"
      )
      expect_identical(readLines(file.path("inputs", name)), "added")
      expect_identical(.stage_directory(archive), before)
      unlink(file.path("inputs", name))
    }

    if (!.is_windows()) {
      # fs would otherwise resolve the new file to the empty directory.
      dir.create("inputs/a/b", recursive = TRUE)
      writeLines('writeLines("later", "inputs/a\\\\b")', "run.R")
      expect_error(
        projr_build_patch("Added literal backslash", project = project),
        "literal backslash"
      )
      expect_identical(readLines("inputs/a\\b"), "later")
      expect_identical(.stage_directory(archive), before)
      unlink("inputs/a\\b", expand = FALSE)
    }

    .publication_project(archive)
    local_mocked_bindings(.pub_transfer_stage = function() {
      stop("unneeded stage")
    })
    expect_true(projr_build_patch("Empty", project = project))
    writeLines("stale", "inputs/x.csv")
    expect_true(projr_restore("raw-data", destination = "store", clear = TRUE))
    expect_false(file.exists("inputs/x.csv"))
  })
})

test_that("a step changing recorded inputs cannot replace a trusted latest archive", {
  skip_if(.is_test_cran())
  project <- withr::local_tempdir()
  archive <- withr::local_tempdir()
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    .publication_project(archive)
    dir.create("inputs")
    writeLines("original", "inputs/x.csv")
    expect_true(projr_build_patch("Original", project = project))
    version <- projr_version_get()
    paths <- file.path(
      archive,
      c("VERSION", "VERSION-history.csv", "BUILD-history.csv", "raw-data/x.csv")
    )
    before <- tools::md5sum(paths)

    .publication_project(archive, steps = "run.R")
    writeLines("writeLines('later', 'inputs/x.csv')", "run.R")
    # The first send would reuse the archive. The second needs a new file.
    for (initial in c("original", "initial")) {
      writeLines(initial, "inputs/x.csv")
      expect_error(
        projr_build_patch("Modified", project = project),
        "changed.*raw-data"
      )
      expect_identical(readLines("inputs/x.csv"), "later")
      expect_identical(tools::md5sum(paths), before)
    }
    restored <- projr_get_local(
      remote = "store",
      label = "raw-data",
      version = version,
      out = withr::local_tempdir()
    )
    expect_identical(
      readLines(file.path(restored[["raw-data"]], "x.csv")),
      "original"
    )
  })
})

test_that("ordinary sends freeze only changed files before the transfer starts", {
  skip_if(.is_test_cran())
  project <- withr::local_tempdir()
  archive <- withr::local_tempdir()
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    .publication_project(archive)
    dir.create("inputs")
    writeLines("first", "inputs/x.csv")
    writeLines("unchanged", "inputs/y.csv")
    expect_true(projr_build_patch("First", project = project))

    writeLines("second", "inputs/x.csv")
    send <- .remote_file_add_local
    local_mocked_bindings(.remote_file_add_local = function(
      fn,
      path_dir_local,
      remote
    ) {
      if ("x.csv" %in% fn) {
        expect_identical(list.files(path_dir_local), "x.csv")
        writeLines("later", "inputs/x.csv")
      }
      send(fn, path_dir_local, remote)
    })
    expect_true(projr_build_patch("Second", project = project))
    expect_identical(readLines("inputs/x.csv"), "later")
    expect_identical(readLines(file.path(archive, "raw-data/x.csv")), "second")
    expect_identical(
      readLines(file.path(archive, "raw-data/y.csv")),
      "unchanged"
    )
  })
})

.check_hf_inputs <- function(kind) {
  fake <- .test_hf_fake()
  project <- .test_hf_project(list(
    repo = "ns/data",
    `repo-type` = kind,
    structure = "latest"
  ))
  config <- yaml::read_yaml("_projr.yml")
  config$build[["r-packages"]] <- list(snapshot = FALSE)
  labels <- "raw-data"
  if (kind == "dataset") {
    config$directories[["raw-first"]] <- list(path = "first")
    dir.create("first")
    writeLines("original", "first/x")
    labels <- c("raw-first", labels)
  }
  config$build$dest$hub$content <- labels
  yaml::write_yaml(config, "_projr.yml")
  expect_true(projr_build_patch("Original", project = project))
  before <- fake$head

  config$build$steps <- "run.R"
  yaml::write_yaml(config, "_projr.yml")
  if (kind == "dataset") {
    writeLines("updated", "first/x")
  }
  writeLines("writeLines('later', '_raw_data/a.txt')", "run.R")
  expect_error(
    projr_build_patch("Modified", project = project),
    "changed.*raw-data"
  )
  expect_identical(fake$head, before)
  expect_false(".projr/publish.json" %in% fake$files())
  if (kind == "dataset") {
    expect_identical(fake$read("raw-first/x"), "original")
  }
  restored <- projr_get(
    "hf",
    remote = "hub",
    label = "raw-data",
    out = withr::local_tempdir()
  )
  expect_identical(readLines(file.path(restored[["raw-data"]], "a.txt")), "a")
}

test_that("a later changed input stops publication before the first dataset write", {
  skip_if(.is_test_cran())
  .check_hf_inputs("dataset")
})

test_that("a changed input leaves the last bucket publication unlocked", {
  skip_if(.is_test_cran())
  .check_hf_inputs("bucket")
})

test_that("an unreadable input subtree cannot empty a latest archive", {
  skip_if(.is_test_cran())
  skip_on_os("windows")
  project <- withr::local_tempdir()
  archive <- withr::local_tempdir()
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    .publication_project(archive)
    private <- file.path(project, "inputs", "private")
    fs::dir_create(private)
    writeLines("original", "inputs/private/main.csv")
    expect_true(projr_build_patch("Original", project = project))
    before <- .stage_directory(archive)
    withr::defer(Sys.chmod(private, "0700"))
    Sys.chmod(private, "0111")
    skip_if(file.access(private, 4L) == 0L, "Cannot restrict directory access")
    expect_identical(.hash_dir_files("inputs", "^priv.*"), character())
    expect_error(projr_build_patch("Unreadable", project = project), "private")
    expect_identical(.stage_directory(archive), before)
    expect_identical(readLines("inputs/private/main.csv"), "original")
  })
})

.test_latest_bucket <- function(
  env = parent.frame(),
  git = FALSE,
  cache = NULL
) {
  fake <- .test_hf_fake(env)
  project <- .test_hf_project(
    list(
      repo = "ns/data",
      `repo-type` = "bucket",
      structure = "latest"
    ),
    env
  )
  config <- yaml::read_yaml("_projr.yml")
  config$build$dest$hub$content <- "raw-data"
  config$build[["r-packages"]] <- list(snapshot = FALSE)
  if (!is.null(cache)) {
    config$directories$cache <- list(path = cache, projr = TRUE)
  }
  if (git) {
    config$build$git <- list(commit = TRUE, push = FALSE)
  }
  yaml::write_yaml(config, "_projr.yml")
  if (git) {
    .test_git_init_branch("main")
    .test_setup_project_git_config()
    processx::run("git", c("add", "_projr.yml", "VERSION"))
    processx::run("git", c("commit", "-m", "Initial"))
  }
  expect_true(projr_build_patch("Original", project = project))
  fake
}

test_that("a local Git hook cannot change inputs and lock the previous publication", {
  skip_if(.is_test_cran())
  skip_on_os("windows")
  skip_if(Sys.which("git") == "")
  withr::local_envvar(c(
    GIT_CONFIG_GLOBAL = withr::local_tempfile(),
    GIT_CONFIG_NOSYSTEM = "1",
    PROJR_GIT_USE_GERT = "false"
  ))
  fake <- .test_latest_bucket(git = TRUE)
  before <- fake$head
  hook <- ".git/hooks/post-commit"
  writeLines(
    c(
      "#!/bin/sh",
      'if test "$(cat VERSION)" = v0.0.3; then echo later >_raw_data/a.txt; fi'
    ),
    hook
  )
  Sys.chmod(hook, "0755")
  writeLines("initial", "_raw_data/a.txt")
  expect_error(
    projr_build_patch("Changed by hook", project = getwd()),
    "changed.*raw-data"
  )
  expect_identical(readLines("_raw_data/a.txt"), "later")
  expect_identical(fake$head, before)
  expect_false(".projr/publish.json" %in% fake$files())
  restored <- projr_get(
    "hf",
    remote = "hub",
    label = "raw-data",
    out = withr::local_tempdir()
  )
  expect_identical(readLines(file.path(restored[["raw-data"]], "a.txt")), "a")
})

test_that("linked input roots fail before claiming a bucket", {
  skip_if(.is_test_cran())
  skip_on_os("windows")
  fake <- .test_latest_bucket()
  before <- fake$head
  fs::file_move("_raw_data", "real")
  fs::link_create("real", "_raw_data")
  writeLines("updated", "_raw_data/a.txt")
  expect_error(
    projr_build_patch("Linked", project = getwd()),
    "link.*_raw_data"
  )
  expect_identical(fake$head, before)
  expect_false(".projr/publish.json" %in% fake$files())
  restored <- projr_get(
    "hf",
    remote = "hub",
    label = "raw-data",
    out = withr::local_tempdir()
  )
  expect_identical(readLines(file.path(restored[["raw-data"]], "a.txt")), "a")
})

test_that("a file replacing an empty input directory cannot claim a bucket", {
  skip_if(.is_test_cran())
  fake <- .test_latest_bucket()
  before <- fake$head
  unlink("_raw_data/a.txt")
  writeLines(
    c(
      "unlink('_raw_data', recursive = TRUE)",
      "writeLines('later', '_raw_data')"
    ),
    "run.R"
  )
  expect_error(
    projr_build_patch("Replaced", project = getwd(), steps = "run.R"),
    "raw-data directories must exist"
  )
  expect_identical(readLines("_raw_data"), "later")
  expect_identical(fake$head, before)
  expect_false(".projr/publish.json" %in% fake$files())
})

test_that("unwritable transfer staging fails before claiming a bucket", {
  skip_if(.is_test_cran())
  skip_on_os("windows")
  fake <- .test_latest_bucket()
  before <- fake$head
  writeLines("second", "_raw_data/a.txt")
  probe <- withr::local_tempdir()
  withr::defer(Sys.chmod(probe, "0700"))
  Sys.chmod(probe, "0555")
  skip_if(file.access(probe, 2L) == 0L, "Cannot restrict directory access")
  staging <- file.path(getwd(), ".projr", "staging")
  withr::defer(Sys.chmod(list.dirs(staging), "0700"))
  writeLines("Sys.chmod(projr::projr_path_get_staging_dir(), '0555')", "run.R")
  expect_error(
    projr_build_patch("Read only", project = getwd(), steps = "run.R"),
    "Cannot create private staging directory"
  )
  expect_identical(fake$head, before)
  expect_false(".projr/publish.json" %in% fake$files())
})

test_that("a file fitting only its original path fails before claiming a bucket", {
  skip_if(.is_test_cran())
  fake <- .test_latest_bucket()
  before <- fake$head
  local_mocked_bindings(.path_long_ok = function() FALSE)
  filename <- strrep("q", 240L - nchar(file.path(getwd(), "_raw_data", "")))
  writeLines("second", file.path("_raw_data", filename))
  expect_error(
    projr_build_patch("Long path", project = getwd()),
    "path limit.*p-"
  )
  expect_identical(fake$head, before)
  expect_false(".projr/publish.json" %in% fake$files())
})

test_that("overlong staged paths cannot collide or lock a bucket", {
  skip_if(.is_test_cran())
  skip_if_not(Sys.info()[["sysname"]] == "Linux")
  limit <- path_byte_limit_cpp()
  skip_if_not(limit == 4096)
  cache <- paste(rep(strrep("c", 199), 18), collapse = "/")
  fake <- .test_latest_bucket(cache = cache)
  stage <- .path_resolve_root(.dir_get_staging(profile = NULL))
  dirs <- paste(rep(strrep("x", 167), 2), collapse = "/")
  prefix <- file.path(stage, "p-abcdefgh", dirs, "")
  room <- limit - 1L - nchar(prefix, type = "bytes")
  skip_if(room < 1L || room > 253L, "Unusual temporary directory length")
  name <- file.path(dirs, strrep("y", room))
  dir.create(file.path("_raw_data", dirs), recursive = TRUE)
  path <- file.path("_raw_data", name)
  writeLines("fits", path)
  expect_true(projr_build_patch("Boundary", project = getwd()))
  before <- fake$head

  # The two targets differ only in the byte that would be truncated.
  writeLines("one", paste0(path, "a"))
  writeLines("two", paste0(path, "b"))
  expect_no_warning(expect_error(
    projr_build_patch("Too long", project = getwd()),
    "path limit.*4095.*4096"
  ))
  expect_identical(fake$head, before)
  expect_false(".projr/publish.json" %in% fake$files())
  restored <- projr_get(
    "hf",
    remote = "hub",
    label = "raw-data",
    out = withr::local_tempdir()
  )
  expect_identical(readLines(file.path(restored[["raw-data"]], name)), "fits")
  expect_identical(readLines(file.path(restored[["raw-data"]], "a.txt")), "a")
})

test_that("generated package staging is checked before claiming a bucket", {
  skip_if(.is_test_cran())
  fake <- .test_hf_fake()
  project <- .test_hf_project(list(
    repo = "ns/data",
    `repo-type` = "bucket",
    structure = "latest"
  ))
  config <- yaml::read_yaml("_projr.yml")
  config$build$dest$hub$content <- "package"
  config$build[["r-packages"]] <- list(snapshot = FALSE)
  yaml::write_yaml(config, "_projr.yml")
  writeLines(
    c(
      "Package: exporteddata",
      "Title: Test Package",
      "Description: Test package archive.",
      "Version: 0.0.1",
      "Author: Test Author",
      "Maintainer: Test Author <test@example.org>",
      "License: MIT"
    ),
    "DESCRIPTION"
  )
  writeLines(character(), "NAMESPACE")
  before <- fake$head
  local_mocked_bindings(.pub_transfer_stage = function() {
    stop("stage unavailable")
  })
  expect_error(
    projr_build_patch("Generated", project = project),
    "stage unavailable"
  )
  expect_identical(fake$head, before)
  expect_false(".projr/publish.json" %in% fake$files())
})

test_that("a bucket can add a single path starting with a literal tilde", {
  skip_if(.is_test_cran())
  fake <- .test_latest_bucket()
  dir.create("_raw_data/~")
  for (name in c("~$survey.xlsx", "~/x")) {
    writeLines(name, file.path("_raw_data", name))
    expect_true(projr_build_patch("Add input", project = getwd()))
    expect_false(".projr/publish.json" %in% fake$files())
    expect_identical(fake$read(file.path("raw-data", name)), name)
  }
  restored <- projr_get(
    "hf",
    remote = "hub",
    label = "raw-data",
    out = withr::local_tempdir()
  )
  for (name in c("~$survey.xlsx", "~/x")) {
    expect_identical(readLines(file.path(restored[["raw-data"]], name)), name)
  }
})

test_that("a dangling link cannot hide a literal tilde directory during publication", {
  skip_if(.is_test_cran())
  skip_on_os("windows")
  project <- withr::local_tempdir()
  archive <- withr::local_tempdir()
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    .publication_project(archive)
    dir.create("inputs/~", recursive = TRUE)
    writeLines("original", "inputs/~/x")
    expect_true(projr_build_patch("First", project = project))

    # Trigger the fallback walker with the name basename("~") would return.
    alias <- file.path("inputs", basename(path.expand("~")))
    skip_if_not(file.symlink("absent", alias))
    expect_identical(.hash_dir_files("inputs"), "~/x")
    expect_true(projr_build_patch("Second", project = project))
    expect_identical(readLines(file.path(archive, "raw-data/~/x")), "original")

    unlink(alias)
    expect_true(projr_restore("raw-data", destination = "store", clear = TRUE))
    expect_identical(readLines("inputs/~/x"), "original")
  })
})
