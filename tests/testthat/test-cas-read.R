test_that("a standalone CAS archive supports verified get and preserves empty directories", {
  skip_if(.is_test_select())
  base <- withr::local_tempdir()
  source <- file.path(base, "source")
  store <- file.path(base, "archive")
  out <- file.path(base, "downloaded")
  fs::dir_create(file.path(source, "empty"))
  file <- file.path(source, "a.txt")
  writeLines("first", file)
  .cas_store_publish(store, c("raw-data" = source), "v1.0.0")
  writeLines("second", file)
  .cas_store_publish(store, c("raw-data" = source), "v1.1.0")
  paths <- projr_get_local(path = store, version = "1.0.0", out = out)
  installed <- paths[["raw-data"]]
  expect_identical(readLines(file.path(installed, "a.txt")), "first")
  expect_true(dir.exists(file.path(installed, "empty")))
  expect_error(projr_get_local(path = store, out = out), "overwrite")
  paths <- projr_get_local(path = store, out = out, overwrite = TRUE)
  expect_identical(readLines(file.path(paths[[1]], "a.txt")), "second")
  writeLines(
    "corrupt",
    file.path(store, .cas_key("file", .cas_hash_file(file)))
  )
  expect_error(
    projr_get_local(path = store, out = out, overwrite = TRUE),
    "Corrupt CAS"
  )
  expect_identical(readLines(file.path(installed, "a.txt")), "second")
})

test_that("source and restore use CAS trees when a checkout lacks archive manifests", {
  skip_if(.is_test_select())
  base <- withr::local_tempdir()
  store <- file.path(base, "archive")
  source <- file.path(base, "source")
  fs::dir_create(file.path(source, "empty", "leaf"))
  file <- file.path(source, "a.txt")
  writeLines("one", file)
  .cas_store_publish(store, c("raw-data" = source), "v1.0.0")
  project <- file.path(base, "consumer")
  fs::dir_create(project)
  yaml::write_yaml(
    list(
      directories = list(`raw-data` = list(path = "inputs")),
      remotes = list(
        local = list(upstream = list(path = store, structure = "cas"))
      ),
      build = list(source = "upstream")
    ),
    file.path(project, "_projr.yml")
  )
  writeLines("v1.0.0", file.path(project, "VERSION"))
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    expect_error(
      projr_get_local(
        remote = "upstream",
        out = ".projr/remotes",
        overwrite = TRUE
      ),
      "overlaps the source"
    )
    expect_false(dir.exists(".projr/remotes"))
    projr_source()
    expect_identical(readLines("inputs/a.txt"), "one")
    expect_true(dir.exists("inputs/empty/leaf"))
    expect_true(.source_record_read("raw-data")$cas)
    unlink("inputs/empty", recursive = TRUE)
    projr_source(version = "1.0.0")
    expect_true(dir.exists("inputs/empty/leaf"))
    writeLines("local edit", "inputs/a.txt")
    expect_error(
      projr_source(cue = "always", conflict = "error"),
      "local changes"
    )
    expect_identical(readLines("inputs/a.txt"), "local edit")
    expect_error(
      projr_restore(version = "1.0.0", destination = "upstream"),
      "clear"
    )
    projr_restore(version = "1.0.0", destination = "upstream", clear = TRUE)
    expect_identical(readLines("inputs/a.txt"), "one")
    expect_true(dir.exists("inputs/empty/leaf"))
    unlink("inputs/empty", recursive = TRUE)
    projr_restore(version = "1.0.0", destination = "upstream")
    expect_true(dir.exists("inputs/empty/leaf"))
  })
})

test_that("CAS reuses verified BLAKE3 hashes and checks older manifest algorithms", {
  skip_if(.is_test_select())
  base <- withr::local_tempdir()
  input <- fs::dir_create(file.path(base, "input"))
  store <- file.path(base, "archive")
  file <- file.path(input, "file")
  writeLines("data", file)
  .cas_store_publish(store, c(raw = input), "v1.0.0")

  rehash <- .restore_build_hashes
  rehashes <- 0L
  local_mocked_bindings(.restore_build_hashes = function(...) {
    rehashes <<- rehashes + 1L
    rehash(...)
  })
  read <- function(expected, algorithm) {
    .cas_get_stage(
      .cas_get_source("local", "archive", NULL, store, NULL, base),
      "raw",
      "v1.0.0",
      tempfile(tmpdir = base),
      list(algorithm = algorithm),
      expected
    )$files
  }
  expected <- c(file = paste0("blake3:", .cas_hash_file(file)))
  expect_identical(read(expected, "sha256"), expected)
  expect_identical(rehashes, 0L)
  expected <- c(file = digest::digest(file = file, algo = "md5"))
  expect_identical(read(expected, "blake3"), expected)
  expect_identical(rehashes, 1L)
})

test_that("an explicit CAS ID disambiguates versions and must agree with a supplied version", {
  skip_if(.is_test_select())
  base <- withr::local_tempdir()
  access <- .cas_store_access(file.path(base, "store"))
  input <- fs::dir_create(file.path(base, "inputs"))
  writeLines("one", file.path(input, "x"))
  roots <- c(raw = .cas_tree_ingest(input, access$put))
  first <- .cas_snapshot_write("v1.0.0", roots, access$put)
  writeLines("two", file.path(input, "x"))
  roots <- c(raw = .cas_tree_ingest(input, access$put))
  second <- .cas_snapshot_write("v1.0.0", roots, access$put)
  foreign <- .cas_snapshot_write("release candidate", roots, access$put)
  out <- file.path(base, "out")
  expect_error(
    projr_get_local(path = access$local_root, out = out),
    "Ambiguous"
  )
  got <- projr_get_local(path = access$local_root, snapshot = first, out = out)
  expect_identical(readLines(file.path(got[[1]], "x")), "one")
  expect_error(
    projr_get_local(
      path = access$local_root,
      snapshot = second,
      version = "1.0.1",
      out = out,
      overwrite = TRUE
    ),
    "requested version"
  )
  expect_identical(readLines(file.path(got[[1]], "x")), "one")
  got <- projr_get_local(
    path = access$local_root,
    snapshot = foreign,
    out = out,
    overwrite = TRUE
  )
  expect_identical(readLines(file.path(got[[1]], "x")), "two")
})

test_that("public GitHub CAS reads use the producer branch's exact locator", {
  skip_if(.is_test_select())
  .test_skip_if_long_windows_path()
  skip_if_not_installed("zip", "3.0.0")
  .test_local_github_releases("share", repo = "fixture/storage")
  # The locator path is resolved (/private/var on macOS), so resolve its root.
  root <- as.character(fs::path_real(withr::local_tempdir()))
  scratch <- as.character(fs::path_real(withr::local_tempdir()))
  inputs <- fs::dir_create(file.path(root, "inputs"))
  writeBin(charToRaw("first\n"), file.path(inputs, "file"))
  dest <- .cas_github_store(
    list(id = "share", repo = "fixture/storage"),
    "published",
    scratch,
    root,
    write = TRUE
  )
  id <- .cas_store_publish(dest$store, c(raw = inputs), "v1.0.0")
  dest$publish(id)()
  config <- yaml::as.yaml(list(
    remotes = list(
      github = list(
        published = list(
          structure = "cas",
          repo = "fixture/storage",
          tag = "share"
        )
      )
    )
  ))
  # The path written by the original locator format for this fixture.
  relative <- paste0(
    ".projr/remotes/f5/b67eab985fdb068cbfe43a8699c89b82bbb3f08fa5fdd45fd3a7f028db9a18/",
    "cas-github/v1/snapshots/c9/6504e3265728db3ab4246305e84e5253627dac089382252990e25975205292.json"
  )
  locator <- file.path(root, relative)
  fixture <- stats::setNames(
    list(charToRaw(config), readBin(locator, "raw", n = file.size(locator))),
    c("_projr.yml", relative)
  )
  local_mocked_bindings(.cas_gh_locator = function(...) {
    stop("GitHub producer reads must use the repo-relative locator")
  })
  sha <- strrep("6", 40L)
  previous <- .test_github_request(function(req) {
    base <- "/repos/fixture/producer/"
    if (!grepl(base, req$url, fixed = TRUE)) {
      return(previous(req))
    }
    path <- sub(paste0(".*", base), "", sub("[?].*$", "", req$url))
    if (startsWith(path, "commits/")) {
      expect_identical(
        utils::URLdecode(sub("^commits/", "", path)),
        "feature/test"
      )
      return(.test_github_response(200L, list(sha = sha)))
    }
    expect_identical(.test_url_query(req$url, "ref"), sha)
    contents <- fixture[[sub("^contents/", "", path)]]
    if (is.null(contents)) {
      return(.test_github_response(404L))
    }
    response <- .test_github_response(200L)
    response$body_raw <- contents
    response
  })
  got <- projr_get_github(
    repo = "fixture/producer@feature/test",
    tag = "share",
    snapshot = id,
    out = file.path(scratch, "get")
  )
  expect_identical(readLines(file.path(got[[1]], "file")), "first")
})

test_that("reproduction can recover recorded output hashes from a CAS-only archive", {
  skip_if(.is_test_select())
  base <- withr::local_tempdir()
  input <- fs::dir_create(file.path(base, "producer-output"))
  writeLines("expected", file.path(input, "report"))
  store <- file.path(base, "store")
  .cas_store_publish(store, c(output = input), "v1.0.0")
  project <- fs::dir_create(file.path(base, "replay"))
  yaml::write_yaml(
    list(
      directories = list(output = list(path = "result")),
      remotes = list(
        local = list(history = list(path = store, structure = "cas"))
      )
    ),
    file.path(project, "_projr.yml")
  )
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    expected <- .reproduce_baseline("v1.0.0", "local:history")
    expect_identical(
      expected$output,
      c(report = unname(.hash_file(file.path(input, "report"))))
    )
    expect_false(file.exists("result"))
    expect_false(file.exists(".projr/manifests"))
  })
})

test_that("a fresh reproduction uses the build's published locator but keeps its code", {
  skip_if(.is_test_select())
  .test_skip_if_long_windows_path()
  skip_if(!nzchar(Sys.which("git")))
  base <- withr::local_tempdir()
  producer <- fs::dir_create(file.path(base, "producer"))
  store <- file.path(base, "object-store")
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
  usethis::with_project(producer, quiet = TRUE, force = TRUE, {
    yaml::write_yaml(
      list(
        directories = list(
          `raw-data` = list(path = "inputs"),
          output = list(path = "result"),
          cache = list(path = "scratch")
        ),
        remotes = list(
          local = list(
            history = list(
              path = store,
              structure = "cas",
              manifest = "project"
            )
          )
        ),
        build = list(scripts = "calculate.R", git = FALSE)
      ),
      "_projr.yml"
    )
    writeLines(c("/inputs/", "/result/", "/scratch/"), ".gitignore")
    writeLines(
      "writeLines(readLines('inputs/data'), 'result/answer')",
      "calculate.R"
    )
    writeLines("v1.0.0", "VERSION")
    .buildlog_add(
      "Published",
      "major",
      list(desc = list(success = "1.0.0")),
      1,
      summary = character(),
      destinations = character()
    )
    git("add", ".")
    git("commit", "-qm", "Completed build")
    built <- git("rev-parse", "HEAD")
    inputs <- fs::dir_create(file.path(producer, "inputs"))
    results <- fs::dir_create(file.path(producer, "result"))
    writeLines("replayed", file.path(inputs, "data"))
    writeLines("replayed", file.path(results, "answer"))
    access <- .cas_store_placement(store, producer, "history", "project", TRUE)
    id <- .cas_store_publish(
      access,
      c(`raw-data` = inputs, output = results),
      "v1.0.0"
    )
    .cas_store_locator(producer, "history", id, access)
    git("add", ".projr/remotes")
    msg <- paste("Record CAS snapshot", id, "for v1.0.0")
    git("commit", "-qm", msg)
    published <- git("rev-parse", "HEAD")
    writeLines("writeLines('later code', 'result/answer')", "calculate.R")
    git("commit", "-qam", msg)
    edited <- git("rev-parse", "HEAD")

    metadata_paths <- git(
      "ls-tree",
      "-r",
      "--name-only",
      published,
      "--",
      ".projr/remotes"
    )
    read_baseline <- .reproduce_baseline
    worktree_path <- NULL
    local_mocked_bindings(.reproduce_baseline = function(...) {
      worktree_path <<- as.character(fs::path_real(getwd()))
      read_baseline(...)
    })
    replay <- projr_reproduce(
      producer,
      branch = "analysis",
      version = "1.0.0",
      destination = "local:history",
      path = file.path(base, "replay")
    )
    expect_true(replay$exact)
    expect_identical(replay$metadata_commit, published)
    expect_identical(replay$build_commit, built)
    expect_identical(replay$code_commit, built)
    expect_identical(
      readLines(file.path(replay$path, "result", "answer")),
      "replayed"
    )
    parent <- fs::path_real(base)
    expect_true(fs::path_has_parent(worktree_path, parent))
    relative <- as.character(fs::path_rel(worktree_path, parent))
    # The Windows check's fixture parent was about 60 characters long.
    full_length <- 60L + nchar(relative) + max(nchar(metadata_paths)) + 2L
    expect_lt(full_length, 260L)
    expect_false(dir.exists(dirname(worktree_path)))
    earlier <- .reproduce_checkout(
      producer,
      commit = built,
      path = file.path(base, "earlier")
    )
    expect_identical(earlier$metadata_commit, built)
    expect_identical(git("rev-parse", "HEAD"), edited)
  })
})

test_that("a corrupt later CAS label leaves earlier downloads intact", {
  skip_if(.is_test_select())
  base <- withr::local_tempdir()
  store <- file.path(base, "history")
  inputs <- fs::dir_create(file.path(base, "input"))
  results <- fs::dir_create(file.path(base, "result"))
  writeLines("valid", file.path(inputs, "a"))
  blob <- file.path(results, "b")
  writeLines("expected", blob)
  .cas_store_publish(store, c(`raw-data` = inputs, output = results), "v1.0.0")
  writeLines(
    "damaged",
    file.path(store, .cas_key("file", .cas_hash_file(blob)))
  )
  out <- fs::dir_create(file.path(base, "downloads"))
  fs::dir_create(file.path(out, "raw-data"))
  writeLines("user edit", file.path(out, "raw-data/a"))
  expect_error(
    projr_get_local(
      path = store,
      out = out,
      label = c("raw-data", "output"),
      overwrite = TRUE
    ),
    "Corrupt CAS"
  )
  expect_identical(readLines(file.path(out, "raw-data/a")), "user edit")
  expect_false(dir.exists(file.path(out, "output")))
})
