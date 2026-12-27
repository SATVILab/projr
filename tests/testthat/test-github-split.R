test_that("split settings group files within their limits", {
  dir <- withr::local_tempdir()
  sizes <- c(a = 10, b = 10, c = 10, d = 30)
  for (name in names(sizes)) {
    writeBin(raw(sizes[[name]]), file.path(dir, name))
  }
  fixed <- list(size = 30, files = Inf, mode = "fixed")
  expect_identical(
    .gh_split_groups(names(sizes), dir, fixed),
    list(c("a", "b", "c"), "d")
  )
  even <- list(size = Inf, files = 3, mode = "even")
  expect_identical(
    .gh_split_groups(names(sizes), dir, even),
    list(c("a", "b"), c("c", "d"))
  )
  expect_identical(
    .gh_split_groups(
      c(first = "d", second = "a", third = "b", fourth = "c"),
      dir,
      list(size = 40, files = Inf, mode = "even")
    ),
    list("d", c("a", "b"), "c")
  )
  expect_identical(
    .gh_split_groups(character(), dir, even),
    list(character())
  )
  plan <- .gh_split_plan(
    names(sizes),
    dir,
    list(size = 120, files = Inf, mode = "fixed")
  )
  expect_identical(plan$paths, "d")
  expect_equal(plan$count, 5)
  expect_identical(
    .gh_split_part_names("out-v1.zip", 2),
    c("out-v1-part01of02.zip", "out-v1-part02of02.zip")
  )
})

test_that("split settings resolve per label and validate", {
  split <- list(
    `max-size` = "1KB",
    output = list(`max-files` = 2L, mode = "even"),
    `raw-data` = FALSE
  )
  expect_identical(
    .gh_split_for("output-v1.2.3.zip", split),
    list(size = 1024, files = 2L, mode = "even")
  )
  expect_null(.gh_split_for("raw-data-v1.2.3.zip", split))
  expect_identical(.gh_split_for("docs.zip", split)$size, 1024)
  expect_null(.gh_split_for("docs.zip", NULL))
  labels <- c("output", "raw-data", "docs")
  expect_true(.gh_split_check(split, "x.split", labels))
  expect_error(
    .gh_split_check(list(other = FALSE), "x.split", labels),
    "x.split"
  )
  expect_error(
    .gh_split_check(list(`max-size` = "lots"), "x.split", labels),
    "max-size must be a size"
  )
  expect_error(
    .gh_split_check(list(`max-files` = 1L), "x.split", c(labels, "mode")),
    "clashes with a split setting"
  )
})

test_that("a release lists a complete set of parts as one archive", {
  part <- function(name, id) list(name = name, id = id, size = 1)
  assets <- list(
    part("out-v1-part02of02.zip", 2),
    part("out-v1-part01of02.zip", 1),
    part("raw-v1-part01of02.zip", 3),
    part("docs.zip", 4)
  )
  grouped <- .gh_parts_group(assets)
  names_grouped <- vapply(grouped, `[[`, "", "name")
  expect_setequal(
    names_grouped,
    c("docs.zip", "raw-v1-part01of02.zip", "out-v1.zip")
  )
  out <- grouped[[which(names_grouped == "out-v1.zip")]]
  expect_identical(
    vapply(out$parts, `[[`, "", "name"),
    c("out-v1-part01of02.zip", "out-v1-part02of02.zip")
  )
})

test_that("a split archive is published in parts and restored whole", {
  skip_if(.is_test_cran())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  .test_local_github_releases(
    "published",
    repo = "fixture/destination",
    checkout_repo = "fixture/source"
  )
  usethis::with_project(project, {
    config <- .yml_get("default")
    config$build$steps <- character()
    config$build$local <- NULL
    config$build$dest <- list(
      share = list(content = "raw-data", split = list(`max-files` = 2L))
    )
    config$remotes$github <- list(
      share = list(repo = "fixture/destination", tag = "published")
    )
    .yml_set(config)
    projr_version_set("1.2.2-1")
    raw <- config$directories[["raw-data"]]$path
    dir.create(raw, showWarnings = FALSE)
    for (name in c("a.txt", "b.txt", "c.txt")) {
      writeLines(name, file.path(raw, name))
    }
    projr_build_patch("split", project = project)
    assets <- names(
      .gh_read_release_all(
        "fixture/destination",
        "published",
        NULL
      )$assets
    )
    expect_setequal(
      assets,
      c(
        "raw-data-v1.2.3-part01of02.zip",
        "raw-data-v1.2.3-part02of02.zip",
        "projr.zip"
      )
    )
    result <- projr_get_github(remote = "share", out = "out")
    expect_setequal(
      list.files(result[["raw-data"]]),
      c("a.txt", "b.txt", "c.txt")
    )
  })
})

test_that("oversized directory and raw file group members restore at their exact paths", {
  skip_if(.is_test_cran())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  .test_local_github_releases(
    "published",
    repo = "fixture/destination",
    checkout_repo = "fixture/source"
  )
  usethis::with_project(project, {
    config <- .yml_get("default")
    config$build$steps <- character()
    config$build$local <- NULL
    config$files$raw <- list(paths = c("one.rar", "two.txt"))
    labels <- c("raw-data", "files-raw")
    config$build$dest <- list(
      share = list(content = labels, split = list(`max-size` = 256))
    )
    config$remotes$github <- list(
      share = list(repo = "fixture/destination", tag = "published")
    )
    .yml_set(config)
    projr_version_set("1.2.2-1")
    dir <- config$directories[["raw-data"]]$path
    fs::dir_create(file.path(dir, "nested"))
    files <- c(
      file.path(dir, c("nested/three.rar", "note.txt", "near.bin")),
      "one.rar",
      "two.txt"
    )
    for (i in seq_along(files)) {
      writeBin(
        as.raw((seq_len(c(701, 13, 250, 530, 5)[i]) + i) %% 256),
        files[i]
      )
    }
    expected <- .hash_file(files, algorithm = "sha256")
    projr_build_patch("chunked", project = project)
    release <- .gh_read_release_all("fixture/destination", "published", NULL)
    parts <- release$assets[grepl("-part", names(release$assets))]
    expect_true(all(vapply(parts, function(x) x$size <= 256, TRUE)))
    expect_true(any(endsWith(names(parts), ".zip")))
    expect_true(any(endsWith(names(parts), ".bin")))
    unlink(files)
    expect_true(
      projr_restore_check(labels, destination = "share", verify = TRUE)$ok
    )
    expect_true(projr_restore(labels, destination = "share"))
    expect_identical(.hash_file(files, algorithm = "sha256"), expected)
  })
})

test_that("a single near-limit file uses bounded parts even when its path needs splitting", {
  .test_local_github_releases("published")
  withr::local_options(projr.github.split = list(`max-size` = 4))
  dir <- withr::local_tempdir()
  out <- withr::local_tempdir()
  remote <- c(tag = "published", fn = "raw.zip")
  writeBin(as.raw(0:3), file.path(dir, "exact.bin"))
  .remote_file_add_github("exact.bin", dir, remote, replace = TRUE)
  parts <- .gh_read_release_all("fixture/project", "published", NULL)$assets
  expect_equal(vapply(unname(parts), function(x) x$size, 0), c(4, 4, 4, 1))
  expect_false("raw.zip" %in% names(.gh_parts_group(parts[-1])))
  expect_false("raw.zip" %in% names(.gh_parts_group(c(parts, parts[1]))))
  expect_identical(
    .gh_split_part_names("raw.zip", 1e6, 1L),
    "raw-part0000001of1000000.zip"
  )
  .remote_file_get_all_github(remote, out)
  expect_identical(readBin(file.path(out, "exact.bin"), "raw", 5), as.raw(0:3))
})

test_that("split files reject damage, unsafe paths, duplicates and excessive total sizes", {
  dir <- withr::local_tempdir()
  writeLines("original", file.path(dir, "raw.zip"))
  bytes <- as.raw(0:7)
  original <- withr::local_tempfile()
  writeBin(bytes, original)
  hash <- .gh_split_checksum(
    .hash_file_batch(original, "cpp", "sha256"),
    charToRaw("x")
  )
  data <- list(bytes[1:4], bytes[5:8], charToRaw("x"))
  names <- paste0(
    "raw-part0",
    1:3,
    "of03",
    c(".bin", ".bin", paste0("-", hash, ".path"))
  )
  parts <- lapply(seq_along(names), function(i) list(id = i, name = names[i]))
  local_mocked_bindings(.remote_file_get_all_github_httr = function(
    repo,
    tag,
    fn,
    dest_dir,
    api_url,
    token,
    asset,
    local_name
  ) {
    file <- file.path(dest_dir, local_name)
    writeBin(data[[asset$id]], file)
    file
  })
  restore <- function(files = parts) {
    .gh_parts_download(
      "fixture/project",
      "tag",
      list(parts = files),
      "raw.zip",
      dir,
      NULL,
      NULL
    )
  }
  expect_error(restore(parts[c(2, 1, 3)]), "checksum mismatch")
  expect_error(restore(parts[1:2]), "Incomplete split file")
  expect_error(restore(c(parts, parts)), "Duplicate split file")
  data[[3]] <- charToRaw("changed")
  expect_error(restore(), "checksum mismatch")
  data[[3]] <- charToRaw("../outside")
  expect_error(restore(), "Unsafe path")
  withr::local_envvar(PROJR_MAX_DOWNLOAD_SIZE = "7")
  expect_error(restore(), "size limit")
  expect_identical(list.files(dir), "raw.zip")
  expect_identical(readLines(file.path(dir, "raw.zip")), "original")
})

test_that("a link to an external directory cannot publish oversized files", {
  skip_on_os("windows")
  dir <- withr::local_tempdir()
  other <- withr::local_tempdir()
  writeBin(raw(512), file.path(other, "outside.bin"))
  fs::link_create(other, file.path(dir, "linked"))
  expect_error(
    .gh_split_plan(
      "linked/outside.bin",
      dir,
      list(size = 128, files = Inf, mode = "even")
    ),
    "link"
  )
})

test_that("a same-length edit during upload cannot complete a split file", {
  dir <- withr::local_tempdir()
  file <- file.path(dir, "raw.bin")
  size <- 3 * 65536
  writeBin(raw(size), file)
  plan <- .gh_split_plan(
    "raw.bin",
    dir,
    list(size = 65536, files = Inf, mode = "fixed")
  )
  plan <- .gh_split_prepare(dir, plan, "raw.bin", NULL, dir)
  sent <- character()
  upload <- function(archive, extension) {
    sent <<- c(sent, extension)
    if (length(sent) == 1L) {
      writeBin(rep(as.raw(1), size), file)
    }
    unlink(archive)
  }
  expect_error(
    .gh_split_file(dir, "raw.bin", size, plan, dir, upload),
    "Changed split file"
  )
  expect_identical(sent, ".bin")
})

test_that("a split archive retries verified parts and joins beside the restore destination", {
  skip_if(.is_test_cran())
  skip_if(Sys.which("git") == "")
  project <- .test_setup_project(git = TRUE, rm_engine = TRUE, base_name = "")
  fail <- .test_local_github_releases(
    "published",
    repo = "fixture/destination",
    checkout_repo = "fixture/source"
  )
  usethis::with_project(project, {
    config <- .yml_get("default")
    config$build$steps <- character()
    origin <- withr::local_tempdir()
    .test_git_init_branch("main", origin, bare = TRUE)
    git <- function(...) processx::run("git", c(...))
    git("branch", "-M", "main")
    git("remote", "add", "origin", origin)
    git("push", "-u", "origin", "main")
    config$build$git <- TRUE
    config$build$local <- NULL
    config$build$dest <- list(
      share = list(content = "raw-data", split = list(`max-size` = 256))
    )
    config$remotes$github <- list(
      share = list(repo = "fixture/destination", tag = "published")
    )
    .yml_set(config)
    projr_version_set("1.2.2-1")
    dir <- config$directories[["raw-data"]]$path
    fs::dir_create(dir)
    path <- file.path(dir, "survey.rar")
    bytes <- as.raw(seq_len(701) %% 256)
    writeBin(bytes, path)
    note <- file.path(dir, "s")
    writeLines("small", note)
    withr::local_envvar(TZ = "UTC")
    fail("raw-data-v1.2.3-part03of05.bin", times = 2L)
    expect_error(projr_build_patch("chunked", project = project), "503")
    first <- function() {
      assets <- .gh_read_release_all(
        "fixture/destination",
        "published",
        NULL
      )$assets
      vapply(
        assets[paste0("raw-data-v1.2.3-part", c("01of05.zip", "02of05.bin"))],
        function(x) x$id,
        numeric(1)
      )
    }
    ids <- first()
    withr::local_envvar(TZ = "Africa/Johannesburg")
    fail("raw-data-v1.2.3-part03of05.bin", stored = TRUE)
    expect_true(projr_publish_retry(project = project))
    expect_identical(Sys.getenv("TZ"), "Africa/Johannesburg")
    expect_identical(first(), ids)
    unlink(c(path, note))
    unpack <- .restore_build_unpack
    checked <- FALSE
    local_mocked_bindings(.restore_build_unpack = function(
      zip,
      directory,
      ...
    ) {
      expect_true(fs::path_has_parent(zip, dirname(directory)))
      expect_false(fs::path_has_parent(zip, directory))
      checked <<- TRUE
      unpack(zip, directory, ...)
    })
    expect_true(projr_restore("raw-data", destination = "share"))
    expect_true(checked)
    expect_identical(readBin(path, "raw", 702), bytes)
    expect_identical(readLines(note), "small")
  })
})

test_that("retry refuses a same-sized conflicting part without replacing it", {
  .test_local_github_releases("published")
  withr::local_options(projr.github.split = list(`max-size` = 128))
  dir <- withr::local_tempdir()
  remote <- c(tag = "published", fn = "raw.zip")
  writeBin(raw(256), file.path(dir, "sample.bin"))
  other <- file.path(dir, "raw-part01of03.bin")
  writeBin(rep(as.raw(1), 128), other)
  asset <- .gh_release_asset_upload_httr("fixture/project", "published", other)
  expect_error(
    .remote_file_add_github("sample.bin", dir, remote, replace = TRUE),
    "Conflicting release part"
  )
  release <- .gh_read_release_all("fixture/project", "published", NULL)
  expect_named(release$assets, basename(other))
  expect_identical(release$assets[[1L]]$id, asset$id)
})

test_that("a stale split position cannot be reused under another filename", {
  .test_local_github_releases("published")
  withr::local_options(projr.github.split = list(`max-size` = 128))
  dir <- withr::local_tempdir()
  writeBin(as.raw(0:255), file.path(dir, "sample.bin"))
  writeLines("old", file.path(dir, "y"))
  stale <- .zip_file("y", dir, "raw-part01of03.zip", dir)
  asset <- .gh_release_asset_upload_httr("fixture/project", "published", stale)
  remote <- c(tag = "published", fn = "raw.zip")
  expect_error(
    .remote_file_add_github("sample.bin", dir, remote, replace = TRUE),
    "Conflicting release part: raw-part01of03.zip"
  )
  release <- .gh_read_release_all("fixture/project", "published", NULL)
  expect_named(release$assets, basename(stale))
  expect_identical(release$assets[[1L]]$id, asset$id)
})

test_that("a stored final part survives a lost response without leaving the latest release locked", {
  skip_if(.is_test_cran())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  fail <- .test_local_github_releases(
    "published",
    repo = "fixture/destination",
    checkout_repo = "fixture/source"
  )
  usethis::with_project(project, {
    config <- .yml_get("default")
    config$build$steps <- character()
    config$build$local <- NULL
    config$build$dest <- list(
      share = list(content = "raw-data", split = list(`max-size` = 128))
    )
    config$remotes$github <- list(
      share = list(
        structure = "latest",
        repo = "fixture/destination",
        tag = "published"
      )
    )
    .yml_set(config)
    projr_version_set("1.2.2-1")
    dir <- config$directories[["raw-data"]]$path
    fs::dir_create(dir)
    path <- file.path(dir, "x.bin")
    writeBin(raw(1), path)
    projr_build_patch("first", project = project)
    writeBin(as.raw(0:255), path)
    hash <- .gh_split_checksum(
      .hash_file_batch(path, "cpp", "sha256"),
      charToRaw("x.bin")
    )
    final <- paste0("raw-data-part03of03-", hash, ".path")
    fail(final, stored = TRUE)
    expect_true(projr_build_patch("chunked", project = project))
    release <- .gh_read_release_all("fixture/destination", "published", NULL)
    expect_true(final %in% names(release$assets))
    expect_false("projr-manifest.lock" %in% names(release$assets))
    unlink(path)
    expect_true(projr_restore("raw-data", destination = "share"))
    expect_identical(readBin(path, "raw", 257), as.raw(0:255))
  })
})

test_that("split preflight checks path positions and rejects ambiguous archives", {
  dir <- withr::local_tempdir()
  writeBin(raw(5), file.path(dir, "sample.bin"))
  plan <- .gh_split_plan(
    "sample.bin",
    dir,
    list(size = 4, files = Inf, mode = "fixed")
  )
  asset <- function(name) list(name = name)
  check <- function(...) .gh_split_previous(list(...), "raw.zip", plan)
  expect_error(
    check(asset("raw.zip"), asset("raw.zip")),
    "Multiple release archives"
  )
  expect_error(check(asset("raw-part04of05.bin")), "Conflicting release part")
  expect_error(check(asset("raw-part1of5.bin")), "Conflicting release part")
  expect_error(
    check(asset(paste0("raw-part05of05-", strrep("0", 64), ".path"))),
    "Conflicting release part"
  )
  expect_named(
    check(
      asset("raw-part03of05.path"),
      asset("raw-part01of06.zip"),
      asset("raw-part02of05.bin"),
      asset("raw-part01of05.bin")
    ),
    c("3", "2", "1")
  )
})

test_that("a later split input cannot change while an earlier part uploads", {
  skip_if(.is_test_cran())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  repo <- "fixture/destination"
  .test_local_github_releases(
    "published",
    repo = repo,
    checkout_repo = "fixture/source"
  )
  usethis::with_project(project, {
    config <- .yml_get("default")
    config$build$steps <- character()
    config$build$local <- NULL
    config$build$dest <- list(
      share = list(content = "raw-data", split = list(`max-size` = 128))
    )
    config$remotes$github <- list(share = list(repo = repo, tag = "published"))
    .yml_set(config)
    dir <- config$directories[["raw-data"]]$path
    fs::dir_create(dir)
    writeBin(as.raw(0:5), file.path(dir, "x.bin"))
    later <- file.path(dir, "y.bin")
    writeBin(as.raw(0:255), later)
    send <- .gh_release_asset_upload_httr
    local_mocked_bindings(.gh_release_asset_upload_httr = function(...) {
      result <- send(...)
      if (endsWith(list(...)$asset_name %||% "", "part01of04.zip")) {
        writeBin(as.raw(255:0), later)
      }
      result
    })
    expect_error(
      projr_build_patch("edited", project = project),
      "Changed split file: y.bin"
    )
    assets <- .gh_read_release_all(repo, "published", NULL)$assets
    expect_false(any(grepl("[.](bin|path)$", names(assets))))
    withr::local_options(projr.github.split = list(`max-size` = 128))
    expect_error(
      .remote_file_add_github(
        c("x.bin", "y.bin"),
        dir,
        c(tag = "published", fn = "raw-data.zip"),
        replace = TRUE,
        label = "raw-data"
      ),
      "changed after recording the manifest"
    )
  })
})

test_that("a later ZIP group or binary file must match the original split selection", {
  dir <- withr::local_tempdir()
  paths <- c("x.bin", "y.bin")
  remote <- c(tag = "published", fn = "raw.zip")
  withr::local_options(projr.github.split = list(`max-size` = 128))
  .test_local_github_releases("published")
  local_mocked_bindings(.gh_release_asset_upload_httr = function(...) {
    writeBin(rev(bytes), file.path(dir, "y.bin"))
  })
  for (bytes in list(as.raw(0:5), as.raw(0:255))) {
    for (path in paths) {
      writeBin(bytes, file.path(dir, path))
    }
    expect_error(
      .remote_file_add_github(paths, dir, remote, replace = TRUE),
      "Changed split file: y.bin"
    )
  }
})

test_that("retry leaves a gap before conflicting later release parts untouched", {
  .test_local_github_releases("published")
  withr::local_options(projr.github.split = list(`max-size` = 128))
  dir <- withr::local_tempdir()
  remote <- c(tag = "published", fn = "raw.zip")
  path <- file.path(dir, "x.bin")
  writeBin(as.raw(0:255), path)
  hash <- .gh_split_checksum(
    .hash_file_batch(path, "cpp", "sha256"),
    charToRaw("x.bin")
  )
  preload <- function(name, bytes) {
    file <- file.path(dir, name)
    writeBin(bytes, file)
    .gh_release_asset_upload_httr("fixture/project", "published", file)
  }
  preload("raw-part02of03.bin", rep(as.raw(1), 128))
  preload(paste0("raw-part03of03-", hash, ".path"), charToRaw("x.bin"))
  assets <- function() {
    .gh_read_release_all("fixture/project", "published", NULL)$assets
  }
  before <- assets()
  expect_error(
    .remote_file_add_github("x.bin", dir, remote, replace = TRUE),
    "Conflicting release parts"
  )
  expect_identical(assets(), before)
})

test_that("verification releases each reassembled download even on a hash mismatch", {
  .test_local_github_releases("published")
  withr::local_options(projr.github.split = list(`max-size` = 128))
  dir <- withr::local_tempdir()
  workspace <- withr::local_tempdir()
  writeLines("keep", file.path(workspace, "other"))
  file <- file.path(dir, "x.bin")
  writeBin(as.raw(0:255), file)
  remote <- c(tag = "published", fn = "raw.zip")
  .remote_file_add_github("x.bin", dir, remote, replace = TRUE)
  source <- list(
    repo = "fixture/project",
    tag = "published",
    assets = "raw.zip",
    append = TRUE,
    structure = "latest"
  )
  check <- function() {
    snap <- list(files = c(x.bin = .hash_file_batch(file, "cpp", "md5")))
    result <- .check_github_payload(
      source,
      "raw",
      "v1.2.3",
      snap,
      workspace,
      list(),
      TRUE
    )
    expect_identical(
      list.files(workspace, recursive = TRUE, all.files = TRUE),
      "other"
    )
    result
  }
  expect_true(check()$verified)
  writeBin(as.raw(255:0), file)
  expect_identical(check()$status, "verification_failed")
})

test_that("a ZIP at the split limit fits even when compression expands its bytes", {
  .test_local_github_releases("published")
  limit <- 128 * 1024
  withr::local_options(projr.github.split = list(`max-size` = limit))
  dir <- withr::local_tempdir()
  withr::local_seed(12)
  note <- as.raw(sample.int(256, limit - 114, replace = TRUE) - 1L)
  writeBin(note, file.path(dir, "note.bin"))
  writeBin(raw(200000), file.path(dir, "big.rar"))
  for (mixed in c(FALSE, TRUE)) {
    remote <- c(
      tag = "published",
      fn = if (mixed) "mixed.zip" else "single.zip"
    )
    files <- c("note.bin", if (mixed) "big.rar")
    .remote_file_add_github(files, dir, remote, replace = TRUE)
    assets <- .gh_read_release_all("fixture/project", "published", NULL)$assets
    zip <- if (mixed) "mixed-part01of04.zip" else "single.zip"
    expect_equal(assets[[zip]]$size, limit)
    out <- withr::local_tempdir()
    .remote_file_get_all_github(remote, out)
    expect_identical(readBin(file.path(out, "note.bin"), "raw", limit), note)
    if (mixed) {
      expect_identical(
        readBin(file.path(out, "big.rar"), "raw", 200001),
        raw(200000)
      )
    }
  }
})

test_that("an exact label takes precedence over a version-like suffix", {
  overrides <- list(`raw-data` = FALSE, `raw-data-v2` = list(`max-size` = 128))
  for (split in list(overrides, rev(overrides))) {
    name <- "raw-data-v2-v0.0.1.zip"
    expect_equal(.gh_split_for(name, split, label = "raw-data-v2")$size, 128)
    expect_null(.gh_split_for("raw-data-v2.zip", split, label = "raw-data"))
    expect_equal(.gh_split_for(name, split)$size, 128)
  }
  defaults <- list(`max-size` = 256, `raw-data` = FALSE)
  expect_equal(
    .gh_split_for("raw-data-v2.zip", defaults, label = "raw-data-v2")$size,
    256
  )
})

test_that("a later label shrinking into a single ZIP still requires the recorded bytes", {
  skip_if(.is_test_cran())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  repo <- "fixture/destination"
  .test_local_github_releases(
    "published",
    repo = repo,
    checkout_repo = "fixture/source"
  )
  usethis::with_project(project, {
    config <- .yml_get("default")
    config$build$steps <- character()
    config$build$local <- NULL
    config$directories[["raw-other"]] <- list(path = "other")
    config$build$dest <- list(
      share = list(
        content = c("raw-data", "raw-other"),
        split = list(`max-size` = 128)
      )
    )
    config$remotes$github <- list(share = list(repo = repo, tag = "published"))
    .yml_set(config)
    dir <- config$directories[["raw-data"]]$path
    fs::dir_create(c(dir, "other"))
    writeBin(as.raw(0:255), file.path(dir, "x.bin"))
    later <- file.path("other", "y.bin")
    writeBin(as.raw(255:0), later)
    send <- .gh_release_asset_upload_httr
    local_mocked_bindings(.gh_release_asset_upload_httr = function(...) {
      result <- send(...)
      if (endsWith(list(...)$asset_name %||% "", "part01of03.bin")) {
        writeBin(as.raw(1:3), later)
      }
      result
    })
    expect_error(
      projr_build_patch("edited", project = project),
      "changed after recording the manifest for raw-other"
    )
    assets <- .gh_read_release_all(repo, "published", NULL)$assets
    expect_false(any(startsWith(names(assets), "raw-other-")))
  })
})

test_that("single split-enabled ZIP contents are checked before upload", {
  .test_local_github_releases("published")
  withr::local_options(projr.github.split = list(`max-size` = 128))
  dir <- withr::local_tempdir()
  remote <- c(tag = "published", fn = "raw.zip")
  path <- file.path(dir, "x")
  writeBin(as.raw(1:3), path)
  zip <- .gh_split_zip
  local_mocked_bindings(.gh_split_zip = function(...) {
    writeBin(as.raw(3:1), path)
    zip(...)
  })
  expect_error(
    .remote_file_add_github("x", dir, remote, replace = TRUE),
    "Changed split file: x"
  )
  expect_length(
    .gh_read_release_all("fixture/project", "published", NULL)$assets,
    0
  )
})

test_that("long split backup names stay relative to their own journal", {
  journal <- file.path(
    tempdir(),
    ".projr/publication-recovery",
    .stage_digest("share")
  )
  part <- paste0(
    "assets/104/",
    strrep("a", 90),
    "-raw-data-part03of03-",
    strrep("b", 64),
    ".path"
  )
  path <- file.path(journal, part)
  expect_gt(nchar(path), 260L)
  expect_identical(.path_entry_names(path, journal), part)
  other <- file.path(paste0(journal, "-other"), "payload")
  expect_error(
    .path_join_remote(journal, .path_entry_names(other, journal)),
    "Unsafe path"
  )
})

test_that("failed latest replacement restores the old parts or single ZIP", {
  skip_if(.is_test_cran())
  check <- function(initial, replacement, mutate = FALSE) {
    project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
    repo <- "fixture/destination"
    fail <- .test_local_github_releases(
      "published",
      repo = repo,
      checkout_repo = "fixture/source"
    )
    usethis::with_project(project, {
      config <- .yml_get("default")
      config$build$steps <- character()
      config$build$local <- NULL
      config$build$dest <- list(
        share = list(content = "raw-data", split = list(`max-size` = 128))
      )
      config$remotes$github <- list(
        share = list(repo = repo, tag = "published", structure = "latest")
      )
      .yml_set(config)
      dir <- config$directories[["raw-data"]]$path
      fs::dir_create(dir)
      path <- file.path(dir, "x.bin")
      writeBin(initial, path)
      projr_build_patch("first", project = project)
      physical <- function() {
        names(.gh_read_release_all(repo, "published", NULL)$assets)
      }
      before <- physical()
      writeBin(replacement, path)
      if (mutate) {
        # Present the expected bytes only for a separate manifest read.
        # The upload and its checksums would otherwise agree on wrong bytes.
        path <- normalizePath(path)
        other <- rep(as.raw(2), length(replacement))
        send <- .remote_file_add_github
        verify <- .restore_build_hashes
        sending <- FALSE
        local_mocked_bindings(
          .remote_file_add_github = function(...) {
            if (!identical(list(...)$label, "raw-data")) {
              return(send(...))
            }
            sending <<- TRUE
            on.exit(sending <<- FALSE)
            writeBin(other, path)
            send(...)
          },
          .restore_build_hashes = function(...) {
            if (sending) {
              writeBin(replacement, path)
              on.exit(writeBin(other, path))
            }
            verify(...)
          }
        )
        expect_error(
          projr_build_patch("second", project = project),
          "changed after recording the manifest for raw-data"
        )
      } else {
        fail("projr.zip", times = 2L)
        expect_error(projr_build_patch("second", project = project), "503")
      }
      expect_setequal(physical(), before)
      out <- projr_get_github(remote = "share", out = "out")
      expect_identical(
        readBin(file.path(out[["raw-data"]], "x.bin"), "raw", 257),
        initial
      )
    })
  }
  check(as.raw(0:255), raw(3))
  check(raw(3), as.raw(0:255))
  for (n in c(3, 256)) {
    check(raw(n), rep(as.raw(1), n), mutate = TRUE)
  }
})

test_that("split preparation checks mixed manifest formats in the upload read", {
  dir <- withr::local_tempdir()
  paths <- c("bare", "sha", "md5", "blake", "retained")
  sizes <- c(0, 3, 256, 131073, 1)
  for (i in seq_along(paths)) {
    writeBin(raw(sizes[[i]]), file.path(dir, paths[[i]]))
  }
  selected <- paths[4:1]
  hashes <- vapply(
    seq_along(selected),
    function(i) {
      .hash_file(
        file.path(dir, selected[[i]]),
        engine = "cpp",
        cores = 1L,
        algorithm = c("blake3", "md5", "sha256", "md5")[[i]],
        prefix = i != 4L
      )
    },
    ""
  )
  local_mocked_bindings(.dsl_get_manifest_source = function(label) {
    data.frame(fn = selected, hash = hashes)
  })
  for (size in c(65537, Inf)) {
    plan <- .gh_split_plan(
      paths,
      dir,
      list(size = size, files = 2, mode = "even")
    )
    prepared <- .gh_split_prepare(dir, plan, selected, "raw-data", dir)
    expect_identical(
      unname(prepared$hashes[paths]),
      .hash_file_batch(file.path(dir, paths), "cpp", "sha256")
    )
    for (i in seq_along(selected)) {
      saved <- hashes[[i]]
      hashes[[i]] <- sub(".$", if (endsWith(saved, "0")) "1" else "0", saved)
      expect_error(
        .gh_split_prepare(dir, plan, selected, "raw-data", dir),
        "changed after recording the manifest"
      )
      hashes[[i]] <- saved
    }
  }
})

test_that("split ZIP verification accepts a colon in a Unix filename", {
  skip_on_os("windows")
  .test_local_github_releases("published")
  withr::local_options(projr.github.split = list(`max-size` = 192))
  dir <- withr::local_tempdir()
  out <- withr::local_tempdir()
  note <- "sub/report-11:00.csv"
  fs::dir_create(file.path(dir, "sub"))
  writeBin(as.raw(1:3), file.path(dir, note))
  writeBin(as.raw(0:255), file.path(dir, "sample.rar"))
  remote <- c(tag = "published", fn = "raw.zip")
  .remote_file_add_github(c(note, "sample.rar"), dir, remote, replace = TRUE)
  .remote_file_get_all_github(remote, out)
  expect_identical(readBin(file.path(out, note), "raw", 4), as.raw(1:3))
  expect_identical(
    readBin(file.path(out, "sample.rar"), "raw", 257),
    as.raw(0:255)
  )
})

test_that("latest archives cannot use numbered part names even when unsplit", {
  skip_if(.is_test_cran())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  repo <- "fixture/destination"
  .test_local_github_releases(
    "published",
    repo = repo,
    checkout_repo = "fixture/source"
  )
  usethis::with_project(project, {
    config <- .yml_get("default")
    config$build$steps <- character()
    config$build$local <- NULL
    label <- "raw-data-part01of03"
    config$directories[[label]] <- list(path = "other")
    config$build$dest <- list(share = list(content = c("raw-data", label)))
    config$remotes$github <- list(
      share = list(repo = repo, tag = "published", structure = "latest")
    )
    dir <- config$directories[["raw-data"]]$path
    fs::dir_create(c(dir, "other"))
    writeBin(as.raw(0:255), file.path(dir, "x.bin"))
    writeBin(as.raw(1:3), file.path("other", "s"))
    for (split in list(FALSE, list(`max-size` = 128))) {
      config$build$dest$share$split <- split
      .yml_set(config)
      expect_error(
        projr_build_patch("collision", project = project),
        "reserved for split release parts"
      )
      expect_length(.gh_read_release_all(repo, "published", NULL)$assets, 0L)
    }
    config$remotes$github$share$structure <- "archive"
    .yml_set(config)
    expect_true(projr_build_patch("versioned", project = project))
    unlink(file.path("other", "s"))
    expect_true(projr_restore(label, destination = "share"))
    expect_identical(readBin(file.path("other", "s"), "raw", 4), as.raw(1:3))
  })
})

test_that("legacy archive names cannot be mistaken for reusable parts", {
  expect_error(
    .gh_split_check_name("part01of03.zip", prefix = "raw-data"),
    "reserved for split release parts"
  )
  alias <- list(
    path = "raw-data-part01of03.zip",
    structure = "latest",
    `path-append-label` = FALSE
  )
  expect_error(
    .gh_split_check_archives(
      list(list(target = alias, labels = "other")),
      NULL,
      list(),
      "1.2.3"
    ),
    "reserved for split release parts"
  )
  target <- list(structure = "archive", `path-append-label` = TRUE)
  entries <- list(list(target = target, labels = "raw-data"))
  for (suffix in c("", "-empty")) {
    name <- paste0("raw-data-v1.2.3", suffix, "-part01of01.zip")
    assets <- .gh_parts_group(list(list(name = name, id = 1L)))
    check <- function(published, version) {
      .gh_split_check_archives(entries, published, assets, version)
    }
    expect_error(check(name, "1.2.3"), "previously published archive")
    expect_no_error(check(name, "1.2.4"))
    expect_no_error(check("raw-data-v1.2.3.zip", "1.2.3"))
  }
})

test_that("long member paths round trip with size and file-count splitting", {
  skip_on_os("windows")
  .test_local_github_releases("published")
  dir <- withr::local_tempdir()
  path <- paste0(strrep("abc/", 63), "note")
  fs::dir_create(dirname(file.path(dir, path)))
  writeBin(as.raw(1:3), file.path(dir, path))
  writeBin(raw(1030), file.path(dir, "x.rar"))
  for (split in list(list(`max-size` = 1024), list(`max-files` = 1L))) {
    withr::local_options(projr.github.split = split)
    out <- withr::local_tempdir()
    remote <- c(tag = "published", fn = "raw-v1.2.3.zip")
    .remote_file_add_github(c(path, "x.rar"), dir, remote, replace = TRUE)
    .remote_file_get_all_github(remote, out)
    expect_identical(readBin(file.path(out, path), "raw", 4), as.raw(1:3))
    expect_identical(readBin(file.path(out, "x.rar"), "raw", 1031), raw(1030))
  }
})

test_that("latest split names round trip at 255 bytes and fail at 256", {
  skip_if(.is_test_cran())
  skip_on_os("windows")
  check <- function(n) {
    project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
    repo <- "fixture/destination"
    .test_local_github_releases(
      "published",
      repo = repo,
      checkout_repo = "fixture/source"
    )
    usethis::with_project(project, {
      config <- .yml_get("default")
      config$build$steps <- character()
      config$build$local <- NULL
      label <- paste0("raw-", strrep("a", n))
      config$directories[[label]] <- list(path = "other")
      config$build$dest <- list(
        share = list(content = label, split = list(`max-size` = 128))
      )
      config$remotes$github <- list(
        share = list(repo = repo, tag = "published", structure = "latest")
      )
      .yml_set(config)
      fs::dir_create("other")
      path <- "other/x.bin"
      writeBin(as.raw(0:255), path)
      assets <- function() .gh_read_release_all(repo, "published", NULL)$assets
      if (n == 171) {
        expect_error(
          projr_build_patch("too long", project = project),
          "exceeds 255 bytes"
        )
        expect_length(assets(), 0L)
      } else {
        expect_true(projr_build_patch("fits", project = project))
        expect_equal(max(nchar(names(assets()), "bytes")), 255L)
        download <- .change_get_file_dir_github
        copies <- character()
        local_mocked_bindings(.change_get_file_dir_github = function(
          remote,
          dir
        ) {
          download(remote, dir)
          copies <<- c(copies, dir)
          dir
        })
        expect_true(projr_build_patch("unchanged", project = project))
        expect_true(length(copies) > 0)
        expect_false(any(dir.exists(copies)))
        unlink(path)
        expect_true(projr_restore(label, destination = "share"))
        expect_identical(readBin(path, "raw", 257), as.raw(0:255))
      }
    })
  }
  check(170)
  check(171)
})

test_that("wider numbering cannot displace a valid split archive", {
  .test_local_github_releases("published")
  withr::local_options(projr.github.split = list(`max-size` = 128))
  dir <- withr::local_tempdir()
  remote <- c(tag = "published", fn = paste0(strrep("a", 174), ".zip"))
  path <- file.path(dir, "x")
  writeBin(raw(256), path)
  send <- function() .remote_file_add_github("x", dir, remote, replace = TRUE)
  send()
  assets <- function() {
    .gh_read_release_all("fixture/project", "published", NULL)$assets
  }
  before <- assets()
  expect_length(before, 3L)
  writeBin(raw(99 * 128), path)
  expect_error(send(), "exceeds 255 bytes")
  expect_identical(assets(), before)
  withr::local_options(projr.github.prefix = "p")
  plan <- list(count = 2L, paths = character())
  expect_no_error(.gh_split_check_length(
    paste0(strrep("a", 238), ".zip"),
    plan
  ))
  expect_error(
    .gh_split_check_length(paste0(strrep("a", 237), "\u00e9.zip"), plan),
    "exceeds 255 bytes"
  )
})

test_that("remote hash removes failed downloads and leaves local sources alone", {
  dir <- withr::local_tempdir()
  file <- file.path(dir, "source")
  writeBin(raw(1), file)
  copy <- NULL
  local_mocked_bindings(
    .remote_file_get_all = function(type, remote, path_dir_save_local) {
      copy <<- path_dir_save_local
      file.copy(file, copy)
      if (remote[["tag"]] == "interrupted") {
        stop("interrupted download")
      }
      copy
    },
    .hash_dir = function(...) stop("interrupted hash")
  )
  expect_error(
    .remote_hash("github", c(tag = "interrupted"), "1.2.3", "raw-data"),
    "interrupted download"
  )
  expect_false(dir.exists(copy))
  expect_error(
    .remote_hash("github", c(tag = "published"), "1.2.3", "raw-data"),
    "interrupted hash"
  )
  expect_false(dir.exists(copy))
  expect_error(
    .remote_hash("local", dir, "1.2.3", "raw-data"),
    "interrupted hash"
  )
  expect_true(file.exists(file))
})

test_that("only complete split file sequences become virtual assets", {
  end <- paste0("-", strrep("a", 64), ".path")
  parts <- function(extensions) {
    names <- .gh_split_part_names(
      "raw.zip",
      length(extensions),
      extension = extensions
    )
    lapply(seq_along(names), function(i) list(name = names[i], id = i))
  }
  for (extensions in list(
    c(".bin", ".bin"),
    c(".bin", ".path"),
    c(".bin", ".zip"),
    c(".path", ".bin", end),
    c(end, ".zip"),
    c(".zip", end, ".path")
  )) {
    assets <- parts(extensions)
    expect_identical(.gh_parts_group(assets), assets)
  }
  bad <- parts(c(".bin", end))
  bad[[1]]$name <- "raw-part1of2.bin"
  expect_identical(.gh_parts_group(bad), bad)
  for (extensions in list(
    c(".zip", ".zip"),
    end,
    c(".zip", ".bin", ".path", ".path", end, end, ".bin", end)
  )) {
    assets <- parts(extensions)
    expect_identical(.gh_parts_group(rev(assets))[[1L]]$parts, assets)
  }
})

test_that("latest sync preserves unrelated numbered binaries and literal tilde paths", {
  skip_if(.is_test_cran())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  repo <- "fixture/destination"
  .test_local_github_releases(
    "published",
    repo = repo,
    checkout_repo = "fixture/source"
  )
  dir <- withr::local_tempdir()
  usethis::with_project(project, {
    config <- .yml_get("default")
    config$build$steps <- character()
    config$build$local <- NULL
    config$build$dest <- list(
      share = list(content = "raw-data", split = list(`max-size` = 128))
    )
    config$remotes$github <- list(
      share = list(repo = repo, tag = "published", structure = "latest")
    )
    .yml_set(config)
    raw <- config$directories[["raw-data"]]$path
    fs::dir_create(file.path(raw, "~"))
    path <- file.path(raw, "survey.rar")
    writeBin(as.raw(0:1), path)
    expect_true(projr_build_patch("first", project = project))
    other <- sprintf("raw-data-empty-part%02dof02.bin", 1:2)
    for (name in other) {
      file <- file.path(dir, name)
      writeBin(as.raw(1:3), file)
      .gh_release_asset_upload_httr(repo, "published", file)
    }
    ids <- function() {
      assets <- .gh_read_release_all(repo, "published", NULL)$assets
      lapply(assets[other], `[[`, "id")
    }
    before <- ids()
    expect_false(any(vapply(before, is.null, TRUE)))
    small <- file.path(raw, "~/x")
    writeBin(as.raw(0:255), path)
    writeBin(as.raw(1:3), small)
    expect_true(projr_build_patch("second", project = project))
    expect_identical(ids(), before)
    unlink(c(path, small))
    expect_true(projr_restore("raw-data", destination = "share"))
    expect_identical(readBin(path, "raw", 257), as.raw(0:255))
    expect_identical(readBin(small, "raw", 4), as.raw(1:3))
  })
})

test_that("only ordinary destinations stage transfers of a shared split label", {
  skip_if(.is_test_cran())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  repo <- "fixture/destination"
  .test_local_github_releases(
    "published",
    repo = repo,
    checkout_repo = "fixture/source"
  )
  usethis::with_project(project, {
    config <- .yml_get("default")
    config$build$steps <- character()
    config$build$local <- NULL
    config$build$dest <- list(
      share = list(content = "raw-data", split = list(`max-files` = 1L))
    )
    config$remotes$github <- list(share = list(repo = repo, tag = "published"))
    .yml_set(config)
    dir <- config$directories[["raw-data"]]$path
    fs::dir_create(dir)
    writeLines("first", file.path(dir, "x"))
    writeLines("second", file.path(dir, "y"))
    stage <- .pub_transfer_stage
    stages <- 0L
    local_mocked_bindings(.pub_transfer_stage = function() {
      stages <<- stages + 1L
      stage()
    })
    expect_true(projr_build_patch("Split", project = project))
    expect_identical(stages, 0L)
    assets <- .gh_read_release_all(repo, "published", NULL)$assets
    expect_equal(sum(grepl("part0[12]of02[.]zip$", names(assets))), 2L)

    archive <- withr::local_tempdir()
    config$remotes$local <- list(
      copy = list(path = archive, structure = "latest")
    )
    config$build$dest$copy <- list(content = "raw-data")
    .yml_set(config)
    writeLines("changed", file.path(dir, "x"))
    expect_true(projr_build_patch("Both", project = project))
    # One preflight probe and one copy for the local upload.
    expect_identical(stages, 2L)
    expect_identical(readLines(file.path(archive, "raw-data/x")), "changed")
  })
})
