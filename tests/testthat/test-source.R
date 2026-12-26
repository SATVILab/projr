# A local archive with two completed builds of raw-data:
# v0.1.0 has x.txt = "a", y.txt = "b"; v0.2.0 has x.txt = "a2".
.test_source_archive <- function(base, latest = c(x.txt = "a2")) {
  archive <- file.path(base, "archive")
  files <- list(
    "v0.1.0" = c(x.txt = "a", y.txt = "b"),
    "v0.2.0" = latest
  )
  rows <- list()
  for (version in names(files)) {
    dir <- file.path(archive, "raw-data", version)
    fs::dir_create(dir)
    for (fn in names(files[[version]])) {
      path <- file.path(dir, fn)
      fs::dir_create(dirname(path))
      writeLines(files[[version]][[fn]], path)
    }
    rows[[version]] <- data.frame(
      label = "raw-data",
      version = version,
      hash = unname(tools::md5sum(file.path(dir, names(files[[version]])))),
      fn = names(files[[version]])
    )
  }
  .manifest_store_write(
    do.call(rbind, rows),
    file.path(archive, "manifests"),
    legacy_path = NULL
  )
  writeLines("v0.2.0", file.path(archive, "VERSION"))
  archive
}

.test_source_project <- function(base, archive, source) {
  project <- file.path(base, "consumer")
  fs::dir_create(file.path(project, "inputs"))
  yaml::write_yaml(
    list(
      directories = list(`raw-data` = list(path = "inputs")),
      remotes = list(local = list(upstream = list(path = archive))),
      build = list(source = source)
    ),
    file.path(project, "_projr.yml")
  )
  writeLines("v0.0.1-1", file.path(project, "VERSION"))
  project
}

.test_source_run <- function() {
  workspace <- withr::local_tempdir(.local_envir = parent.frame())
  .source_install(.source_plan(workspace))
}

test_that("projr_source preserves inputs and the fetch record without a file list", {
  base <- withr::local_tempdir()
  archive <- .test_source_archive(base)
  project <- .test_source_project(base, archive, "upstream")
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    projr_source(version = "0.1.0")
    tracked <- c("inputs/x.txt", "inputs/y.txt", ".projr/source/raw-data.json")
    before <- tools::md5sum(tracked)
    expect_false(anyNA(before))
    store <- file.path(archive, "manifests")
    index <- .manifest_store_index(store, "raw-data")
    latest <- index[index$version == "v0.2.0", , drop = FALSE]
    expect_true(file.remove(file.path(
      store,
      .remote_manifest_snapshots(latest)
    )))

    expect_error(
      projr_source(),
      "no complete snapshot for raw-data in build v0.2.0"
    )
    expect_identical(tools::md5sum(tracked), before)
  })
})

test_that("projr_source repairs a stale empty fetch record at an exact pin", {
  base <- withr::local_tempdir()
  archive <- .test_source_archive(base)
  project <- .test_source_project(base, archive, "upstream")
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    config <- .yml_get("default")
    config$settings <- list(`cache-content` = TRUE)
    config$directories$`raw-data`$license <- "CC-BY"
    .yml_set(config)
    projr_source(version = "0.2.0")
    # Reproduce the old planner's record after syncing a missing list.
    path <- ".projr/source/raw-data.json"
    record <- jsonlite::read_json(path)
    record$files <- record$written <- list()
    cache <- .content_cache_record("source", record$source_key)
    expect_true(file.exists(cache))
    .content_cache_record_write(
      cache,
      list(files = list(), snapshot = record$snapshot)
    )
    jsonlite::write_json(record, path, auto_unbox = TRUE, null = "null")
    unlink("inputs/x.txt")
    writeLines("keep", "inputs/LICENSE")

    expect_true(projr_source(version = "0.2.0"))
    expect_identical(readLines("inputs/LICENSE"), "keep")
    expect_identical(readLines("inputs/x.txt"), "a2")
    expect_identical(names(.source_record_read("raw-data")$files), "x.txt")
  })
})

test_that("a pinned group rechecks a stale empty record and remembers a verified empty match", {
  for (selector in c("x.txt", "*.txt")) {
    base <- withr::local_tempdir()
    archive <- .test_source_archive(base)
    project <- .test_source_project(base, archive, "upstream")
    usethis::with_project(project, quiet = TRUE, force = TRUE, {
      config <- .yml_get("default")
      config$files <- list(raw = selector)
      config$build$source <- list(
        upstream = list(content = list(`files-raw` = "raw-data"))
      )
      .yml_set(config)
      projr_source(version = "0.2.0")
      path <- ".projr/source/files-raw.json"
      record <- jsonlite::read_json(path)
      record$files <- record$written <- list()
      for (cue in c("if-change", "if-empty")) {
        jsonlite::write_json(record, path, auto_unbox = TRUE, null = "null")
        unlink("x.txt")
        expect_true(projr_source(version = "0.2.0", cue = cue))
        expect_identical(readLines("x.txt"), "a2")
      }

      config$files$raw <- sub("txt", "csv", selector)
      .yml_set(config)
      expect_true(projr_source(version = "0.2.0", cue = "if-empty"))
      expect_true(file.rename(archive, paste0(archive, "-offline")))
      expect_true(projr_source(version = "0.2.0"))
      expect_true(projr_source(version = "0.2.0", cue = "if-empty"))
    })
  }
})

test_that("if-empty checks only the literal files in the pinned snapshot", {
  for (existing in c(FALSE, TRUE)) {
    base <- withr::local_tempdir()
    archive <- .test_source_archive(base)
    project <- .test_source_project(base, archive, "upstream")
    usethis::with_project(project, quiet = TRUE, force = TRUE, {
      config <- .yml_get("default")
      config$files <- list(raw = c("x.txt", "y.txt"))
      config$build$source <- list(
        upstream = list(content = list(`files-raw` = "raw-data"))
      )
      .yml_set(config)

      if (existing) {
        writeLines("a2", "x.txt")
      }
      expect_true(projr_source(version = "0.2.0", cue = "if-empty"))
      if (existing) {
        record <- .source_record_read("files-raw")
        expect_length(record$written, 0L)
        expect_length(.source_origins(record, "x.txt"), 0L)
      }
      expect_identical(readLines("x.txt"), "a2")
      expect_false(file.exists("y.txt"))
      expect_true(file.rename(archive, paste0(archive, "-offline")))
      expect_true(projr_source(version = "0.2.0", cue = "if-empty"))
      unlink("x.txt")
      expect_error(
        projr_source(version = "0.2.0", cue = "if-empty"),
        "No published manifest"
      )
    })
  }
})

test_that("project names that differ by punctuation cannot share staged metadata", {
  base <- withr::local_tempdir()
  project <- .test_source_project(base, .test_source_archive(base), "upstream")
  store <- file.path(base, "empty")
  rows <- data.frame(label = "raw-data", version = "v0.2.0", fn = "", hash = "")
  .manifest_store_write(rows, store, legacy_path = NULL)
  utils::write.csv(rows, file.path(store, "manifest.csv"), row.names = FALSE)
  withr::local_envvar(c(GITHUB_PAT = "fixture-token"))
  .test_github_request(function(req) {
    path <- sub(".*/repos/fixture/[^/]+/", "", sub("[?].*$", "", req$url))
    if (path == "commits/main") {
      return(.test_github_response(200, list(sha = strrep("a", 40L))))
    }
    if (path == "contents/.projr/builds/v0.2.0.json") {
      return(.test_github_response(
        200,
        list(
          version = "v0.2.0",
          yml = list(directories = list(`raw-data` = list(path = "data")))
        )
      ))
    }
    empty <- grepl("/fixture/empty/", req$url, fixed = TRUE)
    name <- sub("^contents/[.]projr/manifests/", "", path)
    if (legacy && path == "contents/manifest.csv") {
      name <- "manifest.csv"
    }
    file <- file.path(store, name)
    if (
      file.exists(file) &&
        (empty || name == "FORMAT") &&
        legacy == (name == "manifest.csv")
    ) {
      response <- .test_github_response(200)
      response$body_raw <- readBin(file, "raw", file.size(file))
      return(response)
    }
    .test_github_response(404)
  })
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    projr_source(version = "0.1.0")
    tracked <- c("inputs/x.txt", "inputs/y.txt", ".projr/source/raw-data.json")
    before <- tools::md5sum(tracked)
    expect_false(anyNA(before))
    config <- .yml_get("default")
    config$directories$`raw-other` <- list(path = "other")
    config$remotes <- list(
      project = list(
        lab.one = list(repo = "fixture/empty@main"),
        lab_one = list(repo = "fixture/missing@main")
      )
    )
    config$build$source <- list(
      lab.one = list(content = list(`raw-other` = "raw-data")),
      lab_one = list(content = list(`raw-data` = "raw-data"))
    )
    .yml_set(config)
    for (legacy in c(FALSE, TRUE)) {
      expect_error(
        projr_source(version = "0.2.0", cue = "always"),
        "project:lab_one has no raw-data"
      )
      expect_identical(tools::md5sum(tracked), before)
    }
  })
})

test_that("an exact pin with only a managed license stays usable offline", {
  base <- withr::local_tempdir()
  archive <- .test_source_archive(base, latest = c(LICENSE = "upstream"))
  project <- .test_source_project(base, archive, "upstream")
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    config <- .yml_get("default")
    config$directories$`raw-data`$license <- "CC-BY"
    .yml_set(config)
    writeLines("keep", "inputs/LICENSE")
    projr_source(version = "0.1.0")
    projr_source(version = "0.2.0")
    expect_identical(list.files("inputs"), "LICENSE")
    local_mocked_bindings(.source_archive_resolve = function(...) {
      stop("offline")
    })
    expect_true(projr_source(version = "0.2.0"))
    expect_true(projr_source(version = "0.2.0", cue = "if-empty"))
    expect_identical(readLines("inputs/LICENSE"), "keep")
  })
})

test_that("a filtered pin rechecks a changed managed license", {
  for (kind in c("archive", "legacy", "cas")) {
    for (cue in c("if-change", "if-empty")) {
      base <- withr::local_tempdir()
      if (kind == "cas") {
        archive <- file.path(base, "archive")
        input <- file.path(base, "src")
        fs::dir_create(input)
        writeLines("upstream", file.path(input, "LICENSE"))
        .cas_store_publish(archive, c("raw-data" = input), "v0.2.0")
      } else {
        archive <- .test_source_archive(base, latest = c(LICENSE = "upstream"))
      }
      project <- .test_source_project(base, archive, "upstream")
      usethis::with_project(project, quiet = TRUE, force = TRUE, {
        config <- .yml_get("default")
        if (kind == "cas") {
          config$remotes$local$upstream$structure <- "cas"
        }
        config$directories$`raw-data`$license <- "CC-BY"
        .yml_set(config)
        fetch <- function(cue) {
          projr_source(
            "raw-data",
            version = "0.2.0",
            files = "LICENSE",
            cue = cue
          )
        }
        expect_true(fetch("if-change"))
        expect_false(file.exists("inputs/LICENSE"))
        if (kind == "legacy") {
          path <- .source_record_path("raw-data")
          old <- jsonlite::read_json(path)
          old$managed <- NULL
          jsonlite::write_json(old, path, auto_unbox = TRUE, null = "null")
        }
        if (kind == "cas") {
          expect_true(fetch("always"))
          expect_identical(.source_record_read("raw-data")$managed, "LICENSE")
        }
        config$directories$`raw-data`$license <- NULL
        .yml_set(config)
        expect_true(fetch(cue))
        if (kind == "cas") {
          expect_true(fetch("if-empty"))
        }
        expect_identical(readLines("inputs/LICENSE"), "upstream")
      })
    }
  }
})

test_that("CAS pins distinguish verified empty selections from old exclusions", {
  base <- withr::local_tempdir()
  archive <- file.path(base, "archive")
  input <- file.path(base, "source")
  fs::dir_create(input)
  writeLines("upstream", file.path(input, "LICENSE"))
  .cas_store_publish(archive, c("raw-data" = input), "v0.2.0")
  project <- .test_source_project(base, archive, "upstream")
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    config <- .yml_get("default")
    config$remotes$local$upstream$structure <- "cas"
    config$directories$`raw-data`$license <- "CC-BY"
    .yml_set(config)
    expect_true(projr_source(version = "0.2.0"))
    expect_false(file.exists("inputs/LICENSE"))
    path <- .source_record_path("raw-data")
    old <- jsonlite::read_json(path)
    old$managed <- NULL
    old$verified_empty <- NULL
    jsonlite::write_json(old, path, auto_unbox = TRUE, null = "null")
    config$directories$`raw-data`$license <- NULL
    .yml_set(config)
    expect_true(projr_source(version = "0.2.0", cue = "if-empty"))
    expect_identical(readLines("inputs/LICENSE"), "upstream")
    unlink("inputs/LICENSE")
    fetch <- function(cue) {
      projr_source("raw-data", version = "0.2.0", files = "!LICENSE", cue = cue)
    }
    expect_true(fetch("if-change"))
    expect_true(fetch("always"))
    expect_true(.source_record_read("raw-data")$verified_empty)
    local_mocked_bindings(.source_archive_resolve = function(...) {
      stop("offline")
    })
    expect_true(fetch("if-change"))
    expect_true(fetch("if-empty"))
    expect_false(file.exists("inputs/LICENSE"))
  })
})

test_that("if-empty requires the verified directory shape of a fileless CAS pin", {
  base <- withr::local_tempdir()
  archive <- file.path(base, "archive")
  input <- file.path(base, "source")
  fs::dir_create(file.path(input, "empty"))
  .cas_store_publish(archive, c("raw-data" = input), "v0.2.0")
  project <- .test_source_project(base, archive, "upstream")
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    config <- .yml_get("default")
    config$remotes$local$upstream$structure <- "cas"
    .yml_set(config)
    fetch <- function() projr_source(version = "0.2.0", cue = "if-empty")
    expect_true(fetch())
    expect_true(dir.exists("inputs/empty"))
    local_mocked_bindings(.source_archive_resolve = function(...) {
      stop("offline")
    })
    expect_true(fetch())
    unlink("inputs/empty", recursive = TRUE)
    expect_error(fetch(), "offline")
  })
})

test_that("projr_source syncs a verified empty file list", {
  base <- withr::local_tempdir()
  archive <- .test_source_archive(base)
  project <- .test_source_project(base, archive, "upstream")
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    projr_source(version = "0.1.0")
    expect_setequal(list.files("inputs"), c("x.txt", "y.txt"))
    .manifest_store_write(
      data.frame(label = "raw-data", version = "v0.3.0", fn = "", hash = ""),
      file.path(archive, "manifests"),
      legacy_path = NULL
    )
    writeLines("v0.3.0", file.path(archive, "VERSION"))

    expect_true(projr_source())
    expect_length(list.files("inputs"), 0L)
    expect_identical(.source_record_read("raw-data")$version, "v0.3.0")
    local_mocked_bindings(.source_archive_resolve = function(...) {
      stop("offline")
    })
    expect_true(projr_source(version = "0.3.0"))
    expect_true(projr_source(version = "0.3.0", cue = "if-empty"))
  })
})

test_that("projr_source fetches the selected GitHub project's historical file list", {
  skip_if(.is_test_cran())
  base <- withr::local_tempdir()
  withr::local_dir(base)
  versions <- c("v0.1.0", "v0.2.0")
  .test_local_github_releases(
    c(
      paste0("share-", c(versions, "v0.3.0")),
      "retained-v0.4.0",
      "retained-v0.5.0"
    ),
    repo = "fixture/storage"
  )
  archive <- .test_source_archive(base)
  store <- file.path(archive, "manifests")
  for (version in versions) {
    tag <- paste0("share-", version)
    .remote_write_manifest(
      "github",
      list(tag = tag),
      .manifest_store_read(store, version = version)
    )
    withr::with_dir(file.path(archive, "raw-data", version), {
      utils::zip("data.zip", list.files(), flags = "-q")
      .gh_release_asset_upload_httr(
        "fixture/storage",
        tag,
        "data.zip",
        asset_name = paste0("raw-data-", version, ".zip")
      )
    })
  }

  yml <- list(
    directories = list(`raw-data` = list(path = "inputs")),
    remotes = list(
      github = list(
        share = list(repo = "fixture/storage", tag = "share-@version")
      )
    )
  )
  current_content <- "raw-data"
  variable_tag <- FALSE
  moved <- FALSE
  listings <- commits <- 0L
  previous <- .test_github_request(function(req) {
    if (!grepl("/repos/fixture/producer/", req$url, fixed = TRUE)) {
      return(previous(req))
    }
    path <- sub(".*/repos/fixture/producer/", "", sub("[?].*$", "", req$url))
    sha <- strrep("a", 40L)
    if (path == "commits/main") {
      commits <<- commits + 1L
      return(.test_github_response(200, list(sha = sha)))
    }
    if (!startsWith(path, "contents/")) {
      return(.test_github_response(404))
    }
    expect_identical(.test_url_query(req$url, "ref"), sha)
    path <- sub("^contents/", "", path)
    if (path == ".projr/builds") {
      listings <<- listings + 1L
      return(.test_github_response(
        200,
        lapply(versions, function(v) {
          list(name = paste0(v, ".json"), type = "file")
        })
      ))
    }
    if (path %in% paste0(".projr/builds/", versions, ".json")) {
      version <- sub("[.]json$", "", basename(path))
      yml$remotes$github$share$content <- "raw-data"
      if (moved) {
        yml$remotes$github$share$tag <- "former-@version"
      }
      if (version == "v0.3.0" && !variable_tag) {
        yml$remotes$github$share$tag <- "share-v0.2.0"
      }
      return(.test_github_response(200, list(version = version, yml = yml)))
    }
    response <- .test_github_response(200)
    file <- file.path(store, sub("^[.]projr/manifests/", "", path))
    if (path == ".projr/BUILDLOG.md") {
      response$body_raw <- charToRaw("#### v0.2.1: unchanged output")
    } else if (path == "_projr.yml") {
      yml$remotes$github$share$content <- current_content
      response$body_raw <- charToRaw(yaml::as.yaml(yml))
    } else if (startsWith(path, ".projr/manifests/") && file.exists(file)) {
      response$body_raw <- readBin(file, "raw", file.size(file))
    } else {
      return(.test_github_response(404))
    }
    response
  })

  project <- .test_source_project(base, archive, "upstream")
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    config <- .yml_get("default")
    config$remotes <- list(
      project = list(upstream = list(repo = "fixture/producer@main"))
    )
    .yml_set(config)
    for (pin in c("0.1.0", "0.1")) {
      projr_source()
      expect_identical(readLines("inputs/x.txt"), "a2")
      expect_true(projr_source(version = pin))
      expect_identical(readLines("inputs/x.txt"), "a")
      expect_identical(readLines("inputs/y.txt"), "b")
      record <- .source_record_read("raw-data")
      expect_identical(record$version, "v0.1.0")
      expect_setequal(names(record$files), c("x.txt", "y.txt"))
    }

    moved <- TRUE
    unlink(c("inputs/x.txt", "inputs/y.txt"))
    expect_true(projr_source(version = "0.1.0", cue = "always"))
    expect_identical(readLines("inputs/x.txt"), "a")
    expect_identical(readLines("inputs/y.txt"), "b")
    moved <- FALSE
    current_content <- "docs"
    for (pin in c("0.1", "0.1.0")) {
      unlink(c("inputs/x.txt", "inputs/y.txt"))
      expect_true(projr_source(version = pin, cue = "always"))
      expect_identical(readLines("inputs/x.txt"), "a")
      expect_identical(readLines("inputs/y.txt"), "b")
    }
    current_content <- "raw-data"

    # This build recorded docs only. The selected directory last changed
    # in v0.2.0 and is still served by that release.
    versions <- c(versions, "v0.3.0")
    .manifest_store_write(
      data.frame(label = "docs", version = "v0.3.0", fn = "", hash = ""),
      store,
      legacy_path = NULL
    )
    for (pin in c("0.3", "0.3.0", "latest")) {
      expect_true(projr_source(version = pin, cue = "always"))
      expect_identical(readLines("inputs/x.txt"), "a2")
      expect_identical(.source_record_read("raw-data")$version, "v0.3.0")
    }
    .remote_write_manifest(
      "github",
      list(tag = "share-v0.3.0"),
      .manifest_store_read(store, version = "v0.3.0")
    )
    variable_tag <- TRUE
    for (pin in c("0.3.0", "0.3", "latest", "0.2", "0.2.1")) {
      unlink("inputs/x.txt")
      commits <- 0L
      expect_true(projr_source(version = pin, cue = "always"))
      expect_identical(commits, 1L)
      expect_identical(readLines("inputs/x.txt"), "a2")
      expected <- if (startsWith(pin, "0.2")) "v0.2.1" else "v0.3.0"
      expect_identical(.source_record_read("raw-data")$version, expected)
    }
    # An explicit row for an unchanged snapshot also reuses the old release.
    repeated <- .manifest_store_read(store, version = "v0.2.0")
    repeated$version <- "v0.3.0"
    .manifest_store_write(repeated, store, legacy_path = NULL)
    for (pin in c("0.3", "0.3.0", "latest")) {
      unlink("inputs/x.txt")
      commits <- 0L
      expect_true(projr_source(version = pin, cue = "always"))
      expect_identical(commits, 1L)
      expect_identical(readLines("inputs/x.txt"), "a2")
      expect_identical(.source_record_read("raw-data")$version, "v0.3.0")
    }
    versions <- setdiff(versions, "v0.2.0")
    yml$remotes$github$share$tag <- "share-v0.2.0"
    expect_true(projr_source(version = "0.2", cue = "always"))
    expect_identical(.source_record_read("raw-data")$version, "v0.2.1")
    expect_error(projr_source(version = "0.4.0"), "no completed build matching")
    expect_error(projr_source(version = "0.4"), "no completed build matching")

    # A docs-only release can retain the original upload or republish
    # the same snapshot under the release's own version.
    yml$remotes$github$share$tag <- "retained-@version"
    for (release in c("v0.4.0", "v0.5.0")) {
      versions <- c(versions, release)
      .manifest_store_write(
        data.frame(label = "docs", version = release, fn = "", hash = ""),
        store,
        legacy_path = NULL
      )
      tag <- paste0("retained-", release)
      rows <- .manifest_store_read(store, version = "v0.1.0")
      if (release == "v0.5.0") {
        rows$version <- release
      }
      .remote_write_manifest("github", list(tag = tag), rows)
      .gh_release_asset_upload_httr(
        "fixture/storage",
        tag,
        file.path(archive, "raw-data", "v0.1.0", "data.zip"),
        asset_name = paste0("raw-data-", rows$version[[1L]], ".zip")
      )
      for (pin in c("0.1", "0.1.0")) {
        unlink(c("inputs/x.txt", "inputs/y.txt"))
        listings <- commits <- 0L
        expect_true(projr_source(version = pin, cue = "always"))
        expect_identical(listings, 1L)
        expect_identical(commits, 1L)
        expect_identical(readLines("inputs/x.txt"), "a")
        expect_identical(readLines("inputs/y.txt"), "b")
        expect_identical(.source_record_read("raw-data")$version, "v0.1.0")
      }
    }
  })
})

test_that("both fetch entry points ignore abandoned stages in otherwise empty inputs", {
  base <- withr::local_tempdir()
  original <- "nested/.projr-source-abandoned/original.txt"
  archive <- .test_source_archive(
    base,
    latest = c(x.txt = "a2", stats::setNames("archived stage", original))
  )
  for (standalone in c(FALSE, TRUE)) {
    project <- .test_source_project(withr::local_tempdir(), archive, "upstream")
    usethis::with_project(project, quiet = TRUE, force = TRUE, {
      writeLines(c("Package: study", "Version: 0.0.1"), "DESCRIPTION")
      config <- .yml_get("default")
      config$directories$`raw-data`$ignore <- FALSE
      .yml_set(config)
      backup <- file.path("inputs", original)
      fs::dir_create(dirname(backup))
      writeLines("original bytes", backup)

      if (standalone) {
        projr_source(cue = "if-empty")
      } else {
        projr_build_dev(project = project, steps = character())
      }

      expect_identical(readLines("inputs/x.txt"), "a2")
      expect_identical(readLines(backup), "original bytes")
      expect_identical(
        .manifest_hash_label(
          "raw-data",
          output_run = TRUE,
          version = "0.0.1"
        )$fn,
        "x.txt"
      )
      expect_true(
        ".projr-source-*/" %in% .ignore_path_get_list(".gitignore")$content
      )
      rules <- .ignore_path_get_list(".Rbuildignore")$content
      rule <- rules[grepl("projr-source-", rules, fixed = TRUE)]
      expect_length(rule, 1L)
      expect_match(backup, rule)
      expect_false(grepl(rule, "inputs/x.txt"))
      if (nzchar(Sys.which("git"))) {
        expect_identical(system2("git", c("init", "--quiet")), 0L)
        expect_identical(
          system2("git", c("check-ignore", "--quiet", backup)),
          0L
        )
        expect_identical(
          system2("git", c("check-ignore", "--quiet", "inputs/x.txt")),
          1L
        )
      }
    })
  }
})

test_that("the first build.source download is ignored while staging", {
  skip_if(!nzchar(Sys.which("git")))
  base <- withr::local_tempdir()
  archive <- .test_source_archive(base)
  project <- .test_source_project(base, archive, "upstream")
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    expect_identical(system2("git", c("init", "--quiet")), 0L)
    expect_false(file.exists(".gitignore"))
    stage_dir <- .source_stage_dir
    checked <- FALSE
    local_mocked_bindings(.source_stage_dir = function(path) {
      stage <- stage_dir(path)
      if (!checked) {
        file <- file.path(stage, "in-progress.txt")
        writeLines("partial download", file)
        expect_identical(
          system2("git", c("check-ignore", "--quiet", shQuote(file))),
          0L
        )
        status <- system2(
          "git",
          c("status", "--porcelain", "-uall"),
          stdout = TRUE
        )
        expect_false(any(grepl(".projr-source-", status, fixed = TRUE)))
        checked <<- TRUE
      }
      stage
    })

    projr_build_dev(project = project, steps = character())

    expect_true(checked)
    expect_identical(readLines("inputs/x.txt"), "a2")
  })
})

test_that("build.source fetches, updates stale files and stops on local edits", {
  base <- withr::local_tempdir()
  archive <- .test_source_archive(base)
  project <- .test_source_project(base, archive, "upstream")
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    x <- file.path("inputs", "x.txt")

    # An empty folder fetches the latest completed build.
    .test_source_run()
    expect_identical(readLines(x), "a2")
    expect_false(file.exists(file.path("inputs", "y.txt")))
    record <- .source_record_read("raw-data")
    expect_identical(record$version, "v0.2.0")
    expect_identical(record$remote, "local:upstream")

    # With files present, if-empty leaves the folder alone without
    # contacting the remote, so it works offline.
    config <- .yml_get("default")
    config$remotes$local$upstream$path <- file.path(base, "missing")
    .yml_set(config)
    expect_identical(
      .source_plan(withr::local_tempdir())[[1]]$status,
      "present"
    )
    config$remotes$local$upstream$path <- archive
    .yml_set(config)

    # A pinned older build replaces files that still match the last fetch.
    config <- .yml_get("default")
    config$build$source <- list(
      upstream = list(version = "0.1.0", cue = "if-change")
    )
    .yml_set(config)
    .test_source_run()
    expect_identical(readLines(x), "a")
    expect_identical(readLines(file.path("inputs", "y.txt")), "b")
    expect_identical(.source_record_read("raw-data")$version, "v0.1.0")

    # The same pin with matching files needs no archive access.
    expect_identical(
      .source_plan(withr::local_tempdir())[["raw-data"]]$status,
      "pinned"
    )

    # A licence projr writes into the folder is not a local change.
    config$directories$`raw-data`$license <- "CC-BY"
    config$build$source$upstream$strategy <- "sync-diff"
    config$build$source$upstream$version <- "0.2.0"
    .yml_set(config)
    writeLines("licence", file.path("inputs", "LICENSE"))
    .test_source_run()
    expect_identical(readLines(x), "a2")
    expect_true(file.exists(file.path("inputs", "LICENSE")))
    config$directories$`raw-data`$license <- NULL
    config$build$source$upstream$version <- "0.1.0"
    .yml_set(config)
    unlink(file.path("inputs", "LICENSE"))
    .test_source_run()

    # A local edit is a conflict before anything changes.
    writeLines("mine", x)
    config$build$source$upstream$version <- "0"
    .yml_set(config)
    expect_error(.source_plan(withr::local_tempdir()), "x.txt")
    expect_identical(readLines(x), "mine")

    # conflict: local keeps the edit and applies the rest.
    config$build$source$upstream$conflict <- "local"
    .yml_set(config)
    .test_source_run()
    expect_identical(readLines(x), "mine")
    expect_false(file.exists(file.path("inputs", "y.txt")))
    expect_identical(.source_record_read("raw-data")$kept, "x.txt")

    # conflict: remote replaces it.
    config$build$source$upstream$conflict <- "remote"
    .yml_set(config)
    .test_source_run()
    expect_identical(readLines(x), "a2")
  })
})

test_that("build.source strategies, versions and selections", {
  base <- withr::local_tempdir()
  archive <- .test_source_archive(base)
  project <- .test_source_project(
    base,
    archive,
    list(upstream = list(cue = "always", strategy = "download-all"))
  )
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    # Without a fetch record, an extra local file blocks a sync but not
    # download-all, which never deletes.
    writeLines("extra", file.path("inputs", "z.txt"))
    .test_source_run()
    expect_identical(readLines(file.path("inputs", "z.txt")), "extra")
    expect_identical(readLines(file.path("inputs", "x.txt")), "a2")
    config <- .yml_get("default")
    config$build$source$upstream$strategy <- "sync-diff"
    .yml_set(config)
    expect_error(.source_plan(withr::local_tempdir()), "z.txt")

    # download-missing never overwrites.
    unlink("inputs/z.txt")
    writeLines("old", file.path("inputs", "x.txt"))
    config$build$source$upstream <- list(
      cue = "always",
      strategy = "download-missing",
      version = "0.1.0"
    )
    .yml_set(config)
    .test_source_run()
    expect_identical(readLines(file.path("inputs", "x.txt")), "old")
    expect_identical(readLines(file.path("inputs", "y.txt")), "b")

    # cue: never skips the remote; unknown versions and labels fail.
    config$build$source$upstream <- list(cue = "never")
    .yml_set(config)
    expect_length(.source_plan(withr::local_tempdir()), 0)
    config$build$source$upstream <- list(version = "1", cue = "if-change")
    .yml_set(config)
    expect_error(.source_plan(withr::local_tempdir()), "matching version 1")
    config$directories$`raw-extra` <- list(path = "extra")
    config$build$source$upstream <- list(content = list("raw-extra"))
    .yml_set(config)
    expect_error(.source_plan(withr::local_tempdir()), "no raw-extra")

    # Overlapping directories are rejected before any transfer.
    config$directories$`raw-extra` <- list(path = "inputs/sub")
    config$build$source$upstream <- list(
      content = list("raw-data", "raw-*")
    )
    .yml_set(config)
    expect_error(.source_plan(withr::local_tempdir()), "overlapping")
  })
})

test_that("a build fetches inputs before hashing them and logs the source", {
  skip_if(.is_test_cran())
  base <- withr::local_tempdir()
  archive <- .test_source_archive(base)
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  usethis::with_project(project, {
    config <- .yml_get("default")
    config$remotes <- list(local = list(upstream = list(path = archive)))
    config$build$source <- list(
      upstream = list(content = list("raw-data"), cue = "if-change")
    )
    config$build$steps <- list("copy.R")
    .yml_set(config)
    writeLines(
      c(
        "file.copy(",
        "  projr::projr_path_get('raw-data', 'x.txt'),",
        "  projr::projr_path_get('output', 'x.txt')",
        ")"
      ),
      "copy.R"
    )
    unlink(projr_path_get_dir("raw-data", staged = FALSE), recursive = TRUE)
    writeLines("stale", projr_path_get("raw-data", "x.txt", staged = FALSE))
    # The stale file has no fetch record, so it is a conflict.
    expect_error(
      projr_build_patch("fetch", project = project),
      "x.txt"
    )
    config$build$source$upstream$conflict <- "remote"
    .yml_set(config)
    projr_build_patch("fetch", project = project)
    expect_identical(
      readLines(projr_path_get("output", "x.txt", staged = FALSE)),
      "a2"
    )
    manifest <- .manifest_store_index(.manifest_project_dir(), "raw-data")
    expect_true(nrow(manifest) > 0)
    files <- .restore_build_snapshot(
      .manifest_project_dir(),
      NULL,
      "raw-data",
      utils::tail(manifest$version, 1L)
    )$files
    expect_identical(
      unname(files[["x.txt"]]),
      unname(.hash_file(file.path(archive, "raw-data", "v0.2.0", "x.txt")))
    )
    expect_identical(
      projr_buildlog()$raw_sources[["raw-data"]]$version,
      "v0.2.0"
    )
  })
})

test_that("deleting a planned file never expands wildcards", {
  base <- withr::local_tempdir()
  project <- .test_source_project(base, base, "upstream")
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    writeLines("keep", file.path("inputs", "a1.csv"))
    writeLines("drop", file.path("inputs", "a[1].csv"))
    fs::dir_create(file.path("inputs", "sub", "deep"))
    writeLines("drop", file.path("inputs", "sub", "deep", "b.csv"))
    staging <- withr::local_tempdir()
    writeLines("file", file.path(staging, "sub"))
    .source_install(list(list(
      label = "raw-data",
      remote = "local:upstream",
      path = "inputs",
      version = "v0.1.0",
      status = "update",
      staging = staging,
      write = "sub",
      delete = c("a[1].csv", "sub/deep/b.csv"),
      files = character()
    )))
    expect_true(file.exists(file.path("inputs", "a1.csv")))
    expect_false(file.exists(file.path("inputs", "a[1].csv")))
    # Emptied folders go, so a remote file can replace a local folder.
    expect_identical(readLines(file.path("inputs", "sub")), "file")
  })
})

test_that("build.source fetches from a GitHub release", {
  skip_if(.is_test_cran())
  producer <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  .test_local_github_releases("published", repo = "fixture/destination")
  usethis::with_project(producer, {
    config <- .yml_get("default")
    config$build$steps <- character()
    config$remotes <- list(
      github = list(
        share = list(repo = "fixture/destination", tag = "published")
      )
    )
    config$build$dest <- list(share = list(content = "raw-data"))
    .yml_set(config)
    projr_version_set("0.1.0-1")
    raw <- projr_path_get_dir("raw-data", staged = FALSE)
    unlink(raw, recursive = TRUE)
    writeLines("a", projr_path_get("raw-data", "x.txt", staged = FALSE))
    writeLines("b", projr_path_get("raw-data", "y.txt", staged = FALSE))
    projr_build_patch("first", project = producer)
    writeLines("a2", file.path(raw, "x.txt"))
    unlink(file.path(raw, "y.txt"))
    projr_build_patch("second", project = producer)
  })

  base <- withr::local_tempdir()
  consumer <- file.path(base, "consumer")
  fs::dir_create(file.path(consumer, "inputs"))
  yaml::write_yaml(
    list(
      directories = list(`raw-data` = list(path = "inputs")),
      remotes = list(
        github = list(
          upstream = list(repo = "fixture/destination", tag = "published")
        )
      ),
      build = list(source = "upstream")
    ),
    file.path(consumer, "_projr.yml")
  )
  writeLines("0.0.1-1", file.path(consumer, "VERSION"))
  usethis::with_project(consumer, quiet = TRUE, force = TRUE, {
    x <- file.path("inputs", "x.txt")
    config <- .yml_get("default")
    config$build$source <- NULL
    .yml_set(config)
    requests <- downloads <- character()
    previous <- get(".gh_request", envir = asNamespace("projr"))
    local_mocked_bindings(.gh_request = function(method, url, ...) {
      requests <<- c(requests, url)
      dest <- list(...)[["dest_file"]]
      if (!is.null(dest)) {
        downloads <<- c(downloads, basename(dest))
      }
      previous(method, url, ...)
    })
    projr_source(inspect = "manifest")
    expect_identical(sum(grepl("/releases/tags/", requests)), 1L)
    expect_setequal(
      downloads,
      # The producer's bundle is already cached in this session.
      "raw-data-v0.1.2.zip"
    )
    requests <- downloads <- character()
    projr_source(inspect = "manifest")
    expect_length(requests, 1L)
    expect_length(downloads, 0L)
    expect_identical(readLines(x), "a2")
    expect_false(file.exists(file.path("inputs", "y.txt")))
    expect_identical(.source_record_read("raw-data")$version, "v0.1.2")

    config <- .yml_get("default")
    config$build$source <- list(
      upstream = list(version = "0.1.1", cue = "if-change")
    )
    .yml_set(config)
    local_mocked_bindings(.get_archive_version = function(...) {
      stop("pin requested VERSION")
    })
    .test_source_run()
    expect_identical(readLines(x), "a")
    expect_identical(readLines(file.path("inputs", "y.txt")), "b")
    requests <- downloads <- character()
    expect_identical(.source_plan(withr::local_tempdir())[[1]]$status, "pinned")
    expect_length(requests, 0L)
  })
})

test_that("projr_source fetches, discovers remotes and resolves conflicts", {
  base <- withr::local_tempdir()
  archive <- .test_source_archive(base)
  project <- .test_source_project(base, archive, NULL)
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    x <- file.path("inputs", "x.txt")
    config <- .yml_get("default")
    config$build$source <- NULL
    .yml_set(config)

    # Without build.source, the one remote holding raw-data supplies it.
    projr_source()
    expect_identical(readLines(x), "a2")

    # Arguments override settings; an explicit call updates a non-empty folder.
    projr_source(version = "0.1.0")
    expect_identical(readLines(x), "a")

    # A local edit errors without a choice, and asks interactively.
    writeLines("mine", x)
    expect_error(projr_source(), class = "projr_source_conflict")
    expect_identical(readLines(x), "mine")
    local_mocked_bindings(
      .is_interactive_and_not_test = function() TRUE,
      .source_conflict_choice = function(message) "local"
    )
    projr_source()
    expect_identical(readLines(x), "mine")
    expect_false(file.exists(file.path("inputs", "y.txt")))
    local_mocked_bindings(.source_conflict_choice = function(message) NULL)
    writeLines("again", x)
    config$build$source <- list(upstream = list(conflict = "error"))
    .yml_set(config)
    expect_error(projr_source(version = "0.2.0"), "Cancelled")
    expect_identical(readLines(x), "again")
    projr_source(conflict = "remote")
    expect_identical(readLines(x), "a2")

    # Two registered remotes holding the same label need a choice.
    config$build$source <- NULL
    config$remotes$local$mirror <- list(path = archive)
    .yml_set(config)
    expect_error(projr_source(), "local:upstream and local:mirror")
    projr_source(remote = "mirror", version = "0.1.0", conflict = "remote")
    expect_identical(readLines(x), "a")
    expect_identical(.source_record_read("raw-data")$remote, "local:mirror")
    expect_error(projr_source(remote = "missing"), "not declared")
    expect_error(projr_source(version = "next"), "version must be")

    # version = "current" restores the checkout's recorded build.
    called <- NULL
    local_mocked_bindings(.restore_run = function(
      label,
      destination,
      clear,
      ...
    ) {
      called <<- list(label = label, destination = destination, clear = clear)
      invisible(TRUE)
    })
    projr_source(version = "current", remote = "mirror")
    expect_identical(
      called,
      list(label = NULL, destination = "local:mirror", clear = FALSE)
    )
    projr_source("raw-data", version = "current", conflict = "remote")
    expect_identical(
      called,
      list(label = "raw-data", destination = NULL, clear = TRUE)
    )
  })
})

test_that("a remote's declared content replaces checking it", {
  base <- withr::local_tempdir()
  archive <- .test_source_archive(base)
  project <- .test_source_project(base, archive, NULL)
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    config <- .yml_get("default")
    config$build$source <- NULL
    # The mirror also holds raw-data, but declares that it holds nothing.
    config$remotes$local$mirror <- list(path = archive, content = list())
    .yml_set(config)
    .yml_build_check_dest(NULL)
    projr_source()
    expect_identical(readLines(file.path("inputs", "x.txt")), "a2")
    expect_identical(.source_record_read("raw-data")$remote, "local:upstream")

    # Declared content is trusted without contacting the remote.
    config$remotes$local$mirror <- list(path = "missing", content = "raw-*")
    config$remotes$local$upstream$content <- list()
    .yml_set(config)
    expect_identical(
      names(.source_targets_discover(NULL, .yml_get(NULL))),
      "local:mirror"
    )

    # Declared content does not select the remote for sending.
    expect_identical(.dest_send_type_get_title("local", NULL), character())

    config$remotes$local$mirror$content <- "nope"
    .yml_set(config)
    expect_error(.yml_build_check_dest(NULL), "remotes.local.mirror.content")
  })
})

test_that("projr_restore picks its remote from declared content", {
  base <- withr::local_tempdir()
  project <- .test_source_project(base, file.path(base, "archive"), NULL)
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    config <- .yml_get("default")
    config$build$source <- NULL
    config$directories$docs <- list(path = "docs")
    .yml_set(config)
    # Nothing declared keeps the historical default.
    expect_identical(
      .restore_destination("raw-data"),
      list(type = "github", title = "archive", registered = FALSE)
    )
    config$remotes$github <- list(
      `inputs-@branch` = list(content = list("raw-*", "docs")),
      figures = list(content = list())
    )
    .yml_set(config)
    expect_identical(
      .restore_destination("raw-data"),
      list(type = "github", title = "inputs-@branch", registered = TRUE)
    )
    expect_error(.restore_destination("raw-data", "other"), "not declared")
    expect_error(
      .restore_destination("raw-data", "figures"),
      "remotes.github.figures.content does not list raw-data"
    )
    config$remotes$github$figures$content <- list("raw-data")
    .yml_set(config)
    expect_error(
      .restore_destination("raw-data"),
      "Choose one with destination"
    )
  })
})

test_that("a failed source install restores file and directory swaps and the fetch record", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  yaml::write_yaml(
    list(directories = list(`raw-data` = list(path = "raw"))),
    "_projr.yml"
  )
  fs::dir_create("raw/dir")
  writeLines("old directory", "raw/dir/child.txt")
  writeLines("old file", "raw/file")
  stage <- withr::local_tempdir()
  fs::dir_create(file.path(stage, "file"))
  writeLines("new directory", file.path(stage, "file", "child.txt"))
  writeLines("new file", file.path(stage, "dir"))
  plan <- list(
    label = "raw-data",
    path = .test_path_real("raw"),
    status = "update",
    delete = c("dir/child.txt", "file"),
    write = c("file/child.txt", "dir"),
    staging = stage,
    files = character()
  )
  record <- .source_record_path(plan$label)
  fs::dir_create(dirname(record))
  writeLines("original record", record)
  local_mocked_bindings(.source_record_write = function(plan) {
    writeLines("partial", record)
    stop("simulated failure")
  })
  expect_error(.source_install(list(plan)), "simulated failure")
  expect_identical(readLines("raw/file"), "old file")
  expect_identical(readLines("raw/dir/child.txt"), "old directory")
  expect_identical(readLines(record), "original record")
  expect_length(
    list.files(
      ".",
      all.files = TRUE,
      recursive = TRUE,
      pattern = "[.]projr-source-"
    ),
    0L
  )
})

test_that("source rollback leaves a new file inside a created directory alone", {
  path <- .test_path_real(withr::local_tempdir())
  saved <- file.path(path, "saved.txt")
  writeLines("keep", saved)

  expect_false(.source_rollback(list(path = path, directory = TRUE)))
  expect_identical(readLines(saved), "keep")
})

test_that("standalone installs respect the build claim and matching pins remain readable", {
  base <- withr::local_tempdir()
  archive <- .test_source_archive(base)
  project <- .test_source_project(base, archive, NULL)
  withr::local_dir(project)
  projr_source(version = "0.2.0")
  fs::dir_copy(
    file.path(archive, "manifests"),
    file.path(".projr", "manifests")
  )
  writeLines('{"attempt_id":"another-build"}', .build_lock_path(project))
  # Neither a locally present pin nor a matching checkout needs to write.
  expect_true(projr_source(version = "0.2.0"))
  expect_true(projr_restore(version = "0.2.0", destination = "local:upstream"))
  expect_error(
    projr_source(version = "0.1.0", conflict = "remote"),
    class = "projr_build_locked"
  )
  expect_error(
    projr_restore(
      version = "0.1.0",
      destination = "local:upstream",
      clear = TRUE
    ),
    class = "projr_build_locked"
  )
  expect_identical(readLines("inputs/x.txt"), "a2")
  expect_identical(.source_record_read("raw-data")$version, "v0.2.0")
})

test_that("restore preserves nested backups and verifies explicitly recorded stages", {
  base <- withr::local_tempdir()
  recorded <- "nested/.projr-source-legacy/recorded.txt"
  archive <- .test_source_archive(
    base,
    latest = c(x.txt = "a2", stats::setNames("old snapshot bytes", recorded))
  )
  project <- .test_source_project(base, archive, "upstream")
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    writeLines("0.2.0", "VERSION")
    .dir_copy_exact(file.path(archive, "manifests"), .manifest_project_dir())
    fs::dir_copy(
      file.path(archive, "raw-data", "v0.2.0", "nested"),
      "inputs/nested"
    )
    writeLines("a2", "inputs/x.txt")
    backup <- "inputs/nested/.projr-source-abandoned/original.txt"
    fs::dir_create(dirname(backup))
    writeLines("rollback bytes", backup)

    # The matching checkout succeeds even without access to its archive.
    config <- .yml_get("default")
    config$remotes$local$upstream$path <- file.path(base, "unavailable")
    .yml_set(config)
    expect_true(projr_restore("raw-data", destination = "upstream"))
    expect_identical(readLines(backup), "rollback bytes")

    config$remotes$local$upstream$path <- archive
    .yml_set(config)
    writeLines("edited", "inputs/x.txt")
    legacy <- file.path("inputs", recorded)
    writeLines("edited legacy payload", legacy)
    expect_error(projr_restore("raw-data", destination = "upstream"), "differ")
    expect_true(projr_restore(
      "raw-data",
      destination = "upstream",
      clear = TRUE
    ))
    expect_identical(readLines("inputs/x.txt"), "a2")
    expect_identical(readLines(legacy), "old snapshot bytes")
    expect_identical(readLines(backup), "rollback bytes")

    unlink("inputs/x.txt")
    blocked <- "inputs/x.txt/.projr-source-abandoned/other.txt"
    fs::dir_create(dirname(blocked))
    writeLines("second rollback", blocked)
    expect_error(
      projr_restore("raw-data", destination = "upstream", clear = TRUE),
      "obstructs the reserved source staging directory"
    )
    expect_identical(readLines(blocked), "second rollback")
    expect_identical(readLines(backup), "rollback bytes")
  })
})

test_that("restore rejects a case alias of a backup parent before moving files", {
  base <- withr::local_tempdir()
  archive <- .test_source_archive(
    base,
    latest = c("Trial/data.csv" = "archived data", x.txt = "archived text")
  )
  project <- .test_source_project(base, archive, "upstream")
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    writeLines("0.2.0", "VERSION")
    .dir_copy_exact(file.path(archive, "manifests"), .manifest_project_dir())
    backup <- "inputs/trial/.projr-source-backup/original.txt"
    fs::dir_create(dirname(backup))
    writeLines("rollback bytes", backup)
    writeLines("edited text", "inputs/x.txt")

    case_insensitive <- dir.exists("inputs/Trial")
    check_conflict <- function() {
      if (!case_insensitive) {
        # Exercise the guard on Linux too. Case-insensitive volumes use the
        # real directory lookup below.
        alias <- fs::path_abs("inputs/Trial")
        dir_exists <- fs::dir_exists
        local_mocked_bindings(
          dir_exists = function(path) {
            dir_exists(path) | fs::path_abs(path) == alias
          },
          .package = "fs"
        )
      }
      expect_error(
        projr_restore("raw-data", destination = "upstream", clear = TRUE),
        "Snapshot entry Trial conflicts with the casing.*source staging directory"
      )
      expect_identical(list.files("inputs"), c("trial", "x.txt"))
      expect_identical(readLines("inputs/x.txt"), "edited text")
      expect_false(file.exists("inputs/trial/data.csv"))
    }
    check_conflict()
    if (!case_insensitive) {
      expect_true(projr_restore(
        "raw-data",
        destination = "upstream",
        clear = TRUE
      ))
      expect_identical(readLines("inputs/Trial/data.csv"), "archived data")
      expect_false(file.exists("inputs/trial/data.csv"))
      expect_true(projr_restore("raw-data", destination = "upstream"))
    }
    expect_identical(readLines(backup), "rollback bytes")
  })
})
