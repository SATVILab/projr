test_that("two fetched snapshots deduplicate and restore offline with conflict checks", {
  base <- withr::local_tempdir()
  project <- fs::dir_create(file.path(base, "project"))
  archive <- file.path(base, "archive")
  labels <- c("raw-survey", "raw-reference")
  files <- sprintf("survey-%03d.txt", seq_len(100L))
  versions <- c("v0.6.3", "v0.6.4")
  rows <- do.call(
    rbind,
    lapply(versions, function(version) {
      dir <- fs::dir_create(file.path(archive, labels[[1L]], version))
      values <- files
      if (version == "v0.6.4") {
        values[1:2] <- paste("updated", values[1:2])
      }
      for (i in seq_along(files)) {
        writeLines(values[[i]], file.path(dir, files[[i]]))
      }
      reference <- fs::dir_create(file.path(archive, labels[[2L]], version))
      fs::file_copy(
        file.path(dir, files[[100L]]),
        file.path(reference, "copy.txt")
      )
      data.frame(
        label = rep(labels, c(100L, 1L)),
        version = version,
        fn = c(files, "copy.txt"),
        hash = unname(tools::md5sum(c(
          file.path(dir, files),
          file.path(reference, "copy.txt")
        )))
      )
    })
  )
  .manifest_store_write(
    rows,
    file.path(archive, "manifests"),
    legacy_path = NULL
  )
  writeLines(versions[[2L]], file.path(archive, "VERSION"))
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    writeLines(
      c(
        "directories:",
        "  raw-survey: {path: inputs/survey}",
        "  raw-reference: {path: inputs/reference}",
        "settings: {cache-content: true}",
        "remotes: {local: {upstream: {path: ../archive}}}",
        "build: {source: upstream}"
      ),
      "_projr.yml"
    )
    writeLines(versions[[2L]], "VERSION")
    .manifest_store_write(rows, .manifest_project_dir(), legacy_path = NULL)
    source <- function(v, ...) {
      projr_source(version = sub("^v", "", v), conflict = "error", ...)
    }
    source(versions[[1L]])
    source(versions[[2L]])
    store <- .content_cache_root()
    expect_length(
      fs::dir_ls(file.path(store, "objects"), recurse = TRUE, type = "file"),
      102L
    )
    first <- rows[rows$version == versions[[1L]] & rows$label == labels[[1L]], ]
    first_object <- .content_cache_object(store, first$hash[1L])
    second_object <- .content_cache_object(store, first$hash[2L])
    x <- file.path("inputs/survey", files[[1L]])
    writeLines("workspace edit", x)
    expect_identical(readLines(first_object), files[[1L]])
    resolve <- .get_resolve
    offline <- FALSE
    calls <- 0L
    local_mocked_bindings(.get_resolve = function(...) {
      if (offline) {
        calls <<- calls + 1L
        stop("archive disconnected")
      }
      resolve(...)
    })
    offline <- TRUE
    expect_error(source(versions[[1L]]), "local changes.*survey-001")
    expect_identical(readLines(x), "workspace edit")
    unlink("inputs", recursive = TRUE)
    expect_true(projr_restore(version = "0.6.3", destination = "upstream"))
    expect_identical(
      .restore_build_hashes(
        "inputs/survey",
        expected = .restore_build_files(first)
      ),
      .restore_build_files(first)
    )
    unlink("inputs", recursive = TRUE)
    expect_true(source(versions[[1L]]))
    expect_identical(readLines(x), files[[1L]])
    expect_identical(calls, 0L)

    writeLines("local addition", x)
    ref <- "inputs/reference/copy.txt"
    writeLines("untouched", ref)
    writeLines("corrupt object", first_object)
    unlink(second_object)
    expect_error(
      projr_restore(version = "0.6.3", destination = "upstream", clear = TRUE),
      "raw-survey: survey-001.txt, survey-002.txt.*archive disconnected"
    )
    expect_identical(readLines(x), "local addition")
    expect_identical(readLines(ref), "untouched")
    expect_error(
      source(versions[[1L]]),
      "raw-survey: survey-001.txt, survey-002.txt"
    )
    expect_identical(readLines(x), "local addition")
    expect_identical(readLines(ref), "untouched")

    offline <- FALSE
    expect_true(projr_restore(
      version = "0.6.3",
      destination = "upstream",
      clear = TRUE
    ))
    expect_identical(readLines(first_object), files[[1L]])
    expect_identical(readLines(second_object), files[[2L]])
    format <- file.path(store, "FORMAT")
    writeLines("invalid format", format)
    unlink("inputs", recursive = TRUE)
    expect_true(source(versions[[1L]]))
    expect_identical(readLines(x), files[[1L]])
    expect_identical(readLines(format), "invalid format")
    unlink("inputs", recursive = TRUE)
    expect_true(projr_restore(version = "0.6.3", destination = "upstream"))
    expect_identical(readLines(x), files[[1L]])

    writeLines("projr-content-v1", format)
    materialize <- .content_cache_materialize
    local_mocked_bindings(.content_cache_materialize = function(...) {
      stop("could not read cached bytes")
    })
    unlink("inputs", recursive = TRUE)
    expect_true(projr_restore(version = "0.6.3", destination = "upstream"))
    expect_identical(readLines(x), files[[1L]])
    offline <- TRUE
    unlink("inputs", recursive = TRUE)
    expect_error(
      source(versions[[1L]]),
      "raw-survey: survey-001.txt.*archive disconnected"
    )
    expect_false(dir.exists("inputs/survey"))
    local_mocked_bindings(.content_cache_materialize = materialize)
    offline <- TRUE
    expect_error(source("latest"), "archive disconnected")
    expect_error(source("0.6"), "archive disconnected")
  })
})

test_that("CAS source and restore keep verified empty directories offline", {
  base <- withr::local_tempdir()
  archive <- file.path(base, "archive")
  input <- fs::dir_create(file.path(base, "producer"))
  fs::dir_create(file.path(input, "empty/nested"))
  writeLines("one", file.path(input, "x"))
  .cas_store_publish(archive, c("raw-data" = input), "v1.0.0")
  usethis::with_project(
    fs::dir_create(file.path(base, "project")),
    quiet = TRUE,
    force = TRUE,
    {
      writeLines(
        c(
          "directories: {raw-data: {path: inputs, cache: true}}",
          "settings: {cache-content: true}",
          "remotes: {local: {upstream: {path: ../archive, structure: cas}}}",
          "build: {source: upstream}"
        ),
        "_projr.yml"
      )
      writeLines("v1.0.0", "VERSION")
      expect_true(projr_source(version = "1.0.0"))
      expect_true(dir.exists("inputs/empty/nested"))
      rows <- data.frame(
        label = "raw-data",
        version = "v1.0.0",
        fn = "x",
        hash = .source_record_read("raw-data")$files[["x"]]
      )
      .manifest_store_write(rows, .manifest_project_dir(), NULL)

      local_mocked_bindings(.get_resolve = function(...) {
        stop("archive disconnected")
      })
      unlink("inputs", recursive = TRUE)
      expect_true(projr_restore(destination = "upstream"))
      expect_true(dir.exists("inputs/empty/nested"))
      expect_identical(readLines("inputs/x"), "one")
      unlink("inputs", recursive = TRUE)
      expect_true(projr_source(version = "1.0.0"))
      expect_true(dir.exists("inputs/empty/nested"))
      expect_identical(readLines("inputs/x"), "one")
    }
  )
})

test_that("retention and the store location configure independently", {
  usethis::with_project(withr::local_tempdir(), quiet = TRUE, force = TRUE, {
    withr::local_envvar(c(PROJR_PROFILE = NA, PROJR_BUILD_VERSION = NA))
    writeLines(
      "directories: {cache: {path: _tmp, cache-store: true}, raw: {path: input}}",
      "_projr.yml"
    )
    expect_false(.content_cache_enabled("raw")[[1L]])
    expect_null(.content_cache_root())
    expect_identical(.dir_get_build_root(NULL), ".projr/staging")
    expect_false(dir.exists("_tmp"))

    writeLines(
      c(
        "settings: {cache-content: true}",
        "directories: {raw-one: {path: one}, raw-two: {path: two, cache: false}}"
      ),
      "_projr.yml"
    )
    projr_yml_check()
    expect_identical(
      .content_cache_root(),
      as.character(.path_get(".projr/cache"))
    )
    expect_identical(
      .content_cache_enabled(c("raw-one", "raw-two")),
      c(`raw-one` = TRUE, `raw-two` = FALSE)
    )
    expect_false(dir.exists(".projr"))

    writeLines(
      c(
        "settings: {cache-content: true}",
        "directories: {cache: {path: _tmp, projr: true, cache-store: true}}"
      ),
      "_projr.yml"
    )
    projr_yml_check()
    expect_identical(
      .content_cache_root(),
      as.character(.path_get("_tmp/.projr/cache"))
    )
    expect_identical(.dir_get_build_root(NULL), "_tmp/.projr/staging")

    config <- "directories: {cache: {path: _tmp, projr: true}, cache-storage: {path: disk, cache-store: true}}"
    writeLines(c("settings: {cache-content: true}", config), "_projr.yml")
    writeLines(
      "directories: {cache-storage: {path: profile-disk}}",
      "_projr-large.yml"
    )
    Sys.setenv(PROJR_PROFILE = "large")
    expect_identical(
      .content_cache_root(),
      as.character(.path_get("profile-disk/.projr/cache"))
    )
    writeLines(
      "directories: {cache-storage: {path: local-disk}}",
      "_projr-local.yml"
    )
    expect_identical(
      .content_cache_root(),
      as.character(.path_get("local-disk/.projr/cache"))
    )
    expect_identical(.dir_get_build_root(NULL), "_tmp/.projr/staging")

    writeLines("directories: {cache: {cache-store: true}}", "_projr-local.yml")
    expect_error(
      projr_yml_check(),
      "Only one cache directory can set cache-store"
    )
    writeLines(
      "directories: {raw-data: {path: raw, cache-store: false}}",
      "_projr-local.yml"
    )
    expect_error(
      projr_yml_check(),
      "cache-store is only allowed on cache directories"
    )
    writeLines("settings: {cache-content: yes-please}", "_projr-local.yml")
    expect_error(projr_yml_check(), "settings.cache-content")
    writeLines("directories: {cache: {content: true}}", "_projr-local.yml")
    expect_error(projr_yml_check(), "content")
    writeLines(
      "directories: {raw: {path: input, cache: someday}}",
      "_projr-local.yml"
    )
    expect_error(projr_yml_check(), "directories.raw.cache")
    writeLines(
      "directories: {cache-storage: {path: _tmp/.projr/staging/v1}}",
      "_projr-local.yml"
    )
    expect_error(projr_yml_check(), "overlaps the managed content cache")
    unlink("_projr-local.yml")
    Sys.unsetenv("PROJR_PROFILE")
    writeLines(
      "directories: {cache: {cache-store: true, projr: true}}",
      "_projr.yml"
    )
    expect_error(projr_yml_check(), "directories.cache.path")
    writeLines("directories: {cache: {projr: true, path: work}}", "_projr.yml")
    projr_yml_check()
    expect_identical(.dir_get_build_root(NULL), "work/.projr/staging")
    writeLines("directories: {raw: {path: input, cache: true}}", "_projr.yml")
    expect_null(.content_cache_root())
    expect_false(.content_cache_enabled("raw")[[1L]])
  })
})

test_that("source retains only labels that opt in", {
  base <- withr::local_tempdir()
  project <- fs::dir_create(file.path(base, "project"))
  archive <- file.path(base, "archive")
  labels <- c("raw-inherited", "raw-disabled", "raw-enabled")
  files <- vapply(
    labels,
    function(label) {
      dir <- fs::dir_create(file.path(archive, label, "v1.0.0"))
      path <- file.path(dir, "x")
      writeLines(label, path)
      path
    },
    ""
  )
  hashes <- unname(tools::md5sum(files))
  .manifest_store_write(
    data.frame(label = labels, fn = "x", hash = hashes, version = "v1.0.0"),
    file.path(archive, "manifests"),
    NULL
  )
  writeLines("v1.0.0", file.path(archive, "VERSION"))
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    writeLines(
      c(
        "settings: {cache-content: true}",
        "directories:",
        "  raw-inherited: {path: inherited}",
        "  raw-disabled: {path: disabled, cache: false}",
        "  raw-enabled: {path: enabled, cache: true}",
        "remotes: {local: {upstream: {path: ../archive}}}",
        "build: {source: upstream}"
      ),
      "_projr.yml"
    )
    writeLines("v1.0.0", "VERSION")
    expect_true(projr_source())
    objects <- vapply(
      hashes,
      function(hash) .content_cache_object(.content_cache_root(), hash),
      ""
    )
    expect_identical(file.exists(objects), c(TRUE, FALSE, TRUE))
    local_mocked_bindings(.get_resolve = function(...) {
      stop("archive disconnected")
    })
    # Opting in after a fetch preserves the existing offline cue when the
    # requested build is still in the checkout.
    writeLines("directories: {raw-disabled: {cache: true}}", "_projr-local.yml")
    expect_true(projr_source("raw-disabled", version = "1.0.0"))
    unlink("_projr-local.yml")
    unlink(c("inherited", "disabled", "enabled"), recursive = TRUE)
    expect_true(projr_source(
      c("raw-inherited", "raw-enabled"),
      version = "1.0.0"
    ))
    expect_error(
      projr_source("raw-disabled", version = "1.0.0"),
      "archive disconnected"
    )
    expect_false(dir.exists("disabled"))
  })
})

test_that("builds, publication, replay and ordinary restores preserve the store", {
  usethis::with_project(withr::local_tempdir(), quiet = TRUE, force = TRUE, {
    withr::local_options(projr.supervise = FALSE)
    writeLines(
      c(
        "settings: {cache-content: true}",
        "directories:",
        "  cache: {path: scratch, projr: true, cache-store: true, hash: true}",
        "  output: {path: results}",
        "remotes: {local: {archive: {path: archive}}}",
        "build: {git: false, r-packages: {snapshot: false}, dest: {archive: {content: [cache]}}}"
      ),
      "_projr.yml"
    )
    fs::dir_create("scratch/.projr/content")
    writeLines("ordinary nested file", "scratch/.projr/content/analysis.txt")
    writeLines("cache payload", "scratch/analysis.txt")
    writeLines("retained raw input", "seed.txt")
    hash <- unname(tools::md5sum("seed.txt"))
    root <- .content_cache_root()
    .content_cache_put(root, ".", c(seed.txt = hash))
    object <- .content_cache_object(root, hash)

    legacy <- "scratch/projr/v0.0.1"
    other <- "scratch/.projr/staging/another-checkout/v0.0.1/output"
    fs::dir_create(c(legacy, other))
    writeLines("private", file.path(other, "private.txt"))
    projr_build_patch("Build with cached analysis files", project = getwd())
    version <- .buildlog_last_version()
    expect_true(dir.exists(legacy))
    expect_identical(readLines(file.path(other, "private.txt")), "private")
    expect_identical(readLines(object), "retained raw input")
    sig <- .stage_directory(
      "scratch",
      algorithm = "sha256",
      exclude = ".projr/cache"
    )
    writeLines("changed cache bytes", object)
    expect_identical(
      .stage_directory(
        "scratch",
        algorithm = "sha256",
        exclude = ".projr/cache"
      ),
      sig
    )
    expect_false(identical(
      .stage_directory(
        "scratch",
        algorithm = "blake3",
        exclude = ".projr/cache"
      ),
      sig
    ))
    writeLines("retained raw input", object)
    expect_identical(
      .restore_build_snapshot(
        .manifest_project_dir(),
        NULL,
        "cache",
        version
      )$files |>
        names(),
      c(".projr/content/analysis.txt", "analysis.txt")
    )
    payload <- file.path("archive/cache", version)
    expect_setequal(
      list.files(payload, recursive = TRUE, all.files = TRUE),
      c(".projr/content/analysis.txt", "analysis.txt")
    )
    frozen <- fs::dir_create("frozen")
    .pub_pending_copy_cas("scratch", frozen, "cache")
    expect_setequal(
      list.files(frozen, recursive = TRUE, all.files = TRUE),
      c(".projr/content/analysis.txt", "analysis.txt")
    )

    writeLines("changed", "scratch/analysis.txt")
    writeLines("changed nested", "scratch/.projr/content/analysis.txt")
    expect_error(projr_restore("cache", version, "archive"), "clear")
    expect_true(projr_restore("cache", version, "archive", clear = TRUE))
    expect_identical(readLines("scratch/analysis.txt"), "cache payload")
    expect_identical(readLines(object), "retained raw input")

    writeLines("stale", "scratch/.stale")
    expect_true(.reproduce_render(
      version,
      cached = c(cache = as.character(fs::path_abs(payload)))
    ))
    expect_false(file.exists("scratch/.stale"))
    expect_identical(readLines("scratch/analysis.txt"), "cache payload")
    expect_identical(readLines(object), "retained raw input")
    expect_true(.reproduce_render(version))
    expect_false(file.exists("scratch/analysis.txt"))
    expect_false(file.exists("scratch/.projr/content/analysis.txt"))
    expect_identical(readLines(file.path(other, "private.txt")), "private")
    expect_identical(readLines(object), "retained raw input")

    writeLines("settings: {cache-content: false}", "_projr-local.yml")
    expect_null(.content_cache_root())
    expect_error(
      .dir_rm("scratch/.projr/cache"),
      "overlaps the managed content cache"
    )
    .reproduce_clear_dir("scratch")
    expect_identical(readLines(object), "retained raw input")
  })
})

test_that("an external store needs approval and local archives cannot clear it", {
  base <- withr::local_tempdir()
  project <- fs::dir_create(file.path(base, "project"))
  disk <- file.path(base, "disk")
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    yaml::write_yaml(
      list(
        settings = list(`cache-content` = TRUE),
        directories = list(cache = list(path = disk, `cache-store` = TRUE))
      ),
      "_projr.yml"
    )
    writeLines("verified input", "seed")
    files <- c(seed = unname(tools::md5sum("seed")))
    store <- .content_cache_root()
    allowed <- FALSE
    local_mocked_bindings(.path_write_allowed = function(path, action) allowed)
    expect_error(
      .content_cache_put(store, ".", files),
      "outside this checkout and not approved"
    )
    expect_false(dir.exists(disk))
    allowed <- TRUE
    .content_cache_put(store, ".", files)
    object <- .content_cache_object(store, files[[1L]])
    expect_identical(readLines(object), "verified input")
    expect_error(
      .remote_final_empty_local(disk),
      "overlaps the managed content cache"
    )
    expect_error(.remote_rm_local(store), "overlaps the managed content cache")
    expect_identical(readLines(object), "verified input")
    injected <- fs::dir_create("bad-payload")
    fs::dir_create(file.path(injected, .content_cache_subtree))
    expect_error(
      .content_cache_check_payload(injected, .content_cache_subtree),
      "reserved content cache"
    )
  })
})

test_that("reserved paths sharing a case-folded parent are protected together", {
  path <- withr::local_tempdir()
  fs::dir_create(file.path(path, "Data", c("A", "B")))
  writeLines("report", file.path(path, "Data", "report.txt"))
  writeLines("other", file.path(path, "other.txt"))
  alias <- fs::path_abs("data", start = path)
  case_folded <- dir.exists(alias)

  check_alias <- function() {
    if (!case_folded) {
      file_exists <- fs::file_exists
      local_mocked_bindings(
        file_exists = function(path, ...) {
          file_exists(path, ...) | fs::path_abs(path) == alias
        },
        .package = "fs"
      )
    }
    expect_setequal(
      .content_cache_entries(path, c("Data/A", "data/B")),
      c("Data/report.txt", "other.txt")
    )
    expect_identical(
      .content_cache_entries(path, c("Data", "data/B")),
      "other.txt"
    )
    expect_identical(
      .content_cache_entries(path, c("Data/A", "data")),
      "other.txt"
    )
  }
  check_alias()

  if (!case_folded) {
    fs::dir_create(file.path(path, "data", c("A", "B")))
    expect_setequal(
      .content_cache_entries(path, c("Data/A", "data/B")),
      c("Data/B", "Data/report.txt", "data/A", "other.txt")
    )
  }
})
