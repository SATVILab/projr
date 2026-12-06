# Serve "https://example.org/<name>" from `files`, counting downloads.
.test_download_mock <- function(files, env = parent.frame()) {
  served <- new.env()
  served$n <- 0L
  local_mocked_bindings(
    .download_file = function(url, dest, token = NULL, ...) {
      served$n <- served$n + 1L
      served$token <- token
      file.copy(files[[basename(url)]], dest, overwrite = TRUE)
    },
    .env = env
  )
  served
}

.test_download_consumer <- function(remotes, cue = "if-change") {
  consumer <- withr::local_tempdir(.local_envir = parent.frame())
  fs::dir_create(file.path(consumer, "inputs"))
  yaml::write_yaml(
    list(
      directories = list(`raw-data` = list(path = "inputs")),
      remotes = remotes,
      build = list(source = list(src = list(cue = cue)))
    ),
    file.path(consumer, "_projr.yml")
  )
  writeLines("0.0.1-1", file.path(consumer, "VERSION"))
  consumer
}

.test_download_fetch <- function() {
  plans <- .source_plan(withr::local_tempdir())
  .source_install(plans)
}

test_that("a url remote downloads, verifies, extracts and records the files", {
  skip_if(.is_test_select())
  files <- withr::local_tempdir()
  writeLines("a", file.path(files, "a.txt"))
  withr::with_dir(files, utils::zip("data.zip", "a.txt", flags = "-q"))
  zip <- file.path(files, "data.zip")
  sha <- digest::digest(file = zip, algo = "sha256")
  consumer <- .test_download_consumer(list(
    url = list(
      src = list(url = "https://example.org/data.zip", extract = TRUE)
    )
  ))
  usethis::with_project(consumer, quiet = TRUE, force = TRUE, {
    served <- .test_download_mock(list(data.zip = zip))
    .test_download_fetch()
    expect_identical(readLines(file.path("inputs", "a.txt")), "a")
    record <- .source_record_read("raw-data")
    expect_identical(record$remote, "url:src")
    expect_identical(record$version, "latest")
    expect_match(record$snapshot, "^[0-9a-f]{64}$")

    # Unpinned, if-change downloads again; a sha256 pin skips it once fetched.
    .test_download_fetch()
    expect_identical(served$n, 2L)
    config <- .yml_get("default")
    config$remotes$url$src$sha256 <- sha
    .yml_set(config)
    .test_download_fetch()
    expect_identical(served$n, 3L)
    .test_download_fetch()
    expect_identical(served$n, 3L)

    # A wrong checksum stops before any file changes.
    config$remotes$url$src$sha256 <- strrep("0", 64)
    .yml_set(config)
    expect_error(.source_plan(withr::local_tempdir()), "Checksum mismatch")
    expect_identical(readLines(file.path("inputs", "a.txt")), "a")
  })
})

test_that("a zenodo remote resolves a record, its files and checksums", {
  skip_if(.is_test_select())
  files <- withr::local_tempdir()
  writeLines("fcs", file.path(files, "x.fcs"))
  writeLines("other", file.path(files, "y.txt"))
  md5 <- unname(tools::md5sum(file.path(files, "x.fcs")))
  consumer <- .test_download_consumer(list(
    zenodo = list(
      src = list(concept = 100, files = list("*.fcs", "?.fcs"), token = "lab")
    )
  ))
  usethis::with_project(consumer, quiet = TRUE, force = TRUE, {
    withr::local_envvar(c(
      PROJR_ZENODO_API = "https://records.example.org/api",
      ZENODO_TOKEN_LAB = "secret"
    ))
    requested <- NULL
    md5_other <- unname(tools::md5sum(file.path(files, "y.txt")))
    local_mocked_bindings(
      .zenodo_record_get = function(api, path, token, ...) {
        requested <<- path
        list(
          id = 123,
          files = list(
            list(
              key = "x.fcs",
              checksum = paste0("md5:", md5),
              links = list(self = "https://RECORDS.example.org:443/x.fcs")
            ),
            list(
              key = "y.txt",
              checksum = paste0("md5:", md5_other),
              links = list(self = "https://example.org/y.txt")
            )
          )
        )
      }
    )
    served <- .test_download_mock(list(
      x.fcs = file.path(files, "x.fcs"),
      y.txt = file.path(files, "y.txt")
    ))
    .test_download_fetch()
    expect_identical(requested, "records/100/versions/latest")
    expect_identical(served$token, "secret")
    expect_identical(list.files("inputs"), "x.fcs")
    expect_identical(.source_record_read("raw-data")$version, "123")

    # The same record with unchanged files needs no download.
    .test_download_fetch()
    expect_identical(served$n, 1L)

    config <- .yml_get("default")
    config$build$source$src$content <- "raw-*"
    config$remotes$zenodo$src$files <- c("x.fcs", "*.txt")
    .yml_set(config)
    .test_download_fetch()
    expect_identical(list.files("inputs"), c("x.fcs", "y.txt"))

    config$remotes$zenodo$src$files <- c("x.fcs", "*.csv")
    .yml_set(config)
    expect_error(
      .test_download_fetch(),
      "Zenodo record 123 files.*matches nothing"
    )
  })
})

test_that("Zenodo credentials stay on the HTTPS API origin", {
  skip_if(.is_test_select())
  withr::local_envvar(c(
    PROJR_ZENODO_API = "https://records.example.org:8443/api",
    ZENODO_TOKEN = "fixture"
  ))
  urls <- c(
    "https://records.example.org:8443/data",
    "https://records.example.org/data",
    "https://cdn.example.org:8443/data"
  )
  requested <- list()
  local_mocked_bindings(
    .zenodo_record_get = function(api, path, token, ...) {
      list(
        id = 1L,
        files = lapply(seq_along(urls), function(i) {
          list(key = as.character(i), links = list(self = urls[[i]]))
        })
      )
    },
    .download_file = function(url, dest, token, ...) {
      requested[url] <<- list(token)
    }
  )
  target <- function() .download_target("zenodo", list(record = 1L))
  suppressWarnings(.download_fetch(target(), withr::local_tempdir(), FALSE))
  expect_identical(unname(requested), list("fixture", NULL, NULL))

  urls <- "http://records.example.org/data"
  expect_error(target(), "HTTPS")
  urls <- "https://user@records.example.org/data"
  expect_error(target(), "embedded credentials")
  urls <- character()
  withr::local_envvar(PROJR_ZENODO_API = "http://records.example.org/api")
  expect_error(target(), "HTTPS")
})

test_that("Zenodo tokens are available with older libcurl", {
  skip_if(.is_test_select())
  local_mocked_bindings(
    curl_version = function() list(version = "7.82.0"),
    .package = "curl"
  )
  withr::local_envvar(ZENODO_TOKEN = "fixture")
  expect_identical(.zenodo_token(), "fixture")
  withr::local_envvar(ZENODO_TOKEN = NA)
  expect_null(.zenodo_token())
})

test_that("url and zenodo remotes are validated and read-only", {
  skip_if(.is_test_select())
  consumer <- .test_download_consumer(list(
    zenodo = list(src = list(record = 1, concept = 2))
  ))
  usethis::with_project(consumer, quiet = TRUE, force = TRUE, {
    expect_error(
      .yml_build_check_dest(NULL),
      "exactly one of record, concept or draft"
    )
    config <- .yml_get("default")
    config$remotes <- list(url = list(src = list(url = "ftp://x")))
    .yml_set(config)
    expect_error(.yml_build_check_dest(NULL), "url")
    config$remotes$url$src$url <- "https://example.org/x"
    config$build$source$src$version <- "1.0.0"
    .yml_set(config)
    expect_error(.yml_build_check_source(NULL), "version must be latest")
    config$build$source <- NULL
    config$build$dest <- "src"
    .yml_set(config)
    expect_error(.yml_build_dest_resolve(.yml_get("default")), "read-only")
  })
})

test_that("restoring a Zenodo-sourced build uses its exact verified record", {
  skip_if(.is_test_select())
  files <- withr::local_tempdir()
  sample <- file.path(files, "data.txt")
  writeLines("original", sample)
  consumer <- .test_download_consumer(list(
    zenodo = list(src = list(concept = 100))
  ))
  usethis::with_project(consumer, quiet = TRUE, force = TRUE, {
    requests <- character()
    record_id <- 123L
    local_mocked_bindings(
      .zenodo_record_get = function(api, path, token, ...) {
        requests <<- c(requests, path)
        list(
          id = record_id,
          files = list(list(
            key = "data.txt",
            checksum = paste0("md5:", unname(tools::md5sum(sample))),
            links = list(self = "https://example.org/data.txt")
          ))
        )
      },
      .gh_repo_get = function(...) stop("No GitHub archive")
    )
    .test_download_mock(list(data.txt = sample))
    config <- .yml_get("default")
    config$build$git <- FALSE
    config$build$scripts <- list()
    .yml_set(config)
    projr_build_minor(project = consumer)
    version <- .buildlog_last_version()
    input <- file.path("inputs", "data.txt")
    unlink(input)
    expect_true(projr_restore(version = version))
    expect_identical(readLines(input), "original")
    expect_identical(requests, c("records/100/versions/latest", "records/123"))

    writeLines("local change", input)
    writeLines("changed in Zenodo", sample)
    expect_error(projr_restore(version = version, clear = TRUE), "do not match")
    expect_identical(readLines(input), "local change")
    record_id <- 124L
    expect_error(
      projr_restore(version = version, clear = TRUE),
      "recorded version"
    )
    expect_identical(readLines(input), "local change")
  })
})

test_that("Zenodo drafts are verified on each fetch and historical restore", {
  skip_if(.is_test_select())
  sample <- withr::local_tempfile()
  writeLines("original", sample)
  consumer <- .test_download_consumer(list(
    zenodo = list(
      src = list(draft = 123, files = list("data.txt"), token = "lab")
    )
  ))
  withr::local_envvar(c(
    ZENODO_TOKEN_LAB = "test-token",
    PROJR_ZENODO_API = "https://zenodo.org/api"
  ))
  usethis::with_project(consumer, quiet = TRUE, force = TRUE, {
    denied <- FALSE
    checksum <- function() unname(tools::md5sum(sample))
    pinned <- NULL
    received <- character()
    local_mocked_bindings(
      .zenodo_record_get = function(api, path, token, required_origin) {
        expect_identical(api, "https://zenodo.org/api")
        expect_identical(path, "deposit/depositions/123")
        expect_identical(token, "test-token")
        expect_identical(required_origin, "zenodo.org:443")
        if (denied) {
          stop("Zenodo returned HTTP 403", call. = FALSE)
        }
        list(
          id = 123,
          submitted = FALSE,
          files = list(
            list(
              filename = "data.txt",
              checksum = pinned %||% checksum(),
              links = list(
                download = "https://zenodo.org/api/records/123/draft/files/data.txt/content"
              )
            ),
            list(filename = "ignored.csv")
          )
        )
      },
      .download_file = function(url, dest, token = NULL, required_origin) {
        expect_identical(token, "test-token")
        expect_identical(required_origin, "zenodo.org:443")
        received <<- c(received, url)
        file.copy(sample, dest)
      },
      .gh_repo_get = function(...) stop("No GitHub archive")
    )
    config <- .yml_get("default")
    config$build$git <- FALSE
    config$build$scripts <- list()
    .yml_set(config)
    projr_build_minor(project = consumer)
    version <- .buildlog_last_version()
    input <- file.path("inputs", "data.txt")
    original <- .source_record_read("raw-data")
    expect_identical(readLines(input), "original")
    expect_identical(original$version, "draft:123")
    expect_match(original$snapshot, "^[0-9a-f]{64}$")
    expect_identical(
      received,
      "https://zenodo.org/api/records/123/draft/files/data.txt/content"
    )

    denied <- TRUE
    expect_error(projr_source(), "HTTP 403")
    expect_identical(readLines(input), "original")
    denied <- FALSE
    checksum_before <- checksum()
    writeLines("replacement", sample)
    pinned <- paste0("md5:", checksum_before)
    expect_error(projr_source(), "Checksum mismatch")
    expect_identical(readLines(input), "original")
    pinned <- NULL

    projr_build_minor(project = consumer)
    expect_identical(readLines(input), "replacement")
    updated <- .source_record_read("raw-data")
    expect_identical(updated$version, original$version)
    expect_false(identical(updated$snapshot, original$snapshot))
    expect_error(
      projr_restore(version = version, clear = TRUE),
      "draft:123.*do not match"
    )
    expect_identical(readLines(input), "replacement")

    writeLines("local edit", input)
    writeLines("third version", sample)
    expect_error(projr_source(conflict = "error"), "local changes")
    expect_identical(readLines(input), "local edit")

    writeLines("original", sample)
    expect_true(projr_restore(version = version, clear = TRUE))
    expect_identical(readLines(input), "original")
  })
})

test_that("unverified Zenodo drafts stop before transferring files", {
  skip_if(.is_test_select())
  withr::local_envvar(c(
    PROJR_ZENODO_API = "https://deposits.example.org/api/",
    ZENODO_TOKEN = NA
  ))
  metadata <- list(
    id = 123,
    submitted = FALSE,
    files = list(list(
      filename = "data.txt",
      checksum = strrep("0", 32),
      links = list(download = "https://DEPOSITS.example.org:443/api/files/data")
    ))
  )
  local_mocked_bindings(
    .zenodo_record_get = function(api, path, token, ...) {
      expect_identical(api, "https://deposits.example.org/api")
      expect_identical(path, "deposit/depositions/123")
      expect_identical(token, "fixture")
      metadata
    },
    .download_file = function(...) stop("unexpected transfer")
  )
  def <- list(draft = "123")
  target <- function() .download_target("zenodo", def)
  expect_error(target(), "Set ZENODO_TOKEN")
  withr::local_envvar(ZENODO_TOKEN = "fixture")
  expect_true(target()$files$send_token)
  def$record <- 123
  expect_error(target(), "exactly one")
  def$record <- NULL
  metadata$id <- 124
  expect_error(target(), "requested unpublished draft")
  metadata$id <- 123
  metadata$submitted <- TRUE
  expect_error(target(), "requested unpublished draft")
  metadata$submitted <- FALSE
  metadata$files[[1]]$checksum <- NULL
  expect_error(target(), "invalid file checksum")
  metadata$files[[1]]$checksum <- strrep("0", 32)
  for (invalid in c(
    "https://cdn.example.org/api/files/data",
    "https://deposits.example.org:9443/api/files/data",
    "https://deposits.example.org/api-other/files/data"
  )) {
    metadata$files[[1]]$links$download <- invalid
    expect_error(target(), "Invalid file download URL")
  }
  metadata$files[[
    1
  ]]$links$download <- "https://deposits.example.org/api/files/data"
  metadata$files[[1]]$filename <- "../file"
  expect_error(
    .download_fetch(target(), withr::local_tempdir(), FALSE),
    "Unsafe path"
  )
})

test_that("a Zenodo source's file selection is recorded and re-applied on restore", {
  skip_if(.is_test_select())
  files <- withr::local_tempdir()
  writeLines("keep", file.path(files, "keep.txt"))
  writeLines("skip", file.path(files, "skip.txt"))
  consumer <- .test_download_consumer(list(
    zenodo = list(src = list(concept = 100))
  ))
  usethis::with_project(consumer, quiet = TRUE, force = TRUE, {
    entry <- function(key) {
      list(
        key = key,
        checksum = paste0(
          "md5:",
          unname(tools::md5sum(file.path(files, key)))
        ),
        links = list(self = paste0("https://example.org/", key))
      )
    }
    local_mocked_bindings(
      .zenodo_record_get = function(api, path, token, ...) {
        list(id = 123L, files = list(entry("keep.txt"), entry("skip.txt")))
      },
      .gh_repo_get = function(...) stop("No GitHub archive")
    )
    .test_download_mock(list(
      keep.txt = file.path(files, "keep.txt"),
      skip.txt = file.path(files, "skip.txt")
    ))
    config <- .yml_get("default")
    config$build$git <- FALSE
    config$build$scripts <- list()
    config$build$source$src$content <- list(
      `raw-data` = list(files = list("keep*"))
    )
    .yml_set(config)
    projr_build_minor(project = consumer)
    expect_identical(list.files("inputs"), "keep.txt")
    version <- .buildlog_last_version()
    record <- .get_build_record(.buildlog_read(), version)
    expect_identical(unlist(record$raw_sources$`raw-data`$files), "keep*")

    unlink(file.path("inputs", "keep.txt"))
    expect_true(projr_restore(version = version))
    expect_identical(list.files("inputs"), "keep.txt")
  })
})
