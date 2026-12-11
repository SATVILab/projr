# A local archive with completed builds of the label `output`:
# v0.1.0: sub/a.fcs, sub/qc/q.fcs, sub/LICENSE, other.txt
# v0.2.0: as v0.1.0 but other.txt changed (outside sub/)
# v0.3.0: sub/a.fcs changed
.test_select_archive <- function(base) {
  archive <- file.path(base, "archive")
  common <- c(`sub/qc/q.fcs` = "q", `sub/LICENSE` = "lic")
  files <- list(
    "v0.1.0" = c(`sub/a.fcs` = "a", common, other.txt = "o"),
    "v0.2.0" = c(`sub/a.fcs` = "a", common, other.txt = "o2"),
    "v0.3.0" = c(`sub/a.fcs` = "a3", common, other.txt = "o2")
  )
  rows <- list()
  for (version in names(files)) {
    dir <- file.path(archive, "output", version)
    for (fn in names(files[[version]])) {
      fs::dir_create(dirname(file.path(dir, fn)))
      writeLines(files[[version]][[fn]], file.path(dir, fn))
    }
    rows[[version]] <- data.frame(
      label = "output",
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
  writeLines("v0.3.0", file.path(archive, "VERSION"))
  archive
}

.test_select_project <- function(base, archive, source, remote = list()) {
  project <- file.path(base, "consumer")
  fs::dir_create(file.path(project, "inputs"))
  yaml::write_yaml(
    list(
      directories = list(
        `raw-data` = list(path = "inputs"),
        `raw-other` = list(path = "other")
      ),
      remotes = list(local = list(upstream = c(list(path = archive), remote))),
      build = list(source = source)
    ),
    file.path(project, "_projr.yml")
  )
  writeLines("v0.0.1-1", file.path(project, "VERSION"))
  project
}

.test_select_run <- function() {
  workspace <- withr::local_tempdir(.local_envir = parent.frame())
  .source_install(.source_plan(workspace))
}

.test_select_set <- function(upstream) {
  config <- .yml_get("default")
  config$build$source <- list(upstream = upstream)
  .yml_set(config)
}

test_that("content selections parse and validate", {
  skip_if(.is_test_select())
  labels <- c("raw-a", "raw-b", "raw-c")
  from <- .yml_source_content_map(
    list(
      "raw-a",
      list(`raw-b` = list(from = "out", root = "x/", files = list("!*.log")))
    ),
    labels,
    "k"
  )
  expect_identical(c(from), c(`raw-a` = "raw-a", `raw-b` = "out"))
  expect_identical(
    attr(from, "select")[["raw-b"]],
    list(from = "out", root = "x", files = c("**", "!*.log"))
  )
  expect_null(attr(.yml_source_content_map("raw-*", labels, "k"), "select"))
  expect_identical(
    c(.yml_source_content_map(list(`raw-a` = NULL), labels, "k")),
    c(`raw-a` = "raw-a")
  )
  for (root in c("../x", "/x", "a\\b", "a/*", "a//b", ".")) {
    expect_error(
      .yml_source_content_map(list(`raw-a` = list(root = root)), labels, "k"),
      "relative path"
    )
  }
  expect_error(
    .yml_source_content_map(list(`raw-a` = list(bad = 1)), labels, "k"),
    "from, root, files"
  )
  expect_error(
    .yml_source_content_map(list(`raw-a` = list(files = list())), labels, "k"),
    "at least one"
  )

  paths <- c("s/a.fcs", "s/qc/b.fcs", "s/d/c.fcs", "s/.hidden", "top.fcs")
  expect_identical(
    .source_select(paths, "s"),
    c(
      a.fcs = "s/a.fcs",
      `qc/b.fcs` = "s/qc/b.fcs",
      `d/c.fcs` = "s/d/c.fcs",
      .hidden = "s/.hidden"
    )
  )
  expect_identical(
    names(.source_select(paths, "s", c("**/*.fcs", "!qc/**"))),
    c("a.fcs", "d/c.fcs")
  )
  # `*` stays within a folder; `**/` also matches no folder.
  expect_identical(names(.source_select(paths, NULL, "*.fcs")), "top.fcs")
  expect_identical(
    names(.source_select(paths, NULL, "**/*.fcs")),
    c("s/a.fcs", "s/qc/b.fcs", "s/d/c.fcs", "top.fcs")
  )
  expect_identical(
    names(.source_select(paths, "s", "*")),
    c("a.fcs", ".hidden")
  )
  expect_error(.source_select(paths, "nope", context = "ctx"), "root .nope.")
  expect_error(.source_select(paths, "s", "*.csv", "ctx"), "matches nothing")
})

test_that("a selection fetches only its files and strips root", {
  skip_if(.is_test_select())
  base <- withr::local_tempdir()
  archive <- .test_select_archive(base)
  project <- .test_select_project(
    base,
    archive,
    list(
      upstream = list(
        version = "0.1.0",
        cue = "if-change",
        content = list(`raw-data` = list(from = "output", root = "sub"))
      )
    )
  )
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    .test_select_run()
    expect_setequal(
      list.files("inputs", recursive = TRUE),
      c("a.fcs", "qc/q.fcs", "LICENSE")
    )
    record <- .source_record_read("raw-data")
    expect_identical(record$root, "sub")
    expect_match(record$selection, "^[0-9a-f]+$")
    expect_false(identical(record$snapshot, record$label_snapshot))

    # A producer change outside the selection is no change here.
    .test_select_set(list(
      version = "0.2.0",
      cue = "if-change",
      content = list(`raw-data` = list(from = "output", root = "sub"))
    ))
    plan <- .source_plan(withr::local_tempdir())[["raw-data"]]
    expect_identical(plan$status, "current")
    expect_null(plan$staging)

    # Changing the selection is a change: files no longer selected go, even
    # though the remote version is the same.
    .test_select_set(list(
      version = "0.2.0",
      cue = "if-change",
      strategy = "sync-purge",
      content = list(
        `raw-data` = list(
          from = "output",
          root = "sub",
          files = list("**/*.fcs", "!qc/**")
        )
      )
    ))
    .test_select_run()
    expect_identical(list.files("inputs", recursive = TRUE), "a.fcs")

    # A pinned version with a changed selection is not up to date offline.
    .test_select_set(list(
      version = "0.2.0",
      cue = "if-change",
      content = list(`raw-data` = list(from = "output", root = "sub"))
    ))
    config <- .yml_get("default")
    expect_null(.source_offline_status(
      .yml_build_source_get(NULL)[[1L]],
      "local:upstream",
      list(`raw-data` = .source_local_hashes("raw-data"))
    ))

    # A change inside the selection updates it.
    .test_select_set(list(
      version = "0.3.0",
      cue = "if-change",
      content = list(
        `raw-data` = list(
          from = "output",
          root = "sub",
          files = list("**/*.fcs", "!qc/**")
        )
      )
    ))
    .test_select_run()
    expect_identical(readLines(file.path("inputs", "a.fcs")), "a3")

    # A licensed folder keeps projr's LICENSE, not the selected one.
    config <- .yml_get("default")
    config$directories$`raw-data`$license <- "CC-BY"
    config$build$source$upstream$content$`raw-data`$files <- NULL
    .yml_set(config)
    writeLines("licence", file.path("inputs", "LICENSE"))
    .test_select_run()
    expect_identical(readLines(file.path("inputs", "LICENSE")), "licence")
    expect_true(file.exists(file.path("inputs", "qc", "q.fcs")))

    # A missing root or a pattern matching nothing stops before any change.
    config$build$source$upstream$content$`raw-data`$root <- "missing"
    .yml_set(config)
    expect_error(.source_plan(withr::local_tempdir()), "root .missing.")
    config$build$source$upstream$content$`raw-data`$root <- "sub"
    config$build$source$upstream$content$`raw-data`$files <- list("*.csv")
    .yml_set(config)
    expect_error(.source_plan(withr::local_tempdir()), "matches nothing")
    expect_true(file.exists(file.path("inputs", "qc", "q.fcs")))
  })
})

test_that("labels read folders of one remote label and layers replace whole", {
  skip_if(.is_test_select())
  base <- withr::local_tempdir()
  archive <- .test_select_archive(base)
  project <- .test_select_project(
    base,
    archive,
    "upstream",
    remote = list(
      get = list(
        cue = "if-change",
        content = list(
          `raw-data` = list(
            from = "output",
            root = "sub",
            files = list("*.fcs")
          ),
          `raw-other` = list(from = "output", files = list("other.txt"))
        )
      )
    )
  )
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    .test_select_run()
    expect_identical(list.files("inputs", recursive = TRUE), "a.fcs")
    expect_identical(readLines(file.path("other", "other.txt")), "o2")

    # build.source content replaces get.content whole, selections included.
    .test_select_set(list(
      cue = "if-change",
      content = list(`raw-data` = list(from = "output", root = "sub/qc"))
    ))
    .test_select_run()
    expect_identical(list.files("inputs", recursive = TRUE), "q.fcs")
    expect_null(.yml_build_source_get(NULL)[[1L]]$select$`raw-other`)
  })
})

test_that("projr_source takes a one-off selection for one label", {
  skip_if(.is_test_select())
  base <- withr::local_tempdir()
  archive <- .test_select_archive(base)
  project <- .test_select_project(
    base,
    archive,
    list(
      upstream = list(
        cue = "if-change",
        content = list(`raw-data` = list(from = "output", root = "sub"))
      )
    )
  )
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    expect_error(
      projr_source(c("raw-data", "raw-other"), root = "sub"),
      "exactly one label"
    )
    # One-off arguments replace the configured entry whole.
    projr_source("raw-data", root = "sub", files = "*.fcs")
    expect_identical(list.files("inputs", recursive = TRUE), "a.fcs")
    expect_identical(.source_record_read("raw-data")$select, "*.fcs")

    # The configured selection differs, so the next fetch restores it.
    plan <- .source_plan(withr::local_tempdir())[["raw-data"]]
    expect_identical(plan$status, "update")
    expect_setequal(plan$write, c("qc/q.fcs", "LICENSE"))
  })
})

test_that("a targeted fetch leaves an unavailable source and its label alone", {
  skip_if(.is_test_select())
  base <- withr::local_tempdir()
  archive <- .test_select_archive(base)
  offline <- file.path(base, "offline")
  fs::dir_copy(archive, offline)
  project <- .test_select_project(
    base,
    archive,
    list(
      upstream = list(
        content = list(`raw-data` = list(from = "output", root = "sub"))
      ),
      offline = list(
        content = list(`raw-other` = list(from = "output", root = "sub"))
      )
    )
  )

  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    config <- .yml_get("default")
    config$remotes$local$offline <- list(path = offline)
    .yml_set(config)
    expect_true(projr_source("raw-other", remote = "local:offline"))
    record <- .source_record_path("raw-other")
    expect_identical(.source_record_read("raw-other")$remote, "local:offline")
    writeLines("local edit", "other/a.fcs")
    read_bytes <- function(path) readBin(path, "raw", n = file.size(path))
    other_files <- fs::dir_ls(
      "other",
      all = TRUE,
      recurse = TRUE,
      type = "file"
    )
    other_before <- lapply(other_files, read_bytes)
    record_before <- read_bytes(record)
    expect_true(file.rename(offline, paste0(offline, "-unavailable")))

    calls <- written <- character()
    resolve <- .get_resolve
    write_record <- .source_record_write
    local_mocked_bindings(
      .get_resolve = function(type, direct, remote, ...) {
        calls <<- c(calls, remote)
        if (identical(remote, "offline")) {
          stop("The unrelated archive is unavailable.")
        }
        resolve(type, direct, remote, ...)
      },
      .source_record_write = function(plan) {
        written <<- c(written, plan$label)
        write_record(plan)
      }
    )

    expect_true(projr_source("raw-data"))
    expect_identical(calls, "upstream")
    expect_identical(written, "raw-data")
    expect_identical(readLines("inputs/a.fcs"), "a3")
    expect_identical(.source_record_read("raw-data")$remote, "local:upstream")
    expect_identical(
      fs::dir_ls("other", all = TRUE, recurse = TRUE, type = "file"),
      other_files
    )
    expect_identical(lapply(other_files, read_bytes), other_before)
    expect_identical(read_bytes(record), record_before)
  })
})

test_that("projr_yml_source_add writes a selection", {
  skip_if(.is_test_select())
  base <- withr::local_tempdir()
  archive <- .test_select_archive(base)
  project <- .test_select_project(base, archive, NULL)
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    projr_yml_source_add(
      "upstream",
      content = list(`raw-data` = list(from = "output", root = "sub"))
    )
    source <- .yml_build_source_get(NULL)[["local:upstream"]]
    expect_identical(source$from[["raw-data"]], "output")
    expect_identical(source$select$`raw-data`$root, "sub")
  })
})

test_that("a GitHub source extracts only the selected files", {
  skip_if(.is_test_select())
  skip_if(.is_test_cran())
  producer <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  .test_local_github_releases("published", repo = "fixture/destination")
  usethis::with_project(producer, {
    config <- .yml_get("default")
    config$build$scripts <- character()
    config$remotes <- list(
      github = list(
        share = list(repo = "fixture/destination", tag = "published")
      )
    )
    config$build$dest <- list(share = list(content = "raw-data"))
    .yml_set(config)
    projr_version_set("0.1.0-1")
    raw <- projr_path_get_dir("raw-data", safe = FALSE)
    unlink(raw, recursive = TRUE)
    fs::dir_create(file.path(raw, "keep"))
    writeLines("a", file.path(raw, "keep", "a.txt"))
    writeLines("b", file.path(raw, "b.txt"))
    projr_build_patch("first", project = producer)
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
      build = list(
        source = list(
          upstream = list(
            cue = "if-change",
            content = list(`raw-data` = list(root = "keep"))
          )
        )
      )
    ),
    file.path(consumer, "_projr.yml")
  )
  writeLines("0.0.1-1", file.path(consumer, "VERSION"))
  usethis::with_project(consumer, quiet = TRUE, force = TRUE, {
    extracted <- NULL
    unpack <- .restore_build_unpack
    local_mocked_bindings(
      .restore_build_unpack = function(
        zip,
        directory,
        expected,
        hashing,
        fetch
      ) {
        extracted <<- fetch
        unpack(zip, directory, expected, hashing, fetch)
      }
    )
    .test_select_run()
    expect_identical(extracted, "keep/a.txt")
    expect_identical(list.files("inputs", recursive = TRUE), "a.txt")
  })
})

test_that("a url source selects files within its download", {
  skip_if(.is_test_select())
  files <- withr::local_tempdir()
  fs::dir_create(file.path(files, "data", "keep"))
  writeLines("a", file.path(files, "data", "keep", "a.txt"))
  writeLines("b", file.path(files, "data", "b.txt"))
  withr::with_dir(files, utils::zip("data.zip", "data", flags = "-qr"))
  consumer <- withr::local_tempdir()
  fs::dir_create(file.path(consumer, "inputs"))
  yaml::write_yaml(
    list(
      directories = list(`raw-data` = list(path = "inputs")),
      remotes = list(
        url = list(
          src = list(url = "https://example.org/data.zip", extract = TRUE)
        )
      ),
      build = list(
        source = list(
          src = list(
            cue = "if-change",
            content = list(`raw-data` = list(root = "data/keep"))
          )
        )
      )
    ),
    file.path(consumer, "_projr.yml")
  )
  writeLines("0.0.1-1", file.path(consumer, "VERSION"))
  usethis::with_project(consumer, quiet = TRUE, force = TRUE, {
    local_mocked_bindings(
      .download_file = function(url, dest, token = NULL, ...) {
        file.copy(file.path(files, "data.zip"), dest, overwrite = TRUE)
      }
    )
    .test_select_run()
    expect_identical(list.files("inputs", recursive = TRUE), "a.txt")
    expect_identical(.source_record_read("raw-data")$root, "data/keep")
  })
})

test_that("a dev-stage project source copies only the selection", {
  skip_if(.is_test_select())
  base <- withr::local_tempdir()
  producer <- file.path(base, "producer")
  dev <- file.path(producer, ".projr", "v0.1.0-1", "output")
  fs::dir_create(file.path(dev, "keep"))
  writeLines(
    "directories:\n  output: {path: _output}",
    file.path(producer, "_projr.yml")
  )
  writeLines("0.1.0-1", file.path(producer, "VERSION"))
  writeLines("a", file.path(dev, "keep", "a.txt"))
  writeLines("c", file.path(dev, "keep", "c.txt"))
  writeLines("b", file.path(dev, "b.txt"))
  consumer <- file.path(base, "consumer")
  fs::dir_create(file.path(consumer, "inputs"))
  yaml::write_yaml(
    list(
      directories = list(`raw-data` = list(path = "inputs")),
      remotes = list(
        project = list(
          analysis = list(path = "../producer", stage = "dev")
        )
      ),
      build = list(
        source = list(
          analysis = list(
            cue = "if-change",
            inspect = "manifest",
            strategy = "sync-diff",
            content = list(`raw-data` = list(from = "output", root = "keep"))
          )
        )
      )
    ),
    file.path(consumer, "_projr.yml")
  )
  writeLines("0.0.1-1", file.path(consumer, "VERSION"))
  usethis::with_project(consumer, quiet = TRUE, force = TRUE, {
    withr::local_envvar(PROJR_PROFILE = "")
    copied <- NULL
    copy <- .dir_copy_file
    local_mocked_bindings(.dir_copy_file = function(fn, ...) {
      copied <<- c(copied, fn)
      copy(fn, ...)
    })
    .test_select_run()
    expect_identical(copied, c("keep/a.txt", "keep/c.txt"))
    expect_identical(
      list.files("inputs", recursive = TRUE),
      c("a.txt", "c.txt")
    )

    copied <- NULL
    writeLines("changed", file.path(dev, "keep", "a.txt"))
    .test_select_run()
    expect_identical(copied, "keep/a.txt")
    expect_identical(readLines("inputs/a.txt"), "changed")
    expect_identical(readLines("inputs/c.txt"), "c")
  })
})
