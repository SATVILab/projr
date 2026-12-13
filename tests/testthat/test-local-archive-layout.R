test_that("local publishing destinations stay outside project data and stores", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    config <- list(
      directories = list(
        output = list(path = "_output"),
        `raw-data` = list(path = "inputs"),
        cache = list(path = "_tmp"),
        `cache-content` = list(path = "store", `cache-store` = TRUE)
      ),
      remotes = list(local = list(archive = list(path = "_archive"))),
      build = list(dest = list(archive = list(content = "output")))
    )
    writeLines("v0.1.0", "VERSION")
    archive_plan <- function(path, content = "output") {
      config$remotes$local$archive$path <- path
      config$build$dest$archive$content <- content
      yaml::write_yaml(config, "_projr.yml")
      .dest_send_plan("patch", FALSE, FALSE, FALSE)
    }

    expect_error(
      archive_plan("_output/archive"),
      "directories[.]output.*remotes[.]local[.]archive[.]path",
      class = "projr_config_error"
    )
    expect_error(archive_plan("_output"), class = "projr_config_error")
    expect_error(
      archive_plan("inputs/archive"),
      "directories[.]raw-data",
      class = "projr_config_error"
    )
    expect_error(
      archive_plan("store/archive"),
      "directories[.]cache-content",
      class = "projr_config_error"
    )
    expect_error(
      archive_plan("_tmp/archive", "cache"),
      "directories[.]cache",
      class = "projr_config_error"
    )
    expect_no_error(archive_plan("_tmp/archive"))
    expect_no_error(archive_plan("_archive"))
    expect_no_error(archive_plan("_output-archive"))
    expect_false(dir.exists("_output"))
    expect_false(dir.exists("_archive"))

    config$remotes <- config$build$dest <- NULL
    yaml::write_yaml(config, "_projr.yml")
    default <- .dest_send_plan("patch", FALSE, TRUE, FALSE)[["local:archive"]]
    expect_identical(default$target$id, as.character(.path_get("_archive")))
    config$directories$output$path <- "_archive"
    yaml::write_yaml(config, "_projr.yml")
    expect_error(
      .dest_send_plan("patch", FALSE, TRUE, FALSE),
      "directories[.]output",
      class = "projr_config_error"
    )
  })
})

test_that("the overlap check resolves symlinked archive parents", {
  skip_if(.is_test_select())
  skip_on_os("windows")
  project <- withr::local_tempdir()
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    writeLines(
      c(
        "directories: {output: {path: _output}}",
        "remotes: {local: {archive: {path: alias/new-archive}}}",
        "build: {dest: archive}"
      ),
      "_projr.yml"
    )
    fs::dir_create("_output")
    fs::link_create("_output", "alias")
    expect_error(
      .dest_send_plan("patch", FALSE, FALSE, FALSE),
      "directories[.]output",
      class = "projr_config_error"
    )
    expect_false(dir.exists("_output/new-archive"))
  })
})

test_that("a nested local archive stops production before hooks or version changes", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    withr::local_options(projr.supervise = FALSE)
    writeLines(
      c(
        "directories: {cache: {path: _tmp, hash: true}}",
        "remotes: {local: {archive: {path: _tmp/archive}}}",
        "build:",
        "  git: false",
        "  renv: never",
        "  dest: {archive: {content: [cache]}}",
        "  hooks: {pre: pre.R}"
      ),
      "_projr.yml"
    )
    writeLines("v0.1.0", "VERSION")
    writeLines('writeLines("ran", "hook-ran")', "pre.R")
    expect_error(
      projr_build_patch(msg = "Check archive layout", project = project),
      "directories[.]cache",
      class = "projr_config_error"
    )
    expect_identical(readLines("VERSION"), "v0.1.0")
    expect_false(file.exists("hook-ran"))
    expect_false(dir.exists("_tmp/archive"))
  })
})

test_that("every publication protects cache labels hashed or sent by the build", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    config <- list(
      directories = list(
        output = list(path = "_output"),
        cache = list(path = "_tmp")
      ),
      remotes = list(
        local = list(
          report = list(path = "_tmp/archive"),
          snapshots = list(path = "_archive")
        ),
        s3 = list(snapshots = list(bucket = "research"))
      ),
      build = list(dest = list(report = list(content = "output")))
    )
    plan <- function() {
      yaml::write_yaml(config, "_projr.yml")
      .dest_send_plan("patch", FALSE, FALSE, FALSE)
    }

    for (type in c("local", "s3")) {
      config$build$dest[[paste0(type, ":snapshots")]] <- list(content = "cache")
      expect_error(
        plan(),
        "Local archive.*directories[.]cache",
        class = "projr_config_error"
      )
      config$build$dest[[paste0(type, ":snapshots")]] <- NULL
    }
    expect_no_error(plan())
    config$directories$cache$hash <- TRUE
    expect_error(
      plan(),
      "Local archive.*directories[.]cache",
      class = "projr_config_error"
    )
  })
})

test_that("local archive payloads and metadata cannot overwrite analysis directories", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    config <- list(
      directories = list(output = list(path = "parent/output")),
      remotes = list(local = list(archive = list(path = "parent"))),
      build = list(dest = list(archive = list(content = "output")))
    )
    plan <- function() {
      yaml::write_yaml(config, "_projr.yml")
      .dest_send_plan("patch", FALSE, FALSE, FALSE)
    }

    for (layout in c("latest", "archive")) {
      config$remotes$local$archive$structure <- layout
      config$directories$output$path <- "parent/output"
      expect_error(
        plan(),
        "parent/output.*directories[.]output",
        class = "projr_config_error"
      )
      config$directories$output$path <- "parent/output/work"
      expect_error(
        plan(),
        "parent/output.*directories[.]output",
        class = "projr_config_error"
      )
      config$directories$output$path <- "parent/analysis"
      expect_no_error(plan())
    }

    config$directories$cache <- list(path = "parent/manifests/history")
    expect_error(
      plan(),
      "parent/manifests.*directories[.]cache",
      class = "projr_config_error"
    )
    config$directories$cache$path <- "parent/.projr/state"
    expect_error(plan(), "directories[.]cache", class = "projr_config_error")
    config$directories$cache <- NULL

    config$remotes$local$archive$structure <- "latest"
    config$directories$output$path <- "parent/output-empty"
    expect_error(
      plan(),
      "parent/output-empty.*directories[.]output",
      class = "projr_config_error"
    )
    config$directories$output$path <- "parent/analysis"
    config$remotes$local$archive[["path-append-label"]] <- FALSE
    expect_error(plan(), "directories[.]output", class = "projr_config_error")
    expect_false(dir.exists("parent"))
  })
})

test_that("root-level docs is rejected and nested archive overlap is blocked", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    config <- list(
      directories = list(
        docs = list(path = "."),
        output = list(path = "_output")
      ),
      remotes = list(local = list(archive = list(path = "_archive"))),
      build = list(dest = list(archive = list(content = "output")))
    )
    yaml::write_yaml(config, "_projr.yml")
    expect_error(
      projr_path_get_dir("docs", safe = FALSE, create = FALSE),
      "root directory of the project"
    )

    config$directories$docs <- list(path = "docs")
    config$remotes$local$archive$path <- "docs/_archive"
    plan <- function() {
      yaml::write_yaml(config, "_projr.yml")
      .dest_send_plan("patch", FALSE, FALSE, FALSE)
    }

    expect_error(plan(), "directories[.]docs", class = "projr_config_error")
    config$build$dest$archive$content <- c("output", "docs")
    expect_error(plan(), "directories[.]docs", class = "projr_config_error")
    config$build$dest$archive$content <- "output"
    config$remotes$local$archive$path <- "docs"
    expect_error(plan(), "directories[.]docs", class = "projr_config_error")
    config$remotes$local$archive$path <- "_archive"
    expect_no_error(plan())

    config$remotes$local$archive$path <- "_archive"
    config$build$git <- FALSE
    config$build$renv <- "never"
    config$build$scripts <- list()
    yaml::write_yaml(config, "_projr.yml")
    fs::dir_create(c("_output", "docs"))
    writeLines("result", "_output/result.txt")
    writeLines("docs note", "docs/guide.md")
    withr::local_options(projr.supervise = FALSE)
    expect_true(projr_build_patch(
      msg = "Publish alongside docs",
      project = project
    ))
    published <- file.path(
      "_archive",
      "output",
      .buildlog_last_version(),
      "result.txt"
    )
    expect_identical(readLines(published), "result")
    expect_identical(readLines("docs/guide.md"), "docs note")
  })
})

test_that("a latest publication stops before deleting a nested CAS store", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    withr::local_options(projr.supervise = FALSE)
    config <- list(
      directories = list(`raw-data` = list(path = "inputs")),
      remotes = list(
        local = list(
          archive = list(
            path = "archive",
            structure = "latest",
            `path-append-label` = FALSE,
            send = list(strategy = "sync-purge")
          )
        )
      ),
      build = list(
        git = FALSE,
        renv = "never",
        scripts = list(),
        dest = list(archive = list(content = "raw-data"))
      )
    )
    yaml::write_yaml(config, "_projr.yml")
    fs::dir_create("inputs")
    writeLines("original", "inputs/source.txt")
    expect_true(projr_build_patch(msg = "Publish latest", project = project))
    before <- readLines("VERSION")

    storage <- fs::path_abs("archive/nested/cas")
    .cas_store_publish(storage, c(raw = fs::path_abs("inputs")), "v1.0.0")
    objects <- fs::dir_ls(storage, all = TRUE, recurse = TRUE, type = "file")
    expect_gt(length(objects), 0L)
    hashes <- tools::md5sum(objects)
    config$build$hooks <- list(pre = "pre.R")
    config$build$scripts <- "run.R"
    yaml::write_yaml(config, "_projr.yml")
    writeLines('writeLines("ran", "hook-ran")', "pre.R")
    writeLines('writeLines("ran", "script-ran")', "run.R")
    writeLines("replacement", "inputs/source.txt")

    expect_error(
      projr_build_patch(msg = "Replace latest", project = project),
      "overlaps a CAS store.*archive/nested/cas",
      class = "projr_config_error"
    )
    expect_error(
      .remote_final_empty_local(structure("archive", label_at_root = TRUE)),
      "Cannot clear.*overlaps a CAS store.*archive/nested/cas",
      class = "projr_config_error"
    )
    expect_false(file.exists("hook-ran"))
    expect_false(file.exists("script-ran"))
    expect_identical(readLines("VERSION"), before)
    expect_identical(readLines("archive/source.txt"), "original")
    expect_identical(tools::md5sum(objects), hashes)
  })
})

test_that("local archive plans protect checkout state and existing CAS roots", {
  skip_if(.is_test_select())
  parent <- withr::local_tempdir()
  project <- fs::dir_create(file.path(parent, "project"))
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    config <- list(
      directories = list(
        output = list(path = "output"),
        cache = list(path = "scratch", projr = TRUE)
      ),
      remotes = list(local = list(archive = list(path = "archive"))),
      build = list(dest = list(archive = list(content = "output")))
    )
    plan <- function(path, structure = "archive", append = TRUE) {
      config$remotes$local$archive <- list(
        path = path,
        structure = structure,
        `path-append-label` = append
      )
      yaml::write_yaml(config, "_projr.yml")
      .dest_send_plan("patch", FALSE, FALSE, FALSE)
    }
    expect_error(
      plan("."),
      "overlaps directories",
      class = "projr_config_error"
    )
    for (path in c(
      "..",
      ".projr/archive",
      "_projr/archive",
      ".git/archive",
      "scratch/projr/archive"
    )) {
      expect_error(plan(path), "project state", class = "projr_config_error")
    }
    expect_no_error(plan("scratch/archive"))

    # Project-side tree manifests leave only the accounting directory and blobs
    # on the publication destination.
    storage <- fs::dir_create(file.path(parent, "object-store"))
    fs::dir_create(file.path(storage, ".projr", "publication"))
    for (structure in c("archive", "latest")) {
      expect_error(
        plan(storage, structure),
        "a CAS store",
        class = "projr_config_error"
      )
      expect_error(
        plan(file.path(storage, "objects", "archive"), structure),
        "a CAS store",
        class = "projr_config_error"
      )
    }
    expect_no_error(plan(file.path(parent, "ordinary")))
    expect_no_error(plan(storage, "cas"))
    expect_error(plan(file.path(storage, "other"), "cas"), "a CAS store")

    checkout <- fs::dir_create(file.path(parent, "other-checkout"))
    writeLines("gitdir: elsewhere", file.path(checkout, ".git"))
    expect_error(
      plan(checkout, "latest", FALSE),
      "a checkout",
      class = "projr_config_error"
    )
    expect_error(
      .remote_final_empty_local(structure(checkout, label_at_root = TRUE)),
      "Cannot clear.*a checkout",
      class = "projr_config_error"
    )
    expect_no_error(plan(file.path(checkout, "archive"), "latest", FALSE))

    latest <- fs::dir_create(file.path(parent, "latest"))
    nested <- fs::dir_create(file.path(
      latest,
      "nested",
      "checkout",
      ".projr",
      "config"
    ))
    writeLines("build: {}", file.path(nested, "_projr.yml"))
    expect_error(
      plan(latest, "latest", FALSE),
      "a checkout.*nested/checkout",
      class = "projr_config_error"
    )
    expect_no_error(plan(latest, "latest", TRUE))
    writeLines("v1.0.0", file.path(latest, "VERSION"))
    plan(latest, "cas")
    expect_error(
      .dest_check_overlap("patch", FALSE, FALSE, FALSE),
      "Cannot publish a tree CAS into a directory containing other files or archive formats"
    )
    expect_identical(readLines(file.path(latest, "VERSION")), "v1.0.0")
    expect_false(dir.exists(file.path(parent, "ordinary")))
    expect_false(dir.exists("scratch/archive"))
  })
})

test_that("simultaneous local destinations only share compatible archive paths", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    config <- list(
      directories = list(
        output = list(path = "output"),
        `raw-data` = list(path = "inputs")
      ),
      remotes = list(
        local = list(
          one = list(path = "archive", structure = "cas"),
          two = list(path = "archive", structure = "archive")
        )
      ),
      build = list(
        dest = list(
          one = list(content = "output"),
          two = list(content = "raw-data")
        )
      )
    )
    check <- function() {
      yaml::write_yaml(config, "_projr.yml")
      .dest_check_overlap("patch", FALSE, FALSE, FALSE)
    }
    for (path in c("archive", "archive/nested")) {
      config$remotes$local$two$path <- path
      expect_error(check(), "CAS destination overlaps another selected archive")
    }
    config$remotes$local$two$path <- "other"
    expect_true(check())
    config$remotes$local$one$structure <- "archive"
    config$remotes$local$two$path <- "archive"
    expect_true(check())
    expect_false(dir.exists("archive"))
  })
})

test_that("a versioned diff protects CAS stores and checkouts in its destination", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    withr::local_options(projr.supervise = FALSE)
    writeLines(
      c(
        "directories: {raw-data: {path: inputs}}",
        "remotes:",
        "  local:",
        "    archive:",
        "      path: archive",
        "      structure: archive",
        "      send: {strategy: sync-diff, inspect: file, cue: always}",
        "build:",
        "  git: false",
        "  renv: never",
        "  scripts: []",
        "  dest: {archive: {content: [raw-data]}}"
      ),
      "_projr.yml"
    )
    fs::dir_create("inputs")
    writeLines("original", "inputs/source.txt")
    expect_true(projr_build_patch(
      msg = "Publish first version",
      project = project
    ))

    before <- readLines("VERSION")
    retained <- file.path("archive/raw-data", .version_get_v())
    proposed <- .version_run_onwards_get("patch", initial = "0.0.1")
    version_path <- file.path(
      "archive/raw-data",
      .version_v_add(proposed$desc[["run"]])
    )
    storage <- fs::path_abs(file.path(version_path, "nested/cas"))
    .cas_store_publish(storage, c(raw = fs::path_abs("inputs")), "v1.0.0")
    objects <- fs::dir_ls(storage, all = TRUE, recurse = TRUE, type = "file")
    expect_gt(length(objects), 0L)
    hashes <- tools::md5sum(objects)
    writeLines('writeLines("ran", "hook-ran")', "pre.R")
    cat("  hooks: {pre: pre.R}\n", file = "_projr.yml", append = TRUE)
    writeLines("payload", "inputs/source.txt")

    expect_error(
      projr_build_patch(msg = "Publish versioned diff", project = project),
      "overlaps a CAS store.*archive/raw-data/.*/nested/cas",
      class = "projr_config_error"
    )
    expect_identical(readLines("VERSION"), before)
    expect_false(file.exists("hook-ran"))
    expect_false(file.exists(file.path(version_path, "source.txt")))
    expect_identical(tools::md5sum(objects), hashes)

    fs::file_move(
      file.path(version_path, "nested"),
      file.path(retained, "nested")
    )
    checkout <- fs::path_abs(file.path(version_path, "nested-checkout"))
    fs::dir_create(checkout)
    gert::git_init(checkout)
    writeLines("unfinished work", file.path(checkout, "notes.txt"))
    checkout_files <- fs::dir_ls(
      checkout,
      all = TRUE,
      recurse = TRUE,
      type = "file"
    )
    checkout_hashes <- tools::md5sum(checkout_files)

    expect_error(
      projr_build_patch(msg = "Publish versioned diff", project = project),
      "overlaps a checkout.*archive/raw-data/.*/nested-checkout",
      class = "projr_config_error"
    )
    expect_identical(readLines("VERSION"), before)
    expect_false(file.exists("hook-ran"))
    expect_false(file.exists(file.path(version_path, "source.txt")))
    expect_identical(tools::md5sum(checkout_files), checkout_hashes)

    fs::file_move(checkout, file.path(retained, "nested-checkout"))
    expect_true(projr_build_patch(
      msg = "Publish versioned diff",
      project = project
    ))
    expect_identical(
      readLines(file.path(version_path, "source.txt")),
      "payload"
    )
    retained_objects <- file.path(retained, fs::path_rel(objects, version_path))
    expect_identical(unname(tools::md5sum(retained_objects)), unname(hashes))
    checkout_relative <- fs::path_rel(checkout_files, checkout)
    kept_checkout <- file.path(retained, "nested-checkout")
    expect_identical(
      unname(tools::md5sum(file.path(kept_checkout, checkout_relative))),
      unname(checkout_hashes)
    )

    # A hook can introduce a checkout after destination preflight.
    archive_version <- readLines("archive/VERSION")
    proposed <- .version_run_onwards_get("patch", initial = "0.0.1")
    next_path <- file.path(
      "archive/raw-data",
      .version_v_add(proposed$desc[["run"]])
    )
    next_checkout <- file.path(next_path, "nested-checkout")
    quote_path <- function(path) encodeString(path, quote = '"')
    writeLines(
      c(
        sprintf("dir.create(%s, recursive = TRUE)", quote_path(next_path)),
        sprintf(
          "stopifnot(file.rename(%s, %s))",
          quote_path(kept_checkout),
          quote_path(next_checkout)
        )
      ),
      "pre.R"
    )
    expect_error(
      projr_build_patch(msg = "Publish after hook", project = project),
      "overlaps a checkout.*archive/raw-data/.*/nested-checkout",
      class = "projr_config_error"
    )
    expect_identical(readLines("archive/VERSION"), archive_version)
    expect_false(file.exists(file.path(next_path, "source.txt")))
    expect_identical(
      unname(tools::md5sum(file.path(next_checkout, checkout_relative))),
      unname(checkout_hashes)
    )
  })
})
