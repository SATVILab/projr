test_that("replay compares individual output files and distinguishes empty, absent and unrecorded directories", {
  project <- withr::local_tempdir()
  yaml::write_yaml(
    list(
      directories = list(
        output = list(path = "result"),
        docs = list(path = "site"),
        `output-new` = list(path = "new"),
        `output-no-hashes` = list(path = "untracked"),
        `raw-data` = list(path = "inputs")
      )
    ),
    file.path(project, "_projr.yml")
  )
  fs::dir_create(file.path(
    project,
    c("result/sub", "site", "new", "untracked")
  ))
  for (file in c(
    "result/.same",
    "result/sub/changed",
    "result/extra",
    "new/new"
  )) {
    writeLines(file, file.path(project, file))
  }
  usethis::with_project(
    project,
    {
      hashes <- .restore_build_hashes(.path_get("result"))
      expected <- c(
        hashes[".same"],
        "sub/changed" = hashes[[1L]],
        missing = hashes[[1L]]
      )
      baseline <- list(
        output = expected,
        docs = character(),
        `output-gone` = character(),
        `output-no-hashes` = NULL
      )
      comparison <- .reproduce_compare(baseline)
      expect_false(comparison$exact)
      dirs <- comparison$directories
      rownames(dirs) <- dirs$label
      expect_true(dirs["docs", "exact"])
      expect_false(dirs["output-gone", "exact"])
      expect_identical(dirs["output-gone", "status"], "missing_directory")
      expect_identical(dirs["output-new", "status"], "extra_directory")
      expect_identical(dirs["output-no-hashes", "status"], "unrecorded")
      expect_true(is.na(dirs["output-no-hashes", "identical"]))
      expect_identical(
        unlist(
          dirs["output", c("identical", "changed", "missing", "extra")],
          use.names = FALSE
        ),
        rep(1L, 4)
      )
      expect_identical(
        comparison$files$path,
        c(".same", "extra", "missing", "sub/changed", "new")
      )
      expect_identical(
        comparison$files$status,
        c("identical", "extra", "missing", "changed", "extra")
      )
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("replay reads the exact build's merged directories and recovers matching lists from metadata alone", {
  project <- withr::local_tempdir()
  writeLines(
    c("directories:", "  output-new: {path: added}"),
    file.path(project, "_projr.yml")
  )
  fs::dir_create(file.path(project, ".projr"))
  writeLines(
    c(
      "## v1.0.0: First",
      "**`projr` config**",
      "```yaml",
      "directories:",
      "  docs: {path: docs}",
      "  output: {path: results}",
      "  output-empty: {path: empty}",
      "  output-disabled: {path: disabled, hash: false}",
      "  raw-data: {path: raw}",
      "remotes:",
      "  local:",
      "    reports: {path: shared}",
      "```"
    ),
    file.path(project, ".projr", "BUILDLOG.md")
  )
  usethis::with_project(
    project,
    {
      rows <- data.frame(
        label = c("docs", "output", "output-empty"),
        fn = c("index.html", "report.txt", ""),
        hash = c(strrep("a", 32), strrep("b", 32), ""),
        version = "v1.0.0"
      )
      store <- .manifest_project_dir()
      .manifest_store_write(rows, store, legacy_path = NULL)
      # The archive first received the same output files during a later build.
      archived <- rows[2L, ]
      archived$version <- "v1.1.0"
      .manifest_store_write(
        archived,
        .path_get("shared", "manifests"),
        legacy_path = NULL
      )
      unlink(list.files(
        file.path(store, "output"),
        pattern = "^files-",
        full.names = TRUE
      ))
      local_mocked_bindings(
        .gh_git_remote_url = function(...) {
          "https://github.com/fixture/project.git"
        },
        .gh_request = function(...) stop("unexpected GitHub request")
      )
      baseline <- .reproduce_baseline("1.0.0", destination = "reports")
      expect_identical(.reproduce_baseline("1.0.0", "local:reports"), baseline)
      expect_identical(
        names(baseline),
        c("docs", "output", "output-empty", "output-disabled")
      )
      expect_identical(baseline$output, c(report.txt = strrep("b", 32)))
      expect_identical(baseline$docs, c(index.html = strrep("a", 32)))
      expect_identical(baseline[["output-empty"]], character())
      expect_null(baseline[["output-disabled"]])
      replay <- function(destination) {
        projr_reproduce(
          project = project,
          version = "1.0.0",
          destination = destination
        )
      }
      recovered <- replay("reports")
      expect_identical(recovered$inputs$directories$status, "unrecorded")
      expect_identical(recovered$outputs$files$path, "report.txt")
      expect_identical(recovered$outputs$files$status, "missing")
      projr_yml_remote_add_github("reports", repo = "fixture/project")
      expect_error(
        .reproduce_baseline("1.0.0", "reports"),
        "local:reports or github:reports"
      )
      expect_identical(.reproduce_baseline("1.0.0", "local:reports"), baseline)
      expect_error(replay("reports"), "local:reports or github:reports")
      expect_identical(replay("local:reports")$outputs, recovered$outputs)
      archived$version <- "v1.0.0"
      archived$hash <- strrep("c", 32)
      .manifest_store_write(
        archived,
        .path_get("shared", "manifests"),
        legacy_path = NULL
      )
      expect_error(
        .reproduce_baseline("1.0.0", "local:reports"),
        "Project and archive disagree"
      )
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("legacy records compare verified files without using a remote", {
  project <- withr::local_tempdir()
  writeLines(
    c("directories:", "  output: {path: results}"),
    file.path(project, "_projr.yml")
  )
  fs::dir_create(file.path(project, "results"))
  writeLines("one", file.path(project, "results", "x"))
  usethis::with_project(
    project,
    {
      rows <- data.frame(
        label = "output",
        version = "v1.0.0",
        fn = "x",
        hash = unname(tools::md5sum(.path_get("results", "x")))
      )
      .manifest_write(rows, .path_get("manifest.csv"))
      testthat::local_mocked_bindings(.reproduce_archive_metadata = function(
        ...
      ) {
        stop("unexpected remote read")
      })
      expect_error(.reproduce_baseline("1.0.0", "archive"), "not declared")
      result <- .reproduce_compare(.reproduce_baseline("1.0.0"))
      expect_true(result$exact)
      expect_identical(result$files$status, "identical")
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("an explicit GitHub archive supplies only the requested build's manifest", {
  .test_local_github_releases(c("reports-v1.0.0", "archive"))
  project <- withr::local_tempdir()
  writeLines(
    c(
      "directories:",
      "  output: {path: results}",
      "remotes:",
      "  github:",
      '    reports: {repo: fixture/project, tag: "reports-@version"}'
    ),
    file.path(project, "_projr.yml")
  )
  usethis::with_project(
    project,
    {
      rows <- data.frame(
        label = "output",
        version = "v1.0.0",
        fn = "x",
        hash = strrep("d", 32)
      )
      .remote_write_manifest("github", list(tag = "reports-v1.0.0"), rows)
      rows$hash <- strrep("e", 32)
      .remote_write_manifest("github", list(tag = "archive"), rows)
      expect_identical(
        .reproduce_baseline("1.0.0", "reports")$output,
        c(x = strrep("d", 32))
      )
      expect_identical(
        .reproduce_baseline("2.0.0", "reports"),
        list(output = NULL)
      )
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("replay resolves the selected destination before any archive request", {
  .test_local_github_releases(c("archive", "published"))
  project <- withr::local_tempdir()
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    config <- list(directories = list(output = list(path = "results")))
    yaml::write_yaml(config, "_projr.yml")
    local_mocked_bindings(
      .gh_git_remote_url = function(...) {
        "https://github.com/fixture/project.git"
      }
    )
    rows <- data.frame(
      label = "output",
      version = "v1.0.0",
      fn = "x",
      hash = strrep("a", 32)
    )
    .remote_write_manifest("github", list(tag = "archive"), rows)
    expect_identical(.reproduce_baseline("1.0.0")$output, c(x = rows$hash))

    config$remotes <- list(
      local = list(reports = list(path = "shared")),
      github = list(
        reports = list(repo = "fixture/project", tag = "published")
      ),
      url = list(inputs = list(url = "https://fixture.invalid/file"))
    )
    yaml::write_yaml(config, "_projr.yml")
    rows$hash <- strrep("b", 32)
    .remote_write_manifest("github", list(tag = "published"), rows)
    expect_identical(
      .reproduce_baseline("1.0.0", "github:reports")$output,
      c(x = rows$hash)
    )
    # A matching list can be recorded in a later build of the same release.
    rows$version <- "v0.9.0"
    .manifest_store_write(rows)
    unlink(Sys.glob(".projr/manifests/output/files-*.csv"))
    expect_identical(
      .reproduce_baseline("0.9.0", "github:reports")$output,
      c(x = rows$hash)
    )
    rows$version <- "v1.0.0"
    local_mocked_bindings(.gh_request = function(...) {
      stop("unexpected GitHub request")
    })
    expect_error(
      .reproduce_baseline("1.0.0", "reports"),
      "local:reports or github:reports"
    )
    expect_error(.reproduce_baseline("1.0.0", "typo"), "not declared")
    expect_error(projr_restore(destination = "typo"), "not declared")
    expect_error(projr_restore_check(destination = "typo"), "not declared")
    expect_error(.reproduce_baseline("1.0.0", "github:typo"), "not declared")
    expect_error(.reproduce_baseline("1.0.0", "url:inputs"), "read-only")
    expect_null(.reproduce_baseline("1.0.0", "local:reports")$output)

    rows$hash <- strrep("c", 32)
    .manifest_store_write(rows, "shared/manifests", legacy_path = NULL)
    local <- .reproduce_baseline("1.0.0", "local:reports")
    expect_identical(local$output, c(x = rows$hash))
    .manifest_store_write(rows)
    expect_identical(.reproduce_baseline("1.0.0", "github:reports"), local)
    expect_error(
      .reproduce_baseline("1.0.0", "reports"),
      "local:reports or github:reports"
    )
  })
})

test_that("legacy build archives retain their recorded names and concrete paths", {
  project <- withr::local_tempdir()
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    writeLines("directories: {output: {path: results}}", "_projr.yml")
    writeLines(
      c(
        "## v1.0.0: Legacy",
        "**`projr` config**",
        "```yaml",
        "directories: {output: {path: results}}",
        'build: {local: {reports: {path: "reports-@uuid"}}}',
        "```",
        "**Resolved archive destinations**",
        "```yaml",
        "local: {reports: {destination: saved}}",
        "```"
      ),
      "BUILDLOG.md"
    )
    rows <- data.frame(
      label = "output",
      version = "v1.0.0",
      fn = "x",
      hash = strrep("f", 32)
    )
    .manifest_store_write(rows, "saved/manifests", legacy_path = NULL)
    expect_identical(
      .reproduce_baseline("1.0.0", "reports")$output,
      c(x = rows$hash)
    )
  })
})

test_that("Actions checks inputs after pre-hooks even when analysis restores them", {
  skip_if(.is_test_cran())
  root <- withr::local_tempdir()
  project <- file.path(root, "project")
  fs::dir_create(project)
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    withr::local_envvar(c(PROJR_BUILD_VERSION = "v1.0.0"))
    writeLines(
      c(
        "directories: {raw-data: {path: inputs}, output: {path: results}}",
        "build: {steps: run.R, hooks: {pre: pre.R}, git: false}"
      ),
      "_projr.yml"
    )
    fs::dir_create(c("inputs", "results"))
    writeLines("one", "inputs/a.csv")
    writeLines("3", "results/answer.txt")
    baseline <- list(
      `raw-data` = .restore_build_hashes(.path_get("inputs")),
      output = .restore_build_hashes(.path_get("results"))
    )
    writeLines(
      c(
        'writeLines(as.character(nchar(readLines("inputs/a.csv"))), "results/answer.txt")',
        'writeLines("one", "inputs/a.csv")'
      ),
      "run.R"
    )

    # Use a private plan path and the real renderer without installing a driver.
    path <- file.path(root, "build.rds")
    plan <- .gha_reproduce_plan
    offline <- .gha_reproduce_offline
    environment(plan) <- environment(offline) <- list2env(
      list(
        saveRDS = function(object, file) base::saveRDS(object, path),
        readRDS = function(file) base::readRDS(path),
        quit = function(save, status) status,
        .reproduce_run = function(
          version,
          scratch,
          renv_profile,
          cellar,
          lockfile,
          ...
        ) {
          .reproduce_render(version, ...)
        }
      ),
      parent = environment(plan)
    )
    for (value in c("two", "one")) {
      writeLines(sprintf('writeLines("%s", "inputs/a.csv")', value), "pre.R")
      plan(
        list(path = project, version = "v1.0.0"),
        baseline,
        NULL,
        NULL,
        lockfile = NULL
      )
      offline()
      expect_identical(readLines("inputs/a.csv"), "one")
      json <- capture.output(status <- offline(compare = TRUE))
      report <- jsonlite::parse_json(
        paste(json, collapse = "\n"),
        simplifyVector = TRUE
      )
      expect_identical(report$files$status, "identical")
      expect_identical(
        report$inputs$files$status,
        if (value == "two") "changed" else "identical"
      )
      expect_identical(report$exact, value == "one")
      expect_identical(status, as.integer(value == "two"))
    }

    # A replay without inputs still checks its outputs. A missing or incomplete
    # report must not be interpreted as an empty input selection.
    input_report <- readRDS(path)$input_report
    writeLines('{"directories":[],"files":[],"exact":false}', input_report)
    expect_error(offline(compare = TRUE), "Invalid replay input report")
    unlink(input_report)
    expect_error(offline(compare = TRUE), "regular replay input report")
    writeLines(
      c(
        "directories: {output: {path: results}}",
        "build: {steps: [], git: false}"
      ),
      "_projr.yml"
    )
    plan(
      list(path = project, version = "v1.0.0"),
      list(output = character()),
      NULL,
      NULL,
      lockfile = NULL
    )
    offline()
    json <- capture.output(status <- offline(compare = TRUE))
    expect_identical(status, 0L)
    expect_true(jsonlite::parse_json(paste(json, collapse = "\n"))$exact)
  })
})
