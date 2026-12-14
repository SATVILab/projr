test_that("a clone restores the checked-out build from its implicit GitHub archive", {
  skip_if_not_installed("gert")
  .test_local_github_releases("archive")
  project <- .test_setup_project(rm_engine = TRUE)
  clone <- file.path(withr::local_tempdir(), "clone")
  usethis::with_project(project, {
    yml <- .yml_get("default")
    yml$directories <- list(
      "raw-data" = list(path = "_raw_data"),
      "raw-reference" = list(path = "_reference"),
      output = list(path = "_output"),
      cache = list(path = "_tmp")
    )
    yml$build <- list(
      steps = "analysis.R",
      git = list(commit = TRUE, push = FALSE)
    )
    .yml_set(yml, "default")
    writeLines(
      c(
        'data <- readLines(projr::projr_path_get("raw-data", "data.txt"))',
        'ref <- readLines(projr::projr_path_get("raw-reference", "key.txt"))',
        'writeLines(paste(ref, data), projr::projr_path_get("output", "result.txt"))'
      ),
      "analysis.R"
    )
    input <- projr_path_get("raw-data", "data.txt")
    writeLines("first", input)
    writeLines("constant", projr_path_get("raw-reference", "key.txt"))
    projr_build_patch("First analysis", archive_github = TRUE)
    first_build <- gert::git_log(max = 1)$commit[[1L]]
    expected <- readBin(
      "_output/result.txt",
      "raw",
      n = file.size("_output/result.txt")
    )
    writeLines("second", input)
    projr_build_patch("Second analysis", archive_github = TRUE)
    expect_identical(readLines("_output/result.txt"), "constant second")
    gert::git_clone(project, clone)
  })
  usethis::with_project(clone, {
    # The clone checks out the latest build commit.
    expect_false(file.exists("_raw_data/data.txt"))
    projr_restore()
    expect_identical(readLines("_raw_data/data.txt"), "second")
    expect_identical(readLines("_reference/key.txt"), "constant")
    unlink(c("_raw_data", "_reference"), recursive = TRUE)
    expect_equal(
      system2("git", c("checkout", "--quiet", "--detach", first_build)),
      0L
    )
    unlink(c(".projr/manifests", "manifest.csv", "_output"), recursive = TRUE)
    projr_restore()
    expect_identical(readLines("_raw_data/data.txt"), "first")
    expect_identical(readLines("_reference/key.txt"), "constant")
    expect_false(file.exists("_output/result.txt"))
    projr_build_dev(project = clone)
    result <- projr_path_get("output", "result.txt", staged = TRUE)
    expect_identical(readBin(result, "raw", n = file.size(result)), expected)
  })
})

test_that("the README can restore and catch a blocked build without disrupting publication", {
  skip_if(.is_test_cran())
  skip_if_not_installed("rmarkdown")
  skip_if_not(rmarkdown::pandoc_available())
  .test_local_github_releases("archive")
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  usethis::with_project(
    project,
    {
      yml <- .yml_get("default")
      yml$build <- list(
        git = FALSE,
        steps = list(),
        dest = list(archive = list(content = "raw-data"))
      )
      yml$remotes <- list(github = list(archive = list(structure = "archive")))
      .yml_set(yml, "default")
      projr_version_set("0.5.0-1")
      input <- projr_path_get("raw-data", "input.txt")
      writeLines("original measurements", input)
      writeLines(
        c(
          "```{r}",
          "projr::projr_restore()",
          "blocked <- tryCatch(projr::projr_build_dev(), projr_build_locked = identity)",
          "stopifnot(inherits(blocked, 'projr_build_locked'))",
          "writeLines(projr::projr_version_get(), 'version-during-readme')",
          "```"
        ),
        "README.Rmd"
      )

      projr_build_minor(archive_github = TRUE)
      expect_identical(readLines("version-during-readme"), "0.6.0")
      manifest <- .remote_get_manifest("github", c(tag = "archive"), "raw-data")
      expect_identical(manifest$version, "v0.6.0")
      expect_identical(manifest$hash, unname(.hash_file(input)))
      unlink(input)
      projr_restore("raw-data")
      expect_identical(readLines(input), "original measurements")
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that("restore verifies an earlier matching archive before replacing local files", {
  .test_local_github_releases("artifacts")
  project <- .test_setup_project(git = FALSE)
  usethis::with_project(
    project,
    {
      projr_yml_remote_add_github("artifacts")
      stage <- withr::local_tempdir()
      writeLines("original", file.path(stage, "sample.txt"))
      rows <- data.frame(
        label = "raw-data",
        fn = "sample.txt",
        version = paste0("v0.0.", 1:3),
        hash = c(
          unname(tools::md5sum(file.path(stage, "sample.txt"))),
          digest::digest("changed", algo = "md5"),
          unname(tools::md5sum(file.path(stage, "sample.txt")))
        )
      )
      .manifest_store_write(rows)
      legacy <- tempfile()
      utils::write.csv(rows, legacy, row.names = FALSE)
      legacy_snapshot <- .restore_build_snapshot(
        tempfile(),
        legacy,
        "raw-data",
        "v0.0.3"
      )
      current_snapshot <- .restore_build_snapshot(
        .path_get(".projr", "manifests"),
        legacy,
        "raw-data",
        "v0.0.3"
      )
      expect_identical(legacy_snapshot$id, current_snapshot$id)
      expect_identical(legacy_snapshot$versions, c("v0.0.1", "v0.0.3"))
      archive <- tempfile(fileext = ".zip")
      upload <- function(files) {
        unlink(archive)
        expect_equal(
          with_dir(stage, utils::zip(archive, files, flags = "-q")),
          0L
        )
        .gh_release_asset_upload_httr(
          .gh_repo_get(),
          "artifacts",
          archive,
          asset_name = "raw-data-v0.0.1.zip"
        )
      }
      upload("sample.txt")
      input <- projr_path_get("raw-data", "sample.txt")
      writeLines("local edits", input)
      expect_error(projr_restore("raw-data", "0.0.3", "artifacts"), "differ")
      expect_identical(readLines(input), "local edits")
      expect_true(projr_restore("raw-data", "0.0.3", "artifacts", clear = TRUE))
      expect_identical(readLines(input), "original")

      writeLines("local edits", input)
      writeLines("damaged", file.path(stage, "sample.txt"))
      upload("sample.txt")
      expect_error(
        projr_restore("raw-data", "0.0.3", "artifacts", clear = TRUE),
        "hash"
      )
      expect_identical(readLines(input), "local edits")

      writeLines("extra", file.path(stage, "other.txt"))
      upload(c("sample.txt", "other.txt"))
      expect_error(
        projr_restore("raw-data", "0.0.3", "artifacts", clear = TRUE),
        "file list"
      )
      expect_identical(readLines(input), "local edits")
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that("restore recovers a missing immutable file list and VERSION from recorded metadata", {
  .test_local_github_releases("archive")
  project <- .test_setup_project(git = FALSE)
  usethis::with_project(
    project,
    {
      version <- "v0.0.2"
      yml <- .yml_get("default")
      yml$directories[["raw-data"]]$path <- "inputs/@version"
      .yml_set(yml, "default")
      rows <- .empty_tbl_get_manifest("raw-data", version)
      .manifest_store_write(rows)
      earlier <- .empty_tbl_get_manifest("raw-data", "v0.0.1")
      .remote_write_manifest("github", c(tag = "archive"), rbind(earlier, rows))
      unlink(c(
        .path_get("VERSION"),
        .path_get("DESCRIPTION"),
        Sys.glob(.path_get(".projr", "manifests", "raw-data", "files-*.csv"))
      ))
      writeLines(
        c("# BUILDLOG", "", "#### v0.0.2: Published"),
        .path_get("BUILDLOG.md")
      )
      expect_true(projr_restore("raw-data"))
      expect_identical(readLines(.path_get("VERSION")), version)
      expect_identical(.manifest_read_project("raw-data", version), rows)
      history <- .manifest_store_index(label = "raw-data")
      expect_identical(history$directory_version, c("v0.0.1", "v0.0.1"))
      expect_true(dir.exists("inputs/v0.0.2"))
      unlink("inputs", recursive = TRUE)
      # The build log also supplies the version for a dependency-only DESCRIPTION.
      unlink("VERSION")
      writeBin(charToRaw("Imports: stats"), "DESCRIPTION")
      expect_error(
        projr_restore("raw-data", destination = "typo"),
        "not declared"
      )
      expect_error(
        projr_restore_check("raw-data", destination = "typo"),
        "not declared"
      )
      # Empty committed snapshots require no release access.
      projr_yml_remote_add_github("absent-release")
      expect_true(projr_restore("raw-data", destination = "absent-release"))
      expect_true(dir.exists("inputs/v0.0.2"))
      expect_identical(readLines("VERSION"), version)
      expect_identical(
        readBin("DESCRIPTION", "raw", 100L),
        charToRaw("Imports: stats")
      )
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that("a later upload restores an older checkout only when its recorded snapshot matches", {
  .test_local_github_releases("repair")
  usethis::with_project(.test_setup_project(git = FALSE), {
    projr_yml_remote_add_github("repair")
    stage <- withr::local_tempdir()
    writeLines("original", file.path(stage, "sample.txt"))
    original <- data.frame(
      label = "raw-data",
      fn = "sample.txt",
      version = "v0.1.0",
      hash = unname(tools::md5sum(file.path(stage, "sample.txt")))
    )
    .manifest_store_write(original)
    archive <- tempfile(fileext = ".zip")
    expect_equal(
      with_dir(stage, utils::zip(archive, "sample.txt", flags = "-q")),
      0L
    )
    .gh_release_asset_upload_httr(
      .gh_repo_get(),
      "repair",
      archive,
      asset_name = "raw-data-v0.3.0.zip"
    )
    # A newer ZIP by itself gives no evidence that the snapshots match.
    expect_error(
      projr_restore("raw-data", "0.1.0", "repair"),
      "No matching archive"
    )
    later <- original
    later$version <- "v0.3.0"
    .remote_write_manifest("github", c(tag = "repair"), later)
    expect_true(projr_restore("raw-data", "0.1.0", "repair"))
    input <- projr_path_get("raw-data", "sample.txt")
    expect_identical(readLines(input), "original")
    changed <- original
    changed$version <- "v0.2.0"
    changed$hash <- digest::digest("different", algo = "md5", serialize = FALSE)
    .manifest_store_write(changed)
    expect_error(
      projr_restore("raw-data", "0.2.0", "repair", clear = TRUE),
      "No matching archive"
    )
    expect_identical(readLines(input), "original")
  })
})

test_that("a first build archives literal starter paths and restores them into a clone", {
  skip_if_not_installed("gert")
  .test_local_github_releases("archive")
  project <- withr::local_tempdir()
  clone <- file.path(withr::local_tempdir(), "clone")
  upstream <- withr::local_tempdir()
  gert::git_init(upstream, bare = TRUE)
  gert::git_init(project)
  gert::git_remote_add(upstream, repo = project)
  .test_setup_project_git_config(project)
  usethis::with_project(
    project,
    {
      dir.create("_raw_data")
      writeLines("21", "_raw_data/number.txt")
      writeLines(
        c(
          'number <- as.integer(readLines("_raw_data/number.txt"))',
          'writeLines(as.character(2L * number), "_output/result.txt")'
        ),
        "analysis.R"
      )
      gert::git_add("analysis.R")
      gert::git_commit("Initial analysis")
      gert::git_push("origin", set_upstream = TRUE)
      expect_false(file.exists("_projr.yml"))
      expect_false(dir.exists("_output"))
      projr_build(archive_github = TRUE, project = project)
      expect_identical(readLines("_output/result.txt"), "42")
      assets <- .remote_ls_final_github_httr(.gh_repo_get(), "archive")
      version <- .restore_build_version(NULL)
      output_asset <- paste0("output-", version, ".zip")
      expect_true(all(
        c(
          paste0("raw-data-", version, ".zip"),
          output_asset,
          "manifest.zip"
        ) %in%
          assets
      ))
      archive <- .remote_file_get_all_github_httr(
        .gh_repo_get(),
        "archive",
        output_asset,
        tempdir()
      )
      expect_identical(readLines(unz(archive, "result.txt")), "42")
      gert::git_clone(upstream, clone, branch = gert::git_branch())
      .test_setup_project_git_config(clone)
    },
    quiet = TRUE,
    force = TRUE
  )
  usethis::with_project(
    clone,
    {
      expect_false(file.exists("_raw_data/number.txt"))
      expect_true(projr_restore())
      expect_identical(readLines("_raw_data/number.txt"), "21")
      expect_false(file.exists("_output/result.txt"))
      projr_build(project = clone)
      expect_identical(readLines("_output/result.txt"), "42")
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that("existing restore functions can read registered destinations after publishing stops", {
  .test_local_github_releases("archive")
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  usethis::with_project(project, {
    yml <- .yml_get("default")
    yml$build <- list(git = FALSE, steps = list())
    .yml_set(yml, "default")
    input <- projr_path_get("raw-data", "measurements.csv")
    writeLines("first", input)
    projr_build_patch(
      "Publish inputs",
      archive_local = TRUE,
      archive_github = TRUE
    )

    yml$remotes <- list(
      github = list(reports = list(repo = "fixture/project", tag = "archive")),
      local = list(mirror = list(path = "_archive"))
    )
    .yml_set(yml, "default")
    # The archive is in a different repository from the current checkout.
    local_mocked_bindings(.gh_guess_repo = function(...) {
      stop("unexpected checkout repository")
    })
    unlink(input)
    expect_true(projr_restore(label = "raw-data", destination = "reports"))
    expect_identical(readLines(input), "first")

    unlink(input)
    expect_true(projr_source(
      label = "raw-data",
      remote = "github:reports",
      cue = "always",
      conflict = "error"
    ))
    expect_identical(readLines(input), "first")
    unlink(input)
    expect_true(projr_source(
      label = "raw-data",
      remote = "local:mirror",
      cue = "always",
      conflict = "error"
    ))
    expect_identical(readLines(input), "first")
  })
})

test_that("restore reads a checkout's inputs from a local archive", {
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  usethis::with_project(
    project,
    {
      yml <- .yml_get("default")
      yml$build <- list(git = FALSE, steps = list())
      .yml_set(yml, "default")
      input <- projr_path_get("raw-data", "measurements.csv")
      writeLines("first", input)
      projr_build_patch("Publish inputs", archive_local = TRUE)
      expect_identical(
        .restore_destination("raw-data"),
        list(type = "local", title = "archive", registered = TRUE)
      )

      # Only the local archive is registered, so it is the default.
      unlink(input)
      expect_true(projr_restore("raw-data"))
      expect_identical(readLines(input), "first")

      writeLines("local edits", input)
      expect_error(projr_restore("raw-data", destination = "local:archive"))
      expect_identical(readLines(input), "local edits")
      expect_true(projr_restore(
        "raw-data",
        destination = "archive",
        clear = TRUE
      ))
      expect_identical(readLines(input), "first")

      unlink(input)
      projr_source("raw-data", remote = "local:archive", version = "current")
      expect_identical(readLines(input), "first")

      unlink(input)
      file.rename("_archive", "_moved")
      expect_error(projr_restore("raw-data"), "Local archive archive not found")
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that("a Zenodo transport cannot hide a local archive with the same title", {
  withr::local_dir(withr::local_tempdir())
  writeLines(
    c(
      "remotes:",
      "  local: {reports: {path: shared}}",
      "  zenodo: {reports: {concept: '42', prefix: demo}}",
      "build: {dest: ['zenodo:reports', 'local:reports']}"
    ),
    "_projr.yml"
  )
  for (registry in list(
    NULL,
    .restore_recorded_remotes(list(yml = .yml_get(NULL)))
  )) {
    expect_error(
      .restore_destination("output", "reports", registry),
      "local:reports.*zenodo:reports"
    )
    expect_identical(
      .restore_destination("output", "local:reports", registry)$type,
      "local"
    )
    expect_identical(
      .restore_destination("output", "zenodo:reports", registry)$type,
      "github"
    )
    expect_error(
      .restore_destination("output", "github:reports", registry),
      "not declared"
    )
  }
})

test_that("restores honour recorded versions after the build format changes", {
  withr::local_dir(withr::local_tempdir())
  config <- c(
    "directories: {raw-data: {path: inputs}}",
    "build: {steps: [], git: false, r-packages: {snapshot: false}, dest: archive}",
    "remotes: {local: {archive: {path: backup, content: raw-data}}}",
    "settings: {version-format: major.minor-dev}"
  )
  writeLines(config, "_projr.yml")
  dir.create("inputs")
  writeLines("original", "inputs/x")
  expect_true(projr_build_minor(project = getwd()))
  writeLines(
    c(sub("^settings", "metadata", config), "settings: {hash-engine: legacy}"),
    "_projr.yml"
  )
  unlink("inputs", recursive = TRUE)
  expect_true(
    projr_restore_check("raw-data", version = "0.1", destination = "archive")$ok
  )
  expect_true(projr_restore("raw-data", destination = "archive"))
  expect_identical(readLines("inputs/x"), "original")
  writeLines("v0.1-1", "VERSION")
  expect_true(projr_restore_check("raw-data", destination = "archive")$ok)
  unlink("VERSION")
  writeLines("edited", "inputs/x")
  expect_true(projr_restore(
    "raw-data",
    version = "0.1",
    destination = "archive",
    clear = TRUE
  ))
  expect_identical(readLines("VERSION"), "v0.1")
  expect_identical(readLines("inputs/x"), "original")
  unlink(".projr/builds", recursive = TRUE)
  expect_true(projr_restore_check("raw-data", destination = "archive")$ok)
  expect_error(.restore_build_version("unknown"), "version-format")
})
