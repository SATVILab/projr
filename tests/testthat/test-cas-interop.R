test_that("projcli and projr publish and restore each other's configured CAS archives", {
  proj <- Sys.getenv("PROJR_TEST_PROJCLI")
  skip_if(
    !nzchar(proj),
    "Set PROJR_TEST_PROJCLI to a projcli tree-v1 executable"
  )
  dir <- withr::local_tempdir()
  write_project <- function(name, store, manifest = "remote") {
    project <- file.path(dir, name)
    fs::dir_create(file.path(project, "input", "empty"))
    writeBin(charToRaw("abc"), file.path(project, "input", "hello.txt"))
    file.create(file.path(project, "input", "zero"))
    writeLines("v1.2.3", file.path(project, "VERSION"))
    jsonlite::write_json(
      list(
        directories = list(raw = list(path = "input")),
        remotes = list(
          local = list(
            snapshots = list(
              path = store,
              structure = "cas",
              manifest = manifest
            )
          )
        ),
        # Neither producer has scripts. Keep this fixture to shared archive keys.
        build = list(git = FALSE, dest = "snapshots")
      ),
      file.path(project, "_projr.yml"),
      auto_unbox = TRUE,
      pretty = TRUE
    )
    project
  }
  run_cli <- function(project, args) {
    result <- processx::run(
      proj,
      c("--machine", "--non-interactive", "--project", project, args),
      wd = project,
      error_on_status = FALSE
    )
    if (result$status != 0L) {
      stop(result$stdout, result$stderr, call. = FALSE)
    }
    result
  }

  cli_store <- file.path(dir, "cli-store")
  producer <- write_project("cli-producer", cli_store)
  expect_identical(run_cli(producer, "build")$status, 0L)
  stage <- file.path(dir, "cli-download")
  got <- projr_get_local(cli_store, version = "1.2.4", out = stage)
  expect_identical(
    readBin(file.path(got[["raw"]], "hello.txt"), "raw", 3L),
    charToRaw("abc")
  )
  expect_equal(file.size(file.path(got[["raw"]], "zero")), 0)
  expect_true(dir.exists(file.path(got[["raw"]], "empty")))

  r_store <- file.path(dir, "r-store")
  project <- write_project("r-producer", r_store)
  usethis::with_project(
    project,
    projr_build_patch(project = project),
    force = TRUE
  )
  id <- .cas_store_select(r_store, "v1.2.4")
  # This checkout has its own config and receives only the archive produced by R.
  receiver <- write_project("cli-receiver", r_store)
  raw <- file.path(receiver, "input")
  unlink(raw, recursive = TRUE)
  args <- c(
    "remote",
    "restore",
    "--title",
    "snapshots",
    "--snapshot",
    id,
    "--label",
    "raw",
    "--clear"
  )
  expect_identical(run_cli(receiver, args)$status, 0L)
  expect_identical(
    readBin(file.path(raw, "hello.txt"), "raw", 3L),
    charToRaw("abc")
  )
  expect_equal(file.size(file.path(raw, "zero")), 0)
  expect_true(dir.exists(file.path(raw, "empty")))

  for (placement in c("project", "both")) {
    # A checkout with only the store path cannot discover metadata placed
    # solely in the producer checkout. Each tool reads that checkout's binding.
    split_store <- file.path(dir, paste0(placement, "-cli-store"))
    split_cli <- write_project(
      paste0(placement, "-cli-producer"),
      split_store,
      placement
    )
    expect_identical(run_cli(split_cli, "build")$status, 0L)
    split_out <- file.path(dir, paste0(placement, "-out"))
    got <- usethis::with_project(
      split_cli,
      projr_get_local(
        remote = "snapshots",
        label = "raw",
        version = "v1.2.4",
        out = split_out
      ),
      force = TRUE
    )
    expect_identical(
      readBin(file.path(got[["raw"]], "hello.txt"), "raw", 3L),
      charToRaw("abc")
    )

    r_split_store <- file.path(dir, paste0(placement, "-r-store"))
    r_split_proj <- write_project(
      paste0(placement, "-r-producer"),
      r_split_store,
      placement
    )
    usethis::with_project(
      r_split_proj,
      projr_build_patch(project = r_split_proj),
      force = TRUE
    )
    snapshot <- .cas_store_select(
      .cas_store_placement(r_split_store, r_split_proj, "snapshots"),
      "v1.2.4"
    )
    split_args <- args
    split_args[match("--snapshot", split_args) + 1L] <- snapshot
    input_path <- file.path(r_split_proj, "input")
    unlink(input_path, recursive = TRUE)
    expect_identical(run_cli(r_split_proj, split_args)$status, 0L)
    expect_true(dir.exists(file.path(input_path, "empty")))
    expect_identical(
      readBin(file.path(input_path, "hello.txt"), "raw", 3L),
      charToRaw("abc")
    )
  }

  # Both tools must verify the source before replacing an existing destination.
  key <- .cas_key("file", .cas_hash_file(file.path(raw, "hello.txt")))
  writeBin(charToRaw("bad"), file.path(r_store, key))
  writeBin(charToRaw("my edit"), file.path(raw, "hello.txt"))
  expect_error(run_cli(receiver, args), "(?i)corrupt|mismatch")
  expect_identical(
    readBin(file.path(raw, "hello.txt"), "raw", 10L),
    charToRaw("my edit")
  )
  out <- file.path(dir, "r-download")
  fs::dir_create(file.path(out, "raw"))
  writeLines("preserve", file.path(out, "raw", "existing"))
  expect_error(
    projr_get_local(r_store, version = "v1.2.4", out = out, overwrite = TRUE),
    "Corrupt CAS file"
  )
  expect_identical(readLines(file.path(out, "raw", "existing")), "preserve")
})
