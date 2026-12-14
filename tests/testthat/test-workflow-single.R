test_that("a single checkout can build again after moving its input and output directories", {
  base <- withr::local_tempdir()
  project <- fs::dir_create(file.path(base, "analysis"))
  withr::local_dir(project)
  gert::git_init(project)
  config <- list(
    settings = list(`cache-content` = TRUE),
    directories = list(
      `raw-data` = list(path = "inputs"),
      output = list(path = "results")
    ),
    build = list(
      steps = "analysis.R",
      git = list(push = FALSE),
      # Resolving a pak lockfile contacts package repositories.
      `r-packages` = list(snapshot = FALSE)
    )
  )
  yaml::write_yaml(config, "_projr.yml")
  projr_yml_dest_add_local(
    "archive",
    content = c("raw-data", "output"),
    path = "../archive",
    structure = "archive"
  )
  writeLines(
    c(
      'value <- readLines(projr::projr_path_get("raw-data", "value.txt"))',
      'writeLines(toupper(value), projr::projr_path_get("output", "result.txt"))'
    ),
    "analysis.R"
  )
  snapshot <- function(path) {
    withr::with_dir(
      path,
      tools::md5sum(list.files(recursive = TRUE, all.files = TRUE))
    )
  }
  dir.create("inputs")
  writeLines("first", "inputs/value.txt")
  first_inputs <- snapshot("inputs")

  expect_true(projr_build_dev(project = project))
  dev_result <- projr_path_get(
    "output",
    "result.txt",
    staged = TRUE,
    create = FALSE
  )
  expect_identical(readLines(dev_result), "FIRST")
  expect_false(file.exists("results/result.txt"))

  expect_true(projr_build_patch("First publication", project = project))
  first <- projr_version_get()
  expect_identical(readLines("results/result.txt"), "FIRST")

  config <- yaml::read_yaml("_projr.yml")
  config$directories$`raw-data`$path <- "new-inputs"
  config$directories$output$path <- "new-results"
  yaml::write_yaml(config, "_projr.yml")
  fs::dir_create("new-inputs/set b")
  writeLines("second", "new-inputs/value.txt")
  writeBin(as.raw(c(0, 255)), "new-inputs/set b/extra.bin")
  current_inputs <- snapshot("new-inputs")

  expect_true(projr_build_patch("After moving directories", project = project))
  current <- projr_version_get()
  expect_false(identical(current, first))
  expect_identical(readLines("new-results/result.txt"), "SECOND")
  expect_identical(readLines("results/result.txt"), "FIRST")
  expect_length(gert::git_status(repo = project)$file, 0L)

  expect_error(
    projr_restore(version = first, destination = "archive"),
    "clear = TRUE"
  )
  expect_identical(readLines("new-inputs/value.txt"), "second")
  cache <- ".projr/cache"
  unlink(cache, recursive = TRUE)
  expect_false(dir.exists(cache))
  expect_true(projr_restore(
    version = first,
    destination = "archive",
    clear = TRUE
  ))
  expect_identical(snapshot("new-inputs"), first_inputs)
  expect_identical(snapshot("inputs"), first_inputs)

  # Force the next restore to verify the archive before replacing the edit.
  expect_true(dir.exists(cache))
  unlink(cache, recursive = TRUE)
  expect_false(dir.exists(cache))
  path <- file.path("../archive/raw-data", paste0("v", current), "value.txt")
  bytes <- readBin(path, "raw", file.size(path))
  writeLines("corrupt", path)
  writeLines("my edit", "new-inputs/value.txt")
  expect_error(
    projr_restore(destination = "archive", clear = TRUE),
    "No matching files"
  )
  expect_identical(readLines("new-inputs/value.txt"), "my edit")
  expect_identical(readLines("new-results/result.txt"), "SECOND")

  archived <- projr_get_local(
    remote = "archive",
    version = first,
    label = c("raw-data", "output"),
    out = file.path(base, "retrieved")
  )
  expect_identical(snapshot(archived[["raw-data"]]), first_inputs)
  expect_identical(
    readLines(file.path(archived[["output"]], "result.txt")),
    "FIRST"
  )

  writeBin(bytes, path)
  expect_true(projr_restore(destination = "archive", clear = TRUE))
  expect_identical(snapshot("new-inputs"), current_inputs)
  expect_length(gert::git_status(staged = TRUE)$file, 0L)
  expect_length(gert::git_status(staged = FALSE)$file, 0L)
})
