test_that("a single checkout can build again after moving its input and output directories", {
  skip_if(.is_test_select())
  base <- withr::local_tempdir()
  project <- fs::dir_create(file.path(base, "analysis"))
  withr::local_dir(project)
  gert::git_init(project)
  config <- list(
    directories = list(
      `raw-data` = list(path = "inputs"),
      output = list(path = "results")
    ),
    build = list(scripts = "analysis.R", git = list(push = FALSE))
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
  dir.create("inputs")
  writeLines("first", "inputs/value.txt")

  expect_true(projr_build_dev(project = project))
  dev_result <- projr_path_get(
    "output",
    "result.txt",
    safe = TRUE,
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
  dir.create("new-inputs")
  writeLines("second", "new-inputs/value.txt")

  expect_true(projr_build_patch("After moving directories", project = project))
  expect_false(identical(projr_version_get(), first))
  expect_identical(readLines("new-results/result.txt"), "SECOND")
  expect_identical(readLines("results/result.txt"), "FIRST")
  expect_length(gert::git_status(repo = project)$file, 0L)

  expect_error(
    projr_restore(version = first, destination = "archive"),
    "clear = TRUE"
  )
  expect_identical(readLines("new-inputs/value.txt"), "second")
  expect_true(projr_restore(
    version = first,
    destination = "archive",
    clear = TRUE
  ))
  expect_identical(readLines("new-inputs/value.txt"), "first")
  expect_identical(readLines("inputs/value.txt"), "first")

  archived <- projr_get_local(
    remote = "archive",
    version = first,
    label = "output",
    out = file.path(base, "retrieved")
  )
  expect_identical(
    readLines(file.path(archived[["output"]], "result.txt")),
    "FIRST"
  )
})
