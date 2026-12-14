test_that("post clearing releases each directory, then individual file stamps", {
  project <- withr::local_tempdir()
  withr::local_dir(project)
  writeLines(
    c(
      "directories:",
      "  output-one: {path: first}",
      "  output-spare: {path: empty}",
      "  output-two: {path: second}",
      "files: {output: summary.txt}",
      "build: {git: false, scripts: analysis.R, clear-output: post}"
    ),
    "_projr.yml"
  )
  for (path in c("first", "second")) {
    dir.create(path)
    writeLines("old", file.path(path, "stale"))
  }
  writeLines("old", "summary.txt")
  writeLines(
    c(
      "writeLines('new result', 'second/new')",
      "writeLines('new summary', 'summary.txt')"
    ),
    "analysis.R"
  )

  clear_dir <- .build_clear_post_dir
  remaining <- list()
  local_mocked_bindings(.build_clear_post_dir = function(label, path_dir) {
    state <- .build_clear_post_state[[.build_clear_post_key()]]
    remaining[[label]] <<- names(state)
    expect_identical(names(state[["files-output-stamps"]]), "summary.txt")
    clear_dir(label, path_dir)
  })
  expect_true(projr_build_patch(project = project))
  expect_setequal(
    names(remaining),
    c("output-one", "output-spare", "output-two")
  )
  for (i in seq_along(remaining)) {
    expect_setequal(
      remaining[[i]],
      c(names(remaining)[i:length(remaining)], "files-output-stamps")
    )
  }
  expect_false(any(file.exists(c("first/stale", "second/stale"))))
  expect_identical(readLines("second/new"), "new result")
  expect_identical(readLines("summary.txt"), "new summary")
})

test_that("post clearing leaves no run bindings across failures and retries", {
  project <- withr::local_tempdir()
  withr::local_dir(project)
  writeLines(
    c(
      "directories: {output: {path: results}}",
      "build: {git: false, scripts: analysis.R, clear-output: post}"
    ),
    "_projr.yml"
  )
  dir.create("results")
  state <- .build_clear_post_state
  state[["run-unrelated"]] <- "untouched"
  withr::defer(rm(list = "run-unrelated", envir = state))
  baseline <- ls(state, all.names = TRUE)
  for (fail in c(FALSE, TRUE, TRUE, FALSE)) {
    writeLines("old", "results/stale")
    writeLines(
      if (fail) {
        "stop('analysis failed')"
      } else {
        "writeLines('result', 'results/direct')"
      },
      "analysis.R"
    )
    if (fail) {
      expect_error(projr_build_patch(project = project), "analysis failed")
      expect_identical(readLines("results/stale"), "old")
    } else {
      expect_true(projr_build_patch(project = project))
      expect_false(file.exists("results/stale"))
    }
    expect_identical(ls(state, all.names = TRUE), baseline)
    expect_identical(state[["run-unrelated"]], "untouched")
  }
})

test_that("an interruption during baseline capture releases partial records", {
  project <- withr::local_tempdir()
  withr::local_dir(project)
  writeLines(
    c(
      "directories: {output: {path: results}}",
      "build: {git: false, scripts: [], clear-output: post}"
    ),
    "_projr.yml"
  )
  dir.create("results")
  writeLines("old", "results/stale")
  state <- .build_clear_post_state
  baseline <- ls(state, all.names = TRUE)
  record <- .build_clear_post_record
  local_mocked_bindings(.build_clear_post_record = function(label) {
    record(label)
    expect_true(.build_clear_post_key() %in% ls(state))
    stop(structure(
      list(message = "interrupted"),
      class = c("interrupt", "condition")
    ))
  })
  result <- tryCatch(projr_build_patch(project = project), interrupt = identity)
  expect_s3_class(result, "interrupt")
  expect_identical(ls(state, all.names = TRUE), baseline)
  expect_identical(readLines("results/stale"), "old")
})
