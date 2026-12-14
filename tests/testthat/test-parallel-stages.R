test_that("parallel groups survive stage, flat pipeline, inline and argument selection", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  dir.create("probes")
  writeLines('{"R":{"Version":"4.1.0"},"Packages":{}}', "renv.lock")
  writeLines(
    c(
      "directories:",
      "  cache-left: {path: left}",
      "  cache-right: {path: right}",
      "settings: {parallel: {enabled: true, workers: 2}}",
      "build: {git: false, r-packages: {snapshot: false}}",
      "dev:",
      "  steps:",
      "    - parallel: [inline-left.R, inline-right.R]",
      "    - pipeline: plain",
      "    - pipeline: model",
      "pipelines:",
      "  plain:",
      "    steps:",
      "      - parallel: [plain-left.R, plain-right.R]",
      "  model:",
      "    stages:",
      "      fit:",
      "        raw: {files: probe.R}",
      "        output: [cache-left, cache-right]",
      "        reuse: true",
      "        steps:",
      "          - parallel:",
      "            - {steps: stage-left.R, writes: cache-left}",
      "            - {steps: stage-right.R, writes: cache-right}"
    ),
    "_projr.yml"
  )
  # Each branch has to see its sibling start before either can finish.
  writeLines(
    c(
      "probe <- function(group, side, peer) {",
      "  marker <- function(group, side, ext) file.path('probes', paste(group, side, ext, sep = '.'))",
      "  completed <- function(group) all(file.exists(marker(group, c('left','right'), 'done')))",
      "  if (group == 'plain') stopifnot(completed('inline') || completed('argument'))",
      "  if (group == 'stage') stopifnot(completed('plain'))",
      "  file.create(marker(group, side, 'ready'))",
      "  deadline <- Sys.time() + 10",
      "  while (!file.exists(marker(group, peer, 'ready')) && Sys.time() < deadline) Sys.sleep(.02)",
      "  if (!file.exists(marker(group, peer, 'ready'))) stop('No overlapping worker for ', group, '/', side)",
      "  if (group == 'stage') {",
      "    dir.create(side, showWarnings = FALSE)",
      "    writeLines(side, file.path(side, 'fit.txt'))",
      "  }",
      "  file.create(marker(group, side, 'done'))",
      "}"
    ),
    "probe.R"
  )
  groups <- c("inline", "argument", "plain", "stage")
  sides <- c("left", "right")
  for (group in groups) {
    for (side in sides) {
      peer <- setdiff(sides, side)
      script <- sprintf(
        'source("probe.R"); probe("%s", "%s", "%s")',
        group,
        side,
        peer
      )
      writeLines(script, paste0(group, "-", side, ".R"))
    }
  }
  completed <- function() sort(list.files("probes", pattern = "[.]done$"))
  markers <- function(groups) {
    sort(as.vector(outer(groups, sides, paste, sep = ".")) |> paste0(".done"))
  }

  expect_true(projr_build_dev(project = root))
  expect_identical(completed(), markers(c("inline", "plain", "stage")))
  expect_identical(readLines("left/fit.txt"), "left")
  expect_identical(readLines("right/fit.txt"), "right")
  unlink(list.files("probes", full.names = TRUE))

  expect_true(projr_build_dev(
    project = root,
    steps = list(
      list(parallel = c("argument-left.R", "argument-right.R")),
      list(pipeline = "plain"),
      list(pipeline = "model")
    )
  ))
  expect_identical(completed(), markers(c("argument", "plain")))
  expect_identical(readLines("left/fit.txt"), "left")
  expect_identical(readLines("right/fit.txt"), "right")

  config <- yaml::read_yaml("_projr.yml")
  config$pipelines$model$stages$fit$output <- "cache-left"
  yaml::write_yaml(config, "_projr.yml")
  expect_error(
    projr_build_dev(project = root),
    "declares writes outside its stage outputs: cache-right"
  )
})

test_that("overlapping branch globs keep ownership through exclusions", {
  withr::local_dir(withr::local_tempdir())
  writeLines("build: {git: false}", "_projr.yml")
  file.create("shared.R", "left.R", "right.py")
  scripts <- list(list(
    parallel = list(
      c("*.R", "left.R"),
      c("shared.*", "right.py")
    )
  ))
  plan <- function(scripts) {
    .engines_get(.scripts_get(scripts, "dev", NULL))
  }
  expect_error(plan(scripts), "repeats script .*shared.R")
  steps <- plan(c(scripts, list(list(exclude = "shared.R"))))
  expect_identical(
    basename(unlist(steps, use.names = FALSE)),
    c("left.R", "right.py")
  )
})
