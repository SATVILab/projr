test_that("local archives probe only candidate aliases on the destination filesystem", {
  parent <- withr::local_tempdir()
  archive <- fs::dir_create(file.path(parent, "archive"))
  payload <- fs::dir_create(file.path(archive, "raw-data"))
  writeLines("case probe", file.path(parent, "Trial"))
  insensitive <- file.exists(file.path(parent, "trial"))
  probe <- .remote_local_names_alias
  checked <- character()
  local_mocked_bindings(.remote_local_names_alias = function(parent, names) {
    checked <<- c(checked, as.character(parent))
    probe(parent, names)
  })

  .remote_local_check_names(payload, c("Trial/a.csv", "repeat/b.csv"), archive)
  expect_length(checked, 0L)
  names <- c("Trial/a.csv", "trial/b.csv")
  if (insensitive) {
    expect_error(
      .remote_local_check_names(payload, names, archive),
      "cannot keep.*Trial.*trial"
    )
  } else {
    expect_no_error(.remote_local_check_names(payload, names, archive))
  }
  expect_identical(checked, as.character(payload))
  expect_length(list.files(payload, all.files = TRUE, no.. = TRUE), 0L)
})

test_that("case-folding destinations keep the previous latest archive after an alias", {
  skip_if(.is_test_select())
  project <- withr::local_tempdir()
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    withr::local_options(projr.supervise = FALSE)
    writeLines(
      c(
        "directories: {raw-data: {path: inputs}}",
        "remotes:",
        "  local:",
        "    archive: {path: published, structure: latest, path-append-label: false, send: {strategy: sync-purge}}",
        "build: {git: false, renv: never, scripts: [], dest: {archive: {content: [raw-data]}}}"
      ),
      "_projr.yml"
    )
    fs::dir_create("inputs")
    writeLines("original", "inputs/stable.csv")
    expect_true(projr_build_patch(msg = "First publication", project = project))
    archive <- fs::path_abs("published")
    prior <- readLines(file.path(archive, "VERSION"))

    files_exist <- fs::file_exists
    local_mocked_bindings(
      file_exists = function(path) {
        present <- files_exist(path)
        for (i in which(startsWith(basename(dirname(path)), ".case-"))) {
          existing <- list.files(
            dirname(path[[i]]),
            all.files = TRUE,
            no.. = TRUE
          )
          present[[i]] <- tolower(basename(path[[i]])) %in% tolower(existing)
        }
        present
      },
      .package = "fs"
    )
    test_aliases <- function() {
      # On an insensitive source volume, supply the second name through the
      # manifest because the fixture checkout cannot store both files.
      writeLines("lower", "inputs/read.csv")
      if (file.exists("inputs/Read.csv")) {
        manifest <- .dsl_gpa_manifest
        local_mocked_bindings(.dsl_gpa_manifest = function(...) {
          rows <- manifest(...)
          changed <- rows[rows$fn == "read.csv", , drop = FALSE]
          changed$fn <- "Read.csv"
          rbind(rows, changed)
        })
      } else {
        writeLines("upper", "inputs/Read.csv")
      }
      expect_error(
        projr_build_patch(msg = "Reject colliding names", project = project),
        "cannot keep these paths distinct"
      )
    }
    test_aliases()
    expect_identical(readLines(file.path(archive, "VERSION")), prior)
    expect_false(file.exists(file.path(archive, "read.csv")))

    unlink(list.files("inputs", full.names = TRUE))
    writeLines("replacement", "inputs/Stable.csv")
    config <- readLines("_projr.yml")
    writeLines(sub("sync-purge", "sync-diff", config), "_projr.yml")
    expect_error(
      projr_build_patch(msg = "Reject case-only rename", project = project),
      "cannot keep these paths distinct"
    )
    expect_identical(readLines(file.path(archive, "VERSION")), prior)
    expect_identical(readLines(file.path(archive, "stable.csv")), "original")
    expect_length(list.files(archive, "^\\.case-", all.files = TRUE), 0L)
  })
})
