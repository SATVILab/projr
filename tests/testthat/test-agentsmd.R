test_that("projr guidance is created once in the checkout root", {
  skip_if(.is_test_select())
  root <- withr::local_tempdir()
  file.create(file.path(root, ".here"), file.path(root, "_projr.yml"))
  usethis::with_project(root, {
    dir.create("analysis")
    withr::with_dir("analysis", projr_agentsmd_add_projify())
    expect_false(file.exists("analysis/AGENTS.md"))
    file <- "AGENTS.md"
    first <- readLines(file)
    expect_true(any(grepl("projr_build_dev()", first, fixed = TRUE)))
    expect_true(any(grepl("config-reference.html", first, fixed = TRUE)))
    expect_false(any(grepl("github-projects|ponytail", first)))
    projr_agentsmd_add_projify()
    expect_identical(readLines(file), first)
  })
})

test_that("refresh preserves the researcher's instructions around the block", {
  skip_if(.is_test_select())
  root <- withr::local_tempdir()
  file.create(file.path(root, ".here"), file.path(root, "_projr.yml"))
  usethis::with_project(root, {
    file <- "AGENTS.md"
    before <- "\xef\xbb\xbf# Existing instructions\r\nDo this first."
    writeBin(charToRaw(before), file)
    projr_agentsmd_add_projify()
    text <- function() rawToChar(readBin(file, "raw", file.size(file)))
    appended <- text()
    expect_true(startsWith(appended, paste0(before, "\r\n\r\n")))
    end <- "\r\nLast instruction."
    expected <- paste0(appended, end)
    outdated <- sub("Working with this projr analysis", "Old advice", expected)
    writeBin(charToRaw(outdated), file)
    projr_agentsmd_add_projify()
    projr_agentsmd_add_projify()
    expect_identical(text(), expected)
  })
})

test_that("malformed project guidance is left unchanged", {
  skip_if(.is_test_select())
  root <- withr::local_tempdir()
  file.create(file.path(root, ".here"), file.path(root, "_projr.yml"))
  usethis::with_project(root, {
    file <- "AGENTS.md"
    start <- "<!-- projr-guidance:start -->"
    end <- "<!-- projr-guidance:end -->"
    for (lines in list(start, end, c(end, start), rep(c(start, end), 2))) {
      writeLines(lines, file)
      expect_error(projr_agentsmd_add_projify(), "AGENTS.md")
      expect_identical(readLines(file), lines)
    }
  })
})

test_that("adding guidance leaves linked instructions untouched", {
  skip_if(.is_test_select())
  root <- withr::local_tempdir()
  file.create(file.path(root, ".here"), file.path(root, "_projr.yml"))
  usethis::with_project(root, {
    writeLines("Shared instructions", "shared.md")
    skip_if_not(suppressWarnings(file.symlink("shared.md", "AGENTS.md")))
    expect_error(projr_agentsmd_add_projify(), "link")
    expect_identical(readLines("shared.md"), "Shared instructions")
  })
})
