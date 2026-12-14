test_that("only eligible sources in an identified package need roxygen", {
  withr::local_dir(withr::local_tempdir())
  writeLines("build: {git: false, steps: []}", "_projr.yml")
  dir.create("R")
  writeLines("#' @export", "R/helper.R")
  expect_false(.build_roxygenise_check(TRUE))
  writeLines("Imports: stats", "DESCRIPTION")
  expect_false(.build_roxygenise_check(TRUE))
  writeLines("Package: example", "DESCRIPTION")
  expect_true(.build_roxygenise_check(TRUE))
  expect_false(.build_roxygenise_check(FALSE))
  expect_true("roxygen2" %in% .build_project_dependencies(TRUE)$packages)
  file.rename("R/helper.R", "R/helper.txt")
  dir.create("R/other.R")
  writeLines("#' Plain comment", "R/example.R")
  expect_false(.build_roxygenise_check(TRUE))
  expect_false("roxygen2" %in% .build_project_dependencies(TRUE)$packages)
})

test_that("vignette engines and selected Suggests follow the output package", {
  withr::local_dir(withr::local_tempdir())
  writeLines(
    c(
      "directories: {output: {path: out, package: true}}",
      "build: {git: false, steps: []}"
    ),
    "_projr.yml"
  )
  dir.create("vignettes")
  writeLines(
    c(
      "---",
      "output: rmarkdown::html_vignette",
      "vignette: >",
      "  %\\VignetteEngine{knitr::rmarkdown}",
      "---",
      "```{r}",
      "library(vignetteHelper)",
      "```"
    ),
    "vignettes/demo.Rmd"
  )
  description <- c(
    "Package: example",
    "Version: 1.0",
    "VignetteBuilder: knitr, extraEngine",
    "Suggests: unused, vignetteHelper, knitr (>= 9000)"
  )
  writeLines(description, "DESCRIPTION")
  plan <- .build_project_dependencies(TRUE)
  expect_setequal(
    plan$packages,
    c(
      "pkgbuild",
      "extraEngine",
      "knitr",
      "rmarkdown",
      "vignetteHelper"
    )
  )
  expect_false("unused" %in% plan$packages)
  expect_identical(plan$external, "pandoc")
  expect_true("knitr" %in% projr_build_check_packages()$missing)
  writeLines(c(description, "BuildVignettes: false"), "DESCRIPTION")
  expect_identical(.build_project_dependencies(TRUE)$packages, "pkgbuild")
  writeLines(description, "DESCRIPTION")
  writeLines("^vignettes$", ".Rbuildignore")
  expect_identical(.build_project_dependencies(TRUE)$packages, "pkgbuild")
  unlink(".Rbuildignore")
  writeLines("build: {steps: []}", "_projr.yml")
  writeLines("example::fn()", "README.Rmd")
  expect_identical(.build_project_dependencies(TRUE)$packages, "pkgbuild")
  expect_length(.build_project_dependencies(FALSE)$packages, 0L)
  writeLines("build: {steps: [], readme: false}", "_projr.yml")
  expect_length(.build_project_dependencies(TRUE)$packages, 0L)
})

test_that("package dependencies and R constraints fail together before hooks", {
  withr::local_dir(withr::local_tempdir())
  writeLines(
    c(
      "directories: {output: {path: out, package: true}}",
      "build: {git: false, r-packages: {snapshot: false}, steps: [], hooks: {pre: pre.R}}"
    ),
    "_projr.yml"
  )
  writeLines(
    c(
      "Package: example",
      "Version: 1.0.0",
      "Depends: R (>= 9000), absentDep",
      "Imports: stats (> 9000)",
      "LinkingTo: absentHeaders",
      "Suggests: unused"
    ),
    "DESCRIPTION"
  )
  writeLines("file.create('ran')", "pre.R")
  result <- projr_build_check_packages()
  expect_false(result$available)
  expect_true(all(c("absentDep", "stats", "absentHeaders") %in% result$missing))
  expect_false(any(c("R", "unused") %in% result$missing))
  expect_match(result$message, "R >= 9000", fixed = TRUE)
  expect_match(result$message, "stats > 9000", fixed = TRUE)
  withr::local_envvar(c(PROJR_AUTO_INSTALL = "false"))
  expect_error(projr_build_patch(project = getwd()), "absentHeaders")
  expect_false(file.exists("ran"))
})

test_that("an external vignette tool is never sent to the R installer", {
  withr::local_dir(withr::local_tempdir())
  withr::local_envvar(c(PROJR_AUTO_INSTALL = "true"))
  writeLines(
    c(
      "directories: {output: {path: out, package: true}}",
      "build: {git: false, steps: []}"
    ),
    "_projr.yml"
  )
  writeLines(
    c("Package: study", "Version: 1.0", "VignetteBuilder: knitr, absentEngine"),
    "DESCRIPTION"
  )
  dir.create("vignettes")
  writeLines("%\\VignetteEngine{knitr::rmarkdown}", "vignettes/demo.Rmd")
  local_mocked_bindings(
    .build_package_external = function(tool) FALSE,
    .build_install_tools = function(...) stop("unexpected install")
  )
  result <- projr_build_check_packages()
  expect_match(result$message, "Install pandoc")
  expect_true("absentEngine" %in% result$missing)
  expect_false("pandoc" %in% result$missing)
  expect_error(.build_check_packages_available(TRUE), "Install pandoc")
})

test_that("DESCRIPTION constraints use R package version ordering", {
  expect_true(.build_package_satisfies("1.0", ">= 1.0.0"))
  expect_false(.build_package_satisfies("1.0.0", "> 1.0"))
  expect_true(.build_package_satisfies("1.0.0-1", "> 1.0.0"))
})
