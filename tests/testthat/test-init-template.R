# Licence, README and DESCRIPTION writers that replaced usethis
# ============================================================

# A temporary project directory; `package` adds a DESCRIPTION, `origin` a Git
# repository with that origin URL.
.test_template_dir <- function(package = FALSE, origin = NULL) {
  # the same basename each time, as project READMEs use the directory name
  path <- file.path(.dir_get_tmp_random_path(), "tmplproj")
  .dir_create(path)
  withr::defer(unlink(dirname(path), recursive = TRUE), envir = parent.frame())
  # usethis needs a project marker for project (non-package) READMEs
  file.create(file.path(path, ".here"))
  # projr needs its configuration file to find the project root
  file.create(file.path(path, "_projr.yml"))
  if (package) {
    writeLines(
      c(
        "Package: tmplpkg",
        "Title: A Test Package",
        "Version: 0.0.1",
        "Description: A test package.",
        "License: MIT",
        "Encoding: UTF-8"
      ),
      file.path(path, "DESCRIPTION")
    )
  }
  if (!is.null(origin)) {
    gert::git_init(path)
    gert::git_remote_add(origin, "origin", repo = path)
  }
  path
}

# Every file under `path` (with .git hooks, without the rest of .git).
.test_template_files <- function(path) {
  files <- list.files(path, recursive = TRUE, all.files = TRUE)
  files <- files[!grepl("^\\.git/", files) | grepl("^\\.git/hooks/pre-commit$", files)]
  files <- sort(files)
  stats::setNames(
    lapply(files, function(f) readBin(file.path(path, f), "raw", 1e6)),
    files
  )
}

# Run usethis in one copy of a project and projr in another; compare all files.
.test_template_compare <- function(usethis_code, projr_code, package = FALSE,
                                   origin = NULL) {
  dir_usethis <- .test_template_dir(package, origin)
  dir_projr <- .test_template_dir(package, origin)
  usethis::with_project(dir_usethis, usethis_code, force = TRUE, quiet = TRUE)
  usethis::with_project(dir_projr, projr_code, force = TRUE, quiet = TRUE)
  files_usethis <- .test_template_files(dir_usethis)
  files_projr <- .test_template_files(dir_projr)
  expect_identical(names(files_projr), names(files_usethis))
  for (f in names(files_usethis)) {
    expect_identical(files_projr[[f]], files_usethis[[f]], label = f)
  }
  if (!is.null(origin) && "README.Rmd" %in% names(files_projr)) {
    expect_identical(
      file.info(file.path(dir_projr, ".git/hooks/pre-commit"))$mode,
      file.info(file.path(dir_usethis, ".git/hooks/pre-commit"))$mode
    )
  }
  invisible(files_projr)
}

test_that("licence files match usethis", {
  skip_if(.is_test_cran())
  skip_if_not_installed("usethis")
  for (package in c(FALSE, TRUE)) {
    .test_template_compare(
      usethis::use_ccby_license(),
      .init_license_write("ccby"),
      package = package
    )
    .test_template_compare(
      usethis::use_cc0_license(),
      .init_license_write("CC0"),
      package = package
    )
    .test_template_compare(
      usethis::use_apache_license(),
      .init_license_write("Apache 2.0"),
      package = package
    )
    .test_template_compare(
      usethis::use_proprietary_license("Jo Doe"),
      .init_license_write("proprietary", "Jo Doe"),
      package = package
    )
  }
})

test_that("README files match usethis", {
  skip_if(.is_test_cran())
  skip_if_not_installed("usethis")
  skip_if_not_installed("gert")
  skip_if_not_installed("rmarkdown")
  origins <- list(NULL, "https://github.com/someone/tmplpkg.git")
  for (package in c(FALSE, TRUE)) {
    for (origin in origins) {
      .test_template_compare(
        usethis::use_readme_md(open = FALSE),
        .init_readme_write(rmd = FALSE),
        package = package,
        origin = origin
      )
      .test_template_compare(
        usethis::use_readme_rmd(open = FALSE),
        .init_readme_write(rmd = TRUE),
        package = package,
        origin = origin
      )
    }
  }
})

test_that("Roxygen markdown field matches usethis", {
  skip_if(.is_test_cran())
  skip_if_not_installed("usethis")
  skip_if_not_installed("roxygen2")
  .test_template_compare(
    usethis::use_roxygen_md(),
    .init_desc_roxygen_md(),
    package = TRUE
  )
})

test_that("licence and README writers work without usethis", {
  skip_if(.is_test_cran())
  path <- .test_template_dir(package = TRUE)
  usethis::with_project(
    path,
    {
      .init_license_write("ccby")
      expect_identical(
        readLines("LICENSE.md", n = 1L),
        "Attribution 4.0 International"
      )
      expect_identical(desc::desc_get_field("License"), "CC BY 4.0")
      expect_true("^LICENSE\\.md$" %in% readLines(".Rbuildignore"))
      # an existing, different file is left alone outside interactive use
      .init_license_write("apache")
      expect_identical(desc::desc_get_field("License"), "Apache License (>= 2)")
      expect_identical(
        readLines("LICENSE.md", n = 1L),
        "Attribution 4.0 International"
      )

      .init_license_write("proprietary", "Jo Doe")
      expect_identical(
        readLines("LICENSE"),
        paste0("Copyright ", format(Sys.Date(), "%Y"), " Jo Doe. All rights reserved.")
      )
      expect_identical(desc::desc_get_field("License"), "file LICENSE")

      expect_true(.init_readme_write(rmd = FALSE))
      readme <- readLines("README.md")
      expect_true("# tmplpkg" %in% readme)
      expect_true(any(grepl("FILL THIS IN", readme, fixed = TRUE)))
      expect_true("library(tmplpkg)" %in% readme)
      # unchanged on a second call
      expect_false(.init_readme_write(rmd = FALSE))

      .init_desc_roxygen_md()
      expect_identical(desc::desc_get_field("Roxygen"), "list(markdown = TRUE)")
    },
    force = TRUE,
    quiet = TRUE
  )

  path <- .test_template_dir(package = FALSE)
  usethis::with_project(
    path,
    {
      expect_true(.init_readme_write(rmd = TRUE))
      readme <- readLines("README.Rmd")
      expect_identical(readme[[1]], "---")
      expect_true(paste0("# ", basename(path)) %in% readme)
      expect_false(file.exists(".Rbuildignore"))
    },
    force = TRUE,
    quiet = TRUE
  )
})
