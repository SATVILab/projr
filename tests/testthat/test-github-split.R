test_that("split settings group files within their limits", {
  skip_if(.is_test_select())
  dir <- withr::local_tempdir()
  sizes <- c(a = 10, b = 10, c = 10, d = 30)
  for (name in names(sizes)) {
    writeBin(raw(sizes[[name]]), file.path(dir, name))
  }
  fixed <- list(size = 30, files = Inf, mode = "fixed")
  expect_identical(
    .gh_split_groups(names(sizes), dir, fixed),
    list(c("a", "b", "c"), "d")
  )
  even <- list(size = Inf, files = 3, mode = "even")
  expect_identical(
    .gh_split_groups(names(sizes), dir, even),
    list(c("a", "b"), c("c", "d"))
  )
  expect_identical(
    .gh_split_groups(
      c(first = "d", second = "a", third = "b", fourth = "c"),
      dir,
      list(size = 40, files = Inf, mode = "even")
    ),
    list("d", c("a", "b"), "c")
  )
  expect_identical(
    .gh_split_groups(character(), dir, even),
    list(character())
  )
  expect_error(
    .gh_split_groups(
      names(sizes),
      dir,
      list(size = 20, files = Inf, mode = "fixed")
    ),
    "File d is larger than split max-size"
  )
  expect_identical(
    .gh_split_part_names("out-v1.zip", 2),
    c("out-v1-part01of02.zip", "out-v1-part02of02.zip")
  )
})

test_that("split settings resolve per label and validate", {
  skip_if(.is_test_select())
  split <- list(
    `max-size` = "1KB",
    output = list(`max-files` = 2L, mode = "even"),
    `raw-data` = FALSE
  )
  expect_identical(
    .gh_split_for("output-v1.2.3.zip", split),
    list(size = 1024, files = 2L, mode = "even")
  )
  expect_null(.gh_split_for("raw-data-v1.2.3.zip", split))
  expect_identical(.gh_split_for("docs.zip", split)$size, 1024)
  expect_null(.gh_split_for("docs.zip", NULL))
  labels <- c("output", "raw-data", "docs")
  expect_true(.gh_split_check(split, "x.split", labels))
  expect_error(
    .gh_split_check(list(other = FALSE), "x.split", labels),
    "x.split"
  )
  expect_error(
    .gh_split_check(list(`max-size` = "lots"), "x.split", labels),
    "max-size must be a size"
  )
  expect_error(
    .gh_split_check(list(`max-files` = 1L), "x.split", c(labels, "mode")),
    "clashes with a split setting"
  )
})

test_that("a release lists a complete set of parts as one archive", {
  skip_if(.is_test_select())
  part <- function(name, id) list(name = name, id = id, size = 1)
  assets <- list(
    part("out-v1-part02of02.zip", 2),
    part("out-v1-part01of02.zip", 1),
    part("raw-v1-part01of02.zip", 3),
    part("docs.zip", 4)
  )
  grouped <- .gh_parts_group(assets)
  names_grouped <- vapply(grouped, `[[`, "", "name")
  expect_setequal(
    names_grouped,
    c("docs.zip", "raw-v1-part01of02.zip", "out-v1.zip")
  )
  out <- grouped[[which(names_grouped == "out-v1.zip")]]
  expect_identical(
    vapply(out$parts, `[[`, "", "name"),
    c("out-v1-part01of02.zip", "out-v1-part02of02.zip")
  )
})

test_that("a split archive is published in parts and restored whole", {
  skip_if(.is_test_select())
  skip_if(.is_test_cran())
  project <- .test_setup_project(git = FALSE, rm_engine = TRUE)
  .test_local_github_releases(
    "published",
    repo = "fixture/destination",
    checkout_repo = "fixture/source"
  )
  usethis::with_project(project, {
    config <- .yml_get("default")
    config$build$scripts <- character()
    config$build$local <- NULL
    config$build$dest <- list(
      share = list(content = "raw-data", split = list(`max-files` = 2L))
    )
    config$remotes$github <- list(
      share = list(repo = "fixture/destination", tag = "published")
    )
    .yml_set(config)
    projr_version_set("1.2.2-1")
    raw <- config$directories[["raw-data"]]$path
    dir.create(raw, showWarnings = FALSE)
    for (name in c("a.txt", "b.txt", "c.txt")) {
      writeLines(name, file.path(raw, name))
    }
    projr_build_patch("split", project = project)
    assets <- names(
      .gh_read_release_all(
        "fixture/destination",
        "published",
        NULL
      )$assets
    )
    expect_setequal(
      assets,
      c(
        "raw-data-v1.2.3-part01of02.zip",
        "raw-data-v1.2.3-part02of02.zip",
        "projr.zip"
      )
    )
    result <- projr_get_github(remote = "share", out = "out")
    expect_setequal(
      list.files(result[["raw-data"]]),
      c("a.txt", "b.txt", "c.txt")
    )
  })
})
