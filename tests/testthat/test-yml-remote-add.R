.test_remote_add_project <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  withr::local_dir(dir, .local_envir = env)
  writeLines("0.0.1", "VERSION")
  yaml::write_yaml(
    list(
      directories = list(
        "raw-data" = list(path = "_raw_data"),
        output = list(path = "_output")
      )
    ),
    "_projr.yml"
  )
  dir
}

test_that("projr_yml_remote_add_* register a remote without selecting it", {
  skip_if(.is_test_select())
  .test_remote_add_project()
  projr_yml_remote_add_s3(
    "hf",
    bucket = "my-analysis",
    endpoint = "https://ns.s3.hf.co",
    aws_profile = "hf",
    content = "raw-data",
    send_cue = "always"
  )
  projr_yml_remote_add_local("backup", path = "../backup")
  projr_yml_remote_add_github("reports", tag = "reports-@version")
  config <- yaml::read_yaml("_projr.yml")
  expect_identical(
    config$remotes$s3$hf,
    list(
      bucket = "my-analysis",
      endpoint = "https://ns.s3.hf.co",
      "aws-profile" = "hf",
      content = "raw-data",
      send = list(cue = "always")
    )
  )
  expect_identical(config$remotes$local$backup, list(path = "../backup"))
  expect_identical(
    config$remotes$github$reports,
    list(tag = "reports-@version")
  )
  # Registering does not select it for builds when not asked.
  expect_null(config$build$dest)

  # A second registration of the same title needs overwrite.
  expect_error(
    projr_yml_remote_add_local("backup", path = "../elsewhere"),
    "already exists"
  )
  projr_yml_remote_add_local("backup", path = "../elsewhere", overwrite = TRUE)
  expect_identical(
    yaml::read_yaml("_projr.yml")$remotes$local$backup$path,
    "../elsewhere"
  )

  # An invalid entry is refused and the file is left as it was.
  before <- readLines("_projr.yml")
  expect_error(
    projr_yml_remote_add_s3("bad", bucket = "b", endpoint = "not-a-url"),
    "http"
  )
  expect_identical(readLines("_projr.yml"), before)

  # dest = TRUE selects it as well.
  projr_yml_remote_add_local("pub", path = "../pub", dest = TRUE)
  expect_true("pub" %in% names(yaml::read_yaml("_projr.yml")$build$dest))
})

test_that("projr_yml_dest_add and projr_yml_source_add select registered remotes", {
  skip_if(.is_test_select())
  .test_remote_add_project()
  projr_yml_remote_add_local("backup", path = "../backup", dest = FALSE)
  projr_yml_dest_add("backup", content = "output", send_strategy = "upload-all")
  projr_yml_source_add("backup", content = "raw-data", version = "latest")
  config <- yaml::read_yaml("_projr.yml")
  expect_identical(
    config$build$dest$backup,
    list(content = "output", strategy = "upload-all")
  )
  expect_identical(
    config$build$source$backup,
    list(content = "raw-data", version = "latest")
  )
  expect_true(projr_yml_check())

  # Selecting again replaces the earlier selection.
  projr_yml_dest_add("backup")
  expect_identical(
    yaml::read_yaml("_projr.yml")$build$dest$backup,
    structure(list(), names = character())
  )

  # Only registered remotes can be selected.
  expect_error(projr_yml_dest_add("missing"), "not declared under remotes")

  # Registering the same title for another type qualifies the existing
  # selection, and the new one is selected by its qualified name.
  projr_yml_remote_add_s3("backup", bucket = "b")
  expect_true(
    "local:backup" %in% names(yaml::read_yaml("_projr.yml")$build$dest)
  )
  projr_yml_dest_add("s3:backup", content = "output")
  expect_true("s3:backup" %in% names(yaml::read_yaml("_projr.yml")$build$dest))
})

test_that("projr_yml_dest_add_s3 registers and selects in one call", {
  skip_if(.is_test_select())
  .test_remote_add_project()
  projr_yml_dest_add_s3(
    "archive",
    content = c("raw-data", "output"),
    bucket = "my-analysis",
    prefix = "study"
  )
  config <- yaml::read_yaml("_projr.yml")
  expect_identical(
    config$remotes$s3$archive,
    list(bucket = "my-analysis", prefix = "study")
  )
  expect_identical(
    config$build$dest$archive,
    list(content = c("raw-data", "output"))
  )
})
