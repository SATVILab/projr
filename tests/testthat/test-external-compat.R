test_that("path and data helpers accept only unnamed arguments in dots", {
  project <- withr::local_tempdir()
  writeLines("build: {git: false}", file.path(project, "_projr.yml"))
  usethis::with_project(project, quiet = TRUE, force = TRUE, {
    item <- 42
    path <- projr_path_get("data", "item.rda", staged = FALSE)
    projr_use_data(item, staged = FALSE)
    expect_true(file.exists(path))
    expect_error(projr_path_get("data", "x", extra = stop("forced")), "unnamed")
    expect_error(projr_use_data(item, extra = stop("forced")), "unnamed")
  })
})

test_that("a development build accepts an empty YAML script selection", {
  project <- withr::local_tempdir()
  withr::local_dir(project)
  writeLines(
    "build: {git: false, r-packages: {snapshot: false}, steps: []}",
    "_projr.yml"
  )
  writeLines('stop("unexpected script execution")', "analysis.R")

  expect_true(projr_build_dev(project = project))
})

test_that("older Quarto wrappers preserve CLI flags and profiles", {
  withr::local_envvar(QUARTO_PROFILE = "previous")
  local_mocked_bindings(
    .build_quarto_path = function() "/fixture/quarto",
    .build_quarto_check_cli = function(quarto, required) {
      expect_identical(quarto, "/fixture/quarto")
      expect_identical(required, c("--profile" = "profile"))
    }
  )
  legacy <- function(input, pandoc_args = NULL) {
    list(
      input = input,
      flags = pandoc_args,
      profile = Sys.getenv("QUARTO_PROFILE")
    )
  }
  args <- list(
    input = "report.qmd",
    pandoc_args = "--number-sections",
    quarto_args = c("-M", "embed-resources:true", "--output-dir", "staged"),
    profile = c("one", "two"),
    as_job = TRUE
  )
  expect_identical(
    .build_quarto_render_compat(args, legacy),
    list(
      input = args$input,
      flags = c(args$quarto_args, args$pandoc_args),
      profile = "one,two"
    )
  )
  expect_identical(Sys.getenv("QUARTO_PROFILE"), "previous")
  expect_identical(
    .build_quarto_render_compat(
      list(input = "report.qmd", profile = NULL),
      legacy
    ),
    list(input = "report.qmd", flags = NULL, profile = "previous")
  )
  expect_identical(
    .build_quarto_render_compat(list("report.qmd"), function(input) input),
    "report.qmd"
  )
  expect_false(.build_quarto_render_compat(
    list(as_job = TRUE),
    function(as_job = "auto") as_job
  ))
})

test_that("a Quarto CLI fallback preserves render settings and renders once", {
  renders <- list()
  input <- "directory with spaces/report.qmd"
  metadata <- list(title = "Report", format = list(html = list(toc = TRUE)))
  metadata_file <- withr::local_tempfile(fileext = ".yml")
  yaml::write_yaml(
    list(
      title = "Old title",
      format = list(html = list(number_sections = TRUE)),
      subtitle = "From file"
    ),
    metadata_file
  )
  params <- list(n = 10L)
  help <- paste(
    "--to --output --execute (--no-execute) --execute-dir --execute-params",
    "--profile -M --output-dir --cache (--no-cache) --quiet"
  )
  local_mocked_bindings(.build_quarto_path = function() "/fixture/quarto")
  local_mocked_bindings(
    run = function(command, args, ...) {
      expect_identical(command, "/fixture/quarto")
      if (identical(args, c("render", "--help"))) {
        return(list(status = 0L, stdout = help, stderr = ""))
      }
      if (identical(args, c("pandoc", "--help"))) {
        return(list(status = 0L, stdout = "", stderr = "--metadata-file=FILE"))
      }
      renders[[length(renders) + 1L]] <<- args
      value <- function(flag) args[[match(flag, args) + 1L]]
      expect_identical(
        yaml::read_yaml(value("--metadata-file")),
        c(metadata, list(subtitle = "From file"))
      )
      expect_identical(yaml::read_yaml(value("--execute-params")), params)
      list(status = 0L)
    },
    .package = "processx"
  )
  wrapper <- function(input, execute = TRUE) stop("unexpected wrapper render")
  args <- list(
    input = input,
    output_format = "html",
    output_file = "result.html",
    execute = FALSE,
    execute_dir = "analysis dir",
    execute_params = params,
    metadata = metadata,
    metadata_file = metadata_file,
    cache = FALSE,
    profile = c("draft", "local"),
    quarto_args = c("-M", "embed-resources:true"),
    output_dir = "staged",
    quiet = TRUE
  )
  .build_quarto_render_compat(args, wrapper)
  expect_length(renders, 1L)
  rendered <- renders[[1L]]
  temp_files <- rendered[
    match(c("--execute-params", "--metadata-file"), rendered) + 1L
  ]
  expect_false(any(file.exists(temp_files)))
  expect_true(file.exists(metadata_file))
  expect_identical(
    rendered[!rendered %in% temp_files],
    c(
      "render",
      input,
      "--to",
      "html",
      "--output",
      "result.html",
      "--no-execute",
      "--execute-params",
      "--execute-dir",
      "analysis dir",
      "--no-cache",
      "--metadata-file",
      "--quiet",
      "--profile",
      "draft,local",
      "--output-dir",
      "staged",
      args$quarto_args
    )
  )

  help <- sub("--output-dir", "", help, fixed = TRUE)
  expect_error(
    .build_quarto_render_compat(args, wrapper),
    "output_dir \\(--output-dir\\).*Update the quarto R package.*Quarto CLI"
  )
  expect_length(renders, 1L)

  # A project target checked by preflight reaches the fallback exactly once.
  local_mocked_bindings(.build_docs_collect = function() FALSE)
  help <- paste(help, "--output-dir")
  args$input <- NULL
  names(args)[names(args) == "output_dir"] <- "output-dir"
  project <- .quarto_project_args(args)
  expect_identical(
    .build_native_project_output(
      "quarto_project",
      project,
      list(type = "website")
    ),
    "staged"
  )
  .build_quarto_render_compat(project, wrapper)
  expect_length(renders, 2L)
  expect_identical(tail(renders[[2L]], 2L), c("--output-dir", "staged"))
  expect_equal(sum(renders[[2L]] == "--output-dir"), 1L)
})

test_that("installed Quarto renders once with the requested metadata and parameters", {
  skip_if_not_installed("quarto")
  skip_if(!nzchar(.build_quarto_path()), "Quarto CLI is unavailable")
  withr::local_dir(withr::local_tempdir())
  dir.create("analysis dir")
  writeLines(
    c(
      "---",
      "format: html",
      "params:",
      "  label: default",
      "---",
      "",
      "```{r}",
      'write(params$label, file = "runs.txt", append = TRUE)',
      "```"
    ),
    "report.qmd"
  )
  .build_quarto_render(list(
    input = "report.qmd",
    output_format = "html",
    output_file = "rendered.html",
    execute_dir = "analysis dir",
    execute_params = list(label = "once"),
    metadata = list(title = "Compatibility report"),
    quiet = TRUE
  ))
  expect_identical(readLines("analysis dir/runs.txt"), "once")
  expect_match(
    paste(readLines("rendered.html", warn = FALSE), collapse = "\n"),
    "Compatibility report"
  )
})

test_that("older S3 clients can omit checksums but cannot publish without a claim", {
  path <- withr::local_tempfile(lines = "payload")
  calls <- character()
  client <- list(
    put_object = function(Bucket, Key, Body) {
      calls <<- c(calls, Key)
    },
    head_object = function(Bucket, Key) list(ETag = "etag"),
    complete_multipart_upload = function(
      Bucket,
      Key,
      UploadId,
      MultipartUpload
    ) {
      stop("unexpected upload")
    }
  )
  local_mocked_bindings(
    .s3_client = function() client,
    .s3_bucket = function() "bucket"
  )
  expect_true(.s3_put(path, "data", checksum = TRUE))
  expect_identical(.s3_cas_head("data")$ETag, "etag")
  expect_error(
    .s3_put(path, "lock", if_none_match = TRUE),
    "Update paws.storage"
  )
  expect_error(
    .s3_put_multipart(path, "data", if_none_match = TRUE),
    "Update paws.storage"
  )
  expect_identical(calls, "data")
})

test_that("older gert status APIs still filter the requested paths", {
  skip_if_not_installed("gert")
  local_mocked_bindings(
    git_ls = function() list(path = c("unchanged", "changed", "other")),
    git_status = function(staged = NULL) {
      data.frame(
        file = c("other", "changed"),
        status = c("deleted", "modified")
      )
    },
    .package = "gert"
  )
  expect_identical(
    .git_changed_filter_gert(c("unchanged", "changed", "new")),
    c("changed", "new")
  )
  expect_error(.git_add_file_gert("literal*"), "Update gert.*Git CLI")
})

test_that("uv must support isolated inline scripts before running a helper", {
  help <- "  --no-config\n  --script        Run a Python script\n"
  local_mocked_bindings(
    run = function(command, args, ...) {
      expect_identical(args, c("run", "--no-config", "--help"))
      list(status = 0L, stdout = help)
    },
    .package = "processx"
  )
  expect_identical(
    .uv_script_args("uv"),
    c("run", "--quiet", "--no-config", "--script")
  )
  help <- "  --no-config\n"
  expect_error(
    .uv_script_args("uv"),
    "Update uv",
    class = "projr_uv_unavailable"
  )
})

test_that("the installed uv accepts the isolated script flags", {
  uv <- unname(Sys.which("uv"))
  skip_if(!nzchar(uv), "uv CLI is unavailable")
  expect_identical(
    .uv_script_args(uv),
    c("run", "--quiet", "--no-config", "--script")
  )
})
