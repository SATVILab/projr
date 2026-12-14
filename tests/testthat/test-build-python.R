# Python scripts and hooks
# ------------------------

.test_python_available <- function() {
  nzchar(.python_find(c("python3", "python")))
}

.test_python_project <- function(build = list(), dev = NULL) {
  project <- withr::local_tempdir(.local_envir = parent.frame())
  config <- list(
    directories = list(
      output = list(path = "_output"),
      docs = list(path = "_docs")
    ),
    build = c(list(git = FALSE), build)
  )
  if (!is.null(dev)) {
    config[["dev"]] <- dev
  }
  yaml::write_yaml(config, file.path(project, "_projr.yml"))
  writeLines("0.0.1", file.path(project, "VERSION"))
  .build_project_approve(project)
  project
}

# A script that appends its name to `order.txt` in the project root.
.test_python_log_script <- function(project, filename) {
  path <- file.path(project, filename)
  if (.script_is_python(path)) {
    writeLines(
      c(
        "with open('order.txt', 'a') as f:",
        paste0("    f.write('", filename, "\\n')")
      ),
      path
    )
  } else {
    writeLines(
      paste0("cat('", filename, "\\n', file = 'order.txt', append = TRUE)"),
      path
    )
  }
  invisible(path)
}

test_that("a production build runs a Python script with the build environment", {
  skip_if_not(.test_python_available(), "Python is not available")
  project <- .test_python_project(build = list(scripts = list("analysis.py")))
  writeLines(
    c(
      "import os",
      "os.makedirs('_output', exist_ok=True)",
      "with open(os.path.join('_output', 'version.txt'), 'w') as f:",
      "    f.write(os.environ['PROJR_BUILD_VERSION'])",
      "with open('cwd.txt', 'w') as f:",
      "    f.write(os.getcwd())",
      "print('python script ran')"
    ),
    file.path(project, "analysis.py")
  )
  withr::local_dir(project)

  python <- .python_get()
  yaml::write_yaml(
    list(settings = list(python = list(path = python))),
    "_projr-local.yml"
  )
  projr_build_patch(msg = "Python build", project = project)
  record <- .buildlog_record("v0.0.2")
  expect_identical(record$interpreter_versions$r, as.character(getRversion()))
  expect_identical(record$interpreter_versions$python, .python_version(python))
  expect_null(record$yml$settings$python$path)

  expect_identical(readLines("_output/version.txt", warn = FALSE), "v0.0.2")
  expect_identical(
    normalizePath(readLines("cwd.txt", warn = FALSE)),
    normalizePath(project)
  )
})

test_that("Python and R scripts keep the selection order", {
  skip_if_not(.test_python_available(), "Python is not available")
  project <- .test_python_project()
  for (filename in c("z.R", "a.R", "a.py", "b.py")) {
    .test_python_log_script(project, filename)
  }
  usethis::with_project(
    project,
    {
      scripts <- c("z.R", "b.py", "a.R", "*.py")
      steps <- .engines_get(.scripts_get_final(scripts))
      expect_identical(names(steps), c("r", "python", "r", "python"))
      projr_build_dev(scripts = scripts, project = project)
      expect_identical(
        readLines("order.txt"),
        c("z.R", "b.py", "a.R", "a.py")
      )

      # Exclusions apply to Python scripts too.
      unlink("order.txt")
      projr_build_dev(scripts = c("*.py", "*.R", "!a.py"), project = project)
      expect_identical(readLines("order.txt"), c("b.py", "a.R", "z.R"))
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that("dev.scripts and pipelines select Python scripts", {
  skip_if_not(.test_python_available(), "Python is not available")
  project <- .test_python_project(dev = list(scripts = list("b.py", "a.R")))
  for (filename in c("a.R", "b.py", "c.py")) {
    .test_python_log_script(project, filename)
  }
  usethis::with_project(
    project,
    {
      projr_build_dev(project = project)
      expect_identical(readLines("order.txt"), c("b.py", "a.R"))

      unlink("order.txt")
      config <- yaml::read_yaml("_projr.yml")
      config[["dev"]] <- NULL
      config[["pipelines"]] <- list(
        py = list(scripts = list("c.py"), hooks = list(pre = list("b.py")))
      )
      config[["build"]][["pipeline"]] <- "py"
      yaml::write_yaml(config, "_projr.yml")
      projr_build_dev(project = project)
      expect_identical(readLines("order.txt"), "c.py")

      unlink("order.txt")
      projr_build_dev(pipeline = "py", project = project)
      expect_identical(readLines("order.txt"), c("b.py", "c.py"))
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that("a failing Python script stops the build with its stderr", {
  skip_if_not(.test_python_available(), "Python is not available")
  project <- .test_python_project()
  writeLines(
    c(
      "import sys",
      "sys.stderr.write('python went wrong\\n')",
      "sys.exit(3)"
    ),
    file.path(project, "fail.py")
  )
  .test_python_log_script(project, "after.R")
  usethis::with_project(
    project,
    {
      expect_error(
        projr_build_dev(scripts = c("fail.py", "after.R"), project = project),
        "fail\\.py.*exit status 3.*python went wrong"
      )
      expect_false(file.exists("order.txt"))
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that("Python pre- and post-build hooks run", {
  skip_if_not(.test_python_available(), "Python is not available")
  project <- .test_python_project(
    dev = list(
      scripts = list("main.R"),
      hooks = list(pre = list("pre.py"), post = list("post.py"))
    )
  )
  for (filename in c("pre.py", "main.R", "post.py")) {
    .test_python_log_script(project, filename)
  }
  usethis::with_project(
    project,
    {
      projr_build_dev(project = project)
      expect_identical(readLines("order.txt"), c("pre.py", "main.R", "post.py"))

      # A failing hook reports its stderr too.
      writeLines(
        "import sys\nsys.stderr.write('hook failed\\n')\nsys.exit(1)",
        "pre.py"
      )
      expect_error(projr_build_dev(project = project), "pre\\.py.*hook failed")
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that("automatic discovery runs top-level Python and R scripts", {
  skip_if_not(.test_python_available(), "Python is not available")
  project <- .test_python_project(
    build = list(hooks = list(post = list("hook.py")))
  )
  for (filename in c("b.py", "a.R", "c.R", "_helper.py", "hook.py")) {
    .test_python_log_script(project, filename)
  }
  fs::dir_create(file.path(project, "pkg"))
  .test_python_log_script(project, file.path("pkg", "nested.py"))
  usethis::with_project(
    project,
    {
      steps <- .engines_get()
      expect_identical(names(steps), c("r", "python", "r"))
      expect_identical(basename(unlist(steps)), c("a.R", "b.py", "c.R"))
      expect_identical(
        basename(unlist(.engines_get(c("!b.py")))),
        c("a.R", "c.R")
      )

      # With a project, discovered scripts follow its render.
      file.create("_bookdown.yml")
      steps <- .engines_get()
      expect_identical(names(steps), c("bookdown", "r", "python", "r"))
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that("a build stops before running anything without Python", {
  project <- .test_python_project()
  .test_python_log_script(project, "first.R")
  writeLines("print('never')", file.path(project, "analysis.py"))
  usethis::with_project(
    project,
    {
      local_mocked_bindings(.python_find = function(candidates) "")
      withr::local_envvar(PROJR_PYTHON = NA)
      expect_error(
        projr_build_dev(
          scripts = c("first.R", "analysis.py"),
          project = project
        ),
        "neither python3 nor python"
      )
      expect_false(file.exists("order.txt"))

      # A Python hook needs Python too.
      config <- yaml::read_yaml("_projr.yml")
      config[["dev"]] <- list(hooks = list(post = list("analysis.py")))
      yaml::write_yaml(config, "_projr.yml")
      expect_error(
        projr_build_dev(scripts = "first.R", project = project),
        "neither python3 nor python"
      )
      expect_false(file.exists("order.txt"))

      # Builds without Python scripts or hooks do not look for it.
      config[["dev"]] <- NULL
      yaml::write_yaml(config, "_projr.yml")
      projr_build_dev(scripts = "first.R", project = project)
      expect_identical(readLines("order.txt"), "first.R")
    },
    quiet = TRUE,
    force = TRUE
  )
})

test_that("PROJR_PYTHON selects the interpreter", {
  withr::local_envvar(PROJR_PYTHON = file.path(tempdir(), "no-such-python"))
  expect_error(.python_get(), "PROJR_PYTHON")

  skip_if_not(.test_python_available(), "Python is not available")
  python <- .python_find(c("python3", "python"))
  withr::local_envvar(PROJR_PYTHON = python)
  expect_identical(.python_get(), python)

  local_mocked_bindings(.python_find = function(candidates) {
    expect_identical(candidates, python)
    python
  })
  .python_get()
})

test_that("interpreter ranges use numeric versions and validate configuration", {
  project <- .test_python_project()
  withr::local_dir(project)
  cfg <- yaml::read_yaml("_projr.yml")
  cfg$settings$r$version <- ">= 4.1, < 99, != 4.1.1"
  yaml::write_yaml(cfg, "_projr.yml")
  expect_true(projr_yml_check())
  expect_no_error(.interpreter_check("4.10.0", .interpreter_settings("r"), "R"))
  expect_error(
    .interpreter_check("4.1.1", .interpreter_settings("r"), "R"),
    "4.1.1.*required range"
  )
  cfg$settings$r$version <- ">= 4.1,"
  yaml::write_yaml(cfg, "_projr.yml")
  expect_error(
    projr_yml_check(),
    "settings.r.version.*comparisons",
    class = "projr_config_error"
  )
  cfg$settings$r$version <- NULL
  cfg$settings$r$path <- "/usr/local/bin/Rscript"
  yaml::write_yaml(cfg, "_projr.yml")
  expect_warning(projr_yml_check(), "Git-ignored _projr-local.yml.*_projr.yml")
})

test_that("version comparisons use the precision supplied in each condition", {
  check <- function(version, range) {
    settings <- list(
      version = range,
      rules = .interpreter_rules(range, "version")
    )
    .interpreter_check(version, settings, "Interpreter")
  }
  for (range in c("4", "4.4", "=4.4", "==4.4", ">=4.4", "<=4.4", ">4.4.0")) {
    expect_no_error(check("4.4.3", range))
  }
  for (range in c("4.4.0", "!=4.4", ">4.4", "<4.4", ">=4.2, !=4.4, <4.6")) {
    expect_error(check("4.4.3", range), "required range")
  }
  expect_no_error(check("4.4.0", "4.4.0"))
  expect_no_error(check("4.5.0", ">4.4"))
  expect_no_error(check("4.5.1", ">=4.2, !=4.4, <4.6"))
  expect_error(check("4.40.0", "4.4"), "required range")
  expect_error(check("5.0.0", "4"), "required range")
  expect_no_error(check("3.10.12", "3.10"))
  expect_error(check("3.1.9", "3.10"), "required range")
})

test_that("a configured child R outside the caller's minor series stops before writes", {
  project <- .test_python_project(build = list(hooks = list(pre = "hook.R")))
  withr::local_dir(project)
  writeLines("stop('hook executed')", "hook.R")
  current <- as.character(getRversion()[1L, 1:2])
  yaml::write_yaml(
    list(
      settings = list(
        r = list(
          version = current,
          path = .r_interpreter(list())$rscript
        )
      )
    ),
    "_projr-local.yml"
  )
  child <- .r_interpreter
  local_mocked_bindings(.r_interpreter = function(settings) {
    result <- child(settings)
    result$version <- "99.0.1"
    result
  })
  before <- list.files(all.files = TRUE)
  expect_error(projr_build_patch(project = project), "Child R version 99.0.1")
  expect_identical(list.files(all.files = TRUE), before)
  expect_identical(readLines("VERSION"), "0.0.1")
})

test_that("local interpreter paths and Python environment overrides take precedence", {
  project <- .test_python_project()
  withr::local_dir(project)
  withr::local_envvar(PROJR_PYTHON = NA)
  local_mocked_bindings(.python_find = function(candidates) candidates[[1L]])
  expect_identical(.python_get(), "python3")
  yaml::write_yaml(
    list(settings = list(python = list(path = "python-local"))),
    "_projr-local.yml"
  )
  expect_no_warning(projr_yml_check())
  # Compare resolved directories: Windows temp paths may use 8.3 short names.
  python <- .python_get()
  expect_identical(basename(python), "python-local")
  expect_identical(
    normalizePath(dirname(python), winslash = "/"),
    normalizePath(".", winslash = "/")
  )
  withr::local_envvar(PROJR_PYTHON = "python-one-off")
  expect_identical(.python_get(), "python-one-off")
})

test_that("bad interpreter versions leave the checkout untouched", {
  project <- .test_python_project(build = list(hooks = list(pre = "hook.R")))
  withr::local_dir(project)
  writeLines("stop('hook executed')", "hook.R")
  writeLines("PROJR_PYTHON=python-local", "_environment.local")
  withr::local_envvar(PROJR_PYTHON = NA)
  cfg <- yaml::read_yaml("_projr.yml")
  cfg$settings$r$version <- ">= 99"
  yaml::write_yaml(cfg, "_projr.yml")
  files <- list.files(
    all.files = TRUE,
    no.. = TRUE,
    recursive = TRUE,
    include.dirs = TRUE
  )
  expect_error(projr_build_patch(project = project), "Calling R version .*99")
  expect_identical(
    list.files(
      all.files = TRUE,
      no.. = TRUE,
      recursive = TRUE,
      include.dirs = TRUE
    ),
    files
  )
  cfg$settings <- list(python = list(version = ">= 3.10, < 3.13"))
  yaml::write_yaml(cfg, "_projr.yml")
  local_mocked_bindings(
    .python_find = function(candidates) {
      expect_identical(candidates, "python-local")
      "mock-python"
    },
    .python_version = function(path) "3.9.9"
  )
  expect_error(projr_build_dev(project = project), "Python version 3.9.9.*3.10")
  expect_identical(
    list.files(
      all.files = TRUE,
      no.. = TRUE,
      recursive = TRUE,
      include.dirs = TRUE
    ),
    files
  )
  expect_identical(readLines("VERSION"), "0.0.1")
  expect_identical(Sys.getenv("PROJR_PYTHON", unset = NA), NA_character_)
})

test_that("configured Rscript selects the build's child R", {
  project <- .test_python_project()
  withr::local_dir(project)
  rscript <- .r_interpreter(list())$rscript
  yaml::write_yaml(
    list(settings = list(r = list(path = rscript))),
    "_projr-local.yml"
  )
  child <- .r_interpreter()
  expect_equal(child$version, as.character(getRversion()))
  expect_equal(child$rscript, as.character(fs::path_abs(rscript)))
  restore <- .build_user_start(r = child)
  withr::defer(restore())
  expect_equal(.build_user_call(function() R.home(), list()), R.home())
})

test_that("recorded interpreter differences are reported during replay", {
  expect_warning(
    .interpreter_report_differences(
      list(python = "3.11.4"),
      list(python = "3.11.8")
    ),
    "Reproduction python version is 3.11.8.*3.11.4"
  )
  expect_no_warning(.interpreter_report_differences(
    NULL,
    list(python = "3.11.8")
  ))
})
