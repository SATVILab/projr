.test_python_environment_project <- function(
  manager,
  snapshot = "pre-and-post",
  scripts = list()
) {
  root <- withr::local_tempdir(.local_envir = parent.frame())
  withr::local_dir(root, .local_envir = parent.frame())
  yaml::write_yaml(
    list(
      directories = list(output = list(path = "out")),
      build = list(
        git = FALSE,
        steps = scripts,
        python = list(manager = manager, snapshot = snapshot)
      )
    ),
    "_projr.yml"
  )
  if (manager == "uv") {
    writeLines(
      c("[project]", 'name = "example"', 'version = "0.1.0"'),
      "pyproject.toml"
    )
    writeLines("version = 1", "uv.lock")
  } else {
    writeLines("sample>=1.0", "requirements.txt")
  }
  root
}

.test_python_environment_venv <- function() {
  path <- if (.is_windows()) ".venv/Scripts/python.exe" else ".venv/bin/python"
  fs::dir_create(dirname(path))
  writeLines("include-system-site-packages = false", ".venv/pyvenv.cfg")
  file.create(path)
  as.character(.path_get(path))
}

test_that("project Python management is opt-in and validates snapshot policy", {
  root <- .test_python_environment_project("requirements", "sometimes")
  expect_error(projr_yml_check(), "build.python.snapshot")
  config <- yaml::read_yaml("_projr.yml")
  config$build$python <- FALSE
  yaml::write_yaml(config, "_projr.yml")
  expect_true(projr_yml_check())
  expect_null(.python_environment_settings())
  projr_build_dev(project = root)
  expect_false(dir.exists(".venv"))
  expect_false(file.exists("requirements.lock"))
  config$build$python <- list(manager = "requirements")
  config$directories$output$path <- ".venv/results"
  yaml::write_yaml(config, "_projr.yml")
  expect_error(
    projr_build_dev(project = root),
    "overlaps the project Python environment"
  )
})

test_that("builds check the virtual environment before hooks and execute with its Python", {
  root <- .test_python_environment_project(
    "requirements",
    scripts = list("analysis.py")
  )
  config <- yaml::read_yaml("_projr.yml")
  config$build$hooks <- list(pre = "hook.py")
  yaml::write_yaml(config, "_projr.yml")
  file.create("analysis.py", "hook.py")
  expect_error(
    projr_build_patch(project = root),
    "requires an existing project .venv"
  )
  expect_false(file.exists("VERSION"))
  expect_false(dir.exists(".venv"))

  path <- .test_python_environment_venv()
  withr::local_envvar(PROJR_PYTHON = "ignored-for-builds")
  events <- character()
  report <- '{"install":[{}]}'
  local_mocked_bindings(
    .python_version = function(python) {
      expect_identical(python, path)
      "3.12.3"
    },
    .python_environment_pip = function(python, args, action) {
      expect_identical(python, path)
      events <<- c(events, args[[1L]])
      switch(
        args[[1L]],
        check = "",
        install = report,
        freeze = "sample==1.2.3\n"
      )
    },
    .python_run = function(script) {
      expect_identical(.python_get(), path)
      events <<- c(events, basename(script))
      invisible(NULL)
    }
  )
  expect_error(
    projr_build_patch(project = root),
    "Install requirements.txt in .venv"
  )
  expect_identical(events, c("check", "install"))
  expect_false(file.exists("requirements.lock"))
  events <- character()
  report <- '{"install":[]}'
  projr_build_patch(project = root)
  expect_identical(
    events[1:5],
    c("check", "install", "freeze", "hook.py", "analysis.py")
  )
  expect_identical(readLines("requirements.lock"), "sample==1.2.3")
  record <- .buildlog_record(.version_get_v())
  expect_identical(record$interpreter_versions$python, "3.12.3")
  expect_identical(
    record$python_environment,
    list(
      manager = "requirements",
      lockfile = "requirements.lock",
      sha256 = .environment_lock_hash("requirements.lock")
    )
  )
  expect_true("/.venv/" %in% readLines(".gitignore"))
  events <- character()
  writeLines("a different lock", "requirements.lock")
  local <- projr_reproduce(project = root)
  expect_identical(local$dependencies$interpreter_versions$python, "3.12.3")
  expect_identical(events, c("check", "install", "hook.py", "analysis.py"))
  expect_identical(readLines("requirements.lock"), "a different lock")
  expect_true(file.exists(path))
})

test_that("requirements preflight rejects direct dependencies before calling pip", {
  .test_python_environment_project("requirements")
  settings <- .python_environment_settings()
  local_mocked_bindings(
    .python_environment_pip = function(...) stop("unexpected pip invocation")
  )
  for (requirement in c(
    "sample @ https://example.com/file.whl",
    "-r other.txt",
    "./local"
  )) {
    writeLines(requirement, "requirements.txt")
    expect_error(
      .python_environment_check(settings, "python"),
      "named packages"
    )
  }
  writeLines(
    c("# requirements", "sample>=1.0, <2", "other==2.0 # pinned"),
    "requirements.txt"
  )
  expect_identical(
    .python_requirements_declaration("requirements.txt"),
    c("sample>=1.0, <2", "other==2.0")
  )
})

test_that("the post snapshot records Python dependencies and rolls back on failure", {
  root <- .test_python_environment_project(
    "requirements",
    "post",
    list("check.py")
  )
  .test_python_environment_venv()
  file.create("check.py")
  writeLines("sample==1.0", "requirements.lock")
  local_mocked_bindings(
    .python_version = function(...) "3.12.3",
    .python_environment_pip = function(python, args, action) {
      switch(
        args[[1L]],
        check = "",
        install = '{"install":[]}',
        freeze = "sample==1.2.3\n"
      )
    },
    .python_run = function(...) {
      expect_identical(readLines("requirements.lock"), "sample==1.0")
      invisible(NULL)
    },
    .build_readme_rmd_render = function(...) {
      key <- paste0("run-", Sys.getenv("PROJR_BUILD_UUID"))
      expect_true(all(
        c("requirements.txt", "requirements.lock") %in%
          .recovery_state[[key]]$index_paths
      ))
      stop("README failure")
    }
  )
  expect_error(projr_build_patch(project = root), "README failure")
  expect_identical(readLines("requirements.lock"), "sample==1.0")
})

test_that("replay verifies the requirements lock and falls back to Python without uv", {
  root <- .test_python_environment_project(
    "requirements",
    scripts = list("replay.py")
  )
  file.create("replay.py")
  config <- yaml::read_yaml("_projr.yml")
  config$directories$cache <- list(path = "saved-cache")
  yaml::write_yaml(config, "_projr.yml")
  staged <- withr::local_tempdir()
  writeLines("cached input", file.path(staged, "cached.txt"))
  cached <- c(cache = staged)
  writeLines("sample==1.2.3", "requirements.lock")
  record <- list(
    manager = "requirements",
    lockfile = "requirements.lock",
    sha256 = .environment_lock_hash("requirements.lock")
  )
  commands <- character()
  local_mocked_bindings(
    .uv_find = function() NULL,
    .python_select = function(...) "base-python",
    .python_version = function(...) "3.12.3",
    .python_environment_command = function(exe, args, action, env = NULL) {
      commands <<- c(commands, action)
      if (identical(exe, "base-python")) {
        expect_identical(args[1:3], c("-I", "-m", "venv"))
        .test_python_environment_venv()
      }
      if ("--report" %in% args) {
        return('{"install":[]}')
      }
      if ("freeze" %in% args) {
        return("sample==1.2.3\n")
      }
      ""
    },
    .python_run = function(...) {
      expect_identical(.python_get(), .python_environment_interpreter())
      expect_identical(readLines("saved-cache/cached.txt"), "cached input")
      commands <<- c(commands, "replay")
      invisible(NULL)
    }
  )
  bad <- record
  bad$sha256 <- "wrong"
  expect_error(
    .reproduce_render("v1.0.0", cached = cached, python_environment = bad),
    "SHA-256"
  )
  expect_length(commands, 0L)
  expect_false(dir.exists(".venv"))
  expect_true(.reproduce_render(
    "v1.0.0",
    cached = cached,
    python_environment = record
  ))
  expect_identical(
    commands[1:2],
    c("Creating .venv", "Restoring requirements.lock")
  )
  expect_identical(tail(commands, 1L), "replay")
})

test_that("uv checks and snapshots an existing environment and replays in a fresh venv", {
  root <- .test_python_environment_project("uv", "pre")
  path <- .test_python_environment_venv()
  commands <- list()
  withr::local_envvar(c(UV_CACHE_DIR = NA, UV_PYTHON_INSTALL_DIR = NA))
  local_mocked_bindings(
    .uv_find = function() "uv",
    .python_select = function(...) "base-python",
    .python_version = function(...) "3.12.3",
    .python_environment_command = function(exe, args, action, env = NULL) {
      expect_identical(exe, "uv")
      expect_identical(
        env[["UV_PROJECT_ENVIRONMENT"]],
        as.character(.path_get(".venv"))
      )
      expect_identical(
        env[["UV_CACHE_DIR"]],
        file.path(.uv_managed_dir(), "cache")
      )
      expect_true("--no-python-downloads" %in% args)
      commands[[length(commands) + 1L]] <<- args
      if (identical(args[[1L]], "workspace")) {
        return(as.character(.path_get()))
      }
      if (identical(args[[1L]], "sync") && !("--check" %in% args)) {
        .test_python_environment_venv()
      }
      ""
    }
  )
  projr_build_patch(project = root)
  expect_identical(
    commands[[2L]][1:6],
    c("sync", "--check", "--locked", "--offline", "--python", path)
  )
  expect_identical(
    sum(vapply(commands, function(x) identical(x[[1]], "lock"), logical(1))),
    1L
  )
  record <- .buildlog_record(.version_get_v())$python_environment
  expect_identical(record$lockfile, "uv.lock")
  unlink(".venv", recursive = TRUE)
  expect_true(.reproduce_render("v1.0.0", python_environment = record))
  expect_true(dir.exists(".venv"))
  expect_true(any(vapply(
    commands,
    function(x) {
      identical(x[1:4], c("sync", "--locked", "--python", "base-python"))
    },
    logical(1)
  )))
})

test_that("a missing uv can be prepared without synchronising the project", {
  root <- .test_python_environment_project("uv", "never")
  .test_python_environment_venv()
  withr::local_envvar(c(PROJR_AUTO_INSTALL = "true"))
  commands <- character()
  local_mocked_bindings(
    .python_version = function(...) "3.12.3",
    .uv_find = function() if ("install uv" %in% commands) "uv",
    .uv_install = function() commands <<- c(commands, "install uv"),
    .python_environment_command = function(exe, args, ...) {
      commands <<- c(commands, args[[1L]])
      if (args[[1L]] == "workspace") {
        return(root)
      }
      expect_true("--check" %in% args)
      expect_true("--offline" %in% args)
      ""
    }
  )
  expect_true(projr_build_dev(project = root))
  expect_identical(commands, c("install uv", "workspace", "sync"))
})
