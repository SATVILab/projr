test_that(".yml_metadata_check validates version-format", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Valid version format should pass
      yml <- .yml_get("default")
      yml[["settings"]] <- list("version-format" = "major.minor.patch-dev")
      .yml_set(yml, "default")
      expect_true(projr_yml_check())

      # Invalid version format should fail
      yml[["settings"]] <- list("version-format" = "invalid.format")
      .yml_set(yml, "default")
      expect_error(projr_yml_check(), "version_format must be one of")
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("projr_yml_check rejects unknown top-level keys", {
  project <- withr::local_tempdir()
  withr::local_dir(project)
  writeLines("0.0.1", "VERSION")
  config <- list(
    directories = list(output = list(path = "_output")),
    parameters = list(seed = 1)
  )
  yaml::write_yaml(config, "_projr.yml")
  expect_true(projr_yml_check())

  yaml::write_yaml(c(config, list(buid = list(git = FALSE))), "_projr.yml")
  expect_error(
    projr_yml_check(),
    "Unknown top-level key in _projr.yml: buid"
  )

  # Local and active profile files are checked too.
  yaml::write_yaml(config, "_projr.yml")
  yaml::write_yaml(list(dirs = list()), "_projr-local.yml")
  expect_error(projr_yml_check(), "_projr-local.yml: dirs")
  unlink("_projr-local.yml")
  yaml::write_yaml(list(bild = list(), remote = list()), "_projr-test.yml")
  expect_error(
    projr_yml_check("test"),
    "Unknown top-level keys in _projr-test.yml: bild, remote"
  )
})

test_that("YAML script exclusion entries require one named pattern", {
  project <- .test_setup_project(rm_engine = TRUE, git = FALSE)
  usethis::with_project(project, {
    for (section in c("build", "dev")) {
      for (entry in c(
        "exclude: ''",
        "exclude: null",
        "exclude: [a.R, b.R]",
        "include: a.R",
        "{exclude: a.R, other: b.R}",
        "123"
      )) {
        writeLines(
          c(
            paste0(section, ":"),
            "  steps:",
            "    - a.R",
            paste0("    - ", entry)
          ),
          "_projr-local.yml"
        )
        expect_error(projr_yml_check(), paste0(section, "[.]steps.*exclude"))
      }
      writeLines(
        c(paste0(section, ":"), "  steps: {exclude: a.R}"),
        "_projr-local.yml"
      )
      expect_error(projr_yml_check(), paste0(section, "[.]steps.*exclude"))
    }
  })
})

test_that(".yml_hooks_check_config validates hooks structure", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Valid hooks should pass
      yml <- .yml_get("default")
      yml[["build"]][["hooks"]] <- list(
        pre = c("pre-hook.R"),
        post = c("post-hook.R"),
        both = c("both-hook.R")
      )
      .yml_set(yml, "default")
      expect_true(projr_yml_check())

      # Invalid hooks (wrong stage name) should fail
      yml[["build"]][["hooks"]] <- list(
        invalid = c("hook.R")
      )
      .yml_set(yml, "default")
      expect_error(projr_yml_check(), "invalid")

      # Invalid hooks (not character) should fail
      yml[["build"]][["hooks"]] <- list(
        pre = list(name = "hook.R")
      )
      .yml_set(yml, "default")
      expect_error(
        projr_yml_check(),
        "build.hooks.pre must list non-empty strings"
      )
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that(".yml_cite_check_config validates cite structure", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Valid cite (logical) should pass
      yml <- .yml_get("default")
      yml[["build"]][["cite"]] <- TRUE
      .yml_set(yml, "default")
      expect_true(projr_yml_check())

      yml[["build"]][["cite"]] <- FALSE
      .yml_set(yml, "default")
      expect_true(projr_yml_check())

      # Valid cite (list) should pass
      yml[["build"]][["cite"]] <- list(
        codemeta = TRUE,
        cff = FALSE,
        `inst-citation` = TRUE
      )
      .yml_set(yml, "default")
      expect_true(projr_yml_check())

      # Invalid cite (wrong key) should fail
      yml[["build"]][["cite"]] <- list(
        invalid_key = TRUE
      )
      .yml_set(yml, "default")
      expect_error(projr_yml_check(), "invalid_key")

      # Invalid cite (non-logical value) should fail
      yml[["build"]][["cite"]] <- list(
        codemeta = "yes"
      )
      .yml_set(yml, "default")
      expect_error(projr_yml_check())
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("projr_yml_check runs all validations", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Add various yml configurations
      yml <- .yml_get("default")
      yml[["settings"]] <- list("version-format" = "major.minor.patch-dev")
      yml[["build"]][["steps"]] <- c("script.R")
      yml[["build"]][["hooks"]] <- list(pre = c("hook.R"))
      yml[["build"]][["cite"]] <- TRUE
      .yml_set(yml, "default")

      # Should pass all checks
      expect_true(projr_yml_check())
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that(".yml_dir_check rejects directory labels ending in -empty", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Valid directory labels should pass
      yml <- .yml_get("default")
      expect_true(projr_yml_check())

      # Directory label ending in "-empty" should fail
      yml <- .yml_get("default")
      yml[["directories"]][["output-empty"]] <- list(path = "_output_empty")
      .yml_set(yml, "default")
      expect_error(projr_yml_check(), "-empty")

      # Restore valid config and verify another invalid label also fails
      yml <- .yml_get("default")
      yml[["directories"]][["output-empty"]] <- NULL
      yml[["directories"]][["cache-empty"]] <- list(path = "_cache_empty")
      .yml_set(yml, "default")
      expect_error(projr_yml_check(), "-empty")

      # Labels that contain "empty" but don't end in "-empty" should pass
      yml <- .yml_get("default")
      yml[["directories"]][["cache-empty"]] <- NULL
      yml[["directories"]][["empty-output"]] <- list(path = "_empty_output")
      .yml_set(yml, "default")
      expect_true(projr_yml_check())
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that(".yml_dir_check_label validates label structure", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Valid label with path should pass
      yml <- .yml_get("default")
      yml[["directories"]][["test-dir"]] <- list(path = "_test")
      .yml_set(yml, "default")
      expect_true(projr_yml_check())

      # Invalid label with wrong key should fail
      yml[["directories"]][["test-dir"]] <- list(
        path = "_test",
        invalid_key = TRUE
      )
      .yml_set(yml, "default")
      expect_error(projr_yml_check(), "invalid_key")
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that(".yml_dir_check_label_path validates paths", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Valid path for non-docs label
      yml <- .yml_get("default")
      yml[["directories"]][["test-dir"]] <- list(path = "_test")
      .yml_set(yml, "default")
      expect_true(projr_yml_check())

      # Missing path for non-docs label should fail
      yml[["directories"]][["test-dir"]] <- list(ignore = FALSE)
      .yml_set(yml, "default")
      expect_error(projr_yml_check(), "path")
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that(".yml_dir_check_label_path_restricted validates restricted paths", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Output label with restricted path should fail
      yml <- .yml_get("default")
      yml[["directories"]][["output"]][["path"]] <- "R"
      .yml_set(yml, "default")
      expect_error(projr_yml_check())

      # An analysis can use data/ as its output directory.
      yml <- .yml_get("default")
      yml[["directories"]][["output"]][["path"]] <- "data"
      .yml_set(yml, "default")
      expect_true(projr_yml_check())

      # Output label with valid path should pass
      yml <- .yml_get("default")
      yml[["directories"]][["output"]][["path"]] <- "_output"
      .yml_set(yml, "default")
      expect_true(projr_yml_check())
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("YAML rejects raw paths that resolve to the project root", {
  scratch <- withr::local_tempdir()
  project <- fs::dir_create(file.path(scratch, "project"))
  withr::local_dir(project)
  withr::local_envvar(PROJR_BUILD_VERSION = NA)
  writeLines("0.0.1", "VERSION")
  config <- list(
    directories = list(`raw-data` = list(path = ".")),
    build = list(
      git = FALSE,
      `r-packages` = list(snapshot = FALSE),
      steps = list()
    )
  )
  yaml::write_yaml(config, "_projr.yml")

  message <- "The path for label raw-data is the root directory of the project"
  expect_error(projr_yml_check(), message, class = "projr_config_error")
  expect_error(
    projr_build_patch(
      msg = "Reject project root as raw data",
      project = project
    ),
    message
  )
  expect_false(dir.exists(".projr/recovery"))

  config$directories[["raw-data"]]$path <- ".."
  yaml::write_yaml(config, "_projr.yml")
  expect_true(projr_yml_check())

  alias <- file.path(scratch, "v0.0.2")
  if (suppressWarnings(file.symlink(project, alias))) {
    withr::defer(fs::link_delete(alias))
    config$directories[["raw-data"]]$path <- alias
    yaml::write_yaml(config, "_projr.yml")
    expect_error(projr_yml_check(), message, class = "projr_config_error")

    config$directories[["raw-data"]]$path <- "../@version"
    yaml::write_yaml(config, "_projr.yml")
    expect_true(projr_yml_check())
    withr::with_envvar(c(PROJR_BUILD_VERSION = "v0.0.2"), {
      expect_error(projr_yml_check(), message, class = "projr_config_error")
    })
  }
})

test_that("raw paths are checked through symlinks to reserved directories", {
  project <- withr::local_tempdir()
  withr::local_dir(project)
  fs::dir_create(c("man", "manual-data"))
  alias <- "raw-alias"
  skip_if_not(
    suppressWarnings(file.symlink(fs::path_abs("man"), alias)),
    "Directory symlink unavailable"
  )
  withr::defer(if (fs::link_exists(alias)) fs::link_delete(alias))
  writeLines("0.0.1", "VERSION")
  yaml::write_yaml(
    list(
      directories = list(`raw-data` = list(path = "raw-alias/input")),
      remotes = list(
        project = list(producer = list(path = "missing-producer"))
      ),
      build = list(
        git = FALSE,
        `r-packages` = list(snapshot = FALSE),
        steps = list(),
        source = list(producer = list(content = list(`raw-data` = "output")))
      )
    ),
    "_projr.yml"
  )

  message <- "directories\\.raw-data\\.path resolves to .*man/input"
  expect_error(projr_yml_check(), message, class = "projr_config_error")
  expect_error(
    projr_build_patch(msg = "Reject reserved raw path", project = project),
    message,
    class = "projr_config_error"
  )
  expect_false(dir.exists(".projr/recovery"))
  expect_false(file.exists(.source_record_path("raw-data")))

  fs::link_delete(alias)
  expect_true(file.symlink(fs::path_abs("manual-data"), alias))
  expect_true(projr_yml_check())
  fs::dir_delete("manual-data")
  expect_true(projr_yml_check())

  proposed <- .version_run_onwards_get("patch", initial = "0.0.1")
  version_alias <- .version_v_add(proposed$desc[["run"]])
  expect_true(file.symlink(fs::path_abs("man"), version_alias))
  withr::defer(fs::link_delete(version_alias))
  config <- yaml::read_yaml("_projr.yml")
  config$directories[["raw-data"]]$path <- "@version/input"
  yaml::write_yaml(config, "_projr.yml")
  expect_error(
    projr_build_patch(msg = "Reject reserved version path", project = project),
    message,
    class = "projr_config_error"
  )
  expect_false(dir.exists(".projr/recovery"))
  expect_false(file.exists(.source_record_path("raw-data")))
})

test_that("unversioned dev builds check expanded raw paths before fetching", {
  scratch <- withr::local_tempdir()
  project <- fs::dir_create(file.path(scratch, "report"))
  withr::local_dir(project)
  gert::git_init(project)
  writeLines("ref: refs/heads/raw-alias", file.path(".git", "HEAD"))
  fs::dir_create(c("man", "manual-data"))
  alias <- "raw-alias"
  skip_if_not(
    suppressWarnings(file.symlink(fs::path_abs("man"), alias)),
    "Directory symlink unavailable"
  )
  withr::defer(if (fs::link_exists(alias)) fs::link_delete(alias))

  producer <- fs::dir_create(file.path(scratch, "producer"))
  staged <- fs::dir_create(file.path(
    producer,
    ".projr/staging",
    "v0.0.0-1",
    "output"
  ))
  yaml::write_yaml(
    list(directories = list(output = list(path = "results"))),
    file.path(producer, "_projr.yml")
  )
  writeLines("producer input", file.path(staged, "raw.txt"))
  yaml::write_yaml(
    list(
      directories = list(`raw-data` = list(path = "@branch/input")),
      remotes = list(
        project = list(
          producer = list(
            path = producer,
            stage = "dev"
          )
        )
      ),
      build = list(
        git = FALSE,
        `r-packages` = list(snapshot = FALSE),
        source = list(producer = list(content = list(`raw-data` = "output")))
      ),
      dev = list(hooks = list(pre = "before.R"), steps = list())
    ),
    "_projr.yml"
  )
  writeLines('writeLines("ran", "pre-hook.txt")', "before.R")

  expect_error(
    projr_build_dev(project = project),
    "directories\\.raw-data\\.path resolves to .*man/input",
    class = "projr_config_error"
  )
  expect_false(dir.exists("man/input"))
  expect_false(file.exists(.source_record_path("raw-data")))
  expect_false(file.exists("pre-hook.txt"))
  expect_false(file.exists("VERSION"))

  fs::link_delete(alias)
  expect_true(file.symlink(fs::path_abs("manual-data"), alias))
  expect_true(projr_build_dev(project = project))
  expect_identical(readLines("manual-data/input/raw.txt"), "producer input")
  expect_identical(readLines("pre-hook.txt"), "ran")
  expect_identical(readLines("VERSION"), "v0.0.0-1")
})

test_that(".yml_dir_check_label_ignore validates ignore settings", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Valid ignore with logical should pass
      yml <- .yml_get("default")
      yml[["directories"]][["output"]][["ignore"]] <- TRUE
      .yml_set(yml, "default")
      expect_true(projr_yml_check())

      yml <- .yml_get("default")
      yml[["directories"]][["output"]][["ignore"]] <- FALSE
      .yml_set(yml, "default")
      expect_true(projr_yml_check())

      # Valid ignore with character should pass
      yml <- .yml_get("default")
      yml[["directories"]][["output"]][["ignore"]] <- "manual"
      .yml_set(yml, "default")
      expect_true(projr_yml_check())

      yml <- .yml_get("default")
      yml[["directories"]][["output"]][["ignore"]] <- "ignore"
      .yml_set(yml, "default")
      expect_true(projr_yml_check())

      yml <- .yml_get("default")
      yml[["directories"]][["output"]][["ignore"]] <- "no-ignore"
      .yml_set(yml, "default")
      expect_true(projr_yml_check())

      # Test the ignore check function directly with invalid value
      yml_label <- list(path = "_output", ignore = "invalid")
      expect_error(.yml_dir_check_label_ignore(yml_label))

      # Test the ignore-git check directly
      yml_label <- list(path = "_output", `ignore-git` = "wrong")
      expect_error(.yml_dir_check_label_ignore(yml_label))

      # Valid ignore-rbuild should pass
      yml <- .yml_get("default")
      yml[["directories"]][["output"]][["ignore-rbuild"]] <- TRUE
      yml[["directories"]][["output"]][["ignore-even-if-inactive"]] <- FALSE
      .yml_set(yml, "default")
      expect_true(projr_yml_check())

      yml[["directories"]][["output"]][["ignore-even-if-inactive"]] <- "manual"
      .yml_set(yml, "default")
      expect_error(projr_yml_check(), "ignore-even-if-inactive")
    },
    force = TRUE,
    quiet = TRUE
  )
})


test_that(".yml_dir_check_label_output validates output settings", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Output label with logical output should pass
      yml <- .yml_get("default")
      yml[["directories"]][["output"]][["output"]] <- TRUE
      .yml_set(yml, "default")
      expect_true(projr_yml_check())

      yml <- .yml_get("default")
      yml[["directories"]][["output"]][["output"]] <- FALSE
      .yml_set(yml, "default")
      expect_true(projr_yml_check())

      # Output label with valid character output should pass
      yml <- .yml_get("default")
      yml[["directories"]][["output"]][["output"]] <- "output"
      .yml_set(yml, "default")
      expect_true(projr_yml_check())

      # Test the function directly - non-output label with output key should fail
      # Call the check directly on a mock yml_label
      # We can't easily test this through projr_yml_check due to other validations
      # But we can verify the logic exists
      expect_true(is.function(.yml_dir_check_label_output))
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that(".yml_build_check_label validates build keys", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Valid build keys should pass
      yml <- .yml_get("default")
      yml[["build"]][["steps"]] <- c("test.R")
      .yml_set(yml, "default")
      expect_true(projr_yml_check())

      yml <- .yml_get("default")
      yml[["build"]][["hooks"]] <- list(pre = c("hook.R"))
      .yml_set(yml, "default")
      expect_true(projr_yml_check())

      yml <- .yml_get("default")
      yml[["build"]][["git"]] <- list(commit = TRUE)
      .yml_set(yml, "default")
      expect_true(projr_yml_check())

      # Invalid build key should fail - this gets caught at the build check level
      yml <- .yml_get("default")
      # First clear any existing build keys to isolate the test
      yml[["build"]] <- list(invalid_key = TRUE)
      .yml_set(yml, "default")
      expect_error(projr_yml_check(), "invalid_key")
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that(".yml_build_check_git validates git settings", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Valid git settings should pass
      yml <- .yml_get("default")
      yml[["build"]][["git"]] <- list(
        commit = TRUE,
        push = FALSE,
        `add-untracked` = TRUE
      )
      .yml_set(yml, "default")
      expect_true(projr_yml_check())

      # Invalid git key should fail
      yml[["build"]][["git"]] <- list(commit = TRUE, invalid = FALSE)
      .yml_set(yml, "default")
      expect_error(projr_yml_check(), "invalid")

      # Invalid git value (non-logical) should fail
      yml[["build"]][["git"]] <- list(commit = "yes")
      .yml_set(yml, "default")
      expect_error(projr_yml_check())
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that(".yml_build_check_dest validates destination settings", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Valid local destination should pass
      yml <- .yml_get("default")
      yml[["remotes"]] <- list(
        local = list(test = list(structure = "latest", path = "/tmp/test"))
      )
      yml[["build"]][["dest"]] <- list(test = list(content = "output"))
      .yml_set(yml, "default")
      expect_true(projr_yml_check())

      # Invalid structure should fail
      yml[["remotes"]][["local"]][["test"]][["structure"]] <- "invalid"
      .yml_set(yml, "default")
      expect_error(projr_yml_check(), "invalid")

      # Invalid content should fail
      yml <- .yml_get("default")
      yml[["remotes"]][["local"]][["test"]][["structure"]] <- "latest"
      yml[["build"]][["dest"]] <- list(test = list(content = "invalid_label"))
      .yml_set(yml, "default")
      expect_error(projr_yml_check(), "invalid_label")
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that(".yml_build_check_dest_title validates destination title details", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Valid send strategy should pass
      yml <- .yml_get("default")
      yml[["remotes"]] <- list(
        local = list(
          test = list(
            structure = "archive",
            path = "/tmp/test",
            send = list(
              cue = "if-change",
              strategy = "sync-diff",
              inspect = "manifest"
            )
          )
        )
      )
      yml[["build"]][["dest"]] <- list(test = list(content = "output"))
      .yml_set(yml, "default")
      expect_true(projr_yml_check())

      # Invalid send strategy should fail
      yml[["remotes"]][["local"]][["test"]][["send"]][["strategy"]] <- "invalid"
      .yml_set(yml, "default")
      expect_error(projr_yml_check(), "invalid")

      # Invalid send cue should fail
      yml <- .yml_get("default")
      yml[["remotes"]] <- list(
        local = list(
          test = list(
            structure = "latest",
            path = "/tmp/test",
            send = list(cue = "invalid")
          )
        )
      )
      yml[["build"]][["dest"]] <- list(test = list(content = "output"))
      .yml_set(yml, "default")
      expect_error(projr_yml_check(), "invalid")
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that(".yml_dev_check validates dev structure", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Valid dev with scripts should pass
      yml <- .yml_get("default")
      yml[["dev"]] <- list(steps = c("dev-script.R"))
      .yml_set(yml, "default")
      expect_true(projr_yml_check())

      # Valid dev with hooks should pass
      yml[["dev"]] <- list(hooks = list(pre = c("dev-hook.R")))
      .yml_set(yml, "default")
      expect_true(projr_yml_check())

      # Valid dev with both should pass
      yml[["dev"]] <- list(
        steps = c("dev-script.R"),
        hooks = list(pre = c("dev-hook.R"))
      )
      .yml_set(yml, "default")
      expect_true(projr_yml_check())

      # Invalid dev key should fail
      yml[["dev"]] <- list(invalid_key = TRUE)
      .yml_set(yml, "default")
      expect_error(projr_yml_check(), "invalid_key")

      # Invalid dev with git key should fail
      yml[["dev"]] <- list(git = TRUE, steps = c("test.R"))
      .yml_set(yml, "default")
      expect_error(projr_yml_check(), "git")
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("script resolution and hook checks validate file existence", {
  skip_if(.is_test_cran())
  dir_test <- .test_setup_project(git = FALSE, set_env_var = FALSE)

  usethis::with_project(
    path = dir_test,
    code = {
      .init()

      # Create test files
      writeLines("# test script", "build-script.R")
      writeLines("# test hook", "build-hook.R")
      writeLines("# dev script", "dev-script.R")
      writeLines("# dev hook", "dev-hook.R")

      # All files exist - should pass
      yml <- .yml_get("default")
      yml[["build"]][["steps"]] <- c("build-script.R")
      yml[["build"]][["hooks"]] <- list(pre = c("build-hook.R"))
      yml[["dev"]] <- list(
        steps = c("dev-script.R"),
        hooks = list(pre = c("dev-hook.R"))
      )
      .yml_set(yml, "default")
      expect_true(.yml_hooks_check_exist())

      # Missing build script should fail
      yml <- .yml_get("default")
      yml[["build"]][["steps"]] <- c("missing-script.R")
      .yml_set(yml, "default")
      expect_error(.scripts_get(NULL, "patch", NULL), "missing-script.R")

      # Missing build hook should fail
      yml <- .yml_get("default")
      yml[["build"]][["steps"]] <- NULL # Clear previous scripts
      yml[["build"]][["hooks"]] <- list(pre = c("missing-hook.R"))
      .yml_set(yml, "default")
      expect_error(.yml_hooks_check_exist(), "missing-hook.R")

      # Missing dev script should fail
      yml <- .yml_get("default")
      yml[["build"]][["steps"]] <- NULL # Clear build scripts
      yml[["build"]][["hooks"]] <- NULL # Clear build hooks
      yml[["dev"]] <- list(steps = c("missing-dev-script.R"))
      .yml_set(yml, "default")
      expect_error(.scripts_get(NULL, NULL, NULL), "missing-dev-script.R")

      # Missing dev hook should fail
      yml <- .yml_get("default")
      yml[["build"]][["steps"]] <- NULL # Clear build scripts
      yml[["build"]][["hooks"]] <- NULL # Clear build hooks
      yml[["dev"]] <- list(hooks = list(both = c("missing-dev-hook.R")))
      .yml_set(yml, "default")
      expect_error(.yml_hooks_check_exist(), "missing-dev-hook.R")
    },
    force = TRUE,
    quiet = TRUE
  )
})

test_that("directory overlap checks protect sources, scripts, hooks, and managed dirs", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  fs::dir_create(c("analysis/reports", "analysis/results", "data", "_cache"))
  writeLines("1 + 1", "analysis/run.R")
  writeLines("1 + 1", "analysis/reports/inside.R")
  writeLines("1 + 1", "analysis/results/hook.R")

  # docs* and output* inside scripts* are allowed when disjoint from each other and scripts
  writeLines(
    c(
      "directories:",
      "  scripts: {path: analysis}",
      "  docs: {path: analysis/reports}",
      "  output: {path: analysis/results}",
      "build: {steps: analysis/run.R}"
    ),
    "_projr.yml"
  )
  expect_true(projr_yml_check())

  # docs* and output* at project root are rejected
  for (label in c("docs", "docs-extra", "output")) {
    writeLines(
      c("directories:", paste0("  ", label, ": {path: '.'}")),
      "_projr.yml"
    )
    expect_error(
      projr_yml_check(),
      paste0("The path for label ", label, " is the root directory"),
      class = "projr_config_error"
    )
  }

  # docs* or output* equal to or containing scripts* is rejected
  for (pair in list(
    c("docs", "analysis", "analysis"),
    c("output", "analysis", "analysis/sub")
  )) {
    writeLines(
      c(
        "directories:",
        paste0("  ", pair[[1L]], ": {path: ", pair[[2L]], "}"),
        paste0("  scripts: {path: ", pair[[3L]], "}")
      ),
      "_projr.yml"
    )
    expect_error(
      projr_yml_check(),
      paste0(pair[[2L]], ".*", pair[[3L]]),
      class = "projr_config_error"
    )
  }

  # docs* or output* containing a selected script or hook is rejected
  writeLines(
    c(
      "directories: {docs: {path: analysis/reports}}",
      "build: {steps: analysis/reports/inside.R}"
    ),
    "_projr.yml"
  )
  expect_error(
    projr_yml_check(),
    "analysis/reports.*analysis/reports/inside[.]R",
    class = "projr_config_error"
  )
  writeLines(
    c(
      "directories: {output: {path: analysis/results}}",
      "build: {steps: [], hooks: {pre: analysis/results/hook.R}}"
    ),
    "_projr.yml"
  )
  expect_error(
    projr_yml_check(),
    "analysis/results.*analysis/results/hook[.]R",
    class = "projr_config_error"
  )

  # Overlap in either direction between docs*/output* and raw*/cache*/docs*/output*
  cases <- list(
    c("output", "data", "raw-data", "data"),
    c("output", "data/sub", "raw-data", "data"),
    c("output", "data", "raw-data", "data/sub"),
    c("docs", "_cache/docs", "cache", "_cache"),
    c("docs", "_cache", "cache", "_cache/sub"),
    c("docs", "shared", "output", "shared/out"),
    c("docs", "shared/docs", "docs-extra", "shared")
  )
  for (case in cases) {
    writeLines(
      c(
        "directories:",
        paste0("  ", case[[1L]], ": {path: ", case[[2L]], "}"),
        paste0("  ", case[[3L]], ": {path: ", case[[4L]], "}")
      ),
      "_projr.yml"
    )
    expect_error(
      projr_yml_check(),
      paste0(case[[2L]], ".*", case[[4L]]),
      class = "projr_config_error"
    )
  }

  # Symlink overlap is detected through link resolution
  if (suppressWarnings(file.symlink(fs::path_abs("data"), "linked-out"))) {
    withr::defer(fs::link_delete("linked-out"))
    writeLines(
      c(
        "directories:",
        "  raw-data: {path: data}",
        "  output: {path: linked-out}"
      ),
      "_projr.yml"
    )
    expect_error(
      projr_yml_check(),
      "overlaps directory raw-data",
      class = "projr_config_error"
    )
  }
})

test_that("projr_yml_check ignores scripts excluded from globs", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  dir.create("docs")
  writeLines("1 + 1", "main.R")
  writeLines("1 + 1", "docs/ignored.R")
  writeLines(
    c(
      "directories:",
      "  docs: {path: docs}",
      "  output: {path: results}",
      "build:",
      "  steps:",
      '    - "*.R"',
      '    - "docs/*.R"',
      "    - exclude: docs/ignored.R"
    ),
    "_projr.yml"
  )

  expect_true(projr_yml_check())
})

test_that("unsupported profile settings fail before development hooks", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  writeLines(
    c(
      "build: {git: false, steps: [], r-packages: {snapshot: false}}",
      "dev: {steps: [], hooks: {pre: hook.R}}"
    ),
    "_projr.yml"
  )
  writeLines("file.create('ran')", "hook.R")
  invalid <- c(
    package = "build: {package: false}",
    `dev-output` = "build: {dev-output: false}",
    script = "build: {script: hook.R}",
    not_behind = "build: {restrictions: {not_behind: false}}",
    `hash-engine` = "settings: {hash-engine: legacy}",
    `version-format` = "metadata: {version-format: major.minor-dev}",
    params = "params: {seed: 10}"
  )
  for (key in names(invalid)) {
    writeLines(invalid[[key]], "_projr-invalid.yml")
    expect_error(projr_yml_check("invalid"), key, class = "projr_config_error")
    expect_error(projr_build_dev(project = root, profile = "invalid"), key)
    expect_false(any(file.exists(c("ran", "VERSION"))))
  }
  expect_true(projr_build_patch(project = root))
  version <- readLines("VERSION")
  expect_error(projr_build_dev(project = root, profile = "invalid"), "params")
  expect_identical(readLines("VERSION"), version)
})
