test_that("devcontainer initialization and Codespaces edits preserve user settings", {
  skip_if(.is_test_select())
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    writeLines('{"R": {"Version": "4.4.3"}, "Packages": {}}', "renv.lock")
    path <- projr_init_devcontainer(
      "lockfile",
      provider = "rocker",
      project = root
    )
    config <- jsonlite::fromJSON(path)
    expect_match(config$image, "rocker/r-ver:4.4.3@sha256:")
    expect_identical(
      config$customizations$vscode$extensions,
      c(
        "REditorSupport.r",
        "quarto.quarto",
        "redhat.vscode-yaml",
        "Posit.air-vscode",
        "GitHub.vscode-github-actions",
        "ms-python.python",
        "ms-toolsai.jupyter"
      )
    )
    projr_init_devcontainer(image = "custom", project = root)
    expect_match(jsonlite::fromJSON(path)$image, "4.4.3")
    expect_warning(
      projr_init_devcontainer(
        "4.6.2",
        overwrite = TRUE,
        image = "custom",
        extensions = character(),
        project = root
      ),
      "renv.lock records R 4.4.3"
    )
    projr_devcontainer_add_codespace(
      "org/data",
      repository = "org/analysis",
      project = root
    )
    expect_error(
      projr_devcontainer_add_codespace(
        "other/data",
        repository = "org/analysis",
        project = root
      ),
      "owned by org"
    )
    projr_devcontainer_update_codespace(
      "org/data",
      c(issues = "write"),
      repository = "org/analysis",
      project = root
    )
    config <- jsonlite::fromJSON(path, simplifyVector = FALSE)
    expect_identical(config$image, "custom")
    expect_identical(
      config$customizations$codespaces$repositories[["org/data"]]$permissions,
      list(issues = "write")
    )
  })
})

test_that("Codespaces defaults to the active compendium's repositories", {
  skip_if(.is_test_select())
  skip_if(Sys.which("git") == "")
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    processx::run("git", "init")
    processx::run(
      "git",
      c(
        "remote",
        "add",
        "origin",
        "https://github.com/org/compendium.git"
      )
    )
    dir.create(".devcontainer")
    path <- ".devcontainer/devcontainer.json"
    writeLines(
      '{"image":"example","customizations":{"vscode":{"settings":{}}}}',
      path
    )
    projr_init_compendium("org/default", project = root)
    projr_init_compendium(
      c(
        "# external repositories are used by the analysis",
        "org/data@main Data",
        "https://github.com/ORG/analysis.git nested/analysis",
        "git@github.com:org/report.git report --worktree",
        "other/public public",
        "hf:datasets/org/data",
        "@variant compendium"
      ),
      profile = "lab",
      project = root
    )
    withr::local_envvar(PROJR_PROFILE = "lab")

    projr_devcontainer_add_codespace(project = root)
    read_config <- function() jsonlite::fromJSON(path, simplifyVector = FALSE)
    read_repos <- function() {
      read_config()$customizations$codespaces$repositories
    }
    expect_named(read_repos(), c("org/data", "org/analysis", "org/report"))
    expect_identical(
      read_repos()[["org/data"]]$permissions,
      list(contents = "read")
    )

    projr_devcontainer_update_codespace(
      permissions = c(issues = "write"),
      project = root
    )
    expect_true(all(vapply(
      read_repos(),
      function(repo) {
        identical(repo$permissions, list(issues = "write"))
      },
      logical(1)
    )))
    expect_identical(read_config()$image, "example")
  })
})

test_that("workflow templates keep analysis manual and publishing separate", {
  skip_if(.is_test_select())
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    projr_init_compendium("org/analysis analysis", "analysis", project = root)
    writeLines(c("---", "title: Example", "---", "Project"), "README.Rmd")
    path <- projr_init_gha(badge = TRUE, repository = "org/compendium")
    config <- yaml::read_yaml(path)
    expect_named(config[["on"]], "workflow_dispatch")
    expect_identical(config$jobs$analysis$env$PROJR_CI_MODE, "compendium")
    install <- Filter(
      function(step) identical(step$name, "Install projr"),
      config$jobs$analysis$steps
    )[[1L]]
    expect_identical(install$with$packages, "SATVILab/projr@main, any::renv")
    expect_true(any(grepl("/badge.svg", readLines("README.Rmd"), fixed = TRUE)))
    expect_false(file.exists("README.md"))
    path <- projr_init_gha("devcontainer")
    expect_named(yaml::read_yaml(path)$jobs, "validate")
    path <- projr_init_gha("devcontainer", publish = TRUE, overwrite = TRUE)
    config <- yaml::read_yaml(path)
    expect_identical(config$jobs$publish$needs, "validate")
    expect_identical(config$jobs$publish$permissions$packages, "write")
    save <- Filter(
      function(step) identical(step$name, "Save validated image"),
      config$jobs$validate$steps
    )[[1L]]
    expect_match(save$run, "org.opencontainers.image.source", fixed = TRUE)
    expect_false(grepl(
      "GHCR_TOKEN",
      paste(unlist(config$jobs$validate), collapse = " ")
    ))
  })
})

test_that("setup files stay in the selected project", {
  skip_if(.is_test_select())
  skip_on_os("windows")
  root <- withr::local_tempdir()
  other <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    fs::link_create(other, ".github")
    expect_error(projr_init_gha(project = root), "outside the project")
    expect_false(dir.exists(file.path(other, "workflows")))
    unlink(".github")

    external <- file.path(other, "README.md")
    writeLines("external", external)
    fs::link_create(external, "README.md")
    expect_error(
      projr_init_gha(badge = TRUE, repository = "org/project", project = root),
      "symbolic link"
    )
    expect_identical(readLines(external), "external")
    expect_false(dir.exists(".github"))
  })
})

test_that("production and reproduction workflows share pinned R setup", {
  skip_if(.is_test_select())
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    generate <- function(template, ...) {
      path <- projr_init_gha(
        template,
        projr_ref = "refs/tags/v1.2.3",
        r_version = "4.5.1",
        project = root,
        ...
      )
      expect_false(any(grepl("@[a-z_]+@", readLines(path))))
      workflow <- yaml::read_yaml(path)
      expect_named(workflow[["on"]], "workflow_dispatch")
      steps <- workflow$jobs[[1L]]$steps
      actions <- vapply(
        Filter(function(step) !is.null(step$uses), steps),
        function(step) step$uses,
        character(1)
      )
      expect_true(all(grepl("@[0-9a-f]{40}$", actions)))
      expect_identical(
        workflow$jobs[[1L]]$env$PROJR_AUTO_INSTALL,
        "false"
      )
      setup <- Filter(
        function(step) grepl("^(r-lib|quarto-dev)/", step$uses %||% ""),
        steps
      )
      expect_identical(setup[[1L]]$with[["r-version"]], "4.5.1")
      expect_match(setup[[4L]]$with$packages, "SATVILab/projr@refs/tags/v1.2.3")
      list(workflow = workflow, setup = setup)
    }
    production <- generate("production", profile = c("ci", "public"))
    workflow <- production$workflow
    inputs <- workflow[["on"]]$workflow_dispatch$inputs
    expect_identical(inputs$bump$options, c("patch", "minor", "major"))
    expect_identical(inputs$profile$default, "ci,public")
    expect_identical(workflow$permissions, list(contents = "write"))
    expect_false(workflow$concurrency[["cancel-in-progress"]])
    job <- workflow$jobs$production
    expect_match(job[["if"]], "github.event.repository.default_branch")
    expect_identical(job$steps[[1L]]$with[["fetch-depth"]], 0L)
    expect_false(job$steps[[1L]]$with[["persist-credentials"]])
    expect_identical(
      tail(job$steps, 1L)[[1L]]$env$GITHUB_TOKEN,
      "${{ github.token }}"
    )
    expect_error(projr_init_gha("production", project = root), "already exists")

    reproduce <- generate("reproduce")
    workflow <- reproduce$workflow
    expect_named(
      workflow[["on"]]$workflow_dispatch$inputs,
      c("repository", "branch", "version", "commit", "destination")
    )
    expect_identical(workflow$permissions, list(contents = "read"))
    expect_identical(production$setup, reproduce$setup)
    steps <- workflow$jobs$reproduce$steps
    expect_false(any(grepl("actions/checkout", unlist(steps), fixed = TRUE)))
    expect_identical(tail(steps, 1L)[[1L]][["if"]], "always()")
  })
})

test_that("invalid workflow options leave the checkout untouched", {
  skip_if(.is_test_select())
  root <- withr::local_tempdir()
  usethis::with_project(root, quiet = TRUE, force = TRUE, {
    expect_error(projr_init_gha("invalid", project = root), "arg")
    expect_error(
      projr_init_gha("production", publish = TRUE, project = root),
      "publish"
    )
    expect_error(
      projr_init_gha("production", compendium = FALSE, project = root),
      "compendium"
    )
    expect_error(
      projr_init_gha("production", profile = "../bad", project = root),
      "profile"
    )
    expect_error(
      projr_init_gha("reproduce", badge = TRUE, project = root),
      "badge"
    )
    expect_error(
      projr_init_gha("reproduce", profile = "ci", project = root),
      "profile"
    )
    for (template in c("production", "reproduce")) {
      expect_error(
        projr_init_gha(template, r_version = "release", project = root),
        "r_version"
      )
      expect_error(
        projr_init_gha(template, projr_ref = "\n  bad", project = root),
        "projr_ref"
      )
    }
    expect_false(dir.exists(file.path(root, ".github")))
  })
})

test_that("production dispatch validates inputs before restoring and building", {
  skip_if(.is_test_select())
  root <- withr::local_tempdir()
  withr::local_dir(root)
  restored <- FALSE
  local_mocked_bindings(
    .gha_restore_dependencies = function() restored <<- TRUE,
    projr_build = function(bump_component, profile, project) {
      expect_true(restored)
      expect_identical(bump_component, "minor")
      expect_identical(profile, "ci,public")
      expect_identical(project, getwd())
    }
  )
  withr::local_envvar(c(PROJR_CI_BUMP = "dev", PROJR_CI_PROFILE = "../bad"))
  expect_error(.gha_production_run(), "patch, minor, major")
  Sys.setenv(PROJR_CI_BUMP = "minor")
  expect_error(.gha_production_run(), "profile")
  expect_false(restored)
  Sys.setenv(PROJR_CI_PROFILE = "ci, public")
  .gha_production_run()
})

test_that("hosted workflows reject a configured or recorded Python environment", {
  skip_if(.is_test_select())
  withr::local_dir(withr::local_tempdir())
  withr::local_envvar(c(
    PROJR_CI_BUMP = "patch",
    PROJR_CI_PROFILE = "ci",
    PROJR_PROFILE = NA_character_
  ))
  writeLines("build: {python: false}", "_projr.yml")
  writeLines("build: {python: {manager: uv}}", "_projr-ci.yml")
  local_mocked_bindings(
    .gha_restore_dependencies = function() stop("unexpected restore")
  )
  expect_error(.gha_production_run(), "do not support managed Python")
  expect_error(
    .gha_check_python_environment(list(manager = "requirements")),
    "do not support managed Python"
  )
  expect_invisible(.gha_check_python_environment())
})
